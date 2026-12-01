;;; org-llm-wiki-worker.el --- Detached Wiki digest process -*- lexical-binding: t; -*-

;;; Code:
(require 'org-llm-wiki)

(defconst org-llm-wiki-worker--log "_meta/org-llm-wiki/worker.log")
(defconst org-llm-wiki-worker--library-directory
  (file-name-directory (or load-file-name (locate-library "org-llm-wiki-worker"))))
(defconst org-llm-wiki-worker--settings
  '(org-llm-wiki-source-directory org-llm-wiki-directory
    org-llm-wiki-source-include-regexp org-llm-wiki-source-exclude-regexp
    org-llm-wiki-include-tags org-llm-wiki-exclude-tags
    org-llm-wiki-unit-max-bytes org-llm-wiki-unit-hard-max-bytes
    org-llm-wiki-request-timeout org-llm-wiki-auto-embed
    org-llm-wiki-embedding-backend org-llm-wiki-search-top-k
    org-llm-wiki-ingest-context-page-limit org-llm-wiki-ingest-context-max-bytes
    org-llm-wiki-rebuild-input-bytes org-llm-wiki-rebuild-max-batches
    org-llm-wiki-html-auto-build org-llm-wiki-html-site-title
    gptel-model gptel-use-curl gptel-curl-file-size-threshold
    gptel-api-key auth-sources exec-path))

(defun org-llm-wiki-worker--backend ()
  "Export the active backend using gptel's backend customization format."
  (require 'gptel)
  (let* ((backend (or org-llm-wiki-gptel-backend (default-value 'gptel-backend)))
         (export (get 'gptel-backend 'custom-get)))
    (unless backend (user-error "Configure a gptel backend before starting a Wiki digest"))
    (if export
        (let ((setting (make-symbol "wiki-worker-backend")))
          (set setting backend)
          (funcall export setting))
      backend)))

(defun org-llm-wiki-worker-start (mode due &optional scope)
  "Launch a detached worker for MODE, scheduled slot DUE and file SCOPE."
  (let ((owner (org-llm-wiki--lock-owner)))
    (when (or org-llm-wiki--run
              (and (file-exists-p (org-llm-wiki--path org-llm-wiki--lock-dir))
                   (not (org-llm-wiki--dead-lock-p owner))))
      (signal 'org-llm-wiki-locked (list (org-llm-wiki--root)))))
  (if (and due (org-llm-wiki--slot-covered-p due)) 'skipped
    (let* ((backend (org-llm-wiki-worker--backend))
           (settings (cl-loop for symbol in org-llm-wiki-worker--settings
                              when (boundp symbol)
                              collect (cons symbol (default-value symbol))))
           (model (or org-llm-wiki-gptel-model (cdr (assq 'gptel-model settings))))
           (library org-llm-wiki-worker--library-directory)
           (binary (expand-file-name invocation-name invocation-directory))
           (nohup (or (executable-find "nohup") (user-error "Wiki background digest requires nohup")))
           (log (org-llm-wiki--path org-llm-wiki-worker--log))
           (payload (let ((print-length nil) (print-level nil) (print-circle nil))
                      (setf (alist-get 'org-llm-wiki-directory settings) (org-llm-wiki--root)
                            (alist-get 'org-llm-wiki-source-directory settings)
                            (expand-file-name org-llm-wiki-source-directory))
                      (prin1-to-string
                       (list mode due scope settings (delq nil (mapcar (lambda (path)
                                                                  (and path (expand-file-name path)))
                                                                load-path)) backend model))))
           (default-directory (file-name-as-directory temporary-file-directory))
           (last-id (plist-get (org-llm-wiki--read org-llm-wiki--last-run-file) :id))
           process)
      (condition-case nil (read-from-string payload)
        (error (user-error "A Wiki or gptel setting cannot be passed to a background Emacs")))
      (make-directory (file-name-directory log) t)
      (setq process
            (make-process :name "org-llm-wiki-launcher" :connection-type 'pipe
                          :noquery t :buffer nil :sentinel #'ignore
                          :command (list "/bin/sh" "-c"
                                         "trap '' HUP; umask 077; log=$1; shift; IFS= read -r payload || exit 1; printf '%s\\n' \"$payload\" | \"$@\" >>\"$log\" 2>&1 &"
                                         "org-llm-wiki" log nohup binary "--batch" "-Q" "-L" library
                                         "-l" "org-llm-wiki-worker" "--eval" "(org-llm-wiki-worker-main)")))
      (process-send-string process (concat (base64-encode-string (encode-coding-string payload 'utf-8) t) "\n"))
      (let ((deadline (+ (float-time) 5)))
        (while (and (process-live-p process) (< (float-time) deadline))
          (accept-process-output process 0.05))
        (unless (and (eq (process-status process) 'exit) (zerop (process-exit-status process)))
          (when (process-live-p process) (delete-process process))
          (user-error "Could not launch Wiki worker; check %s" log)))
      (let ((deadline (+ (float-time) 5)) ready)
        (while (and (not ready) (< (float-time) deadline))
          (let ((owner (org-llm-wiki--lock-owner)))
            (setq ready (or (and (plist-get owner :run-id)
                                 (not (org-llm-wiki--dead-lock-p owner)))
                            (not (equal last-id (plist-get (org-llm-wiki--read
                                                          org-llm-wiki--last-run-file) :id))))))
          (unless ready (accept-process-output nil 0.05)))
        (if ready
            (message "Org LLM Wiki: M-x org-llm-wiki-progress shows background progress")
          (message "Org LLM Wiki: worker has not acquired the lock yet; check %s" log)))
      'started)))

(defun org-llm-wiki-worker-main ()
  "Read launcher settings over stdin and run the detached digest."
  (condition-case err
      (pcase-let ((`(,mode ,due ,scope ,settings ,paths ,backend ,model)
                   (car (read-from-string (decode-coding-string
                                           (base64-decode-string (read-string "")) 'utf-8)))))
        (setq load-path (cons org-llm-wiki-worker--library-directory paths))
        (require 'gptel)
        (dolist (setting settings) (set (car setting) (cdr setting)))
        (setq org-llm-wiki-gptel-model model)
        (when (consp backend)
          (require (car backend) nil t))
        (customize-set-variable 'gptel-backend backend)
        (org-llm-wiki-run-batch mode due scope))
    (org-llm-wiki-locked (message "Wiki worker: another digest owns the lock") (kill-emacs 1))
    (error (message "Wiki worker setup failed (%s)" (car err)) (kill-emacs 1))))

(provide 'org-llm-wiki-worker)
;;; org-llm-wiki-worker.el ends here
