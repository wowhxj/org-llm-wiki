;;; org-llm-wiki-conflict.el --- Local wiki conflict review -*- lexical-binding: t; indent-tabs-mode: nil; fill-column: 100; -*-

;;; Commentary:
;; Register trusted Core metadata with `org-llm-wiki-conflict-register', or
;; use `org-llm-wiki-conflict-register-locked' when holding the wiki lock.
;; `org-llm-wiki-conflict-list' exposes the ledger to the orchestrator.
;; The `retry' status is a durable request to replan from fresh evidence.
;; The `kept' status closes that candidate, not the source reconciliation.
;; Neither action edits any page, source baseline, or visibility state.
;; Adoption uses the Core rebuild transaction with an explicit live-page hash.

;;; Code:
(require 'diff)
(require 'tabulated-list)
(require 'org-llm-wiki)

(defconst org-llm-wiki-conflict--directory "_meta/org-llm-wiki/conflicts")
(defconst org-llm-wiki-conflict--reasons
  '(update-conflict archive-conflict manual-edit modified-buffer stale-target
                    stale-source ambiguous-ownership target-collision))

(defun org-llm-wiki-conflict--hash-p (value)
  "Return non-nil if VALUE is a lowercase hex SHA-256."
  (and (stringp value)
       (let ((case-fold-search nil))
         (string-match-p "\\`[0-9a-f]\\{64\\}\\'" value))))

(defun org-llm-wiki-conflict--metadata (metadata)
  "Return only validated, body-free fields from METADATA."
  (let ((page-id (plist-get metadata :page-id))
        (path (plist-get metadata :path))
        (reason (or (plist-get metadata :reason) 'update-conflict))
        (run-id (plist-get metadata :run-id))
        (base (plist-get metadata :base-hash))
        (current (plist-get metadata :current-hash))
        (sources (plist-get metadata :source-fingerprint))
         (detached (plist-get metadata :detach-source))
        (case-fold-search nil))
    (unless (and (stringp page-id)
                 (string-match-p "\\`[a-zA-Z0-9:_-]\\{1,200\\}\\'" page-id)
                 (stringp path)
                 (string-match-p
                  "\\`\\(?:concepts\\|entities\\|comparisons\\|queries\\)/[a-z0-9-]+\\.org\\'"
                  path)
                 (memq reason org-llm-wiki-conflict--reasons)
                 (or (null run-id)
                     (and (stringp run-id)
                          (string-match-p "\\`[a-zA-Z0-9_-]\\{1,128\\}\\'" run-id)))
                 (or (null base) (org-llm-wiki-conflict--hash-p base))
                 (or (null current) (org-llm-wiki-conflict--hash-p current))
                 (or (null sources) (org-llm-wiki-conflict--hash-p sources))
                 (or (null detached)
                     (and (stringp detached) (string-prefix-p "org:" detached)
                          (not (string-match-p "[[:cntrl:]]" detached)))))
      (error "Invalid wiki conflict metadata"))
    (append (list :page-id (substring-no-properties page-id)
          :path (substring-no-properties path) :reason reason
          :run-id (and run-id (substring-no-properties run-id))
          :base-hash (and base (substring-no-properties base))
          :current-hash (and current (substring-no-properties current))
          :source-fingerprint (and sources (substring-no-properties sources)))
            (when detached (list :detach-source (substring-no-properties detached))))))

(defun org-llm-wiki-conflict--id (metadata)
  "Return the conflict key for this page and version in METADATA."
  (org-llm-wiki-sha256-string
   (prin1-to-string (list (plist-get metadata :page-id) (plist-get metadata :path)
                          (plist-get metadata :reason) (plist-get metadata :base-hash)
                          (plist-get metadata :current-hash)
                          (plist-get metadata :source-fingerprint)))))

(defun org-llm-wiki-conflict--file (id name)
  "Return relative path for file NAME in conflict ID."
  (unless (org-llm-wiki-conflict--hash-p id) (error "Invalid wiki conflict ID"))
  (format "%s/%s/%s" org-llm-wiki-conflict--directory id name))

(defun org-llm-wiki-conflict--record (metadata id status candidate-hash)
  "Build a record from METADATA, ID, STATUS and CANDIDATE-HASH."
  (append metadata
          (list :version 1 :id id :status status :candidate-hash candidate-hash
                :candidate-path (and candidate-hash
                                     (org-llm-wiki-conflict--file
                                      id (concat candidate-hash ".org"))))))

(defun org-llm-wiki-conflict--read (id)
  "Read and validate persisted conflict ID, or return nil if missing."
  (let* ((relative (org-llm-wiki-conflict--file id "manifest.sexp"))
         (file (org-llm-wiki--path relative)))
    (when (file-exists-p file)
      (unless (file-regular-p file) (error "Invalid wiki conflict manifest"))
      (let* ((record (org-llm-wiki--read relative))
             (metadata (org-llm-wiki-conflict--metadata record))
             (status (plist-get record :status))
             (hash (plist-get record :candidate-hash)))
        (unless (and (equal id (org-llm-wiki-conflict--id metadata))
                     (memq status '(open kept retry adopted manual))
                     (or (null hash) (org-llm-wiki-conflict--hash-p hash))
                     (equal-including-properties
                      record (org-llm-wiki-conflict--record metadata id status hash)))
          (error "Invalid wiki conflict manifest"))
        record))))

(defun org-llm-wiki-conflict-find (metadata)
  "Find a review for METADATA and the current on-disk page version."
  (let* ((metadata (org-llm-wiki-conflict--metadata metadata))
         (target (org-llm-wiki--path (plist-get metadata :path))))
    (when (and (not (plist-get metadata :current-hash)) (file-regular-p target))
      (setq metadata (plist-put metadata :current-hash (org-llm-wiki-sha256-file target))))
    (org-llm-wiki-conflict--read (org-llm-wiki-conflict--id metadata))))

(defun org-llm-wiki-conflict-register-locked (metadata &optional candidate)
  "Register METADATA and optional rendered CANDIDATE while holding the wiki lock.
METADATA requires :page-id and :path, the managed wiki-relative Org path.
Optional fields are :run-id, :reason (one of `org-llm-wiki-conflict--reasons'),
:base-hash, :current-hash and :source-fingerprint (lowercase hex SHA-256).
The fingerprint should include the source version and policy.  If omitted,
source or policy changes alone will not produce a new conflict record.
If :current-hash is omitted, use the current file's disk hash when available.
Other fields are ignored.  CANDIDATE, when supplied, is inert Org text stored
separately.  Return the persisted record.  The same evidence reuses one record
across runs, preserving `kept' and reopening `retry' on fresh registration."
  (let* ((metadata (org-llm-wiki-conflict--metadata metadata))
         (path (org-llm-wiki--path (plist-get metadata :path)))
         (metadata (if (or (plist-get metadata :current-hash) (not (file-regular-p path)))
                       metadata
                     (plist-put metadata :current-hash (org-llm-wiki-sha256-file path))))
         (id (org-llm-wiki-conflict--id metadata))
         (old (org-llm-wiki-conflict--read id)))
    (unless (or (null candidate) (stringp candidate)) (error "Invalid wiki candidate"))
    (if (and old (or (eq (plist-get old :status) 'kept)
                     (and (eq (plist-get old :status) 'open)
                          (or (plist-get old :candidate-hash) (null candidate)))))
        old
      (let* ((hash (and candidate (org-llm-wiki-sha256-string candidate)))
             (record (org-llm-wiki-conflict--record metadata id 'open hash)))
        (when hash
          (let ((file (org-llm-wiki--path (plist-get record :candidate-path))))
            (unless (file-exists-p file)
              (org-llm-wiki--write file (substring-no-properties candidate) t))
            (unless (and (file-regular-p file) (equal hash (org-llm-wiki-sha256-file file)))
              (error "Conflict candidate changed on disk"))))
        (org-llm-wiki--save (org-llm-wiki-conflict--file id "manifest.sexp") record)
        record))))

(defun org-llm-wiki-conflict-register (metadata &optional candidate)
  "Register METADATA and optional CANDIDATE under the shared wiki lock.
See `org-llm-wiki-conflict-register-locked' for the record format."
  (org-llm-wiki-call-with-lock
   org-llm-wiki-directory
   (lambda () (org-llm-wiki-conflict-register-locked metadata candidate))))

(defun org-llm-wiki-conflict-list (&optional status)
  "Return persistent conflict records in this wiki, optionally filtered by STATUS.
`open' records need review and `retry' records await fresh planning.
`kept' records document local decisions with source reconciliation still due."
  (let ((dir (org-llm-wiki--path org-llm-wiki-conflict--directory))
        (case-fold-search nil) records)
    (when (file-directory-p dir)
      (dolist (id (directory-files dir nil "\\`[0-9a-f]\\{64\\}\\'"))
        (let ((record (org-llm-wiki-conflict--read id)))
          (when (and record (or (null status) (eq status (plist-get record :status))))
            (push record records)))))
    (nreverse records)))

(defvar-local org-llm-wiki-conflict--root nil)
(defvar-local org-llm-wiki-conflict--source-root nil)

(defun org-llm-wiki-conflict--refresh ()
  "Read this buffer's conflict ledger into `tabulated-list-entries'."
  (let ((org-llm-wiki-directory org-llm-wiki-conflict--root)
        (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root))
    (setq tabulated-list-entries
          (mapcar (lambda (record)
                    (list record
                          (vector (symbol-name (plist-get record :status))
                                  (plist-get record :path)
                                  (symbol-name (plist-get record :reason))
                                  (if (and (eq (plist-get record :status) 'open)
                                           (plist-get record :candidate-path)) "Yes" ""))))
                  (org-llm-wiki-conflict-list)))))

(defvar-keymap org-llm-wiki-conflict-mode-map
  :doc "Keyboard commands for reviewing wiki conflicts."
  :parent tabulated-list-mode-map
  "RET" #'org-llm-wiki-conflict-visit
  "v" #'org-llm-wiki-conflict-visit-candidate
  "d" #'org-llm-wiki-conflict-diff
  "e" #'org-llm-wiki-conflict-ediff
  "a" #'org-llm-wiki-conflict-adopt
  "k" #'org-llm-wiki-conflict-keep
  "m" #'org-llm-wiki-conflict-mark-manual
  "r" #'org-llm-wiki-conflict-retry)

(define-derived-mode org-llm-wiki-conflict-mode tabulated-list-mode "Wiki Conflicts"
  "Review wiki conflicts.
\\<org-llm-wiki-conflict-mode-map>\\[org-llm-wiki-conflict-diff] shows the diff.
\\[org-llm-wiki-conflict-visit] opens the current page.
\\[org-llm-wiki-conflict-visit-candidate] previews the candidate.
\\[org-llm-wiki-conflict-ediff] opens an editable draft in Ediff.
\\[org-llm-wiki-conflict-keep] keeps the current page.
\\[org-llm-wiki-conflict-retry] requests replanning."
  (setq tabulated-list-format [("Status" 8 t) ("Page" 34 t)
                               ("Reason" 22 t) ("Candidate" 10 nil)])
  (add-hook 'tabulated-list-revert-hook #'org-llm-wiki-conflict--refresh nil t)
  (tabulated-list-init-header))

;;;###autoload
(defun org-llm-wiki-conflicts ()
  "Open the local wiki's keyboard-driven conflict list."
  (interactive)
  (let* ((wiki (org-llm-wiki--root))
         (source (file-name-as-directory (expand-file-name org-llm-wiki-source-directory)))
         (buffer (get-buffer-create (format "*Wiki Conflicts: %s*" wiki))))
    (with-current-buffer buffer
      (org-llm-wiki-conflict-mode)
      (setq org-llm-wiki-conflict--root wiki
            org-llm-wiki-conflict--source-root source
            default-directory wiki)
      (org-llm-wiki-conflict--refresh)
      (tabulated-list-print))
    (pop-to-buffer buffer)))

(defun org-llm-wiki-conflict--at-point ()
  "Return the record at point if it still matches the ledger."
  (let ((record (or (tabulated-list-get-id) (user-error "No conflict on this line"))))
    (unless (equal record (org-llm-wiki-conflict--read (plist-get record :id)))
      (user-error "Conflict changed on disk, refresh with g"))
    record))

(defun org-llm-wiki-conflict-visit ()
  "Visit the current local page for the conflict at point."
  (interactive)
  (let* ((org-llm-wiki-directory org-llm-wiki-conflict--root)
         (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root)
         (record (org-llm-wiki-conflict--at-point))
         (path (org-llm-wiki--path (plist-get record :path)))
         (enable-local-variables nil)
         (enable-local-eval nil))
    (unless (file-regular-p path) (user-error "Current page is missing"))
    (find-file path)))

(defun org-llm-wiki-conflict--insert-candidate (record)
  "Insert locally stored candidate for open RECORD after verifying its hash."
  (unless (and (eq (plist-get record :status) 'open) (plist-get record :candidate-path))
    (user-error "No reviewable candidate"))
  (let ((path (org-llm-wiki--path (plist-get record :candidate-path))) text)
    (unless (file-regular-p path) (user-error "Conflict candidate is missing"))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally path)
      (unless (equal (plist-get record :candidate-hash) (secure-hash 'sha256 (current-buffer)))
        (user-error "Conflict candidate changed on disk"))
      (setq text (decode-coding-string (buffer-string) 'utf-8-unix)))
    (insert text)))

(defun org-llm-wiki-conflict-visit-candidate ()
  "Show an inert, read-only snapshot of the local candidate at point."
  (interactive)
  (let* ((org-llm-wiki-directory org-llm-wiki-conflict--root)
         (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root)
         (record (org-llm-wiki-conflict--at-point))
         (text (with-temp-buffer
                 (org-llm-wiki-conflict--insert-candidate record)
                 (buffer-string)))
         (buffer (get-buffer-create
                  (format "*Wiki Candidate: %s%s*"
                          org-llm-wiki-directory (plist-get record :path)))))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buffer)))

(defun org-llm-wiki-conflict-diff ()
  "Compare the local candidate with the current page, including unsaved edits."
  (interactive)
  (let* ((org-llm-wiki-directory org-llm-wiki-conflict--root)
         (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root)
         (record (org-llm-wiki-conflict--at-point))
         (path (org-llm-wiki--path (plist-get record :path)))
         (visiting (find-buffer-visiting path)))
    (with-temp-buffer
      (rename-buffer (concat "Current " (plist-get record :path)) t)
      (when (file-regular-p path) (insert-file-contents path))
      (when (and visiting (buffer-modified-p visiting))
        (erase-buffer)
        (insert (with-current-buffer visiting
                  (save-restriction
                    (widen)
                    (buffer-substring-no-properties (point-min) (point-max))))))
      (let ((old (current-buffer)))
        (with-temp-buffer
          (rename-buffer (concat "Candidate " (plist-get record :path)) t)
          (org-llm-wiki-conflict--insert-candidate record)
          (display-buffer (diff-no-select old (current-buffer) "-u" t)))))))

(defun org-llm-wiki-conflict--decide (status)
  "Record the review decision STATUS under the global lock."
  (let ((org-llm-wiki-directory org-llm-wiki-conflict--root)
        (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root))
    (org-llm-wiki-call-with-lock
     org-llm-wiki-directory
     (lambda ()
       (let* ((record (org-llm-wiki-conflict--at-point))
              (path (org-llm-wiki--path (plist-get record :path))))
         (when (eq status 'kept)
           (unless (eq (plist-get record :status) 'open) (user-error "Conflict is not open"))
           (unless (equal (plist-get record :current-hash)
                          (and (file-regular-p path) (org-llm-wiki-sha256-file path)))
             (user-error "Current page changed, request a fresh review with r")))
         (org-llm-wiki--save (org-llm-wiki-conflict--file (plist-get record :id) "manifest.sexp")
                             (plist-put record :status status)))))
    (org-llm-wiki-conflict--refresh)
    (tabulated-list-print t)))

(declare-function org-llm-wiki-update-adopt "org-llm-wiki-update" (record text &optional merged))
(declare-function ediff-buffers "ediff" (buffer-A buffer-B &optional startup-hooks job-name))
(defvar-local org-llm-wiki-conflict--draft-review nil)

(defun org-llm-wiki-conflict--install-reviewed (record &optional merged)
  "Install RECORD's verified candidate or MERGED draft under the Wiki lock."
  (org-llm-wiki-call-with-lock
   org-llm-wiki-directory
   (lambda ()
     (let ((id (plist-get record :id)))
       (unless (equal record (org-llm-wiki-conflict--read id))
         (user-error "Conflict changed, refresh the review list"))
       (let ((text (with-temp-buffer
                     (org-llm-wiki-conflict--insert-candidate record)
                     (buffer-string))))
         (require 'org-llm-wiki-update)
         (org-llm-wiki-update-adopt record text merged)
         (org-llm-wiki--save (org-llm-wiki-conflict--file id "manifest.sexp")
                             (plist-put (copy-sequence record) :status 'adopted)))))))

(declare-function org-llm-wiki-reconcile-approve-archive "org-llm-wiki-reconcile" (record))

(defun org-llm-wiki-conflict-adopt ()
  "Approve a candidate or archive the reviewed orphan page."
  (interactive)
  (let* ((org-llm-wiki-directory org-llm-wiki-conflict--root)
         (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root)
         (record (org-llm-wiki-conflict--at-point))
         (archive (eq (plist-get record :reason) 'archive-conflict)))
    (when (yes-or-no-p (if archive "Archive the reviewed saved orphan page? "
                        "Adopt this candidate and archive the current page? "))
      (if archive
          (org-llm-wiki-call-with-lock
           org-llm-wiki-directory
           (lambda ()
             (let ((id (plist-get record :id)))
               (unless (and (eq (plist-get record :status) 'open)
                            (equal record (org-llm-wiki-conflict--read id)))
                 (user-error "Archive review changed, refresh the review list"))
               (require 'org-llm-wiki-reconcile)
               (org-llm-wiki-reconcile-approve-archive record)
               (org-llm-wiki--save (org-llm-wiki-conflict--file id "manifest.sexp")
                                   (plist-put (copy-sequence record) :status 'adopted)))))
        (org-llm-wiki-conflict--install-reviewed record))
      (org-llm-wiki-conflict--refresh)
      (tabulated-list-print t)
      (message "%s The next digest verifies publication."
               (if archive "Page archived." "Candidate adopted.")))))

(defun org-llm-wiki-conflict-submit-draft ()
  "Approve the edited draft and archive the reviewed page version."
  (interactive)
  (unless org-llm-wiki-conflict--draft-review (user-error "No Wiki draft review"))
  (pcase-let ((`(,wiki ,source ,record) org-llm-wiki-conflict--draft-review))
    (when (yes-or-no-p "Confirm this draft excludes withdrawn material and archive the old page? ")
      (let ((org-llm-wiki-directory wiki) (org-llm-wiki-source-directory source))
        (org-llm-wiki-conflict--install-reviewed
         record (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
        (setq org-llm-wiki-conflict--draft-review nil)
        (setq buffer-read-only t))
      (message "Draft adopted. The next digest verifies publication."))))

(defun org-llm-wiki-conflict-ediff ()
  "Compare the saved version with an editable copy of the candidate."
  (interactive)
  (let* ((org-llm-wiki-directory org-llm-wiki-conflict--root)
         (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root)
         (record (org-llm-wiki-conflict--at-point))
         (path (org-llm-wiki--path (plist-get record :path)))
         (original (generate-new-buffer "*Wiki Ediff Current*"))
         (draft (generate-new-buffer "*Wiki Ediff Draft*"))
         started)
    (unwind-protect
        (progn
          (with-current-buffer original
            (set-buffer-multibyte nil)
            (insert-file-contents-literally path)
            (unless (equal (plist-get record :current-hash) (secure-hash 'sha256 (current-buffer)))
              (user-error "Saved page changed; request a fresh review with r"))
            (let ((text (decode-coding-string (buffer-string) 'utf-8-unix)))
              (erase-buffer)
              (set-buffer-multibyte t)
              (insert text))
            (special-mode))
          (with-current-buffer draft
            (org-llm-wiki-conflict--insert-candidate record)
            (use-local-map (make-sparse-keymap))
            (local-set-key (kbd "C-c C-c") #'org-llm-wiki-conflict-submit-draft)
            (setq org-llm-wiki-conflict--draft-review
                  (list org-llm-wiki-directory org-llm-wiki-source-directory record))
            (add-hook 'kill-buffer-hook (lambda () (when (buffer-live-p original) (kill-buffer original))) nil t)
            (set-buffer-modified-p nil))
          (require 'ediff)
          (ediff-buffers original draft)
          (setq started t)
          (message "Edit the draft, quit Ediff, then use C-c C-c in the draft to approve"))
      (unless started
        (when (buffer-live-p draft) (kill-buffer draft))
        (when (buffer-live-p original) (kill-buffer original))))))

(declare-function org-llm-wiki-recovery--pending-p "org-llm-wiki-recovery" ())

(defun org-llm-wiki-conflict--mark-manual (record)
  "Set aside the saved version in RECORD as an independent manual page."
  (require 'org-llm-wiki-recovery)
  (when (org-llm-wiki-recovery--pending-p)
    (user-error "Recover pending Wiki transactions before converting the page"))
  (let* ((id (plist-get record :page-id))
         (state (org-llm-wiki--state))
         (entry (assoc id (plist-get state :pages)))
         (page (cdr entry))
         (path (plist-get record :path))
         (file (org-llm-wiki--path path))
         (hash (plist-get record :current-hash))
         (buffer (find-buffer-visiting file)))
    (unless (and (memq (plist-get record :status) '(open kept))
                 (equal record (org-llm-wiki-conflict--read (plist-get record :id)))
                 page (equal path (plist-get page :path))
                 (= 1 (cl-count path (plist-get state :pages) :test #'equal
                                :key (lambda (item) (plist-get (cdr item) :path))))
                 hash (file-regular-p file) (equal hash (org-llm-wiki-sha256-file file))
                 (equal (plist-get record :base-hash) (plist-get page :hash))
                 (not (file-locked-p file))
                 (or (not buffer) (and (not (buffer-modified-p buffer))
                                       (verify-visited-file-modtime buffer))))
      (user-error "The review or saved page changed; refresh the conflict before converting"))
    (org-llm-wiki--suppress state)
    (setf (plist-get state :suppressed) t
          (plist-get page :historical-sources)
          (delete-dups (append (plist-get page :historical-sources) (plist-get page :sources)))
          (plist-get page :sources) nil
          (plist-get page :source-hashes) nil
          (plist-get page :ledger-sources) nil
          (plist-get page :evidence) nil
          (plist-get page :indexed-hash) nil
          (plist-get page :manual) t
          (plist-get page :withdrawn) t
          (plist-get page :manual-hold-hash) hash)
    (setcdr entry page)
    ;; Record the withdrawal before committing the detached state so ledger
    ;; recovery cannot republish the historical version.
    (org-llm-wiki--save (org-llm-wiki--manual-ledger id)
                        (list :id id :path path :hash hash :historical-sources
                              (plist-get page :historical-sources)))
    (org-llm-wiki--persist-state state)
    (org-llm-wiki--save (org-llm-wiki-conflict--file (plist-get record :id) "manifest.sexp")
                        (plist-put (copy-sequence record) :status 'manual))))

(defun org-llm-wiki-conflict-mark-manual ()
  "Detach the reviewed page and keep its saved version withdrawn."
  (interactive)
  (let* ((org-llm-wiki-directory org-llm-wiki-conflict--root)
         (org-llm-wiki-source-directory org-llm-wiki-conflict--source-root)
         (record (org-llm-wiki-conflict--at-point)))
    (when (yes-or-no-p "Detach automatic sources and keep this saved version withdrawn? ")
      (org-llm-wiki-call-with-lock org-llm-wiki-directory
                                  (lambda () (org-llm-wiki-conflict--mark-manual record)))
      (org-llm-wiki-conflict--refresh)
      (tabulated-list-print t)
      (message "Page is independent and remains withdrawn."))))

(defun org-llm-wiki-conflict-keep ()
  "Close the candidate while retaining the current page and pending reconciliation."
  (interactive)
  (org-llm-wiki-conflict--decide 'kept)
  (message "Kept current page. Source reconciliation remains pending."))

(defun org-llm-wiki-conflict-retry ()
  "Close the candidate and persist a request to replan from fresh evidence."
  (interactive)
  (org-llm-wiki-conflict--decide 'retry)
  (message "Conflict queued for replanning."))

(provide 'org-llm-wiki-conflict)
;;; org-llm-wiki-conflict.el ends here
