;;; org-llm-wiki-ui.el --- Keyboard-driven wiki search results -*- lexical-binding: t; -*-

;;; Commentary:
;; The embedding backend may receive the query.  Results are checked against
;; the core page visibility and version before display or navigation.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'button)
(require 'org-llm-wiki)
(require 'org-llm-wiki-search)

(defvar-local org-llm-wiki-ui--root nil)
(defvar-local org-llm-wiki-ui--query "")
(defvar-local org-llm-wiki-ui--mode 'hybrid)
(defvar-local org-llm-wiki-ui--filters nil)
(defvar-local org-llm-wiki-ui--generation nil)
(defvar-local org-llm-wiki-ui--results nil)
(defvar-local org-llm-wiki-ui--status nil)
(defvar-local org-llm-wiki-ui--follow nil)
(defvar-local org-llm-wiki-ui--index -1)
(defvar-local org-llm-wiki-ui--backlinks-target nil)
(defvar-local org-llm-wiki-ui--expanded-pages nil)

(defun org-llm-wiki-ui--visible-results ()
  "Return results in navigation order, including expanded matches."
  (cl-loop for result in org-llm-wiki-ui--results
           collect result
           when (member (plist-get result :id) org-llm-wiki-ui--expanded-pages)
           append (plist-get result :additional-hits)))

(defun org-llm-wiki-ui--safe-path (root result)
  "Return authorized local path for RESULT under ROOT, or nil."
  (condition-case nil
      (let* ((relative (plist-get result :path))
             (path (and (stringp root) (not (file-remote-p root))
                        (equal root (file-name-as-directory (file-truename root)))
                        (stringp relative) (not (file-name-absolute-p relative))
                        (not (member ".." (split-string relative "/")))
                        (expand-file-name relative root)))
             (canonical (and path (file-truename path))))
        (when (and canonical (not (file-remote-p canonical))
                   (file-in-directory-p canonical root)
                   (file-regular-p canonical) (file-readable-p canonical)
                   (plist-get result :id) (plist-get result :hash)
                   (org-llm-wiki-page-current-p
                    root (plist-get result :id) relative (plist-get result :hash)))
          canonical))
    (error nil)))

(defun org-llm-wiki-ui--render ()
  "Render results as selectable, copyable text."
  (let ((inhibit-read-only t))
    (erase-buffer)
    (if org-llm-wiki-ui--backlinks-target
        (insert (format "Backlinks to %s\nStatus: %s   Results: %d\n"
                        org-llm-wiki-ui--query org-llm-wiki-ui--status
                        (length org-llm-wiki-ui--results)))
      (let* ((fts-only (eq org-llm-wiki-ui--status 'fts-only))
             (local (or fts-only (eq org-llm-wiki-ui--mode 'keyword))))
        (insert (format (concat "Wiki search: %s\nMode: %s   Backend: %s   "
                                "Status: %s   Results: %d\nFilters: %S\n")
                        org-llm-wiki-ui--query
                        (if fts-only "keyword [FTS-only]" org-llm-wiki-ui--mode)
                        (if local "local FTS"
                          (format "%s %s" (plist-get org-llm-wiki-embedding-backend :kind)
                                  (plist-get org-llm-wiki-embedding-backend :model)))
                        (or org-llm-wiki-ui--status 'searching)
                        (length org-llm-wiki-ui--results) org-llm-wiki-ui--filters))
        (unless (eq org-llm-wiki-ui--mode 'keyword)
          (insert "This mode may send the query to the configured embedding backend.\n"))))
    (insert "\n")
    (if (null org-llm-wiki-ui--results)
        (insert (if (eq org-llm-wiki-ui--status 'searching) "Searching…\n" "No visible results.\n"))
      (cl-loop for result in (org-llm-wiki-ui--visible-results) for i from 0 do
               (let ((start (point))
                     (tags (plist-get result :tags))
                     (snippet (or (plist-get result :snippet) "")))
                 (insert-text-button
                  (format "%s — %s%s\n" (or (plist-get result :title) "Untitled")
                           (or (plist-get result :heading) "")
                           (if-let* ((hits (plist-get result :additional-hits)))
                               (if (member (plist-get result :id) org-llm-wiki-ui--expanded-pages)
                                   " [e: collapse]"
                                 (format " [e: %d more]" (length hits)))
                             ""))
                   'follow-link t 'action (lambda (button)
                                           (goto-char (button-start button))
                                           (org-llm-wiki-ui-open)))
                 (insert (format "  [%s] %s  %s:%s\n  %s\n\n"
                                 (or (plist-get result :type) "")
                                 (mapconcat #'identity tags ", ")
                                 (plist-get result :path) (or (plist-get result :line) 1)
                                 (replace-regexp-in-string "\n" "\n  " snippet)))
                 (add-text-properties start (point) (list 'org-llm-wiki-ui-index i)))))
    (goto-char (point-min))))

(defun org-llm-wiki-ui--receive (buffer generation results status)
  "Accept RESULTS and STATUS for BUFFER only if GENERATION is current."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq generation org-llm-wiki-ui--generation)
        (setq org-llm-wiki-ui--results
              (cl-remove-if-not (lambda (result)
                                  (org-llm-wiki-ui--safe-path org-llm-wiki-ui--root result))
                                results)
              org-llm-wiki-ui--status status org-llm-wiki-ui--index -1
               org-llm-wiki-ui--expanded-pages nil)
        (org-llm-wiki-ui--render)))))

(defun org-llm-wiki-ui-repeat ()
  "Repeat the current search, invalidating older callbacks."
  (interactive)
  (unless (and org-llm-wiki-ui--root (not (string-blank-p org-llm-wiki-ui--query)))
    (user-error "Enter a search query"))
  (if org-llm-wiki-ui--backlinks-target
      (org-llm-wiki-ui--refresh-backlinks)
    (let ((generation (setq org-llm-wiki-ui--generation (make-symbol "search")))
          (buffer (current-buffer)) db)
      (setq org-llm-wiki-ui--results nil org-llm-wiki-ui--status 'searching
            org-llm-wiki-ui--index -1 next-error-last-buffer buffer)
      (org-llm-wiki-ui--render)
      (condition-case nil
          (progn
            (setq db (org-llm-wiki-search-open org-llm-wiki-ui--root))
            (org-llm-wiki-search-request
             db org-llm-wiki-ui--query org-llm-wiki-ui--mode
             (lambda (results status)
               (when db
                 (prog1 (org-llm-wiki-search-close db)
                   (setq db nil))
                 (org-llm-wiki-ui--receive buffer generation results status)))
             (plist-put (copy-sequence org-llm-wiki-ui--filters) :additional-hits t)))
        (error
         (when db (org-llm-wiki-search-close db))
         (org-llm-wiki-ui--receive buffer generation nil 'error))))))

(defun org-llm-wiki-ui-cancel ()
  "Discard the response to the current outstanding search."
  (interactive)
  (when (eq org-llm-wiki-ui--status 'searching)
    (setq org-llm-wiki-ui--generation nil org-llm-wiki-ui--status 'cancelled)
    (org-llm-wiki-ui--render)))

(defun org-llm-wiki-ui-quit ()
  "Cancel any outstanding search and quit the results window."
  (interactive)
  (org-llm-wiki-ui-cancel)
  (quit-window))

(defun org-llm-wiki-ui--selected ()
  "Return the selected result, or signal an error."
  (let* ((at (get-text-property (point) 'org-llm-wiki-ui-index))
         (index (if (integerp at) at org-llm-wiki-ui--index)))
    (or (and (>= index 0) (nth index (org-llm-wiki-ui--visible-results)))
        (user-error "No result selected"))))

(defun org-llm-wiki-ui--source-buffer (path)
  "Return a visiting buffer for the current on-disk version of PATH."
  (let* ((enable-local-variables nil)
         (enable-local-eval nil)
         (buffer (or (find-buffer-visiting path) (find-file-noselect path))))
    (with-current-buffer buffer
      (unless (and (not (buffer-modified-p)) (verify-visited-file-modtime buffer))
        (user-error "Visiting buffer differs from the indexed file")))
    buffer))

(defun org-llm-wiki-ui--discard-stale-result (result)
  "Hide stale RESULT and signal a user error."
  (setq org-llm-wiki-ui--results
        (if org-llm-wiki-ui--backlinks-target
            (delq result org-llm-wiki-ui--results)
          (cl-remove (plist-get result :id) org-llm-wiki-ui--results
                     :key (lambda (hit) (plist-get hit :id)) :test #'equal))
        org-llm-wiki-ui--index -1 org-llm-wiki-ui--status 'stale)
  (org-llm-wiki-ui--render)
  (user-error "Result changed or is no longer visible; search again"))

(defun org-llm-wiki-ui--visit (other)
  "Visit the selected result; OTHER controls the destination window."
  (let* ((result (org-llm-wiki-ui--selected))
         (path (org-llm-wiki-ui--safe-path org-llm-wiki-ui--root result)))
    (unless path (org-llm-wiki-ui--discard-stale-result result))
    (let ((buffer (org-llm-wiki-ui--source-buffer path))
          (line (plist-get result :line))
          position)
      (with-current-buffer buffer
        (widen)
        (save-excursion
          (goto-char (point-min))
          (when (and (integerp line) (> line 0) (/= (forward-line (1- line)) 0))
            (user-error "Indexed line is unavailable; search again"))
          (setq position (point))
          (when (derived-mode-p 'org-mode) (org-fold-show-context))))
      (if (eq other 'preview)
          (let ((window (display-buffer buffer '(nil (inhibit-same-window . t)))))
            (unless (and (window-live-p window) (not (eq window (selected-window))))
              (user-error "No other window available for preview"))
            (set-window-point window position))
        (if other (switch-to-buffer-other-window buffer) (switch-to-buffer buffer))
        (goto-char position)))))

(defun org-llm-wiki-ui-open ()
  "Open the result at point."
  (interactive) (org-llm-wiki-ui--visit nil))
(defun org-llm-wiki-ui-preview ()
  "Preview the selected result in another window without changing focus."
  (interactive)
  (org-llm-wiki-ui--visit 'preview))
(defun org-llm-wiki-ui--move (n)
  "Move the selection N results without previewing."
  (let ((count (length (org-llm-wiki-ui--visible-results))))
    (when (zerop count) (user-error "No results"))
    (let* ((at (get-text-property (point) 'org-llm-wiki-ui-index))
           (current (if (integerp at) at org-llm-wiki-ui--index))
           (start (if (and (= current -1) (< n 0)) count current))
           (target (+ start n)))
      (unless (and (>= target 0) (< target count)) (user-error "No more results"))
      (setq org-llm-wiki-ui--index target)
      (goto-char (text-property-any (point-min) (point-max) 'org-llm-wiki-ui-index target))
      (let ((window (get-buffer-window (current-buffer))))
        (when window (set-window-point window (point)))))))

(defun org-llm-wiki-ui-next (&optional n)
  "Move N results forward."
  (interactive "p")
  (org-llm-wiki-ui--move (or n 1))
  (when org-llm-wiki-ui--follow (org-llm-wiki-ui-preview)))

(defun org-llm-wiki-ui-previous (&optional n)
  "Move N results backward."
  (interactive "p")
  (org-llm-wiki-ui-next (- (or n 1))))

(defun org-llm-wiki-ui-next-error (n reset)
  "Visit the Nth next result; RESET restarts traversal."
  (when reset
    (setq org-llm-wiki-ui--index -1)
    (goto-char (point-min)))
  (unless (zerop n) (org-llm-wiki-ui--move n))
  (org-llm-wiki-ui--visit (eq (window-buffer) (current-buffer))))

(defun org-llm-wiki-ui-toggle-matches ()
  "Expand or collapse additional matches for the selected page."
  (interactive)
  (let* ((id (plist-get (org-llm-wiki-ui--selected) :id))
         (primary (cl-find id org-llm-wiki-ui--results
                           :key (lambda (hit) (plist-get hit :id)) :test #'equal)))
    (unless (plist-get primary :additional-hits) (user-error "No additional matches"))
    (unless (org-llm-wiki-ui--safe-path org-llm-wiki-ui--root primary)
      (org-llm-wiki-ui--discard-stale-result primary))
    (if (member id org-llm-wiki-ui--expanded-pages)
        (setq org-llm-wiki-ui--expanded-pages (delete id org-llm-wiki-ui--expanded-pages))
      (push id org-llm-wiki-ui--expanded-pages))
    (setq org-llm-wiki-ui--index (cl-position primary (org-llm-wiki-ui--visible-results)))
    (org-llm-wiki-ui--render)
    (org-llm-wiki-ui--move 0)))

(defun org-llm-wiki-ui-toggle-follow ()
  "Toggle automatic preview when moving between results."
  (interactive)
  (setq org-llm-wiki-ui--follow (not org-llm-wiki-ui--follow))
  (message "Follow preview %s" (if org-llm-wiki-ui--follow "on" "off")))
(defun org-llm-wiki-ui--read-query (mode &optional initial)
  "Read a search query for MODE, starting with INITIAL text."
  (let ((query (read-string (if (eq mode 'keyword)
                                "Wiki search (local keyword): "
                              "Wiki search (may send query to embedding backend): ")
                            initial)))
    (when (string-blank-p query) (user-error "Enter a search query"))
    query))

(defun org-llm-wiki-ui--read-mode (default)
  "Read a search mode with DEFAULT as the default choice."
  (intern (completing-read "Wiki search mode: " '("hybrid" "semantic" "keyword")
                           nil t nil nil (symbol-name default))))

(defun org-llm-wiki-ui-edit-query ()
  "Edit the query and search again."
  (interactive)
  (let ((query (org-llm-wiki-ui--read-query org-llm-wiki-ui--mode org-llm-wiki-ui--query)))
    (if org-llm-wiki-ui--backlinks-target
        (org-llm-wiki-search query org-llm-wiki-ui--mode)
      (setq org-llm-wiki-ui--query query)
      (org-llm-wiki-ui-repeat))))

(defun org-llm-wiki-ui-switch-mode (mode)
  "Search again using MODE."
  (interactive (list (org-llm-wiki-ui--read-mode org-llm-wiki-ui--mode)))
  (if org-llm-wiki-ui--backlinks-target
      (org-llm-wiki-search (org-llm-wiki-ui--read-query mode org-llm-wiki-ui--query) mode)
    (setq org-llm-wiki-ui--mode mode)
    (org-llm-wiki-ui-repeat)))
(defun org-llm-wiki-ui-set-filters ()
  "Set page type and comma-separated tag filters."
  (interactive)
  (when org-llm-wiki-ui--backlinks-target (user-error "Filters apply to search results"))
  (let* ((filters org-llm-wiki-ui--filters)
         (type (read-string "Type (empty for all): " (or (plist-get filters :type) "")))
         (tags (read-string "Tags, comma-separated (empty for all): "
                            (mapconcat #'identity (plist-get filters :tags) ","))))
    (setq org-llm-wiki-ui--filters (list :type (unless (string-empty-p type) type)
                                         :tags (split-string tags "[ ,]+" t)))
    (org-llm-wiki-ui-repeat)))
(defun org-llm-wiki-ui-help ()
  "Display available search operations."
  (interactive)
  (message (concat "n/p move  RET open  e matches  o preview  f follow  g repeat  s query  "
                   "m mode  F filters  x cancel  q quit  C-c C-q ask")))
(defun org-llm-wiki-ui-query ()
  "Start question answering if the query command is available."
  (interactive)
  (if (fboundp 'org-llm-wiki-query)
      (call-interactively #'org-llm-wiki-query)
    (user-error "Wiki question answering is not available")))

(defvar org-llm-wiki-ui-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (dolist (entry '(("n" . org-llm-wiki-ui-next) ("p" . org-llm-wiki-ui-previous)
                     ("RET" . org-llm-wiki-ui-open) ("e" . org-llm-wiki-ui-toggle-matches) ("o" . org-llm-wiki-ui-preview)
                     ("f" . org-llm-wiki-ui-toggle-follow) ("g" . org-llm-wiki-ui-repeat)
                     ("s" . org-llm-wiki-ui-edit-query) ("m" . org-llm-wiki-ui-switch-mode)
                     ("F" . org-llm-wiki-ui-set-filters) ("?" . org-llm-wiki-ui-help)
                     ("q" . org-llm-wiki-ui-quit) ("x" . org-llm-wiki-ui-cancel)
                     ("C-c C-q" . org-llm-wiki-ui-query)))
      (define-key map (kbd (car entry)) (cdr entry))) map))

(define-derived-mode org-llm-wiki-ui-mode special-mode "Wiki-Search"
  "Mode for keyboard-driven wiki search results."
  (setq-local next-error-function #'org-llm-wiki-ui-next-error))

;;;###autoload
(defun org-llm-wiki-search (query &optional mode)
  "Search the wiki for QUERY in MODE, which defaults to hybrid.
With a prefix argument, prompt for the mode before reading the query."
  (interactive
   (let ((mode (if current-prefix-arg (org-llm-wiki-ui--read-mode 'hybrid) 'hybrid)))
     (list (org-llm-wiki-ui--read-query mode) mode)))
  (when (string-blank-p query) (user-error "Enter a search query"))
  (unless (memq mode '(nil hybrid semantic keyword)) (user-error "Unknown wiki search mode"))
  (let ((root (org-llm-wiki-ui--local-root))
        (buffer (get-buffer-create "*Org LLM Wiki Search*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'org-llm-wiki-ui-mode) (org-llm-wiki-ui-mode))
      (setq org-llm-wiki-ui--root root
            org-llm-wiki-ui--query query org-llm-wiki-ui--mode (or mode 'hybrid))
      (org-llm-wiki-ui-repeat))
    (pop-to-buffer buffer)))

;;;###autoload
(defun org-llm-wiki-search-at-point ()
  "Search the active region or symbol at point."
  (interactive)
  (org-llm-wiki-search (or (and (use-region-p)
                                (buffer-substring-no-properties (region-beginning) (region-end)))
                           (thing-at-point 'symbol t)
                           (user-error "No text at point"))))

(defun org-llm-wiki-ui--local-root ()
  "Return the canonical local wiki root."
  (let ((root (expand-file-name org-llm-wiki-directory)))
    (when (file-remote-p root) (user-error "Wiki search requires a local directory"))
    (file-name-as-directory (file-truename root))))

(defun org-llm-wiki-ui--read-index (root function &rest args)
  "Call FUNCTION with a database opened for ROOT and additional ARGS."
  (let ((db (org-llm-wiki-search-open root)))
    (unwind-protect (apply function db args)
      (org-llm-wiki-search-close db))))

;;;###autoload
(defun org-llm-wiki-find-page ()
  "Complete against current visible wiki page titles and visit the choice."
  (interactive)
  (let* ((root (org-llm-wiki-ui--local-root))
         (pages (org-llm-wiki-ui--read-index root #'org-llm-wiki-search-pages))
         (choices (cl-loop for page in pages
                           when (org-llm-wiki-ui--safe-path root page)
                           collect (cons (format "%s (%s)" (plist-get page :title)
                                                 (plist-get page :path)) page))))
    (unless choices (user-error "No visible wiki pages"))
    (let* ((choice (completing-read "Wiki page: " choices nil t))
           (path (org-llm-wiki-ui--safe-path root (cdr (assoc choice choices)))))
      (unless path (user-error "Page changed or is no longer visible"))
      (switch-to-buffer (org-llm-wiki-ui--source-buffer path)))))

(defun org-llm-wiki-ui--refresh-backlinks ()
  "Refresh the backlinks for the current target."
  (let* ((target org-llm-wiki-ui--backlinks-target)
         (root org-llm-wiki-ui--root)
         (generation (setq org-llm-wiki-ui--generation (make-symbol "backlinks"))))
    (setq next-error-last-buffer (current-buffer))
    (if (org-llm-wiki-ui--safe-path root target)
        (condition-case nil
            (org-llm-wiki-ui--receive
             (current-buffer) generation
             (org-llm-wiki-ui--read-index root #'org-llm-wiki-search-backlinks
                                          (plist-get target :id))
             'ok)
          (error (org-llm-wiki-ui--receive (current-buffer) generation nil 'error)))
      (setq org-llm-wiki-ui--query "unavailable page")
      (org-llm-wiki-ui--receive (current-buffer) generation nil 'stale))))

;;;###autoload
(defun org-llm-wiki-backlinks ()
  "Show visible backlinks to the current file in the wiki."
  (interactive)
  (let* ((root (org-llm-wiki-ui--local-root))
         (file (and buffer-file-name (not (file-remote-p buffer-file-name))
                    (file-truename buffer-file-name))))
    (unless (and file (file-in-directory-p file root))
      (user-error "Visit a wiki page to show its backlinks"))
    (let* ((pages (org-llm-wiki-ui--read-index root #'org-llm-wiki-search-pages))
           (target (cl-find-if (lambda (page) (equal (org-llm-wiki-ui--safe-path root page) file))
                               pages))
           (buffer (get-buffer-create "*Org LLM Wiki Backlinks*")))
      (unless target (user-error "Page is not visible in the wiki index"))
      (with-current-buffer buffer
        (unless (derived-mode-p 'org-llm-wiki-ui-mode) (org-llm-wiki-ui-mode))
        (setq org-llm-wiki-ui--root root org-llm-wiki-ui--backlinks-target target
              org-llm-wiki-ui--query (plist-get target :title))
        (org-llm-wiki-ui--refresh-backlinks))
      (pop-to-buffer buffer))))

(provide 'org-llm-wiki-ui)
;; Local Variables:
;; indent-tabs-mode: nil
;; fill-column: 100
;; End:
;;; org-llm-wiki-ui.el ends here
