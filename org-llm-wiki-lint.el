;;; org-llm-wiki-lint.el --- Read-only Wiki consistency checks -*- lexical-binding: t; -*-

;;; Code:
(require 'org-llm-wiki-derived)

(defun org-llm-wiki-lint--links (pages)
  "Report unexportable local links and duplicate Org IDs in PAGES."
  (let ((org-llm-wiki-html--pages pages)
        (org-llm-wiki-html--catalog (org-llm-wiki-html--link-catalog pages))
        (ids (make-hash-table :test #'equal)) issues)
    (dolist (org-llm-wiki-html--current pages)
      (let ((path (plist-get org-llm-wiki-html--current :path)))
        (with-temp-buffer
          (insert (plist-get org-llm-wiki-html--current :body))
          (let ((tree (org-element-parse-buffer)))
            (org-element-map tree 'link
              (lambda (link)
                (when (and (member (org-element-property :type link) '("id" "file"))
                           (not (org-llm-wiki-html--local-link-url link)))
                  (push (cons 'unresolved-link
                              (format "%s:%d" path (line-number-at-pos (org-element-property :begin link))))
                        issues))))
            (org-element-map tree 'node-property
              (lambda (property)
                (when (equal (org-element-property :key property) "ID")
                  (let ((id (org-element-property :value property)))
                    (if (gethash id ids)
                        (push (cons 'duplicate-id path) issues)
                      (puthash id t ids))))))))))
    (nreverse issues)))

(defun org-llm-wiki-lint--index (pages)
  "Check the existing SQLite index against PAGES without creating a database."
  (let ((file (org-llm-wiki--path "_meta/org-llm-wiki/search.sqlite")) issues)
    (if (not (file-regular-p file))
        (when pages (list '(missing-index . "search.sqlite")))
      (condition-case nil
          (progn
            (dolist (suffix '("-wal" "-shm" "-journal"))
              (when (file-symlink-p (concat file suffix)) (error "Unsafe SQLite sidecar")))
            (let ((db (sqlite-open file t t)))
              (unwind-protect
                  (let ((rows (sqlite-select db "SELECT id,path,hash FROM documents")))
                    (dolist (page pages)
                      (unless (member (mapcar (lambda (key) (plist-get page key)) '(:id :path :hash)) rows)
                        (push (cons 'stale-index (plist-get page :path)) issues)))
                    (dolist (row rows)
                      (unless (cl-find (car row) pages :key (lambda (p) (plist-get p :id)) :test #'equal)
                        (push (cons 'extra-index-entry (cadr row)) issues)))
                    (when (sqlite-select db "SELECT 1 FROM chunks_fts f LEFT JOIN chunks c ON c.id=f.id WHERE c.id IS NULL LIMIT 1")
                      (push '(orphaned-keyword-row . "search.sqlite") issues)))
                (sqlite-close db)))
            issues)
        (error (list '(unreadable-index . "search.sqlite")))))))

(defun org-llm-wiki-lint--site (pages)
  "Check published HTML manifests and page files against PAGES."
  (let ((site (org-llm-wiki--path "_site")) issues)
    (condition-case nil
        (when-let* ((manifest (org-llm-wiki-html--manifest site)))
          (when (and (plist-get manifest :files) (plist-get manifest :pending))
            (push '(incomplete-site . "_site") issues))
          (dolist (export (plist-get manifest :pages))
            (let* ((path (plist-get export :path))
                   (html (org-llm-wiki-html--path path)))
              (when (member html (plist-get manifest :files))
                (let ((page (cl-find (plist-get export :id) pages
                                     :key (lambda (p) (plist-get p :id)) :test #'equal)))
                  (unless (and page (equal path (plist-get page :path))
                               (equal (plist-get export :hash) (plist-get page :hash))
                               (equal (plist-get export :html-hash)
                                      (org-llm-wiki-sha256-file (org-llm-wiki-html--output site html))))
                    (push (cons 'stale-site-page path) issues)))))))
      (error (push '(unreadable-site . "_site") issues)))
    issues))

(defun org-llm-wiki-lint ()
  "Report Wiki consistency problems and return a list of (KIND . SUBJECT).
The check reads the local files and index without contacting a model."
  (interactive)
  (let* ((state (org-llm-wiki--state))
         (fresh (condition-case nil (org-llm-wiki--checked-scan state) (error nil)))
         (pages (and fresh (org-llm-wiki-derived--pages state)))
         (paths (make-hash-table :test #'equal)) issues)
    (unless fresh (push '(source-reconciliation-required . "Source snapshot") issues))
    (when (plist-get state :suppressed) (push '(suppressed . "Wiki publication") issues))
    (dolist (entry (plist-get state :pages))
      (let ((path (plist-get (cdr entry) :path)))
        (if (gethash path paths)
            (push (cons 'duplicate-path path) issues)
          (puthash path t paths))
        (unless (or (plist-get (cdr entry) :withdrawn)
                    (condition-case nil (org-llm-wiki-derived--page (car entry) (cdr entry)) (error nil)))
          (push (cons 'missing-or-ineligible-page path) issues))))
    (setq issues (append (nreverse issues) (org-llm-wiki-lint--links pages)
                         (org-llm-wiki-lint--index pages)
                         (org-llm-wiki-lint--site pages)))
    (when (called-interactively-p 'interactive)
      (with-current-buffer (get-buffer-create "*Org LLM Wiki Lint*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "Wiki consistency issues: %d\n\n" (length issues)))
          (dolist (issue issues) (insert (format "%s\t%S\n" (car issue) (cdr issue))))
          (special-mode)
          (goto-char (point-min)))
        (display-buffer (current-buffer))))
    issues))

(provide 'org-llm-wiki-lint)
;;; org-llm-wiki-lint.el ends here
