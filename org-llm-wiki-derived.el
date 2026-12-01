;;; org-llm-wiki-derived.el --- Refresh wiki reading and search outputs -*- lexical-binding: t; -*-

(require 'org-llm-wiki)
(require 'org-llm-wiki-search)
(require 'org-llm-wiki-html)

(defcustom org-llm-wiki-html-auto-build t
  "Whether to regenerate the HTML site after a complete digest."
  :type 'boolean :group 'org-llm-wiki)

(defun org-llm-wiki-derived--directory-text (text)
  "Flatten TEXT into a single Org directory line."
  (string-trim (replace-regexp-in-string "[][{}<>\\\\[:space:][:cntrl:]]+" " " text)))

(defun org-llm-wiki-derived--summary (tree)
  "Return the first visible prose paragraph in TREE as a one-line summary."
  (org-element-map tree 'paragraph
    (lambda (paragraph)
      (let* ((plain (org-element-map paragraph 'plain-text #'substring-no-properties
                      nil nil '(link footnote-reference)))
             (text (org-llm-wiki-derived--directory-text (string-join plain " "))))
        (unless (string-empty-p text)
          (truncate-string-to-width text 120 nil nil "…"))))
    nil t '(drawer property-drawer special-block comment-block)))

(defun org-llm-wiki-derived--page (id metadata)
  "Read and filter the current Org page owned by ID and METADATA."
  (let* ((path (plist-get metadata :path))
         (file (org-llm-wiki--path path)))
    (when (file-regular-p file)
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file)
        (let ((hash (secure-hash 'sha256 (current-buffer)))
               (decoded (decode-coding-string (buffer-string) 'utf-8-unix)))
           (erase-buffer)
           (set-buffer-multibyte t)
           (let ((body (unless (equal hash (plist-get metadata :manual-hold-hash))
                         (org-llm-wiki-source-filter-page decoded))))
            (when body
              (erase-buffer)
              (insert body)
              (goto-char (point-min))
              (setq major-mode 'org-mode)
              (when (equal (org-entry-get nil "ID") id)
                (let* ((tree (org-element-parse-buffer))
                        (meta (org-llm-wiki-source--file-meta tree))
                        (title (plist-get meta :title))
                        (tags (org-element-map (org-llm-wiki-source--section tree) 'node-property
                                (lambda (property)
                                  (when (equal (org-element-property :key property) "TAGS")
                                    (org-element-property :value property))) nil t)))
                   (list :id id :path path :title (or title (file-name-base path))
                        :type (org-entry-get nil "TYPE")
                        :tags (delete-dups (append (split-string (or tags "") "[ :\t]+" t)
                                                    (plist-get meta :filetags)))
                        :summary (org-llm-wiki-derived--summary tree)
                         :body body :hash hash))))))))))

(defun org-llm-wiki-derived--pages (state)
  "Return the currently publishable pages in STATE."
  (unless (plist-get state :suppressed)
    (delq nil (mapcar (lambda (entry)
                       (when (org-llm-wiki--evidence-current-p state (cdr entry) (list (car entry)))
                         (org-llm-wiki-derived--page (car entry) (cdr entry))))
                     (plist-get state :pages)))))

(defun org-llm-wiki-derived--index (pages)
  "Render the Org directory from PAGES."
  (let ((groups (seq-group-by (lambda (page) (car (split-string (plist-get page :path) "/")))
                              pages))
        (labels '(("concepts" . "Concepts") ("entities" . "Entities")
                  ("comparisons" . "Comparisons") ("queries" . "Questions"))))
    (concat "#+title: Wiki Index\n"
            (mapconcat
             (lambda (group)
               (concat "\n* " (or (cdr (assoc (car group) labels)) "Other") "\n"
                       (mapconcat
                        (lambda (page)
                          (let ((summary (plist-get page :summary)))
                            (format "- [[file:%s][%s]]%s\n"
                                    (org-link-escape (plist-get page :path))
                                    (org-llm-wiki-derived--directory-text (plist-get page :title))
                                    (if summary (concat " — " summary) ""))))
                        (cdr group) "")))
             (sort groups (lambda (a b) (string< (car a) (car b)))) ""))))

(defun org-llm-wiki-derived-refresh (&optional build-html force-html reset-search)
  "Refresh search and directory, and BUILD-HTML when requested.
FORCE-HTML regenerates every HTML page.  RESET-SEARCH discards cached rows.
The caller holds the Wiki lock."
  (let* ((root (org-llm-wiki--root))
         (state (org-llm-wiki--state))
         (_ (org-llm-wiki--safe-scan state))
         (pages (org-llm-wiki-derived--pages state))
         (db (org-llm-wiki-search-open root)))
    (unwind-protect
        (progn
          (if reset-search
              (org-llm-wiki-search-clear db)
            (dolist (row (sqlite-select db "SELECT id FROM documents"))
              (unless (cl-find (car row) pages :test #'equal
                               :key (lambda (page) (plist-get page :id)))
                (org-llm-wiki-search-remove-page db (car row)))))
          (dolist (page pages)
            (org-llm-wiki-search-index-page db page))
          (dolist (page pages)
            (plist-put page :backlinks
                       (org-llm-wiki-search-backlinks db (plist-get page :id))))
          (org-llm-wiki--safe-scan state)
          (dolist (page pages)
            (unless (and (equal (plist-get page :hash)
                                 (org-llm-wiki-sha256-file
                                  (org-llm-wiki--path (plist-get page :path))))
                          (org-llm-wiki--evidence-current-p
                           state (cdr (assoc (plist-get page :id) (plist-get state :pages)))
                           (list (plist-get page :id))))
              (org-llm-wiki-derived-purge state)
              (error "Wiki page changed during indexing")))
          (org-llm-wiki--write (org-llm-wiki--path "index.org")
                               (org-llm-wiki-derived--index pages))
          (if build-html
               (org-llm-wiki-html-build root pages force-html)
             (org-llm-wiki-html-withdraw-stale root pages))
          (dolist (entry (plist-get state :pages))
            (let ((page (cl-find (car entry) pages :test #'equal
                                 :key (lambda (item) (plist-get item :id)))))
              (setcdr entry (plist-put (cdr entry) :indexed-hash
                                       (plist-get page :hash)))))
          (org-llm-wiki--persist-state state)
          pages)
      (org-llm-wiki-search-close db))))

(defun org-llm-wiki-sync-manual-edits ()
  "Refresh derived copies of saved Wiki edits."
  (interactive)
  (org-llm-wiki-call-with-lock
   (org-llm-wiki--root)
   (lambda () (org-llm-wiki-derived-refresh org-llm-wiki-html-auto-build))))

;;;###autoload
(defun org-llm-wiki-acknowledge-edit (&optional file)
  "Record the saved manual version of the current Wiki page or FILE.
This records approval without changing the generation or source baseline."
  (interactive)
  (let ((target (or file buffer-file-name (user-error "Visit a managed Wiki page"))))
    (org-llm-wiki-call-with-lock
     org-llm-wiki-directory
     (lambda ()
       (let* ((state (org-llm-wiki--state))
              (relative (file-relative-name (file-truename target)
                                            (file-truename (org-llm-wiki--root))))
              (matches (cl-remove-if-not
                        (lambda (entry) (equal relative (plist-get (cdr entry) :path)))
                        (plist-get state :pages)))
              (entry (car matches)))
         (unless (= 1 (length matches))
           (user-error "Page ownership is missing or ambiguous"))
         (let* ((path (org-llm-wiki--path (plist-get (cdr entry) :path)))
                (buffer (find-buffer-visiting path)))
           (when (or (file-locked-p path)
                     (and buffer (or (buffer-modified-p buffer)
                                     (not (verify-visited-file-modtime buffer)))))
             (user-error "Save the page and resolve file locks before acknowledging it"))
           (let* ((snapshot (org-llm-wiki-derived--page (car entry) (cdr entry)))
                  (hash (plist-get snapshot :hash)))
             (unless (and hash (equal hash (org-llm-wiki-sha256-file path)))
               (user-error "Could not verify the saved page and its file-level ID"))
             (let ((page (cdr entry)))
               (setf (plist-get page :manual-edited) t
                     (plist-get page :approved-edit-hash) hash)
               (setcdr entry page))
             (org-llm-wiki--persist-state state)))))))
  (message "Saved manual version recorded"))

(defun org-llm-wiki-derived--approved-manual-p (snapshot hash)
  "Check that SNAPSHOT matches approved HASH and has no automatic sources."
  (and hash (equal hash (plist-get snapshot :hash))
       (with-temp-buffer
         (insert (plist-get snapshot :body))
         (goto-char (point-min))
         (setq major-mode 'org-mode)
         (string-blank-p (or (org-entry-get nil "SOURCES") "")))))

(defun org-llm-wiki-publish-manual-page ()
  "Approve the current saved revision of a detached manual page."
  (interactive)
  (unless buffer-file-name (user-error "Visit the saved independent Wiki page"))
  (let* ((file buffer-file-name)
         (relative (file-relative-name file (org-llm-wiki--root)))
         (reviewed-hash (and (not (file-remote-p file))
                             (not (file-name-absolute-p relative))
                             (not (string-prefix-p "../" relative))
                             (file-regular-p (org-llm-wiki--path relative))
                             (org-llm-wiki-sha256-file file))))
    (unless reviewed-hash (user-error "Visit the saved independent Wiki page"))
    (when (yes-or-no-p "Confirm this saved revision excludes withdrawn material and references? ")
      (org-llm-wiki-call-with-lock
       org-llm-wiki-directory
       (lambda ()
         (let* ((state (org-llm-wiki--state))
                (matches (cl-remove-if-not
                          (lambda (item) (equal relative (plist-get (cdr item) :path)))
                          (plist-get state :pages)))
                (entry (car matches))
                (page (cdr entry)))
           (unless (and (= 1 (length matches)) (plist-get page :manual)
                        (plist-get page :withdrawn) (plist-get page :manual-hold-hash)
                        (not (buffer-modified-p)) (verify-visited-file-modtime (current-buffer))
                        (not (file-locked-p file)))
             (user-error "Visit and save the withdrawn independent page before approval"))
           (let* ((snapshot (org-llm-wiki-derived--page (car entry) page))
                  (ledger-path (org-llm-wiki--manual-ledger (car entry)))
                  (ledger (org-llm-wiki--read ledger-path)))
             (unless (and (equal (car entry) (plist-get ledger :id))
                          (equal relative (plist-get ledger :path))
                          (equal (plist-get page :manual-hold-hash) (plist-get ledger :hash)))
               (user-error "Manual conversion ledger is missing or changed"))
             (unless (and (org-llm-wiki-derived--approved-manual-p snapshot reviewed-hash)
                          (equal reviewed-hash (org-llm-wiki-sha256-file file)))
               (user-error "Save a revised page with its ID and an empty or removed SOURCES property"))
             (org-llm-wiki--save ledger-path (plist-put ledger :approved-hash reviewed-hash))
             (setf (plist-get page :hash) reviewed-hash
                   (plist-get page :withdrawn) nil)
             (setcdr entry page)
             (org-llm-wiki--persist-state state)))))
      (message "Saved independent version approved. The next digest refreshes publication."))))

(defun org-llm-wiki-build-html (&optional force)
  "Build the static site.  With prefix argument FORCE, regenerate every page."
  (interactive "P")
  (org-llm-wiki-call-with-lock (org-llm-wiki--root)
                              (lambda () (org-llm-wiki-derived-refresh t force))))

(defun org-llm-wiki-open-html (&optional home)
  "Open the current Wiki page in the local site.
Outside a managed page, or with prefix argument HOME, open the homepage."
  (interactive "P")
  (let* ((root (org-llm-wiki--root))
         (site (org-llm-wiki--path "_site"))
         (relative (and (not home) buffer-file-name (not (file-remote-p buffer-file-name))
                        (file-relative-name buffer-file-name root)))
         (entry (and relative
                     (cl-find relative (plist-get (org-llm-wiki--state) :pages)
                              :key (lambda (item) (plist-get (cdr item) :path)) :test #'equal)))
         (route ""))
    (unless (file-regular-p (org-llm-wiki-html--output site "index.html"))
      (org-llm-wiki-build-html))
    (when entry
      (let* ((manifest (org-llm-wiki-html--manifest site))
             (html (org-llm-wiki-html--path relative))
             (exported (cl-find (car entry) (plist-get manifest :pages)
                                :key (lambda (page) (plist-get page :id)) :test #'equal)))
        (unless (and (not (plist-get manifest :pending))
                     (equal relative (plist-get exported :path))
                     (member html (plist-get manifest :files))
                     (file-regular-p (org-llm-wiki-html--output site html))
                     (org-llm-wiki-page-current-p root (car entry) relative (plist-get exported :hash)))
          (user-error "This page has no current HTML export. Reconcile sources or rebuild the site"))
        (setq route (mapconcat #'url-hexify-string (split-string html "/") "/"))))
    (browse-url (concat (org-llm-wiki-start-html-server root) route))))

(defun org-llm-wiki-derived-purge (state)
  "Remove generated reading and search outputs for suppressed STATE."
  (let* ((root (org-llm-wiki--root))
         (site (org-llm-wiki--path "_site")))
    (when (file-directory-p site)
      (org-llm-wiki-html-purge root (mapcar #'car (plist-get state :pages))))
    (when (file-exists-p (org-llm-wiki--path "_meta/org-llm-wiki/search.sqlite"))
      (let ((db (org-llm-wiki-search-open root)))
        (unwind-protect
            (org-llm-wiki-search-clear db)
          (org-llm-wiki-search-close db))))
    (org-llm-wiki--write (org-llm-wiki--path "index.org")
                         "#+title: Wiki Index\n\n来源等待复核。\n")))

(defun org-llm-wiki-index-embeddings (&optional callback reset-search indexed)
  "Fill missing embeddings and call CALLBACK with the number of failed pages.
When RESET-SEARCH is non-nil, discard all cached index rows first.
INDEXED, when supplied by the digest holding the Wiki lock, contains
an `indexed' marker followed by the pages it has just indexed."
  (interactive)
  (let* ((root (org-llm-wiki--root))
         (source org-llm-wiki-source-directory)
         (pages (if indexed (cdr indexed)
                  (org-llm-wiki-call-with-lock
                   root (lambda () (org-llm-wiki-derived-refresh nil nil reset-search)))))
         (db (org-llm-wiki-search-open root))
         (dispatch org-llm-wiki--background-dispatch))
    (cl-labels ((resume (rest failures)
                  (if dispatch
                      (funcall dispatch (lambda () (next rest failures)))
                    (run-at-time 0 nil #'next rest failures)))
                (next (rest failures)
                  (if (null rest)
                      (progn
                        (org-llm-wiki-search-close db)
                        (message "Wiki embedding index: %d page failures" failures)
                        (when callback (funcall callback failures)))
                    (let* ((page (car rest))
                           (valid (lambda ()
                                    (let ((org-llm-wiki-source-directory source))
                                      (org-llm-wiki-page-current-p
                                       root (plist-get page :id) (plist-get page :path)
                                       (plist-get page :hash))))))
                      (condition-case nil
                          (org-llm-wiki-search-embed-page
                           db (plist-get page :id)
                           (lambda (status)
                             (resume (cdr rest) (+ failures (if (eq status 'ok) 0 1))))
                           valid (plist-get page :hash))
                        (error (resume (cdr rest) (1+ failures))))))))
      (next pages 0))))

(defun org-llm-wiki-reindex-search (&optional keyword-only)
  "Rebuild Wiki keyword and semantic indexes from visible Org pages.
With prefix argument KEYWORD-ONLY, rebuild locally without sending text."
  (interactive "P")
  (if keyword-only
      (let ((pages (org-llm-wiki-call-with-lock
                    (org-llm-wiki--root)
                    (lambda () (org-llm-wiki-derived-refresh nil nil t)))))
        (message "Wiki keyword index rebuilt for %d pages" (length pages)))
    (org-llm-wiki-index-embeddings nil t)))

(provide 'org-llm-wiki-derived)
;;; org-llm-wiki-derived.el ends here
