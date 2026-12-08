;;; org-llm-wiki-source.el --- Source scanning, redaction, chunking, and diffing -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Randolph

;;; Commentary:

;; Read-only Org source scanner, privacy redactor, large-file heading
;; splitter (Source Units), two-level hash fast-path, and 4-way change
;; planner (added / modified / deleted / moved) for `org-llm-wiki'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'org)
(require 'org-element)
(require 'subr-x)

(defgroup org-llm-wiki nil
  "Local consistency-oriented LLM Wiki orchestrator for Emacs Org mode."
  :group 'org
  :prefix "org-llm-wiki-")

(defcustom org-llm-wiki-source-directory "~/org"
  "Read-only directory containing raw Org source files."
  :type 'directory
  :group 'org-llm-wiki)

(defcustom org-llm-wiki-directory "~/org-wiki"
  "Root directory of the canonical Org LLM Wiki."
  :type 'directory
  :group 'org-llm-wiki)

(defcustom org-llm-wiki-source-include-regexp nil
  "Optional regexp that relative source paths must match to be included."
  :type '(choice (const :tag "All eligible .org files" nil)
                 regexp)
  :group 'org-llm-wiki)

(defcustom org-llm-wiki-source-exclude-regexp
  (rx (or (seq (or string-start "/") ".")
          ".assets/"
          (seq (or string-start "/") "_archive" (or "/" string-end))
          (seq "_archive.org" string-end)
          (seq (or string-start "/") "#" (+ nonl) "#")
          (seq ".#" (+ nonl))
          (seq "~" string-end)
          (seq ".org.gpg" string-end)))
  "Regexp matching relative paths to exclude from raw source scanning.
By default excludes hidden directories/files, `.assets/' directories,
Org archive files, autosave/backup/lock files, and `.org.gpg' files.
Normal content files such as `diary.org' are NOT excluded."
  :type '(choice (const :tag "None" nil)
                 regexp)
  :group 'org-llm-wiki)

(defcustom org-llm-wiki-include-tags nil
  "Optional allowlist of Org tags; when non-nil, only matching subtrees pass."
  :type '(repeat string)
  :group 'org-llm-wiki)

(defcustom org-llm-wiki-exclude-tags '("private" "secret" "no_llm" "crypt")
  "Org tags whose subtrees (including inherited tags) are redacted."
  :type '(repeat string)
  :group 'org-llm-wiki)

(defcustom org-llm-wiki-unit-max-bytes 24576
  "Target maximum UTF-8 byte size for a single Source Unit.
Files larger than this threshold after redaction are split by Org headings."
  :type 'integer
  :group 'org-llm-wiki)

(defcustom org-llm-wiki-unit-hard-max-bytes 98304
  "Hard maximum UTF-8 byte size for an unsplittable Source Unit.
Oversized blocks split on line boundaries after privacy filtering.
An individual line over this limit leaves its block too large to send."
  :type 'integer
  :group 'org-llm-wiki)

;;; Hashing and slug helpers

(defun org-llm-wiki-sha256-string (text)
  "Return lowercase hex SHA-256 of UTF-8 encoded TEXT."
  (secure-hash 'sha256 (encode-coding-string (or text "") 'utf-8)))

(defun org-llm-wiki-sha256-file (path)
  "Return lowercase hex SHA-256 of raw bytes in file PATH."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally path)
    (secure-hash 'sha256 (current-buffer))))

(defun org-llm-wiki-normalize-slug (text &optional fallback-prefix)
  "Derive a lowercase ASCII hyphen-separated slug from TEXT.
When TEXT contains no ASCII alphanumeric characters, use a stable hash
suffix prefixed with FALLBACK-PREFIX (default \"item\")."
  (let* ((raw (downcase (string-trim (or text ""))))
         (ascii (replace-regexp-in-string "[^a-z0-9]+" "-" raw))
         (trimmed (replace-regexp-in-string "\\`-+\\|-+\\'" "" ascii)))
    (if (string-empty-p trimmed)
        (format "%s-%s"
                (or fallback-prefix "item")
                (substring (org-llm-wiki-sha256-string raw) 0 10))
      (if (> (length trimmed) 80)
          (substring trimmed 0 80)
        trimmed))))

(defun org-llm-wiki-source--relative-path (file root)
  "Return POSIX-style relative path of FILE under ROOT."
  (file-relative-name (expand-file-name file)
                      (file-name-as-directory (expand-file-name root))))

(defun org-llm-wiki-source--file-eligible-p (relpath)
  "Return non-nil if RELPATH is an eligible raw Org source file."
  (and (string-suffix-p ".org" relpath)
       (not (string-suffix-p ".org.gpg" relpath))
       (or (null org-llm-wiki-source-exclude-regexp)
           (not (string-match-p org-llm-wiki-source-exclude-regexp relpath)))
       (or (null org-llm-wiki-source-include-regexp)
           (string-match-p org-llm-wiki-source-include-regexp relpath))))

(defun org-llm-wiki-source-path-excluded-p (relative)
  "Return non-nil if current scan rules explicitly exclude RELATIVE."
  (let* ((parts (split-string relative "/" t))
         (directories (butlast parts))
         prefix)
    (or (not (org-llm-wiki-source--file-eligible-p relative))
        (cl-some (lambda (part) (string-prefix-p "." part)) parts)
        (cl-some (lambda (part)
                   (setq prefix (concat prefix part "/"))
                   (or (string-suffix-p ".assets" part)
                       (and org-llm-wiki-source-exclude-regexp
                            (string-match-p org-llm-wiki-source-exclude-regexp prefix))))
                 directories))))

(defun org-llm-wiki-source-list-files (&optional root)
  "Return sorted list of relative paths of eligible `.org' files under ROOT."
  (let* ((dir (expand-file-name (or root org-llm-wiki-source-directory)))
         (results nil))
    (unless (file-directory-p dir)
      (signal 'file-error (list "Org source directory is unavailable" dir)))
    (cl-labels
          ((walk (current)
             (dolist (entry (directory-files current t "\\`[^.]" t))
               (let* ((name (file-name-nondirectory entry))
                      (rel (org-llm-wiki-source--relative-path entry dir)))
                 (cond
                  ((file-symlink-p entry) nil)
                  ((file-directory-p entry)
                   (unless (or (string-prefix-p "." name)
                               (string-suffix-p ".assets" name)
                               (and org-llm-wiki-source-exclude-regexp
                                    (string-match-p
                                     org-llm-wiki-source-exclude-regexp
                                     (concat rel "/"))))
                     (walk entry)))
                  ((file-regular-p entry)
                   (when (org-llm-wiki-source--file-eligible-p rel)
                     (push rel results))))))))
      (walk dir))
    (sort results #'string<)))

;;; Org parsing, privacy redaction, and heading-level splitting

(defun org-llm-wiki-source--parse-tags-string (raw)
  "Split an Org tag string RAW like \":a:b:\" or \"a b\" into lowercase tags."
  (when (and (stringp raw) (not (string-empty-p raw)))
    (let ((parts (split-string raw "[: \t\n]+" t)))
      (delete-dups (mapcar #'downcase parts)))))

(defun org-llm-wiki-source--tag-excluded-p (tags)
  "Return non-nil if any tag in TAGS appears in `org-llm-wiki-exclude-tags'."
  (let ((excluded (mapcar #'downcase org-llm-wiki-exclude-tags)))
    (cl-some (lambda (tag) (member (downcase tag) excluded)) tags)))

(defun org-llm-wiki-source--tag-included-p (tags)
  "Return non-nil if TAGS satisfies `org-llm-wiki-include-tags'."
  (if (null org-llm-wiki-include-tags)
      t
    (let ((allowed (mapcar #'downcase org-llm-wiki-include-tags)))
      (cl-some (lambda (tag) (member (downcase tag) allowed)) tags))))

(defun org-llm-wiki-source--pgp-encrypted-p (text)
  "Return non-nil if TEXT contains a PGP encrypted message block."
  (and (stringp text)
       (string-match-p "-----BEGIN PGP MESSAGE-----" text)))

(defun org-llm-wiki-source--normalize-text (text)
  "Normalize line endings and trailing whitespace of TEXT."
  (let* ((s (replace-regexp-in-string "\r\n?" "\n" (or text "")))
         (s (replace-regexp-in-string "[ \t]+\n" "\n" s))
         (s (replace-regexp-in-string "\n\\{3,\\}" "\n\n" s)))
    (string-trim s)))

(defun org-llm-wiki-source--section (element)
  "Return the direct Org section of ELEMENT, if present."
  (seq-find (lambda (node) (eq (org-element-type node) 'section))
            (org-element-contents element)))

(defun org-llm-wiki-source--section-text (section)
  "Return SECTION text without interpreting external directives."
  (when section
    (buffer-substring-no-properties (org-element-property :begin section)
                                    (org-element-property :end section))))

(defun org-llm-wiki-source--headlines (element)
  "Return only the direct headlines of ELEMENT."
  (seq-filter (lambda (node) (eq (org-element-type node) 'headline))
              (org-element-contents element)))

(defun org-llm-wiki-source--file-meta (tree)
  "Return file-wide title and tags from Org TREE without following directives."
  (let (title tags)
    (org-element-map tree 'keyword
      (lambda (keyword)
        (pcase (org-element-property :key keyword)
          ("TITLE" (unless title (setq title (org-element-property :value keyword))))
          ("FILETAGS"
           (setq tags (append tags (org-llm-wiki-source--parse-tags-string
                                    (org-element-property :value keyword))))))))
    (list :title title :filetags (delete-dups tags))))

(defun org-llm-wiki-source--redact-headline (headline tags path)
  "Extract visible HEADLINE text with inherited TAGS and outline PATH."
  (let* ((own-tags (mapcar #'downcase (org-element-property :tags headline)))
         (all-tags (delete-dups (append tags own-tags)))
         (heading (org-element-property :raw-value headline))
         (section (org-llm-wiki-source--section-text
                   (org-llm-wiki-source--section headline))))
    (unless (or (org-llm-wiki-source--tag-excluded-p all-tags)
                (org-llm-wiki-source--pgp-encrypted-p section))
      (let* ((allowed (org-llm-wiki-source--tag-included-p all-tags))
             (outline (if allowed (append path (list heading)) path))
             (children (delq nil
                             (mapcar (lambda (child)
                                       (org-llm-wiki-source--redact-headline
                                        child all-tags outline))
                                     (org-llm-wiki-source--headlines headline))))
             (own (when allowed
                    (concat (make-string (org-element-property :level headline) ?*)
                            " " heading "\n" section))))
        (when (or own children)
          (list :path outline :all-tags all-tags
                :org-id (when-let* ((id (and allowed (org-element-property :ID headline))))
                           (unless (string-empty-p id) id))
                :own-text (and own (org-llm-wiki-source--normalize-text own))
                :children children))))))

(defun org-llm-wiki-source--make-unit (unit-id relpath heading-path org-id
                                               title tags text)
  "Construct a Source Unit plist with normalized TEXT and byte-size status."
  (let* ((norm (org-llm-wiki-source--normalize-text text))
         (bytes (string-bytes norm))
         (status (if (> bytes org-llm-wiki-unit-hard-max-bytes)
                     'too-large
                   'ok)))
    (list :unit-id unit-id
          :relpath relpath
          :heading-path heading-path
          :org-id org-id
          :title title
          :tags tags
          :effective-text norm
          :effective-hash (org-llm-wiki-sha256-string norm)
          :bytes bytes
          :status status)))

(defun org-llm-wiki-source--node-section-key (node)
  "Derive the Org ID or normalized outline key for NODE."
  (if-let* ((id (plist-get node :org-id)))
      (concat "id:" id)
    (mapconcat (lambda (heading) (org-llm-wiki-normalize-slug heading "sec"))
               (plist-get node :path) "/")))

(defun org-llm-wiki-source-duplicate-section (id relpath)
  "Return the unnumbered outline when ID has a duplicate fingerprint."
  (when (and (stringp id) (stringp relpath)
             (string-match (concat "\\`" (regexp-quote (concat "org:" relpath "#"))
                                   "\\(.+\\)~[0-9a-f]\\{64\\}\\(?:@[0-9a-f]\\{64\\}\\)?/[0-9]+\\(?:~[0-9a-f]\\{64\\}\\.[0-9]+\\)?\\'") id))
    (match-string 1 id)))

(defun org-llm-wiki-source--split-text (text)
  "Split TEXT at Org element boundaries around the soft size limit."
  (when text
    (if (<= (string-bytes text) org-llm-wiki-unit-max-bytes)
        (unless (string-empty-p text) (list text))
      (with-temp-buffer
        (insert text)
        (let ((tree (org-element-parse-buffer)) boundaries parts current)
          (cl-labels ((collect (node)
                        (pcase (org-element-type node)
                          ('section (mapc #'collect (org-element-contents node)))
                          ('headline
                           (push (org-element-property :begin node) boundaries)
                           (mapc #'collect (org-element-contents node)))
                          (_ (push (org-element-property :begin node) boundaries)))))
            (mapc #'collect (org-element-contents tree)))
          (setq boundaries (sort (delete-dups (cons (point-min) boundaries)) #'<))
          (while boundaries
            (let ((element (buffer-substring-no-properties
                            (pop boundaries) (or (car boundaries) (point-max)))))
              (when (and current (> (+ (string-bytes current) (string-bytes element))
                                    org-llm-wiki-unit-max-bytes))
                (push current parts)
                (setq current nil))
              (setq current (concat current element))))
          (when current (push current parts))
          (nreverse parts))))))

(defun org-llm-wiki-source--split-oversized-lines (text)
  "Split filtered TEXT on line boundaries, or return nil for an oversized line."
  (let ((limit org-llm-wiki-unit-hard-max-bytes)
        (target (min org-llm-wiki-unit-max-bytes org-llm-wiki-unit-hard-max-bytes))
        (bytes 0) lines fragments)
    (catch 'oversized-line
      (dolist (line (split-string text "\n"))
        (let ((size (string-bytes line)))
          (when (> size limit) (throw 'oversized-line nil))
          (when (and lines (> (+ bytes 1 size) target))
            (push (string-join (nreverse lines) "\n") fragments)
            (setq lines nil bytes 0))
          (setq bytes (+ bytes (if lines 1 0) size))
          (push line lines)))
      (when lines (push (string-join (nreverse lines) "\n") fragments))
      (nreverse fragments))))

(defun org-llm-wiki-source--own-units (text key relpath outline org-id title tags)
  "Produce units from TEXT with logical KEY and source metadata."
  (let ((parts (org-llm-wiki-source--split-text text)))
    (cl-loop for part in parts for number from 1
             for id = (format "org:%s#%s/%d" relpath key number)
             for body = (org-llm-wiki-source--normalize-text part)
             for fragments = (and (> (string-bytes body) org-llm-wiki-unit-hard-max-bytes)
                                  (org-llm-wiki-source--split-oversized-lines body))
             append
             (if fragments
                 (let ((hash (org-llm-wiki-sha256-string body)))
                   (cl-loop for fragment in fragments for index from 1
                            unless (string-blank-p fragment)
                            collect (org-llm-wiki-source--make-unit
                                     (format "%s~%s.%08d" id hash index)
                                     relpath outline nil title tags fragment)))
               (list (org-llm-wiki-source--make-unit
                      id relpath outline (and (= (length parts) 1) org-id)
                      title tags part))))))

(defun org-llm-wiki-source--parse-buffer (relpath)
  "Parse the current buffer as inert Org from RELPATH."
  (let* ((tree (org-element-parse-buffer))
         (section (org-llm-wiki-source--section tree))
         (meta (org-llm-wiki-source--file-meta tree))
         (preamble (org-llm-wiki-source--section-text section))
         (tags (plist-get meta :filetags))
         (title (or (plist-get meta :title) (file-name-base relpath)))
         (counts (make-hash-table :test 'equal))
         (seen (make-hash-table :test 'equal))
         (outlines (make-hash-table :test 'equal))
         (collisions (make-hash-table :test 'equal))
         nodes)
    (unless (or (org-llm-wiki-source--tag-excluded-p tags)
                (org-llm-wiki-source--pgp-encrypted-p preamble))
      (cl-labels ((collect-node (node)
                    (when (plist-get node :own-text)
                      (let ((key (org-llm-wiki-source--node-section-key node)))
                        (cl-incf (gethash key counts 0))
                        (push (cons key node) nodes)))
                    (mapc #'collect-node (plist-get node :children))))
        (dolist (headline (org-llm-wiki-source--headlines tree))
          (when-let* ((node (org-llm-wiki-source--redact-headline headline tags nil)))
            (collect-node node))))
      (dolist (entry nodes)
        (let* ((base (car entry)) (node (cdr entry))
               (outline (plist-get node :path)))
          (when (and (null (plist-get node :org-id)) (> (gethash base counts) 1))
            (let* ((key (concat base "~" (org-llm-wiki-sha256-string (plist-get node :own-text))))
                   (previous (gethash key outlines)))
              (when (and previous (not (equal previous outline)))
                (puthash key t collisions))
              (puthash key outline outlines)
              (setcar entry key)))))
      (append (when (org-llm-wiki-source--tag-included-p tags)
                (org-llm-wiki-source--own-units preamble "@preamble" relpath nil nil title tags))
              (cl-loop for (base . node) in (nreverse nodes)
                       for text = (plist-get node :own-text)
                       for id = (plist-get node :org-id)
                       for outline = (plist-get node :path)
                       for key = (if (gethash base collisions)
                                     (concat base "@" (org-llm-wiki-sha256-string
                                                       (mapconcat (lambda (part)
                                                                    (format "%d:%s" (length part) part))
                                                                  outline "")))
                                   base)
                       append (if-let* ((previous (gethash key seen)))
                                   (progn
                                     (when id (error "Duplicate Org ID in source: %s" id))
                                     (unless (and (equal text (plist-get (car previous) :own-text))
                                                  (equal outline (plist-get (car previous) :path))
                                                  (equal (plist-get node :all-tags)
                                                         (plist-get (car previous) :all-tags)))
                                       (dolist (unit (cdr previous))
                                         (setf (plist-get unit :status) 'blocked
                                               (plist-get unit :effective-text) nil)))
                                     nil)
                                 (let ((units (org-llm-wiki-source--own-units
                                               text key relpath outline id (or (car (last outline)) title)
                                               (plist-get node :all-tags))))
                                   (puthash key (cons node units) seen)
                                   (copy-sequence units))))))))

(defun org-llm-wiki-source-redact-and-split (file relpath)
  "Read FILE as inert UTF-8 Org and return visible units for RELPATH."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8-unix)
          (enable-local-variables nil)
          (enable-local-eval nil))
      (insert-file-contents file)
      (org-llm-wiki-source--parse-buffer relpath))))

(defun org-llm-wiki-source-filter-page (text)
  "Return TEXT with private Org subtrees blanked, preserving line numbers.
Return nil if TEXT is entirely excluded or contains encrypted material.
This function does not follow links, evaluate code, or load local variables."
  (with-temp-buffer
    (insert text)
    (let* ((tree (org-element-parse-buffer))
           (meta (org-llm-wiki-source--file-meta tree))
           (tags (plist-get meta :filetags))
           ranges)
      (unless (or (org-llm-wiki-source--tag-excluded-p tags)
                  (org-llm-wiki-source--pgp-encrypted-p text)
                  org-llm-wiki-include-tags)
        (cl-labels ((visit (headline inherited)
                      (let ((all (append inherited (org-element-property :tags headline))))
                        (if (org-llm-wiki-source--tag-excluded-p all)
                            (push (cons (org-element-property :begin headline)
                                        (org-element-property :end headline)) ranges)
                          (dolist (child (org-llm-wiki-source--headlines headline))
                            (visit child all))))))
          (dolist (headline (org-llm-wiki-source--headlines tree))
            (visit headline tags)))
        (dolist (range ranges)
          (let ((start (car range)) (end (cdr range)))
            (goto-char start)
            (while (re-search-forward "[^\n]" end t)
              (replace-match " " t t))))
        (buffer-string)))))

(defun org-llm-wiki-source-policy-hash ()
  "Return the version of the currently configured source policy."
  (org-llm-wiki-sha256-string
   (prin1-to-string (list 4 org-llm-wiki-source-include-regexp
                         org-llm-wiki-source-exclude-regexp
                         org-llm-wiki-include-tags org-llm-wiki-exclude-tags
                         org-llm-wiki-unit-max-bytes
                         org-llm-wiki-unit-hard-max-bytes))))

;;; Authoritative scan

(defvar org-llm-wiki-source--progress nil
  "Optional function called with checked and total file counts during a scan.")

(defun org-llm-wiki-source-scan (&optional previous-files root)
  "Scan ROOT and return file metadata, visible units and explicit errors.
PREVIOUS-FILES holds cached metadata, without source body text.  A file
read failure retains its previous units as blocked.  Enumeration errors
abort the scan so its result cannot be used to infer deletions."
  (let* ((dir (file-name-as-directory
               (file-truename (or root org-llm-wiki-source-directory))))
         (root-id (file-attribute-file-identifier (file-attributes dir)))
         (policy (org-llm-wiki-source-policy-hash))
         (files (org-llm-wiki-source-list-files dir))
         (units (make-hash-table :test 'equal))
         (previous-table (make-hash-table :test 'equal))
         (checked 0) (total (length files))
         entries errors)
    ;; Keep the first pair, as `assoc' does, even when its value is nil.
    (dolist (pair previous-files)
      (when (and (consp pair) (not (gethash (car pair) previous-table)))
        (puthash (car pair) pair previous-table)))
    (dolist (relative files)
      (when org-llm-wiki-source--progress
        (funcall org-llm-wiki-source--progress checked total))
      (cl-incf checked)
      (let* ((path (expand-file-name relative dir))
             (old (cdr (gethash relative previous-table)))
             (entry
              (condition-case err
                  (with-temp-buffer
                    (unless (and (not (file-symlink-p path)) (file-in-directory-p path dir))
                      (signal 'file-error (list "Source path changed" path)))
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally path)
                    (let* ((hash (secure-hash 'sha256 (current-buffer)))
                           (cached (and (equal hash (plist-get old :raw-hash))
                                        (equal policy (plist-get old :policy))
                                        (not (plist-get old :error))
                                         (not (cl-some (lambda (unit)
                                                         (memq (plist-get unit :status) '(blocked too-large)))
                                                       (plist-get old :units)))))
                           (parsed (if cached (plist-get old :units)
                                     (decode-coding-region (point-min) (point-max) 'utf-8-unix)
                                     (set-buffer-multibyte t)
                                     (org-llm-wiki-source--parse-buffer relative))))
                      (list :raw-hash hash :policy policy :units parsed)))
                (error
                 (push (cons relative (error-message-string err)) errors)
                 (list :error t :units
                       (mapcar (lambda (unit)
                                 (plist-put (copy-sequence unit) :status 'blocked))
                               (plist-get old :units)))))))
        (dolist (unit (plist-get entry :units))
          (let ((id (plist-get unit :unit-id)))
            (when (gethash id units)
              (error "Ambiguous source identity: %s" id))
            (puthash id unit units)))
        (push (cons relative entry) entries)))
    (unless (and root-id (equal root-id (file-attribute-file-identifier
                                         (file-attributes dir))))
      (signal 'file-error (list "Org source root changed during scan" dir)))
    (list :files (nreverse entries) :units units :errors (nreverse errors)
          :root dir :root-id root-id
          :policy policy :stats (list :total-files total
                                      :total-units (hash-table-count units)))))

(defun org-llm-wiki-source--checked-file (root relative hash &optional parse)
  "Verify RELATIVE against HASH and optionally parse those same bytes."
  (let ((path (expand-file-name relative root)))
    (unless (and hash (not (org-llm-wiki-source-path-excluded-p relative))
                 (file-regular-p path) (not (file-symlink-p path))
                 (file-in-directory-p path root))
      (error "Source changed during request"))
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally path)
      (unless (equal hash (secure-hash 'sha256 (current-buffer)))
        (error "Source changed during request"))
      (when parse
        (decode-coding-region (point-min) (point-max) 'utf-8-unix)
        (set-buffer-multibyte t)
        (org-llm-wiki-source--parse-buffer relative)))))

(defun org-llm-wiki-source-load-unit-text (unit-id relpath &optional root)
  "Read current visible text for UNIT-ID from RELPATH in ROOT."
  (let* ((dir (expand-file-name (or root org-llm-wiki-source-directory)))
         (path (expand-file-name relpath dir)))
    (when (and (not (org-llm-wiki-source-path-excluded-p relpath))
               (file-regular-p path) (not (file-symlink-p path))
               (file-in-directory-p path dir))
      (cl-loop for unit in (org-llm-wiki-source-redact-and-split path relpath)
               when (and (equal (plist-get unit :unit-id) unit-id)
                         (eq (plist-get unit :status) 'ok))
               return (plist-get unit :effective-text)))))

;;; 4-way change planner (added / modified / deleted / moved)

(defun org-llm-wiki-source-plan-diff (prev-units-alist curr-units-table)
  "Compare PREV-UNITS-ALIST against CURR-UNITS-TABLE.
PREV-UNITS-ALIST maps UNIT-ID to (:effective-hash :org-id :relpath ...).
Return plist (:added :modified :deleted :moved :too-large :unchanged-count)."
  (let ((prev-table (make-hash-table :test 'equal))
        (raw-added nil)
        (modified nil)
        (raw-deleted nil)
        (too-large nil)
        (unchanged 0))
    (dolist (pair prev-units-alist)
      (puthash (car pair) (cdr pair) prev-table))
    ;; Classify current units.
    (maphash
     (lambda (uid unit)
       (if (memq (plist-get unit :status) '(too-large blocked))
           (push unit too-large)
         (let ((prev (gethash uid prev-table)))
           (cond
            ((null prev)
             (push unit raw-added))
            ((not (equal (plist-get prev :effective-hash)
                         (plist-get unit :effective-hash)))
             (push unit modified))
            (t
             (cl-incf unchanged))))))
     curr-units-table)
    ;; Identify missing previous units.
    (maphash
     (lambda (uid prev)
       (let ((curr (gethash uid curr-units-table)))
         (when (null curr)
           (push (cons uid prev) raw-deleted))))
     prev-table)
    ;; Match MOVED / RENAMED units by :org-id first, then by :effective-hash.
    (let ((moved nil)
          (deleted-by-org-id (make-hash-table :test 'equal))
          (deleted-by-hash (make-hash-table :test 'equal))
          (consumed-deleted (make-hash-table :test 'equal))
          (final-added nil)
          (final-deleted nil)
          (current-ids (make-hash-table :test 'equal))
          (current-hashes (make-hash-table :test 'equal)))
      (maphash (lambda (_ unit)
                 (let ((id (plist-get unit :org-id))
                       (hash (plist-get unit :effective-hash)))
                   (when id (cl-incf (gethash id current-ids 0)))
                   (when hash (cl-incf (gethash hash current-hashes 0)))))
               curr-units-table)
      (dolist (pair raw-deleted)
        (let* ((uid (car pair))
               (prev (cdr pair))
               (oid (plist-get prev :org-id))
               (ehash (plist-get prev :effective-hash)))
          (when (and oid (not (string-empty-p oid)))
            (push uid (gethash oid deleted-by-org-id)))
          (when (and ehash (not (string-empty-p ehash)))
            (push uid (gethash ehash deleted-by-hash)))))
      (dolist (unit (sort raw-added
                          (lambda (a b)
                            (string< (plist-get a :unit-id)
                                     (plist-get b :unit-id)))))
        (let* ((oid (plist-get unit :org-id))
               (ehash (plist-get unit :effective-hash))
               (old-ids (gethash oid deleted-by-org-id))
               (old-hashes (gethash ehash deleted-by-hash))
               (matched-old
                (cond ((and oid (= (gethash oid current-ids 0) 1)
                            (= (length old-ids) 1))
                       (car old-ids))
                      ((and ehash (= (gethash ehash current-hashes 0) 1)
                            (= (length old-hashes) 1))
                       (car old-hashes)))))
          (when (gethash matched-old consumed-deleted)
            (setq matched-old nil))
          (if matched-old
              (let ((old-meta (gethash matched-old prev-table)))
                (puthash matched-old t consumed-deleted)
                (push (list :old-unit-id matched-old
                            :new-unit-id (plist-get unit :unit-id)
                            :unit unit
                            :content-changed
                            (not (equal (plist-get old-meta :effective-hash)
                                        ehash)))
                      moved))
            (push unit final-added))))
      (dolist (pair raw-deleted)
        (unless (gethash (car pair) consumed-deleted)
          (push (car pair) final-deleted)))
      (list :added (nreverse final-added)
            :modified (sort modified
                            (lambda (a b)
                              (string< (plist-get a :unit-id)
                                       (plist-get b :unit-id))))
            :deleted (sort final-deleted #'string<)
            :moved (nreverse moved)
            :too-large (sort too-large
                             (lambda (a b)
                               (string< (plist-get a :unit-id)
                                        (plist-get b :unit-id))))
            :unchanged-count unchanged))))

(provide 'org-llm-wiki-source)

;;; org-llm-wiki-source.el ends here
