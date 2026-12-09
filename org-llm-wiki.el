;;; org-llm-wiki.el --- Build an editable Org wiki from your notes -*- lexical-binding: t; -*-

;; Version: 1.4.0
;; Package-Requires: ((emacs "30.1") (gptel "0.9.9.6"))
;; URL: https://github.com/wowhxj/org-llm-wiki
;; Keywords: outlines, hypermedia

;;; Commentary:
;; Digest coordinates recoverable ingestion and conservative reconciliation.
;; No source text, prompt, or raw response is written to the operational state.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'org-id)
(require 'org-llm-wiki-source)
(require 'org-llm-wiki-gptel)

(defvar org-llm-wiki-html-auto-build)
(declare-function org-llm-wiki-derived-refresh "org-llm-wiki-derived"
                  (&optional build-html force-html reset-search))
(autoload 'org-llm-wiki-reindex-search "org-llm-wiki-derived" nil t)
(autoload 'org-llm-wiki-publish-manual-page "org-llm-wiki-derived" nil t)
(autoload 'org-llm-wiki-lint "org-llm-wiki-lint" nil t)
(declare-function org-llm-wiki-lint--links "org-llm-wiki-lint" (pages))
(declare-function org-llm-wiki-derived-purge "org-llm-wiki-derived" (state))
(autoload 'org-llm-wiki-sync-manual-edits "org-llm-wiki-derived" nil t)
(autoload 'org-llm-wiki-acknowledge-edit "org-llm-wiki-derived" nil t)
(autoload 'org-llm-wiki-build-html "org-llm-wiki-derived" nil t)
(autoload 'org-llm-wiki-open-html "org-llm-wiki-derived" nil t)
(autoload 'org-llm-wiki-index-embeddings "org-llm-wiki-derived" nil t)
(autoload 'org-llm-wiki-search "org-llm-wiki-ui" nil t)
(autoload 'org-llm-wiki-search-at-point "org-llm-wiki-ui" nil t)
(autoload 'org-llm-wiki-find-page "org-llm-wiki-ui" nil t)
(autoload 'org-llm-wiki-backlinks "org-llm-wiki-ui" nil t)
(autoload 'org-llm-wiki-query "org-llm-wiki-query" nil t)
(autoload 'org-llm-wiki-conflicts "org-llm-wiki-conflict" nil t)
(autoload 'org-llm-wiki-start-html-server "org-llm-wiki-server" nil t)
(autoload 'org-llm-wiki-stop-html-server "org-llm-wiki-server" nil t)
(autoload 'org-llm-wiki-reconcile-deletions "org-llm-wiki-reconcile" nil t)
(declare-function org-llm-wiki-reconcile-retire-deletions "org-llm-wiki-reconcile" (&optional scope))
(declare-function org-llm-wiki-reconcile-archive-review "org-llm-wiki-reconcile" (state id))

(defvar org-llm-wiki--run nil "Current asynchronous run, or nil.")
(defvar org-llm-wiki--batch-run nil)
(defconst org-llm-wiki--abort-file "_meta/org-llm-wiki/abort-run.sexp")
(defvar org-llm-wiki--last-status nil "Most recent digest result in this Emacs.")
(defcustom org-llm-wiki-auto-embed t
  "Whether digest uses embeddings for page recall and indexes them on completion."
  :type 'boolean :group 'org-llm-wiki)

(defun org-llm-wiki--root ()
  "Return the validated wiki root, disjoint from the source tree."
  (let* ((source (file-name-as-directory (file-truename org-llm-wiki-source-directory)))
         (wiki (file-name-as-directory (expand-file-name org-llm-wiki-directory)))
         (real (file-name-as-directory (file-truename wiki))))
    (when (or (equal source real) (file-in-directory-p real source)
              (file-in-directory-p source real))
      (error "Source and wiki roots overlap"))
    (when (file-symlink-p (directory-file-name wiki)) (error "Wiki root is a symlink"))
    wiki))

(defun org-llm-wiki--path (relative)
  "Resolve safe RELATIVE path under the wiki, rejecting symlinks."
  (unless (and (stringp relative) (not (file-name-absolute-p relative))
               (not (string-match-p "[\\\\\0-\37]" relative))
               (cl-every (lambda (x) (not (member x '("" "." ".."))))
                         (split-string relative "/")))
    (error "Unsafe wiki path"))
  (let ((path (directory-file-name (org-llm-wiki--root))))
    (dolist (part (split-string relative "/"))
      (setq path (concat (file-name-as-directory path) part))
      (when (file-symlink-p path) (error "Symlink in wiki path: %s" path)))
    path))

(defun org-llm-wiki--write (path text &optional exclusive)
  "Atomically write TEXT to PATH; EXCLUSIVE refuses an existing file."
  (make-directory (file-name-directory path) t)
  (let ((tmp (make-temp-file (expand-file-name ".wiki-" (file-name-directory path)))))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region text nil tmp nil 'silent))
          (if exclusive (add-name-to-file tmp path nil) (rename-file tmp path t)))
      (when (file-exists-p tmp) (delete-file tmp)))))

(defun org-llm-wiki--save (relative data)
  "Atomically save DATA as an s-expression at RELATIVE."
  (org-llm-wiki--write (org-llm-wiki--path relative)
                       (concat (prin1-to-string data) "\n")))

(defun org-llm-wiki--read (relative)
  "Read a single inert s-expression from RELATIVE, if it exists."
  (let ((file (org-llm-wiki--path relative)))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let* ((read-circle nil) (value (read (current-buffer))))
          (skip-chars-forward " \t\r\n")
          (unless (eobp) (error "Invalid trailing state data"))
          value)))))

(defconst org-llm-wiki--state-file "_meta/org-llm-wiki/state.sexp")
(defconst org-llm-wiki--state-checkpoint "_meta/org-llm-wiki/state-checkpoint.sexp")

(defun org-llm-wiki--state-validate (state)
  "Return STATE after checking its format."
  (unless (and (listp state) (eq (plist-get state :version) 1)
               (listp (plist-get state :units)) (listp (plist-get state :pages)))
    (error "Invalid wiki state"))
  state)

(defun org-llm-wiki--ownership-evidence-p ()
  "Return non-nil if the Wiki has files or journals requiring state recovery."
  (or (cl-some (lambda (name)
                 (let ((dir (org-llm-wiki--path name)))
                   (and (file-directory-p dir)
                        (directory-files dir nil directory-files-no-dot-files-regexp t 1))))
               '("concepts" "entities" "comparisons" "queries" "_archive"
                 "_meta/org-llm-wiki/runs" "_meta/org-llm-wiki/staging"
                 "_meta/org-llm-wiki/updates" "_meta/org-llm-wiki/reconcile"))
      (cl-some (lambda (name) (file-exists-p (org-llm-wiki--path name)))
               '("_meta/org-llm-wiki/ingest.sexp" "_meta/org-llm-wiki/query-save.sexp"
                 "_site/.manifest.sexp"))))

(defconst org-llm-wiki--manual-ledger-directory "_meta/org-llm-wiki/manual")

(defun org-llm-wiki--manual-ledger (id)
  "Return the durable manual conversion ledger path for page ID."
  (format "%s/%s.sexp" org-llm-wiki--manual-ledger-directory (org-llm-wiki-sha256-string id)))

(defun org-llm-wiki--state ()
  "Read current state, rejecting loss of ownership for an existing Wiki."
  (let ((file (org-llm-wiki--path org-llm-wiki--state-file)))
    (cond
     ((file-exists-p file)
      (org-llm-wiki--state-validate (org-llm-wiki--read org-llm-wiki--state-file)))
     ((or (file-exists-p (org-llm-wiki--path org-llm-wiki--state-checkpoint))
          (org-llm-wiki--ownership-evidence-p))
      (error "Wiki state is missing; use org-llm-wiki-restore-state"))
     (t (list :version 1 :units nil :files nil :pages nil)))))

(defun org-llm-wiki--persist-state (state)
  "Persist body-free STATE and its recovery checkpoint."
  (let ((serialized (concat (prin1-to-string state) "\n")))
    (org-llm-wiki--write (org-llm-wiki--path org-llm-wiki--state-checkpoint) serialized)
    (org-llm-wiki--write (org-llm-wiki--path org-llm-wiki--state-file) serialized)))

(defun org-llm-wiki--unit-metadata (unit)
  "Return a minimal, body-free version of UNIT."
  (list :unit-id (plist-get unit :unit-id) :relpath (plist-get unit :relpath)
        :effective-hash (plist-get unit :effective-hash) :org-id (plist-get unit :org-id)
        :status (plist-get unit :status)))

(defun org-llm-wiki--files-metadata (files)
  "Return FILES with source text removed from cached units."
  (mapcar (lambda (entry)
            (cons (car entry)
                  (list :raw-hash (plist-get (cdr entry) :raw-hash)
                        :policy (plist-get (cdr entry) :policy)
                        :error (plist-get (cdr entry) :error)
                        :units (mapcar #'org-llm-wiki--unit-metadata
                                       (plist-get (cdr entry) :units))))) files))

(define-error 'org-llm-wiki-locked "Wiki is locked")

(defconst org-llm-wiki--lock-dir "_meta/org-llm-wiki/run.lock")

(defun org-llm-wiki--lock-owner ()
  "Return the recorded owner of this Wiki lock."
  (org-llm-wiki--read (concat org-llm-wiki--lock-dir "/owner.sexp")))

(defun org-llm-wiki--dead-lock-p (owner)
  "Check that local OWNER's PID is absent from the process table."
  (let ((pid (plist-get owner :pid)))
    (and (equal (plist-get owner :host) (system-name))
         (integerp pid) (> pid 0) (/= pid (emacs-pid))
         (let ((processes (list-system-processes)))
           (and (memq (emacs-pid) processes) (not (memq pid processes)))))))

(defun org-llm-wiki--reclaim-lock ()
  "Remove a provably stale local lock under the reclamation guard."
  (let ((guard (org-llm-wiki--path (concat org-llm-wiki--lock-dir ".reclaim")))
        (path (org-llm-wiki--path org-llm-wiki--lock-dir)))
    (when (org-llm-wiki--dead-lock-p (org-llm-wiki--lock-owner))
      (condition-case nil
          (progn
            (make-directory guard)
            (unwind-protect
                (when (org-llm-wiki--dead-lock-p (org-llm-wiki--lock-owner))
                  (unless (equal (directory-files path nil directory-files-no-dot-files-regexp)
                                 '("owner.sexp"))
                    (error "Unexpected files in stale Wiki lock"))
                  (let ((retired (org-llm-wiki--path (concat org-llm-wiki--lock-dir ".reclaim/retired"))))
                    (rename-file path retired nil)
                    (delete-file (expand-file-name "owner.sexp" retired))
                    (delete-directory retired))
                  t)
              (delete-directory guard)))
        (file-already-exists nil)))))

(defun org-llm-wiki-unlock ()
  "Reclaim the current Wiki lock when its local owner has exited."
  (interactive)
  (unless (org-llm-wiki--reclaim-lock)
    (user-error "No provably dead local lock owner"))
  (message "Stale Wiki lock reclaimed"))

(defun org-llm-wiki--lock (&optional mode)
  "Acquire the exclusive wiki lock and record MODE."
  (let ((path (org-llm-wiki--path org-llm-wiki--lock-dir)))
    (make-directory (file-name-directory path) t)
    (condition-case nil (make-directory path)
      (file-already-exists
       (unless (org-llm-wiki--reclaim-lock) (signal 'org-llm-wiki-locked (list path)))
       (condition-case nil (make-directory path)
         (file-already-exists (signal 'org-llm-wiki-locked (list path))))))
    (condition-case err
        (progn
          (org-llm-wiki--save (concat org-llm-wiki--lock-dir "/owner.sexp")
                              (list :pid (emacs-pid) :host (system-name) :time (current-time)
                                    :run-id (secure-hash 'sha256 (format "%s:%s:%s" (emacs-pid) (current-time) (random)))
                                    :mode (or mode 'maintenance)
                                    :batch-worker org-llm-wiki--batch-run))
          path)
      (error (delete-directory path) (signal (car err) (cdr err))))))

(defun org-llm-wiki--unlock-owned (path)
  "Release lock PATH acquired by this process."
  (when (and path (file-directory-p path))
    (let ((owner (org-llm-wiki--read "_meta/org-llm-wiki/run.lock/owner.sexp")))
      (unless (and (equal (plist-get owner :pid) (emacs-pid))
                   (equal (plist-get owner :host) (system-name)))
        (error "Wiki lock ownership changed"))
      (delete-file (expand-file-name "owner.sexp" path))
      (delete-directory path))))

(defun org-llm-wiki-call-with-lock (root thunk)
  "Call THUNK synchronously under the global lock for ROOT."
  (let* ((org-llm-wiki-directory root) (lock (org-llm-wiki--lock)))
    (unwind-protect (funcall thunk) (org-llm-wiki--unlock-owned lock))))

(defun org-llm-wiki-init ()
  "Initialize a wiki without replacing existing files."
  (interactive)
  (let ((root (org-llm-wiki--root)))
    (make-directory root t)
    (dolist (dir '("concepts" "entities" "comparisons" "queries" "raw" "_archive"
                   "_meta/org-llm-wiki/staging" "_meta/org-llm-wiki/runs"))
      (make-directory (org-llm-wiki--path dir) t))
    (dolist (item '(("SCHEMA.org" . "#+title: Org LLM Wiki Schema\n\n* Machine Policy\n:PROPERTIES:\n:SCHEMA_VERSION: 1\n:END:\n")
                    ("index.org" . "#+title: Wiki Index\n")
                    ("log.org" . "#+title: Wiki Log\n")))
      (let ((file (org-llm-wiki--path (car item))))
        (unless (file-exists-p file) (org-llm-wiki--write file (cdr item) t))))
    (when (called-interactively-p 'any)
      (message "Wiki ready at %s. Run M-x org-llm-wiki-ingest-file to try one source."
               (abbreviate-file-name root)))))

(defun org-llm-wiki--scan (state)
  "Scan source with STATE and enforce root identity."
  (let ((scan (org-llm-wiki-source-scan (plist-get state :files))))
    (when (and (plist-get state :root)
               (not (and (equal (plist-get state :root) (plist-get scan :root))
                         (equal (plist-get state :root-id) (plist-get scan :root-id)))))
      (error "Source root identity changed"))
    scan))

(defun org-llm-wiki--validate-scan (state scan)
  "Return SCAN if its policy and all processed units still match STATE."
  (when (plist-get scan :errors) (error "Source scan has errors"))
  (when (and (plist-get state :policy)
             (not (equal (plist-get state :policy) (plist-get scan :policy))))
    (error "Source policy changed; reconciliation required"))
  (dolist (pair (plist-get state :units))
    (let ((now (gethash (car pair) (plist-get scan :units))))
      (unless (and now (eq (plist-get now :status) 'ok)
                   (equal (plist-get now :effective-hash)
                          (plist-get (cdr pair) :effective-hash)))
        (error "Processed source changed or missing; reconciliation required: %s" (car pair)))))
  scan)

(defun org-llm-wiki--checked-scan (state)
  "Return a fresh scan if every processed unit in STATE still matches."
  (org-llm-wiki--validate-scan state (org-llm-wiki--scan state)))

(defun org-llm-wiki--restore-page (target before after stage archive quarantine)
  "Restore TARGET from ARCHIVE, withdrawing only a verified STAGE candidate.
BEFORE and AFTER are page hashes.  QUARANTINE retains the withdrawn file.
A nil BEFORE indicates a previously absent page."
  (when (or (get-file-buffer target) (file-locked-p target))
    (error "Stale transaction target is visited or locked"))
  (when (and (file-exists-p target)
             (not (and before (file-regular-p target)
                       (equal before (org-llm-wiki-sha256-file target)))))
    (unless (and stage (file-regular-p target) (file-regular-p stage)
                 (file-equal-p target stage)
                 (equal after (org-llm-wiki-sha256-file target))
                 (or (null before)
                     (and (file-regular-p archive)
                          (equal before (org-llm-wiki-sha256-file archive)))))
      (error "Stale transaction target was changed by another writer"))
    (rename-file target quarantine nil)
    (unless (and (file-equal-p quarantine stage)
                 (equal after (org-llm-wiki-sha256-file quarantine)))
      (unless (file-exists-p target) (add-name-to-file quarantine target nil))
      (error "Stale transaction target changed during withdrawal")))
  (when (and before (not (file-exists-p target)))
    (unless (and (file-regular-p archive)
                 (equal before (org-llm-wiki-sha256-file archive)))
      (error "Stale transaction baseline archive is missing or changed"))
    (rename-file archive target nil)))

(defun org-llm-wiki--safe-scan (state)
  "Validate STATE against sources and persist suppression on uncertainty."
  (condition-case err
      (if (plist-get state :suppressed)
          (error "Wiki visibility suppressed; reconciliation required")
        (org-llm-wiki--checked-scan state))
    (error
     (org-llm-wiki--suppress state)
     (signal (car err) (cdr err)))))

(defun org-llm-wiki--suppress (state)
  "Persist global visibility suppression for STATE and purge known site output."
  (unless (plist-get state :suppressed)
    (org-llm-wiki--persist-state (plist-put state :suppressed t)))
  (require 'org-llm-wiki-derived)
  (org-llm-wiki-derived-purge state))

(defun org-llm-wiki--evidence-current-p (state page &optional seen)
  "Check saved PAGE dependencies recursively against STATE and disk."
  (let ((references (plist-get page :evidence))
        (pinned (plist-get page :source-hashes))
        parent-sources)
    (and (not (plist-get page :withdrawn))
         (or (null references)
             (and
              (cl-every
               (lambda (reference)
                 (let* ((id (plist-get reference :id))
                        (parent (cdr (assoc id (plist-get state :pages))))
                        (path (plist-get reference :path))
                        (hash (plist-get reference :hash)))
                   (setq parent-sources (append (plist-get parent :sources) parent-sources))
                   (and (not (member id seen)) parent
                        (equal path (plist-get parent :path))
                        (equal hash (or (plist-get parent :indexed-hash) (plist-get parent :hash)))
                        (condition-case nil
                            (equal hash (org-llm-wiki-sha256-file (org-llm-wiki--path path)))
                          (error nil))
                        (org-llm-wiki--evidence-current-p state parent (cons id seen)))))
               references)
              pinned
              (null (cl-set-exclusive-or parent-sources (plist-get page :sources) :test #'equal))
              (null (cl-set-exclusive-or (mapcar #'car pinned) parent-sources :test #'equal))
              (cl-every (lambda (pair)
                          (and (stringp (cdr pair))
                               (equal (cdr pair)
                                      (plist-get (cdr (assoc (car pair) (plist-get state :units)))
                                                 :effective-hash))))
                        pinned))))))

(declare-function org-llm-wiki-recovery-rebuild "org-llm-wiki-recovery" ())

(defun org-llm-wiki-restore-state ()
  "Restore missing Wiki state from a checkpoint or verified ledgers.
Withdraw generated output before restoring.  The next digest recovers
pending transactions and refreshes publication."
  (interactive)
  (org-llm-wiki-call-with-lock
   org-llm-wiki-directory
   (lambda ()
     (let ((file (org-llm-wiki--path org-llm-wiki--state-file)))
       (when (file-exists-p file) (user-error "Wiki state already exists"))
       (require 'org-llm-wiki-derived)
       (org-llm-wiki-derived-purge nil)
       (let ((state (if (file-exists-p (org-llm-wiki--path org-llm-wiki--state-checkpoint))
                        (org-llm-wiki--state-validate
                         (org-llm-wiki--read org-llm-wiki--state-checkpoint))
                      (require 'org-llm-wiki-recovery)
                      (org-llm-wiki-recovery-rebuild))))
         (unless (condition-case nil (org-llm-wiki--checked-scan state) (error nil))
           (setf (plist-get state :suppressed) t))
         (org-llm-wiki--save org-llm-wiki--state-checkpoint state)
         (org-llm-wiki--write file (concat (prin1-to-string state) "\n") t)))))
  (message "Wiki state restored. Run digest to reconcile and refresh publication"))

;;;###autoload
(defalias 'org-llm-wiki-rebuild-state #'org-llm-wiki-restore-state)

(defun org-llm-wiki--page-version-current-p (state id path hash)
  "Check the disk version and dependencies of ID against scanned STATE."
  (let ((page (cdr (assoc id (plist-get state :pages)))))
    (and page (stringp id) (stringp path) (stringp hash)
         (equal path (plist-get page :path))
         (equal hash (or (plist-get page :indexed-hash) (plist-get page :hash)))
         (let ((file (org-llm-wiki--path path)))
           (and (file-regular-p file) (equal hash (org-llm-wiki-sha256-file file))))
         (org-llm-wiki--evidence-current-p state page (list id)))))

(defun org-llm-wiki-pages-current-p (root versions)
  "Check page VERSIONS in ROOT against one fresh source snapshot.
Each version contains :id, :path and :hash.  Return nil on uncertainty."
  (condition-case nil
      (let* ((org-llm-wiki-directory root)
             (state (org-llm-wiki--state)))
        (and (not (plist-get state :suppressed))
             (org-llm-wiki--checked-scan state)
             (cl-every (lambda (version)
                         (org-llm-wiki--page-version-current-p
                          state (plist-get version :id) (plist-get version :path)
                          (plist-get version :hash)))
                       versions)))
    (error nil)))

(defun org-llm-wiki-page-current-p (root id path hash)
  "Return non-nil when page ID at PATH and HASH is provably visible in ROOT."
  (org-llm-wiki-pages-current-p root (list (list :id id :path path :hash hash))))

(declare-function org-llm-wiki-search-heading-locations "org-llm-wiki-search" (root id))

(defun org-llm-wiki--open-org-id (key page-id path hash markerp &optional line)
  "Return a verified Wiki Org ID position, using heading LINE if supplied."
  (when (org-llm-wiki-page-current-p org-llm-wiki-directory page-id path hash)
    (let* ((file (org-llm-wiki--path path))
           (visiting (find-buffer-visiting file))
           (enable-local-variables nil)
           (enable-local-eval nil))
      (when (or (not visiting)
                (and (not (buffer-modified-p visiting)) (verify-visited-file-modtime visiting)))
        (if (not line)
            (org-id-find-id-in-file key file markerp)
          (with-current-buffer (find-file-noselect file)
            (save-excursion
              (save-restriction
                (widen)
                (goto-char (point-min))
                (when (and (not (buffer-modified-p)) (verify-visited-file-modtime (current-buffer))
                           (= 0 (forward-line (1- line))) (org-at-heading-p)
                           (equal key (org-entry-get nil "ID")))
                  (if markerp (point-marker) (cons file (point))))))))))))

(defun org-llm-wiki--find-org-id (find id &optional markerp)
  "Resolve Wiki IDs from verified local data; otherwise call FIND."
  (let* ((key (if (symbolp id) (symbol-name id) id))
         (managed (and (stringp key) (string-prefix-p "org-llm-wiki:" key)))
         (in-wiki (and (stringp key) buffer-file-name (not (file-remote-p buffer-file-name))
                       (string-prefix-p (file-name-as-directory (expand-file-name org-llm-wiki-directory))
                                        (expand-file-name buffer-file-name))))
         (locations (when (or in-wiki managed)
                      (condition-case nil
                          (progn (require 'org-llm-wiki-search)
                                 (org-llm-wiki-search-heading-locations (org-llm-wiki--root) key))
                        (error nil)))))
    (cond
     (locations
      (when (= 1 (length locations))
        (pcase-let ((`(,page-id ,path ,hash ,line) (car locations)))
          (condition-case nil
              (org-llm-wiki--open-org-id key page-id path hash markerp line)
            (error nil)))))
     (managed
      (condition-case nil
          (when-let* ((page (cdr (assoc key (plist-get (org-llm-wiki--state) :pages)))))
            (org-llm-wiki--open-org-id key key (plist-get page :path)
                                     (or (plist-get page :indexed-hash) (plist-get page :hash)) markerp))
        (error nil)))
     (t
      (let* ((found (funcall find id markerp))
             (file (cond ((consp found) (car found))
                         ((and (markerp found) (marker-buffer found))
                          (buffer-file-name (marker-buffer found))))))
        ;; A globally cached ID must not bypass Wiki visibility checks.
        (unless (and in-wiki (stringp file) (not (file-remote-p file))
                     (file-in-directory-p file org-llm-wiki-directory))
          found))))))

(advice-add 'org-id-find :around #'org-llm-wiki--find-org-id)

(defun org-llm-wiki--unit-text (unit scan)
  "Re-read UNIT from SCAN and verify its effective hash."
  (let ((text (org-llm-wiki-source-load-unit-text
               (plist-get unit :unit-id) (plist-get unit :relpath) (plist-get scan :root))))
    (unless (and text (equal (org-llm-wiki-sha256-string text)
                             (plist-get unit :effective-hash)))
      (error "Source changed during request"))
    text))

(defun org-llm-wiki--managed-body-safe-p (body)
  "Check BODY before installing generated or reviewed Wiki text."
  (let ((case-fold-search t))
    (and (org-llm-wiki-gptel-body-safe-p body)
         (not (string-match-p
               "^[ \t]*#\\+\\|^-\\*-\\|[ \t]-\\*-\\|\\[\\[\\(?:elisp\\|shell\\|file\\):" body)))))

(defun org-llm-wiki--render (change id unit)
  "Render validated CHANGE with Core-owned ID and UNIT provenance."
  (let ((title (cdr (assoc "title" change))) (body (cdr (assoc "body_org" change))))
    (unless (and (stringp title) (not (string-match-p "[\n\r\0]" title))
                 (org-llm-wiki--managed-body-safe-p body)
                  (not (string-match-p "[\n\r\0]" (plist-get unit :unit-id))))
      (error "Unsafe page content"))
    (let* ((tags (cl-remove-if-not
                  (lambda (tag) (string-match-p "\\`[[:alnum:]_@#%+-]+\\'" tag))
                  (append (cdr (assoc "tags" change)) nil)))
           (date (format-time-string "%F")))
      (format (concat ":PROPERTIES:\n:ID: %s\n:TYPE: %s\n:TAGS: %s\n:SOURCES: %s\n"
                      ":CREATED: %s\n:UPDATED: %s\n:CONFIDENCE: %s\n:CONTESTED: %s\n"
                      ":LLM_WIKI_MANAGED: t\n:END:\n#+title: %s\n\n%s\n")
              id (cdr (assoc "type" change)) (string-join tags " ")
              (replace-regexp-in-string "[\n\r]" " " (plist-get unit :unit-id))
              date date (cdr (assoc "confidence" change))
              (if (eq (cdr (assoc "contested" change)) t) "yes" "no")
              title body))))

(defconst org-llm-wiki--run-journal "_meta/org-llm-wiki/active-run.sexp")
(defconst org-llm-wiki--last-run-file "_meta/org-llm-wiki/last-run.sexp")

(defun org-llm-wiki--run-summary (run state status finished failures)
  "Add terminal STATUS, FINISHED time and counters to RUN using STATE."
  (append run (list :status status :finished finished
                    :units (length (plist-get state :units))
                    :pages (length (plist-get state :pages))
                    :failed-requests failures)))

(defconst org-llm-wiki--run-log-limit 500)

(defun org-llm-wiki--run-log-entry (summary)
  "Render the body-free Org entry for SUMMARY."
  (format (concat "* Digest %s\n- Time :: %s\n- Mode :: %s\n- Status :: %s\n"
                  "- Processed units :: %d\n- Managed pages :: %d\n- Failed requests :: %d\n")
          (plist-get summary :id)
          (format-time-string "%FT%TZ" (plist-get summary :finished) t)
          (plist-get summary :mode) (plist-get summary :status) (plist-get summary :units)
          (plist-get summary :pages) (plist-get summary :failed-requests)))

(defun org-llm-wiki--check-log-writable (file)
  "Refuse to replace FILE when an editor has unsaved changes or a lock."
  (let ((buffer (find-buffer-visiting file)))
    (when (or (and buffer (buffer-modified-p buffer)) (file-locked-p file))
      (error "Wiki log has unsaved edits or a file lock: %s" file))))

(defun org-llm-wiki--run-log-archive (year entry &optional check-only)
  "Find ENTRY in YEAR's log, or append it unless CHECK-ONLY is set."
  (let ((file (org-llm-wiki--path (format "log-%s.org" year)))
        (heading (car (split-string entry "\n"))))
    (with-temp-buffer
      (if (file-exists-p file)
          (insert-file-contents file)
        (insert (format "#+title: Wiki Log %s\n" year)))
      (goto-char (point-min))
      (cond
       ((re-search-forward (concat "^" (regexp-quote heading) "$") nil t)
        (beginning-of-line)
        (unless (looking-at-p (regexp-quote entry))
          (error "Archived Wiki log entry differs: %s" heading))
        t)
       ((not check-only)
        (org-llm-wiki--check-log-writable file)
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert "\n" entry)
        (org-llm-wiki--write file (buffer-string))
        t)))))

(defun org-llm-wiki--rotate-run-log (log)
  "Archive surplus complete digest records in the current buffer for LOG."
  (let ((case-fold-search nil) entries)
    (goto-char (point-min))
    (while (re-search-forward
            (concat "^\\* Digest [0-9a-f]\\{64\\}\n- Time :: \\([0-9]\\{4\\}\\)"
                    "-[0-9:-]+T[0-9:]+Z\n- Mode :: [a-z]+\n- Status :: [a-z-]+\n"
                    "- Processed units :: [0-9]+\n- Managed pages :: [0-9]+\n- Failed requests :: [0-9]+\n")
            nil t)
      (when (save-match-data
              (save-excursion
                (skip-chars-forward " \t\r\n")
                (or (eobp) (looking-at-p "^\\* "))))
        (push (list (match-beginning 0) (match-end 0) (match-string 1) (match-string 0)) entries)))
    (when-let* ((older (nthcdr org-llm-wiki--run-log-limit entries)))
      (org-llm-wiki--check-log-writable log)
      ;; Persist archive entries before removing anything from the active log.
      (dolist (item (reverse older))
        (org-llm-wiki--run-log-archive (nth 2 item) (nth 3 item)))
      (dolist (item older)
        (delete-region (car item) (cadr item))))))

(defun org-llm-wiki--publish-run (summary)
  "Persist SUMMARY and append its Org entry once under the Wiki lock."
  (let* ((id (plist-get summary :id))
         (log (org-llm-wiki--path "log.org"))
         (year (format-time-string "%Y" (plist-get summary :finished) t))
         (heading (format "* Digest %s" id))
         (entry (org-llm-wiki--run-log-entry summary)))
    (org-llm-wiki--save (format "_meta/org-llm-wiki/runs/%s/digest.sexp" id) summary)
    (with-temp-buffer
      (insert-file-contents log)
      (set-buffer-modified-p nil)
      (unless (or (re-search-forward (concat "^" (regexp-quote heading) "$") nil t)
                  (org-llm-wiki--run-log-archive year entry t))
        (org-llm-wiki--check-log-writable log)
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert "\n" entry))
      (org-llm-wiki--rotate-run-log log)
      (when (buffer-modified-p)
        (org-llm-wiki--write log (buffer-string))))
    (org-llm-wiki--save org-llm-wiki--last-run-file summary)
    (delete-file (org-llm-wiki--path org-llm-wiki--run-journal))))

(defun org-llm-wiki--recover-run-log ()
  "Finish logging the previous digest while holding the Wiki lock."
  (when-let* ((run (org-llm-wiki--read org-llm-wiki--run-journal)))
    (let ((id (plist-get run :id)))
      (unless (and (eq 1 (plist-get run :version))
                   (stringp id) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" id)
                   (memq (plist-get run :mode) '(manual timer batch file))
                   (numberp (plist-get run :started)))
        (error "Invalid digest journal"))
      (let* ((state (org-llm-wiki--state))
             (saved (org-llm-wiki--read (format "_meta/org-llm-wiki/runs/%s/digest.sexp" id)))
             (complete (equal id (plist-get state :last-complete-run))))
        (when (and saved (not (equal id (plist-get saved :id))))
          (error "Digest summary identity mismatch"))
        (org-llm-wiki--publish-run
         (or saved (org-llm-wiki--run-summary
                    run state (if complete 'complete 'interrupted)
                    (if complete (plist-get state :last-complete-time) (float-time))
                     (length (plist-get run :failures)))))))))

(defun org-llm-wiki--start-run-log (mode)
  "Recover previous logging and start a journal for MODE."
  (unless (file-exists-p (org-llm-wiki--path org-llm-wiki--state-file))
    (org-llm-wiki--persist-state (org-llm-wiki--state)))
  (org-llm-wiki--recover-run-log)
  (let ((run (list :version 1 :id (plist-get (org-llm-wiki--lock-owner) :run-id)
                   :mode mode :started (float-time))))
    (org-llm-wiki--save org-llm-wiki--run-journal run)
    (setf (plist-get org-llm-wiki--run :log) run)))

(defvar org-llm-wiki--background-stop nil)

(defun org-llm-wiki--finish (status &optional reason)
  "Finish current run with STATUS and optional REASON."
  (when org-llm-wiki--run
    (let ((lock (plist-get org-llm-wiki--run :lock))
          (log (plist-get org-llm-wiki--run :log))
          (finished (float-time)))
      (when (and (eq status 'complete) (not (plist-get org-llm-wiki--run :scope)))
        (condition-case nil
            (let ((state (org-llm-wiki--state)))
              (setf (plist-get state :last-complete-time) finished
                    (plist-get state :last-complete-run) (plist-get log :id))
              (org-llm-wiki--persist-state state))
          (error (setq status 'partial reason "Could not persist digest status"))))
      (when log
        (condition-case nil
            (org-llm-wiki--publish-run
             (org-llm-wiki--run-summary log (org-llm-wiki--state) status finished
                                        (length (plist-get org-llm-wiki--run :failed))))
          (error (message "Wiki digest log pending recovery"))))
      (condition-case err
          (org-llm-wiki--unlock-owned lock)
        (error
         (let ((detail (format "Could not release Wiki lock: %s" (error-message-string err))))
           (setq status 'partial reason (if reason (concat reason ". " detail) detail)))))
      (let ((summary (format "%s%s" status (if reason (concat ": " reason) ""))))
        (unwind-protect
            (if (plist-get org-llm-wiki--run :phase)
                (org-llm-wiki--progress summary)
              (message "org-llm-wiki: %s" summary))
          (setq org-llm-wiki--run nil
                org-llm-wiki--last-status status)))
      (let ((stop org-llm-wiki--background-stop))
        (if (and (eq status 'complete) org-llm-wiki-auto-embed (not noninteractive))
            (condition-case err
                (org-llm-wiki-index-embeddings (when stop (lambda (_) (funcall stop))))
              (error (when stop (funcall stop))
                     (message "Wiki embeddings pending: %s" (error-message-string err))))
          (when stop (funcall stop)))))))

(defun org-llm-wiki--record-unit (state scan unit &optional page)
  "Persist processed UNIT and optional PAGE alongside STATE and SCAN."
  (setq state (plist-put state :root (plist-get scan :root)))
  (setq state (plist-put state :root-id (plist-get scan :root-id)))
  (setq state (plist-put state :policy (plist-get scan :policy)))
  (setq state (plist-put state :files (org-llm-wiki--files-metadata (plist-get scan :files))))
  (setq state (plist-put state :units (cons (cons (plist-get unit :unit-id)
                                                   (org-llm-wiki--unit-metadata unit))
                                             (assoc-delete-all (plist-get unit :unit-id)
                                                              (plist-get state :units)))))
  (when page (setq state (plist-put state :pages (cons page (plist-get state :pages)))))
  (org-llm-wiki--persist-state state)
  state)

(defun org-llm-wiki--recover ()
  "Recover staged create transactions after checking source and page identity."
  (let ((dir (org-llm-wiki--path "_meta/org-llm-wiki/staging")))
    (dolist (token (directory-files dir nil "\\`[^.]"))
      (unless (string-match-p "\\`[0-9a-f]\\{64\\}\\'" token)
        (error "Unknown staging entry"))
      (let* ((base (concat "_meta/org-llm-wiki/staging/" token "/"))
             (manifest (org-llm-wiki--read (concat base "manifest.sexp")))
             (unit (plist-get manifest :unit)) (id (plist-get manifest :id))
             (rel (plist-get manifest :path)) (hash (plist-get manifest :hash))
             (stage (org-llm-wiki--path (concat base "candidate.org")))
             (state (org-llm-wiki--state)) (scan (org-llm-wiki--safe-scan state)))
        (unless (and (eq (plist-get manifest :version) 1)
                     (stringp id) (stringp rel) (stringp hash)
                     (equal (plist-get manifest :root) (plist-get scan :root))
                     (equal (plist-get manifest :root-id) (plist-get scan :root-id))
                     (equal (plist-get manifest :policy) (plist-get scan :policy))
                     (file-regular-p stage) (equal hash (org-llm-wiki-sha256-file stage)))
          (error "Invalid or stale staged transaction"))
        (org-llm-wiki--unit-text unit scan)
        (let* ((target (org-llm-wiki--path rel))
               (already (cdr (assoc (plist-get unit :unit-id) (plist-get state :units)))))
          (unless (or (not already)
                      (and (equal (plist-get already :effective-hash) (plist-get unit :effective-hash))
                           (equal hash (plist-get (cdr (assoc id (plist-get state :pages))) :hash))))
            (error "Staged transaction conflicts with state"))
          (when (or (get-file-buffer target) (file-locked-p target))
            (error "Staged target is visited or locked"))
          (if (file-exists-p target)
              (unless (and (equal (file-attribute-file-identifier (file-attributes stage))
                                  (file-attribute-file-identifier (file-attributes target)))
                           (equal hash (org-llm-wiki-sha256-file target)))
                (error "Staged target was changed by another writer"))
            (add-name-to-file stage target nil))
          (org-llm-wiki--save (concat "_meta/org-llm-wiki/runs/" token "/manifest.sexp") manifest)
          (unless already
            (org-llm-wiki--record-unit state scan unit
                                       (cons id (list :path rel :hash hash
                                                      :sources (list (plist-get unit :unit-id))))))
          (delete-file stage)
          (delete-file (org-llm-wiki--path (concat base "manifest.sexp")))
          (delete-directory (org-llm-wiki--path (directory-file-name base))))))))

(declare-function org-llm-wiki-query--recover "org-llm-wiki-query" ())
(declare-function org-llm-wiki-ingest-prepare "org-llm-wiki-ingest" (unit &optional ranked-ids))
(declare-function org-llm-wiki-ingest-recall "org-llm-wiki-ingest" (unit scan root callback))
(declare-function org-llm-wiki-ingest-commit "org-llm-wiki-ingest" (prepared response))
(declare-function org-llm-wiki-ingest-recover "org-llm-wiki-ingest" ())

(defun org-llm-wiki--record-request-failure (id reason)
  "Record pending source ID and a body-free failure REASON."
  (push id (plist-get org-llm-wiki--run :failed))
  (when-let* ((run (plist-get org-llm-wiki--run :log)))
    (push (cons id reason) (plist-get run :failures))
    (setf (plist-get org-llm-wiki--run :log) run)
    (condition-case nil
        (org-llm-wiki--save org-llm-wiki--run-journal run)
      (error (message "Could not checkpoint Wiki failure metadata"))))
  (message "Wiki source remains pending (%s): %s" reason id))

(defun org-llm-wiki--rejection-guidance (reason)
  "Return safe corrective guidance for rejection REASON."
  (or (cdr (assq reason
                 '((detach-not-allowed . "Only upsert is allowed; do not detach sources.")
                   (duplicate-page . "Each page may occur only once in changes.")
                   (new-page-baseline . "New pages require null page_id and null base_output_sha256.")
                   (new-page-collision . "Choose a different, specific slug for the new page.")
                   (unauthorized-page . "Only page IDs in Authorized page context may be updated; otherwise create a distinct new page.")
                   (page-type-mismatch . "An existing page must retain the type shown in its page ID.")
                   (baseline-mismatch . "Copy the exact SHA-256 baseline shown with the authorized page."))))
      "Only upsert authorized pages with their exact baselines, or create distinct new pages."))

(defun org-llm-wiki--send-unit (unit ids &optional correcting refreshed)
  "Send UNIT with recalled IDS under the digest lock.
When CORRECTING, request a replacement for a rejected page operation.
REFRESHED is non-nil after retrying a changed snapshot."
  (org-llm-wiki--phase "preparing model request")
  (let ((prepared (org-llm-wiki-ingest-prepare unit ids))
        (wiki org-llm-wiki-directory) (source org-llm-wiki-source-directory)
        (ticket (make-symbol "ingest-model")))
    (setf (plist-get org-llm-wiki--run :request) ticket)
    (org-llm-wiki--phase "waiting for model response")
    (let ((cancel
           (org-llm-wiki-gptel-request-contract
            (if correcting
                 (concat (plist-get prepared :system)
                         "\nThe prior operation was rejected. "
                         (org-llm-wiki--rejection-guidance correcting))
               (plist-get prepared :system))
             (plist-get prepared :prompt)
            (lambda ()
              (let ((org-llm-wiki-directory wiki) (org-llm-wiki-source-directory source))
                (unless (and (eq ticket (plist-get org-llm-wiki--run :request))
                             (equal prepared (org-llm-wiki-ingest-prepare unit ids)))
                  (error "Sources or wiki context changed before format retry"))))
            (lambda (answer failure)
              (when (eq ticket (plist-get org-llm-wiki--run :request))
                (setf (plist-get org-llm-wiki--run :request) nil)
                (let ((org-llm-wiki-directory wiki) (org-llm-wiki-source-directory source))
                  (condition-case err
                      (let (rejected stale)
                        (unless failure
                          (org-llm-wiki--phase "saving result")
                          (condition-case rejection
                              (org-llm-wiki-ingest-commit prepared answer)
                            (org-llm-wiki-ingest-rejected (setq rejected (or (cadr rejection) 'rejected-page-operation)))
                            (org-llm-wiki-ingest-stale-snapshot (setq stale t))))
                        (cond
                         ((and stale (not refreshed))
                          (org-llm-wiki--phase "retrying with a fresh source snapshot")
                          (org-llm-wiki--send-unit unit ids correcting t))
                         ((and rejected (not correcting))
                          (org-llm-wiki--phase "retrying rejected page operation")
                          (org-llm-wiki--send-unit unit ids rejected refreshed))
                         (t
                          (when (or failure rejected stale)
                            (org-llm-wiki--record-request-failure
                             (plist-get unit :unit-id)
                             (cond (stale 'source-snapshot-changed)
                                   (rejected rejected)
                                   ((equal failure "Request timed out") 'model-request-timeout)
                                   ((equal failure "Model response failed contract validation twice")
                                    'model-response-format)
                                   (t 'model-request-failed))))
                          (org-llm-wiki--next))))
                      (error (org-llm-wiki--finish 'partial (error-message-string err))))))))))
      (when (eq ticket (plist-get org-llm-wiki--run :request))
        (setf (plist-get org-llm-wiki--run :cancel) cancel)))))

(defun org-llm-wiki--request-unit (unit scan)
  "Recall existing pages, then send UNIT from SCAN to the model."
  (require 'org-llm-wiki-ingest)
  (let ((wiki org-llm-wiki-directory) (source org-llm-wiki-source-directory)
        (ticket (make-symbol "ingest-recall")))
    (setf (plist-get org-llm-wiki--run :request) ticket)
    (let ((cancel
           (org-llm-wiki-ingest-recall
            unit scan (org-llm-wiki--root)
            (lambda (ids)
              (when (eq ticket (plist-get org-llm-wiki--run :request))
                (let ((org-llm-wiki-directory wiki) (org-llm-wiki-source-directory source))
                  (condition-case err
                      (org-llm-wiki--send-unit unit ids)
                    (error (org-llm-wiki--finish 'partial (error-message-string err))))))))))
      (when (eq ticket (plist-get org-llm-wiki--run :request))
        (setf (plist-get org-llm-wiki--run :cancel) cancel)))))

(defun org-llm-wiki--next ()
  "Advance the asynchronous queue after a fresh source scan."
  (when (and org-llm-wiki--run
             (not (when (org-llm-wiki--batch-abort-p) (org-llm-wiki-abort) t)))
    (condition-case err
        (let* ((state (org-llm-wiki--state)) (scan (org-llm-wiki--safe-scan state))
               (units (plist-get scan :units))
               (failed (plist-get org-llm-wiki--run :failed))
               (processed-ids (make-hash-table :test 'equal))
               (failed-ids (make-hash-table :test 'equal)) pending blocked)
          (dolist (entry (plist-get state :units)) (puthash (car entry) t processed-ids))
          (dolist (id failed) (puthash id t failed-ids))
          (maphash (lambda (id unit)
                     (unless (or (and (plist-get org-llm-wiki--run :scope)
                                      (not (equal (plist-get org-llm-wiki--run :scope)
                                                  (plist-get unit :relpath))))
                                 (gethash id processed-ids) (gethash id failed-ids))
                       (if (eq (plist-get unit :status) 'ok)
                           (when (or (null pending)
                                     (string< id (plist-get pending :unit-id)))
                             (setq pending unit))
                         (setq blocked t)))) units)
          (if pending
              (org-llm-wiki--request-unit pending scan)
            (require 'org-llm-wiki-derived)
            (org-llm-wiki--phase "refreshing search and site")
            (let ((pages (org-llm-wiki-derived-refresh org-llm-wiki-html-auto-build)))
              (require 'org-llm-wiki-lint)
              (let ((issues (org-llm-wiki-lint--links pages)))
                (when issues (message "Wiki link check found %d issues" (length issues))))
              (cond
               ((org-llm-wiki--batch-abort-p) (org-llm-wiki-abort))
               ((or blocked failed)
                (org-llm-wiki--finish 'partial "Some source units remain pending"))
               ((and org-llm-wiki--batch-run org-llm-wiki-auto-embed)
                (org-llm-wiki--phase "indexing embeddings")
                (org-llm-wiki-index-embeddings
                 (lambda (failures)
                   (if (> failures 0)
                       (org-llm-wiki--finish 'partial "Some Wiki embeddings remain pending")
                     (org-llm-wiki--finish 'complete)))
                 nil (cons 'indexed pages)))
               (t (org-llm-wiki--finish 'complete))))))
      (error (org-llm-wiki--finish 'partial (error-message-string err))))))

(declare-function org-llm-wiki-update--recover "org-llm-wiki-update" ())
(declare-function org-llm-wiki-update-page "org-llm-wiki-update" (id callback &optional lock-held))
(declare-function org-llm-wiki-conflict-register-locked "org-llm-wiki-conflict" (metadata &optional candidate))

(defun org-llm-wiki--reconcile-next ()
  "Advance reconciliation while the digest holds the lock."
  (require 'org-llm-wiki-update)
  (org-llm-wiki-update--recover)
  (let ((pending (plist-get (org-llm-wiki-reconcile-retire-deletions (plist-get org-llm-wiki--run :scope)) :pending)))
    (if (null pending)
        (progn (org-llm-wiki--recover) (org-llm-wiki--next))
      (let* ((id (car pending))
             (identity (plist-get org-llm-wiki--run :identity))
             (wiki org-llm-wiki-directory)
             (source org-llm-wiki-source-directory)
             (cancel
              (org-llm-wiki-update-page
               id
               (lambda (status detail)
                 (when (eq identity (plist-get org-llm-wiki--run :identity))
                   (let ((org-llm-wiki-directory wiki)
                         (org-llm-wiki-source-directory source))
                     (condition-case err
                         (if (eq status 'complete)
                             (org-llm-wiki--reconcile-next)
                           (when (and (eq status 'conflict)
                                      (require 'org-llm-wiki-conflict nil t))
                             (let* ((state (org-llm-wiki--state))
                                     (page (cdr (assoc id (plist-get state :pages)))))
                                (org-llm-wiki-conflict-register-locked
                                 (or (org-llm-wiki-reconcile-archive-review state id)
                                     (list :page-id id :path (plist-get page :path)
                                           :base-hash (plist-get page :hash))))))
                            (org-llm-wiki--finish 'partial detail))
                       (error (org-llm-wiki--finish 'partial (error-message-string err)))))))
               t)))
        (when (eq identity (plist-get org-llm-wiki--run :identity))
          (setq org-llm-wiki--run (plist-put org-llm-wiki--run :cancel cancel)))))))

(defvar org-llm-wiki--background-stop nil
  "Function that closes the current Wiki worker queue.")

(defun org-llm-wiki--progress (label &optional quiet)
  "Show LABEL in the live dashboard; omit echo output when QUIET."
  (when org-llm-wiki--run
    (let* ((run org-llm-wiki--run)
           (entry (format-time-string "%H:%M:%S  "))
           (history (plist-get run :progress-history)))
      (setf (plist-get run :phase) label)
      (unless quiet
        (setq history (seq-take (cons (concat entry label) history) 30))
        (setf (plist-get run :progress-history) history)
        (message "Org LLM Wiki: %s" label))
      (with-current-buffer (get-buffer-create "*Org LLM Wiki Progress*")
        (let ((inhibit-read-only t) (pos (point)))
          (erase-buffer)
          (insert "Org LLM Wiki — live progress\n\n")
          (insert (format "Phase: %s\n\nRecent events:\n" label))
          (dolist (event (reverse history)) (insert event "\n"))
          (insert "\nM-x org-llm-wiki-abort cancels the current run.\n")
          (special-mode)
          (goto-char (min pos (point-max))))))))

(defun org-llm-wiki--phase (label)
  "Report digest phase LABEL and yield to interactive work."
  (when org-llm-wiki--background-dispatch
    (org-llm-wiki--progress label)
    (thread-yield)))

(defvar-local org-llm-wiki--progress-timer nil)

(defun org-llm-wiki--refresh-external-progress ()
  "Show digest progress from the current Wiki's persisted metadata."
  (interactive)
  (let* ((owner (org-llm-wiki--lock-owner))
         (run (org-llm-wiki--read org-llm-wiki--run-journal))
         (active (and (plist-get owner :run-id)
                      (or (plist-get owner :batch-worker)
                          (equal (plist-get run :id) (plist-get owner :run-id)))
                      (not (org-llm-wiki--dead-lock-p owner))))
         (stopping (and active (equal (plist-get owner :run-id)
                                      (org-llm-wiki--read org-llm-wiki--abort-file))))
         (last (unless active (org-llm-wiki--read org-llm-wiki--last-run-file)))
         (state (org-llm-wiki--state))
         (inhibit-read-only t))
    (save-excursion
      (erase-buffer)
      (insert (format "Org LLM Wiki — saved progress\n\nWiki: %s\n" (org-llm-wiki--root)))
      (insert (format "Status: %s\n"
                      (cond (stopping "Stop requested; waiting for a safe checkpoint")
                            (active (format "Digest running (%s, PID %s)"
                                            (plist-get owner :mode) (plist-get owner :pid)))
                            (run "Digest journal pending recovery")
                            (last (format "Last digest: %s" (plist-get last :status)))
                            (t "No recorded digest"))))
      (insert (format "Saved source units: %d\n" (length (plist-get state :units))))
      (when-let* ((files (plist-get state :files)))
        (insert (format "Eligible units at last saved scan: %d\n"
                        (cl-loop for (_ . file) in files
                                 sum (cl-count-if (lambda (unit) (eq (plist-get unit :status) 'ok))
                                                  (plist-get file :units))))))
      (insert (format "Wiki pages: %d\n" (length (plist-get state :pages))))
      (when active
        (insert (format "Failed units in this run: %d\n" (length (plist-get run :failures)))))
      (when (plist-get state :suppressed)
        (insert "Wiki visibility suppressed pending reconciliation\n"))
      (insert (format "Last checked: %s\n\ng refreshes this view.\n" (format-time-string "%F %T %Z")))
      (goto-char (point-min)))
    active))

(define-derived-mode org-llm-wiki-saved-progress-mode special-mode "Wiki Progress"
  "Display progress read from the Wiki's on-disk state.")

(define-key org-llm-wiki-saved-progress-mode-map (kbd "g")
            #'org-llm-wiki--refresh-external-progress)

(defun org-llm-wiki--poll-external-progress (buffer)
  "Refresh BUFFER while it is visible and a digest is active."
  (when (and (buffer-live-p buffer) (get-buffer-window buffer t))
    (with-current-buffer buffer
      (setq org-llm-wiki--progress-timer nil)
      (when (org-llm-wiki--refresh-external-progress)
        (setq org-llm-wiki--progress-timer
              (run-at-time 30 nil #'org-llm-wiki--poll-external-progress buffer))))))

(defun org-llm-wiki-progress ()
  "Show live local progress or the current Wiki's saved digest progress."
  (interactive)
  (let ((local (get-buffer "*Org LLM Wiki Progress*")))
    (if (and local org-llm-wiki--run)
        (display-buffer local)
      (let ((root (org-llm-wiki--root)))
        (with-current-buffer (get-buffer-create "*Org LLM Wiki Saved Progress*")
          (unless (derived-mode-p 'org-llm-wiki-saved-progress-mode)
            (org-llm-wiki-saved-progress-mode))
          (setq-local org-llm-wiki-directory root)
          (when (timerp org-llm-wiki--progress-timer)
            (cancel-timer org-llm-wiki--progress-timer))
          (let ((active (org-llm-wiki--refresh-external-progress)))
            (prog1 (display-buffer (current-buffer))
              (setq org-llm-wiki--progress-timer
                    (when active
                      (run-at-time 30 nil #'org-llm-wiki--poll-external-progress
                                   (current-buffer)))))))))))

(defvar org-llm-wiki--background-dispatch nil)
(defvar org-llm-wiki-source--progress nil)

(defun org-llm-wiki--start-worker (start)
  "Run START and its queued continuations on a cooperative Emacs thread."
  (unless (fboundp 'org-llm-wiki--background-callback)
    (error "Reload org-llm-wiki together with its runtime modules"))
  (let ((wiki org-llm-wiki-directory) (source org-llm-wiki-source-directory)
        (directory default-directory) (run org-llm-wiki--run)
        (ready (make-condition-variable (make-mutex) "org-llm-wiki"))
        (work (list start)) closed (last-report 0.0) (last-yield (float-time)))
    (cl-labels ((enqueue (task)
                  (with-mutex (condition-mutex ready)
                    (unless closed
                      (setq work (nconc work (list task)))
                      (condition-notify ready))))
                (stop ()
                  (with-mutex (condition-mutex ready)
                    (setq closed t work nil)
                    (condition-notify ready)))
                (take ()
                  (with-mutex (condition-mutex ready)
                    (while (and (null work) (not closed)) (condition-wait ready))
                    (pop work)))
                (scan-progress (checked total)
                  (let ((now (float-time)))
                    (when (> (- now last-report) 1.0)
                      (setq last-report now)
                      (org-llm-wiki--progress (format "checking sources (%d/%d)" checked total) t))
                    (when (or (input-pending-p) (> (- now last-yield) 0.25))
                      (thread-yield)
                      (setq last-yield (float-time))))
                  (when (plist-get run :abort-requested)
                    (throw 'org-llm-wiki-cancel-digest 'cancel))))
      (setf (plist-get org-llm-wiki--run :dispatch) #'enqueue)
      (make-thread
       (lambda ()
         (let ((org-llm-wiki-directory wiki)
               (org-llm-wiki-source-directory source))
           (unwind-protect
               (condition-case err
                   (with-temp-buffer
                     (let ((default-directory directory)
                           (org-llm-wiki--background-dispatch #'enqueue)
                           (org-llm-wiki--background-stop #'stop)
                           (org-llm-wiki-source--progress #'scan-progress))
                       (let (task)
                         (while (setq task (take))
                           (when (eq 'cancel
                                     (catch 'org-llm-wiki-cancel-digest
                                       (if (plist-get run :abort-requested) 'cancel
                                         (funcall task)
                                         nil)))
                             (org-llm-wiki-abort))))))
                 (error
                  (when (eq run org-llm-wiki--run)
                    (org-llm-wiki--finish 'partial
                                          (error-message-string err)))))
             (stop)
             (when (eq run org-llm-wiki--run)
               (org-llm-wiki--finish 'partial "Background worker stopped")))))
       "org-llm-wiki" 'silently))))

(defun org-llm-wiki--begin-digest (mode scope)
  "Start a locked digest for MODE and SCOPE."
  (org-llm-wiki--phase "checking sources")
  (condition-case err
      (progn
        (org-llm-wiki-init)
        (condition-case logging-error
            (org-llm-wiki--start-run-log (if scope 'file (or mode 'manual)))
          (error
           ;; A pending log must not prevent withdrawal of stale exports.
           (let ((state (condition-case nil (org-llm-wiki--state) (error nil))))
             (if state
                 (unless (condition-case nil
                             (and (not (plist-get state :suppressed)) (org-llm-wiki--checked-scan state))
                           (error nil))
                   (org-llm-wiki--suppress state))
               (require 'org-llm-wiki-derived)
               (org-llm-wiki-derived-purge nil)))
           (signal (car logging-error) (cdr logging-error))))
        (require 'org-llm-wiki-query)
        (org-llm-wiki-query--recover)
        (require 'org-llm-wiki-ingest)
        (org-llm-wiki-ingest-recover)
        (let* ((state (org-llm-wiki--state))
               (scan (condition-case nil (org-llm-wiki--checked-scan state) (error nil))))
          (cond
           ((not scan)
            (org-llm-wiki--suppress state)
            (unless (plist-get state :root)
              (error "Cannot establish the initial source snapshot")))
           ((and (null (plist-get state :root)) (null (plist-get state :pages))
                 (null (plist-get state :units)))
            (setf (plist-get state :root) (plist-get scan :root)
                  (plist-get state :root-id) (plist-get scan :root-id)
                  (plist-get state :policy) (plist-get scan :policy)
                  (plist-get state :files) (org-llm-wiki--files-metadata (plist-get scan :files))
                  (plist-get state :suppressed) nil)
            (org-llm-wiki--persist-state state)))
          (if (plist-get (org-llm-wiki--state) :suppressed)
              (org-llm-wiki--reconcile-next)
            (org-llm-wiki--recover)
            (org-llm-wiki--next))))
    (error (org-llm-wiki--finish 'partial (error-message-string err)))))

(autoload 'org-llm-wiki-worker-start "org-llm-wiki-worker")

(defun org-llm-wiki-digest (&optional mode due scope)
  "Start a persistent digest and record entry MODE.
If DUE is supplied, skip a slot already covered by a complete digest.
SCOPE limits the digest to one relative source path.
Batch callers use the in-process entry point."
  (interactive)
  (if noninteractive
      (org-llm-wiki--digest-in-process mode due scope)
    (org-llm-wiki-worker-start (or mode 'manual) due scope)))

(defun org-llm-wiki--digest-in-process (mode due scope)
  "Run the digest engine for MODE, DUE and SCOPE in this Emacs."
  (when org-llm-wiki--run (signal 'org-llm-wiki-locked (list "A wiki run is already active")))
  (let* ((lock (org-llm-wiki--lock (if scope 'file (or mode 'manual))))
         (skip (condition-case err
                   (and due (org-llm-wiki--slot-covered-p due))
                 (error (org-llm-wiki--unlock-owned lock) (signal (car err) (cdr err))))))
    (if skip
        (progn (org-llm-wiki--unlock-owned lock) 'skipped)
      (setq org-llm-wiki--run (list :lock lock :identity (make-symbol "wiki-run")
                                   :wiki org-llm-wiki-directory :source org-llm-wiki-source-directory
                                   :scope scope :abort-requested nil :dispatch nil :phase nil :progress-history nil))
      (if noninteractive
          (org-llm-wiki--begin-digest mode scope)
        (org-llm-wiki--progress
       (if scope "queued file ingest; M-x org-llm-wiki-progress shows details"
         "queued digest; M-x org-llm-wiki-progress shows details"))
        (condition-case err
            (org-llm-wiki--start-worker (lambda () (org-llm-wiki--begin-digest mode scope)))
          (error (org-llm-wiki--finish 'partial (error-message-string err))))))))

(defun org-llm-wiki-ingest-file (file)
  "Digest only FILE and its known associated pages.
Scan the complete source tree for safety; unrelated dirty sources remain pending."
  (interactive (list (read-file-name "Org file: " org-llm-wiki-source-directory
                                     buffer-file-name t nil)))
  (let* ((configured (file-name-as-directory (expand-file-name org-llm-wiki-source-directory)))
         (root (file-name-as-directory (file-truename configured)))
         (absolute (expand-file-name file))
         (relative (file-relative-name absolute configured)))
    (unless (and (file-regular-p absolute) (file-in-directory-p absolute root)
                 (equal (file-truename absolute) (expand-file-name relative root))
                 (not (org-llm-wiki-source-path-excluded-p relative)))
      (user-error "Select an eligible non-symlink Org file inside the source root"))
    (org-llm-wiki-digest 'manual nil relative)))

(defun org-llm-wiki--batch-abort-p ()
  "Return non-nil when this batch run has received a stop request."
  (when-let* ((run-id (and org-llm-wiki--batch-run
                           (plist-get (org-llm-wiki--lock-owner) :run-id))))
    (equal run-id (org-llm-wiki--read org-llm-wiki--abort-file))))

(defun org-llm-wiki-abort ()
  "Stop the current Wiki digest and retain processed units."
  (interactive)
  (if (not org-llm-wiki--run)
      (let ((owner (org-llm-wiki--lock-owner)))
        (if (and (plist-get owner :run-id)
                 (not (org-llm-wiki--dead-lock-p owner))
                 (plist-get owner :batch-worker))
            (progn
              (org-llm-wiki--save org-llm-wiki--abort-file (plist-get owner :run-id))
              (message "Org LLM Wiki: stop requested for digest PID %s" (plist-get owner :pid)))
          (if (and (eq (plist-get owner :mode) 'batch)
                   (not (org-llm-wiki--dead-lock-p owner)))
              (user-error "This digest predates cross-process abort; stop it from its launcher")
            (message "Org LLM Wiki: no active digest"))))
    (if-let* ((dispatch (and (not org-llm-wiki--background-dispatch)
                             (plist-get org-llm-wiki--run :dispatch))))
        (progn
          (setf (plist-get org-llm-wiki--run :abort-requested) t)
          (funcall dispatch #'ignore)
          (message "Org LLM Wiki: cancelling digest…"))
      (let ((cancel (plist-get org-llm-wiki--run :cancel))
          (org-llm-wiki-directory (plist-get org-llm-wiki--run :wiki))
          (org-llm-wiki-source-directory (plist-get org-llm-wiki--run :source)))
      (org-llm-wiki--finish 'aborted)
      (when cancel (funcall cancel))))))

(autoload 'org-llm-wiki-status "org-llm-wiki-status" nil t)

(defvar org-llm-wiki-schedule-mode nil)
(defvar org-llm-wiki--schedule-timer nil)
(defconst org-llm-wiki--daily-time-pattern
  "\\`\\([01][0-9]\\|2[0-3]\\):\\([0-5][0-9]\\)\\'")

(defun org-llm-wiki--set-daily-time (symbol value)
  "Set SYMBOL to VALUE and reschedule an enabled daily digest."
  (unless (and (stringp value) (string-match-p org-llm-wiki--daily-time-pattern value))
    (user-error "Daily Wiki time must be HH:MM"))
  (let ((previous (and (boundp symbol) (default-value symbol))))
    (set-default symbol value)
    (when (and org-llm-wiki-schedule-mode (fboundp 'org-llm-wiki-schedule-mode)
               (not (equal previous value)))
      (org-llm-wiki-schedule-mode 1))))

(defcustom org-llm-wiki-daily-time "03:00"
  "Local time for daily Wiki digestion, in HH:MM format."
  :type 'string :group 'org-llm-wiki :set #'org-llm-wiki--set-daily-time)

(defun org-llm-wiki--scheduled-time (offset)
  "Return the scheduled local time OFFSET days away."
  (unless (string-match org-llm-wiki--daily-time-pattern org-llm-wiki-daily-time)
    (user-error "Daily Wiki time must be HH:MM"))
  (let ((hour (string-to-number (match-string 1 org-llm-wiki-daily-time)))
        (minute (string-to-number (match-string 2 org-llm-wiki-daily-time)))
        (today (decode-time)))
    (encode-time 0 minute hour (+ offset (decoded-time-day today))
                 (decoded-time-month today) (decoded-time-year today))))

(defun org-llm-wiki--slot-covered-p (time)
  "Return whether TIME is covered by a full digest or an explicit stop."
  (let* ((due (float-time time))
         (complete (plist-get (org-llm-wiki--state) :last-complete-time))
         (last (org-llm-wiki--read org-llm-wiki--last-run-file))
         (finished (plist-get last :finished)))
    (or (and (numberp complete) (>= complete due))
        (and (eq (plist-get last :status) 'aborted)
             (not (eq (plist-get last :mode) 'file))
             (numberp finished) (>= finished due)))))

(defun org-llm-wiki--schedule-next ()
  "Schedule the next daily digest on the local calendar."
  (let* ((today (org-llm-wiki--scheduled-time 0))
         (next (if (time-less-p nil today) today (org-llm-wiki--scheduled-time 1))))
    (setq org-llm-wiki--schedule-timer
          (run-at-time (time-convert next 'list) nil
                       #'org-llm-wiki--scheduled-digest next))))

(defun org-llm-wiki--scheduled-digest (due)
  "Attempt DUE, folding in today's slot if Emacs woke after it."
  (setq org-llm-wiki--schedule-timer nil)
  (when org-llm-wiki-schedule-mode
    (let ((today (org-llm-wiki--scheduled-time 0)) busy)
      (when (and (time-less-p due today) (not (time-less-p nil today)))
        (setq due today))
      (condition-case err
          (org-llm-wiki-digest 'timer due)
        (org-llm-wiki-locked (setq busy t))
        (error (message "Scheduled Wiki digest: %s" (error-message-string err))))
      (if busy
          (setq org-llm-wiki--schedule-timer
                (run-at-time 60 nil #'org-llm-wiki--scheduled-digest due))
        (org-llm-wiki--schedule-next)))))

(define-minor-mode org-llm-wiki-schedule-mode
  "Enable the daily Org LLM Wiki digest."
  :global t :group 'org-llm-wiki
  (when (timerp org-llm-wiki--schedule-timer)
    (cancel-timer org-llm-wiki--schedule-timer))
  (setq org-llm-wiki--schedule-timer nil)
  (when org-llm-wiki-schedule-mode
    (condition-case err
        (let ((today (org-llm-wiki--scheduled-time 0)))
          (if (and (not (time-less-p nil today)) (not (org-llm-wiki--slot-covered-p today)))
              (setq org-llm-wiki--schedule-timer
                    (run-at-time 0 nil #'org-llm-wiki--scheduled-digest today))
            (org-llm-wiki--schedule-next)))
      (error (setq org-llm-wiki-schedule-mode nil)
             (signal (car err) (cdr err))))))

(defun org-llm-wiki--set-schedule-enabled (symbol value)
  "Set SYMBOL to VALUE and apply the preference in interactive Emacs."
  (unless noninteractive
    (unless (eq (and value t) (and org-llm-wiki-schedule-mode t))
      (org-llm-wiki-schedule-mode (if value 1 -1))))
  (set-default symbol value))

(defcustom org-llm-wiki-schedule-enabled nil
  "Whether to start daily Wiki digestion when loaded in interactive Emacs.
The `org-llm-wiki-schedule-mode' command changes the current session's timer.
Batch Emacs uses `org-llm-wiki-run-batch' for an explicit one-shot run."
  :type 'boolean :group 'org-llm-wiki
  :set #'org-llm-wiki--set-schedule-enabled)

(defun org-llm-wiki-run-batch (&optional mode due scope)
  "Run a digest for MODE, DUE and SCOPE and wait for its final status."
  (unless noninteractive (user-error "Use org-llm-wiki-digest interactively"))
  (let ((org-llm-wiki--batch-run t)
        (org-llm-wiki--last-status nil))
    (unless (eq (org-llm-wiki-digest (or mode 'batch) due scope) 'skipped)
      (while org-llm-wiki--run
        (if (org-llm-wiki--batch-abort-p)
            (org-llm-wiki-abort)
          (accept-process-output nil 0.25)))
      (unless (memq org-llm-wiki--last-status '(complete aborted)) (kill-emacs 1)))))

(provide 'org-llm-wiki)
;;; org-llm-wiki.el ends here
