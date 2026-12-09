;;; org-llm-wiki-ingest.el --- New source multi-page planning -*- lexical-binding: t; -*-

;;; Commentary:
;; The caller holds the core lock from preparation through commit.  The
;; journal contains version metadata.  Candidate bodies live separately.

;;; Code:
(require 'cl-lib)
(require 'org-llm-wiki)
(require 'org-llm-wiki-search)

(defcustom org-llm-wiki-ingest-context-page-limit 8
  "Maximum number of existing pages offered to an ingest request."
  :type 'integer :group 'org-llm-wiki)

(defcustom org-llm-wiki-ingest-context-max-bytes 98304
  "Maximum bytes of existing page and source evidence in one request."
  :type 'integer :group 'org-llm-wiki)

(define-error 'org-llm-wiki-ingest-conflict "Wiki ingest conflict")
(define-error 'org-llm-wiki-ingest-rejected "Wiki ingest rejected model operation"
  'org-llm-wiki-ingest-conflict)
(define-error 'org-llm-wiki-ingest-stale-snapshot "Wiki source snapshot changed"
  'org-llm-wiki-ingest-conflict)

(defun org-llm-wiki-ingest--snapshot (scan)
  "Return a body-free authoritative snapshot of SCAN."
  (let (units)
    (maphash (lambda (id unit)
               (push (cons id (org-llm-wiki--unit-metadata unit)) units))
             (plist-get scan :units))
    (list :root (plist-get scan :root) :root-id (plist-get scan :root-id)
          :policy (plist-get scan :policy)
          :files (org-llm-wiki--files-metadata (plist-get scan :files))
          :units (sort units (lambda (a b) (string< (car a) (car b)))))))

(defun org-llm-wiki-ingest--snapshot-digest (snapshot)
  "Return the durable SHA-256 fingerprint for a body-free SNAPSHOT."
  (let ((print-length nil) (print-level nil) (print-circle nil)
        (print-quoted nil) (print-escape-newlines t)
        (print-escape-multibyte nil) (print-escape-nonascii nil))
    (concat "sha256:" (org-llm-wiki-sha256-string (prin1-to-string snapshot)))))

(defun org-llm-wiki-ingest--snapshot-matches-p (saved scan)
  "Check SAVED, a snapshot digest or legacy full snapshot, against SCAN."
  (let ((current (org-llm-wiki-ingest--snapshot scan)))
    (equal saved (if (stringp saved)
                     (org-llm-wiki-ingest--snapshot-digest current)
                   current))))

(defun org-llm-wiki-ingest--page-check (id page state)
  "Ensure PAGE ID belongs to STATE and has no user changes or ambiguity."
  (let ((target (org-llm-wiki--path (plist-get page :path))))
    (unless (and (equal page (cdr (assoc id (plist-get state :pages))))
                 (= 1 (cl-count (plist-get page :path) (plist-get state :pages)
                                :key (lambda (entry) (plist-get (cdr entry) :path))
                                :test #'equal))
                 (not (or (plist-get page :manual) (plist-get page :manual-edited)))
                 (file-regular-p target) (not (get-file-buffer target))
                 (not (file-locked-p target))
                 (equal (plist-get page :hash) (org-llm-wiki-sha256-file target)))
      (signal 'org-llm-wiki-ingest-conflict (list (format "Page requires review: %s" id))))))

(defun org-llm-wiki-ingest--page-context (id page state scan &optional budget load-text)
  "Return permitted context for ID PAGE, or nil if it exceeds BUDGET.
LOAD-TEXT optionally reads a verified unit from the current preparation."
  (org-llm-wiki-ingest--page-check id page state)
  (when (or (plist-get page :evidence) (plist-get page :withdrawn))
    (signal 'org-llm-wiki-ingest-conflict (list "Saved answer is not an ingest target")))
  (let* ((file (org-llm-wiki--path (plist-get page :path)))
         (text (with-temp-buffer (insert-file-contents file) (buffer-string)))
         (filtered (org-llm-wiki-source-filter-page text))
         (sources (plist-get page :sources)))
    (unless filtered (signal 'org-llm-wiki-ingest-conflict (list "Page context is private")))
    (unless (and (consp sources) (cl-every #'stringp sources)
                 (= (length sources) (length (delete-dups (copy-sequence sources)))))
      (signal 'org-llm-wiki-ingest-conflict (list "Invalid page provenance")))
    (catch 'org-llm-wiki-context-too-large
      (let* ((header (format "Page ID: %s\nSHA-256: %s\nPage:\n%s\nEvidence:\n"
                             id (plist-get page :hash) filtered))
             (bytes (string-bytes header)) evidence)
        (when (and budget (> bytes budget))
          (throw 'org-llm-wiki-context-too-large nil))
        (dolist (source sources)
          (let* ((old (cdr (assoc source (plist-get state :units))))
                 (unit (gethash source (plist-get scan :units)))
                 (page-hash (or (cdr (assoc source (plist-get page :source-hashes)))
                                (plist-get old :effective-hash))))
            (unless (and old unit (eq (plist-get unit :status) 'ok)
                         (equal (plist-get unit :effective-hash) (plist-get old :effective-hash))
                         (equal page-hash (plist-get unit :effective-hash)))
              (signal 'org-llm-wiki-ingest-conflict (list "Stale page evidence")))
            (let ((label (format "Source %s:\n" source)))
              (cl-incf bytes (+ (string-bytes label) (if evidence 2 0)))
              (when (and budget (> bytes budget))
                (throw 'org-llm-wiki-context-too-large nil))
              (let ((body (if load-text (funcall load-text unit)
                            (org-llm-wiki--unit-text unit scan))))
                (cl-incf bytes (string-bytes body))
                (when (and budget (> bytes budget))
                  (throw 'org-llm-wiki-context-too-large nil))
                (push (concat label body) evidence)))))
        (unless (equal (plist-get page :hash) (org-llm-wiki-sha256-file file))
          (signal 'org-llm-wiki-ingest-conflict (list "Page changed while reading")))
        (concat header (string-join (nreverse evidence) "\n\n"))))))

(defun org-llm-wiki-ingest--load-text (unit scan cache)
  "Read verified UNIT text using the request-local file CACHE for SCAN."
  (let* ((relative (plist-get unit :relpath))
         (units (or (gethash relative cache)
                    (let ((table (make-hash-table :test #'equal)))
                      (dolist (item (org-llm-wiki-source--checked-file
                                     (plist-get scan :root) relative
                                     (plist-get (cdr (assoc relative (plist-get scan :files))) :raw-hash) t))
                        (when (eq (plist-get item :status) 'ok)
                          (puthash (plist-get item :unit-id) item table)))
                      (puthash relative table cache))))
         (current (gethash (plist-get unit :unit-id) units)))
    (unless (and current (equal (plist-get current :effective-hash)
                                (plist-get unit :effective-hash)))
      (error "Source changed during request"))
    (plist-get current :effective-text)))

(defun org-llm-wiki-ingest-recall (unit scan root callback)
  "Recall page IDs for UNIT from SCAN in ROOT and call CALLBACK.
Return a function that invalidates pending results and closes the index."
  (let (db active)
    (cl-labels ((close ()
                  (when db (org-llm-wiki-search-close db) (setq db nil)))
                (finish (results _status)
                  (when active
                    (setq active nil)
                    (close)
                    (funcall callback (mapcar (lambda (result) (plist-get result :id)) results)))))
      (setq active t)
      (condition-case err
          (if (and (> org-llm-wiki-ingest-context-page-limit 0)
                   (file-regular-p (org-llm-wiki--path "_meta/org-llm-wiki/search.sqlite")))
              (let ((text (org-llm-wiki--unit-text unit scan)))
                (setq db (condition-case nil (org-llm-wiki-search-open root) (error nil)))
                (if db
                    (org-llm-wiki-search-request
                     db (substring text 0 (min 512 (length text)))
                     (if org-llm-wiki-auto-embed 'hybrid 'keyword) #'finish)
                  (finish nil 'error)))
            (finish nil 'ok))
        (sqlite-error (if active (finish nil 'error) (signal (car err) (cdr err)))))
      (lambda () (setq active nil) (close)))))

(defvar org-llm-wiki-ingest--title-cache nil
  "Current Wiki root and local title tokens keyed by page ID and version.")

(defun org-llm-wiki-ingest--title-tokens (id page)
  "Read only the title prefix of PAGE for local ranking of ID."
  (let ((slug (car (last (split-string id ":")))) title)
    (condition-case nil
        (let ((file (org-llm-wiki--path (plist-get page :path))))
          (when (file-regular-p file)
            (with-temp-buffer
              (insert-file-contents file nil 0 (min 4096 (file-attribute-size (file-attributes file))))
              (goto-char (point-min))
              (let ((case-fold-search t))
                (when (re-search-forward "^#\\+title:[ \t]*\\([^\n]+\\)\n" nil t)
                  (setq title (match-string-no-properties 1)))))))
      (error nil))
    (delete-dups (org-llm-wiki-search--tokens (concat title " " slug)))))

(defun org-llm-wiki-ingest--rank-titles (entries text)
  "Rank ENTRIES by local title matches in the first 4096 characters of TEXT.
Ranking does not authorize a page.  Its output still needs full validation."
  (let* ((root (org-llm-wiki--root))
         (previous (and (equal root (car org-llm-wiki-ingest--title-cache))
                        (cdr org-llm-wiki-ingest--title-cache)))
         (cache (make-hash-table :test 'equal))
         (query (make-hash-table :test 'equal))
         scored)
    (dolist (token (org-llm-wiki-search--tokens (substring text 0 (min 4096 (length text)))))
      (puthash token t query))
    (dolist (entry entries)
      (let* ((id (car entry)) (page (cdr entry))
             (version (cons (plist-get page :path) (plist-get page :hash)))
             (cached (and previous (gethash id previous)))
             (tokens (if (equal version (car cached)) (cdr cached)
                       (org-llm-wiki-ingest--title-tokens id page)))
             (matches (cl-count-if (lambda (token) (gethash token query)) tokens)))
        (puthash id (cons version tokens) cache)
        (when (> matches 0)
          (push (cons matches entry) scored))))
    (setq org-llm-wiki-ingest--title-cache (cons root cache))
    (mapcar #'cdr (cl-stable-sort (nreverse scored) #'> :key #'car))))

(defun org-llm-wiki-ingest-prepare (unit &optional ranked-ids)
  "Prepare UNIT for ingest; caller must hold the Wiki lock throughout request.
Return an in-memory plist with :system, :prompt and authorization snapshot.
RANKED-IDS prioritizes search hits.  Offer only unchanged, visible pages.
Signal `org-llm-wiki-ingest-conflict' on uncertainty.  No data is written."
  (let* ((state (org-llm-wiki--state))
         (_ (when (plist-get state :suppressed)
              (signal 'org-llm-wiki-ingest-conflict (list "Wiki visibility is suppressed"))))
         (scan (org-llm-wiki--checked-scan state))
         (id (plist-get unit :unit-id))
         (now (gethash id (plist-get scan :units)))
         (cache (make-hash-table :test #'equal))
         (load-text (lambda (item) (org-llm-wiki-ingest--load-text item scan cache)))
         (text (and now (funcall load-text now)))
         (entries (sort (copy-sequence (plist-get state :pages))
                        (lambda (a b) (string< (car a) (car b)))))
         (limit org-llm-wiki-ingest-context-page-limit)
         (remaining org-llm-wiki-ingest-context-max-bytes)
         (separator "\n\n---\n\n")
         pages contexts)
    (unless (and (not (assoc id (plist-get state :units)))
                 now (eq (plist-get now :status) 'ok)
                 (equal (plist-get unit :effective-hash) (plist-get now :effective-hash))
                 (integerp limit) (>= limit 0)
                 (integerp org-llm-wiki-ingest-context-max-bytes)
                 (> org-llm-wiki-ingest-context-max-bytes 0))
      (signal 'org-llm-wiki-ingest-conflict (list "Invalid or stale new source")))
    (when (> limit 0)
      (let* ((by-id (make-hash-table :test 'equal))
             (ranked (if ranked-ids
                         (progn
                           (dolist (entry entries) (puthash (car entry) entry by-id))
                           (delq nil (mapcar (lambda (id) (gethash id by-id)) ranked-ids)))
                       (org-llm-wiki-ingest--rank-titles entries text))))
        (setq entries (delete-dups (append ranked entries))))
      (cl-loop repeat (max 32 limit)
               while (and entries (< (length pages) limit) (> remaining 0)) do
               (let* ((entry (pop entries))
                      (budget (- remaining (if contexts (string-bytes separator) 0))))
                 ;; Only complete, verified contexts authorize a page update.
                 (condition-case nil
                     (when-let* ((context (org-llm-wiki-ingest--page-context
                                           (car entry) (cdr entry) state scan budget load-text)))
                       (push (cons (car entry) (copy-tree (cdr entry))) pages)
                       (push context contexts)
                       (setq remaining (- budget (string-bytes context))))
                   (org-llm-wiki-ingest-conflict nil)))))
    (let ((root (plist-get scan :root))
          (used (make-hash-table :test #'equal)))
      (unless (and (equal (plist-get scan :policy) (org-llm-wiki-source-policy-hash))
                   (equal (plist-get scan :root-id)
                          (file-attribute-file-identifier (file-attributes root))))
        (error "Source policy or root changed during request"))
      (puthash (plist-get now :relpath) t used)
      (dolist (entry pages)
        (dolist (source (plist-get (cdr entry) :sources))
          (puthash (plist-get (gethash source (plist-get scan :units)) :relpath) t used)))
      (maphash (lambda (relative _)
                 (org-llm-wiki-source--checked-file
                  root relative (plist-get (cdr (assoc relative (plist-get scan :files))) :raw-hash)))
               used))
    (let ((prompt (org-llm-wiki-gptel-build-prompt
                   'ingest id text "" (string-join (nreverse contexts) separator))))
      (list :version 1 :unit (org-llm-wiki--unit-metadata now)
            :state (copy-tree state) :snapshot (org-llm-wiki-ingest--snapshot scan)
            :authorized (nreverse pages) :system (car prompt) :prompt (cdr prompt)))))

(defun org-llm-wiki-ingest--render (change id unit sources)
  "Render CHANGE for ID and UNIT with Core-computed SOURCES."
  (dolist (source sources)
    (unless (and (stringp source) (not (string-match-p "[ \t\r\n\0]" source)))
      (signal 'org-llm-wiki-ingest-conflict (list "Unsafe source identity"))))
  (replace-regexp-in-string
   "^:SOURCES: .*$$" (concat ":SOURCES: " (string-join sources " "))
   (org-llm-wiki--render change id unit) t t))

(defconst org-llm-wiki-ingest--page-directories
  '(("concept" . "concepts") ("entity" . "entities")
    ("comparison" . "comparisons") ("query" . "queries")))

(defun org-llm-wiki-ingest-plan (prepared response-text)
  "Validate RESPONSE-TEXT against PREPARED and return an in-memory plan.
The returned plist has :unit, :snapshot and :operations.  Each operation has
:id, :path, :before, :after and :text; nil :before means create.  This function
performs no writes.  In particular, it does not commit a partial set of pages."
  (let* ((state (org-llm-wiki--state))
         (scan (org-llm-wiki--checked-scan state))
         (unit (plist-get prepared :unit))
         (unit-id (plist-get unit :unit-id))
         (response (org-llm-wiki-gptel-parse-response response-text))
         (seen-ids (make-hash-table :test 'equal))
         (seen-paths (make-hash-table :test 'equal)) ops)
    (unless (and (eq (plist-get prepared :version) 1)
                 (not (plist-get state :suppressed))
                 (equal state (plist-get prepared :state))
                 (not (assoc unit-id (plist-get state :units)))
                 (equal (cdr (assoc "mode" response)) "ingest")
                 (equal (cdr (assoc "source_unit_id" response)) unit-id))
      (signal 'org-llm-wiki-ingest-conflict (list "Source or request baseline changed")))
    (unless (equal (org-llm-wiki-ingest--snapshot scan) (plist-get prepared :snapshot))
      (signal 'org-llm-wiki-ingest-stale-snapshot nil))
    (org-llm-wiki--unit-text unit scan)
    (cl-loop for change across (cdr (assoc "changes" response)) do
             (unless (equal (cdr (assoc "action" change)) "upsert")
               (signal 'org-llm-wiki-ingest-rejected '(detach-not-allowed)))
             (let* ((type (cdr (assoc "type" change)))
                    (model-id (cdr (assoc "page_id" change)))
                    (newp (eq model-id :null))
                    (slug (and newp (org-llm-wiki-normalize-slug (cdr (assoc "slug_hint" change)))))
                    (id (if newp (format "org-llm-wiki:%s:%s" type slug) model-id))
                    (before (unless newp (cdr (assoc id (plist-get prepared :authorized)))))
                    (path (if newp (format "%s/%s.org" (cdr (assoc type org-llm-wiki-ingest--page-directories)) slug)
                            (plist-get before :path)))
                    (target (and path (org-llm-wiki--path path)))
                    (base (cdr (assoc "base_output_sha256" change)))
                    (sources (append (and before (copy-sequence (plist-get before :sources))) (list unit-id)))
                    (hashes (mapcar (lambda (source)
                                      (let ((u (gethash source (plist-get scan :units))))
                                        (unless u (signal 'org-llm-wiki-ingest-conflict (list "Missing evidence")))
                                        (cons source (plist-get u :effective-hash)))) sources)))
               (let ((reason
                      (cond
                       ((not path) 'unauthorized-page)
                       ((or (gethash id seen-ids) (gethash path seen-paths)) 'duplicate-page)
                       ((and newp (not (eq base :null))) 'new-page-baseline)
                       ((and newp (or (assoc id (plist-get state :pages))
                                      (cl-find path (plist-get state :pages)
                                               :key (lambda (p) (plist-get (cdr p) :path)) :test #'equal)
                                      (file-exists-p target) (get-file-buffer target))) 'new-page-collision)
                       ((and (not newp) (not (equal type (cadr (split-string id ":"))))) 'page-type-mismatch)
                       ((and (not newp) (not (equal (string-remove-prefix "sha256:" base)
                                                    (plist-get before :hash)))) 'baseline-mismatch))))
                 (when reason (signal 'org-llm-wiki-ingest-rejected (list reason))))
               (when before (org-llm-wiki-ingest--page-context id before state scan))
               (puthash id t seen-ids) (puthash path t seen-paths)
               (let* ((text (org-llm-wiki-ingest--render change id unit sources))
                      (after (copy-sequence before)))
                 (setq after (plist-put after :path path))
                 (setq after (plist-put after :hash (org-llm-wiki-sha256-string text)))
                   (setq after (plist-put after :ledger-sources nil))
                 (setq after (plist-put after :sources sources))
                 (setq after (plist-put after :source-hashes hashes))
                 (setq after (plist-put after :indexed-hash nil))
                 (push (list :id id :path path :before before :after after :text text) ops))))
    (list :version 1 :unit unit :snapshot (plist-get prepared :snapshot)
          :operations (nreverse ops))))

(defconst org-llm-wiki-ingest--journal "_meta/org-llm-wiki/ingest.sexp")

(defun org-llm-wiki-ingest--target (operation)
  "Resolve and validate an ingest OPERATION's owned target."
  (let* ((id (plist-get operation :id))
         (relative (plist-get operation :path))
         (after (plist-get operation :after)))
    (unless (and (stringp id)
                 (string-match
                  "\\`org-llm-wiki:\\(concept\\|entity\\|comparison\\|query\\):\\([a-z0-9-]+\\)\\'" id)
                 (equal relative (format "%s/%s.org"
                                         (cdr (assoc (match-string 1 id)
                                                      org-llm-wiki-ingest--page-directories))
                                         (match-string 2 id)))
                 (equal relative (plist-get after :path)))
      (error "Invalid staged ingest target"))
    (org-llm-wiki--path relative)))

(defun org-llm-wiki-ingest--install (operation stage archive)
  "Apply OPERATION from verified STAGE, retaining its baseline at ARCHIVE."
  (let* ((target (org-llm-wiki-ingest--target operation))
         (before (plist-get (plist-get operation :before) :hash))
         (after (plist-get (plist-get operation :after) :hash)))
    (unless (and (file-regular-p stage)
                 (equal after (org-llm-wiki-sha256-file stage)))
      (error "Staged ingest candidate changed"))
    (unless (and (file-regular-p target) (file-equal-p stage target))
      (when (or (get-file-buffer target) (file-locked-p target))
        (error "Ingest target is visited or locked"))
      (cond
       ((file-exists-p target)
        (unless (and before (file-regular-p target)
                     (equal before (org-llm-wiki-sha256-file target))
                     (not (file-exists-p archive)))
          (error "Ingest target changed since planning"))
        (make-directory (file-name-directory archive) t)
        (rename-file target archive nil)
        (unless (equal before (org-llm-wiki-sha256-file archive))
          (unless (file-exists-p target) (add-name-to-file archive target nil))
          (error "Ingest target changed during archival")))
       ((and before (not (file-regular-p archive)))
        (error "Missing ingest target and archive")))
      (when (and before (not (equal before (org-llm-wiki-sha256-file archive))))
        (error "Ingest archive no longer matches its baseline"))
      (make-directory (file-name-directory target) t)
      (add-name-to-file stage target nil))
    (unless (and (equal after (org-llm-wiki-sha256-file target))
                 (or (null before)
                     (equal before (org-llm-wiki-sha256-file archive))))
      (error "Published ingest files failed verification"))))

(defun org-llm-wiki-ingest--remove-journal (base count)
  "Retire the journal and remove its COUNT private candidates in BASE."
  ;; The journal must remain replayable until every filesystem change is done.
  (delete-file (org-llm-wiki--path org-llm-wiki-ingest--journal))
  (dotimes (index count)
    (let ((stage (org-llm-wiki--path (format "%s%d.org" base index))))
      (when (file-exists-p stage) (delete-file stage))))
  ;; Quarantined candidates remain in this private directory for inspection.
  (let ((dir (org-llm-wiki--path (directory-file-name base))))
    (unless (directory-files dir nil directory-files-no-dot-files-regexp)
      (delete-directory dir))))

(defun org-llm-wiki-ingest-recover ()
  "Recover a pending ingest under the caller's core lock."
  (when-let* ((journal (org-llm-wiki--read org-llm-wiki-ingest--journal)))
    (let* ((token (plist-get journal :token))
           (_ (unless (and (eq (plist-get journal :version) 1)
                           (stringp token) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" token))
                (error "Invalid ingest journal")))
           (base (format "_meta/org-llm-wiki/ingest/%s/" token))
           (operations (plist-get journal :operations))
           (unit (plist-get journal :unit))
           (uid (plist-get unit :unit-id))
           (state (org-llm-wiki--state))
           (already (cdr (assoc uid (plist-get state :units)))))
      (org-llm-wiki--suppress state)
      (setq state (org-llm-wiki--state))
      (catch 'stale
        (let ((scan (org-llm-wiki--scan state)))
          (when (plist-get scan :errors)
            (error "Cannot recover ingest without an authoritative scan"))
          (unless (or (null already) (equal already unit))
            (error "Staged ingest source baseline changed"))
          (when (or (plist-get journal :withdrawn)
                    (not (org-llm-wiki-ingest--snapshot-matches-p
                           (plist-get journal :snapshot) scan)))
            ;; The next recovery continues withdrawal even if sources revert.
            (unless (plist-get journal :withdrawn)
              (org-llm-wiki--save org-llm-wiki-ingest--journal
                                  (plist-put journal :withdrawn t)))
            (cl-loop for operation in operations for index from 0 do
                     (let ((expected (plist-get operation (if already :after :before))))
                       (unless (equal expected (cdr (assoc (plist-get operation :id)
                                                           (plist-get state :pages))))
                         (error "Stale ingest page baseline changed"))
                       (unless already
                         (org-llm-wiki--restore-page
                          (org-llm-wiki-ingest--target operation)
                          (plist-get (plist-get operation :before) :hash)
                          (plist-get (plist-get operation :after) :hash)
                          (org-llm-wiki--path (format "%s%d.org" base index))
                          (org-llm-wiki--path (format "_archive/ingest/%s/%d.org" token index))
                          (org-llm-wiki--path (format "%swithdrawn-%d.org" base index))))))
            (org-llm-wiki-ingest--remove-journal base (length operations))
            (throw 'stale 'retired))
          (org-llm-wiki--validate-scan state scan)
          (org-llm-wiki--unit-text unit scan)
          (cl-loop for operation in operations for index from 0 do
                   (let* ((id (plist-get operation :id))
                          (expected (plist-get operation (if already :after :before))))
                     (unless (equal expected (cdr (assoc id (plist-get state :pages))))
                       (error "Staged ingest baseline changed"))
                     (org-llm-wiki-ingest--install
                      operation (org-llm-wiki--path (format "%s%d.org" base index))
                      (org-llm-wiki--path (format "_archive/ingest/%s/%d.org" token index)))))
          (unless (org-llm-wiki-ingest--snapshot-matches-p
                    (plist-get journal :snapshot) (org-llm-wiki--checked-scan state))
            (error "Sources changed during ingest publication"))
          (dolist (operation operations)
            (let* ((id (plist-get operation :id)) (after (plist-get operation :after)))
              (org-llm-wiki--save
               (format "_meta/org-llm-wiki/runs/%s/manifest.sexp"
                       (secure-hash 'sha256 (concat token ":" id)))
               (list :version 1 :id id :path (plist-get after :path)
                     :hash (plist-get after :hash) :sources (plist-get after :sources)
                     :source-hashes (plist-get after :source-hashes)
                      :root (plist-get scan :root) :root-id (plist-get scan :root-id)
                      :policy (plist-get scan :policy) :unit unit))
              (setf (plist-get state :pages)
                    (cons (cons id after) (assoc-delete-all id (plist-get state :pages))))))
          (setf (plist-get state :suppressed) nil)
          (org-llm-wiki--record-unit state scan unit)
          (org-llm-wiki-ingest--remove-journal base (length operations)))))))

(defun org-llm-wiki-ingest-commit (prepared response)
  "Validate RESPONSE, then commit all operations authorized by PREPARED."
  (when (org-llm-wiki--read org-llm-wiki-ingest--journal)
    (error "An ingest transaction is already pending"))
  (let* ((plan (org-llm-wiki-ingest-plan prepared response))
         (operations (plist-get plan :operations))
         (state (org-llm-wiki--state))
         (scan (org-llm-wiki--checked-scan state))
         (unit (plist-get plan :unit)))
    (unless (equal (plist-get plan :snapshot) (org-llm-wiki-ingest--snapshot scan))
      (error "Sources changed after planning ingest"))
    (if (null operations)
        (org-llm-wiki--record-unit state scan unit)
      (let* ((token (secure-hash 'sha256 (format "%s:%s:%s" (plist-get unit :unit-id)
                                                (float-time) (random))))
             (base (format "_meta/org-llm-wiki/ingest/%s/" token))
             metadata)
        (cl-loop for operation in operations for index from 0 do
                 (org-llm-wiki--write
                  (org-llm-wiki--path (format "%s%d.org" base index))
                  (plist-get operation :text) t)
                 (let ((item (copy-sequence operation)))
                   (setf (plist-get item :text) nil)
                   (push item metadata)))
        (setf (plist-get plan :operations) (nreverse metadata)
               (plist-get plan :snapshot)
               (org-llm-wiki-ingest--snapshot-digest (plist-get plan :snapshot)))
        (org-llm-wiki--save org-llm-wiki-ingest--journal (plist-put plan :token token))
        (org-llm-wiki-ingest-recover)))))

(provide 'org-llm-wiki-ingest)
;;; org-llm-wiki-ingest.el ends here
