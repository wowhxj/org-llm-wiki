;;; org-llm-wiki-reconcile.el --- Conservative deleted-source reconciliation -*- lexical-binding: t; -*-

;;; Commentary:
;; `org-llm-wiki-reconcile-deletions' runs synchronously under the core lock.
;; It archives unmodified pages whose sources are all verifiably absent from
;; the visible snapshot.  Incomplete archive
;; transactions resume on the next invocation.  Pages with surviving sources,
;; uncertain identities or edits remain pending.
;; No models are called.  The core must not publish while :suppressed is set.

;;; Code:
(require 'cl-lib)
(require 'org-llm-wiki)

(defconst org-llm-wiki-reconcile--transactions
  "_meta/org-llm-wiki/reconcile")

(defun org-llm-wiki-reconcile--scan (state)
  "Return an authoritative scan for STATE or signal an error."
  (unless (and (plist-get state :root) (plist-get state :root-id)
               (plist-get state :policy) (plist-get state :suppressed))
    (error "Missing authoritative baseline or suppression"))
  (let ((scan (org-llm-wiki--scan state)))
    (when (plist-get scan :errors)
      (error "Source scan incomplete"))
    scan))

(defun org-llm-wiki-reconcile--deleted-p (id old scan)
  "Return non-nil when ID is absent from a successfully scanned scope.
Possible moves or path substitutions make the result uncertain."
  (let* ((relative (plist-get old :relpath))
         (root (plist-get scan :root))
         (candidate (and (stringp relative) (expand-file-name relative root)))
         (hash (plist-get old :effective-hash))
         (org-id (plist-get old :org-id))
         (duplicate (and (not org-id) (org-llm-wiki-source-duplicate-section id relative)))
         (ambiguous nil))
    (maphash (lambda (uid unit)
                (when (or (and hash (equal hash (plist-get unit :effective-hash)))
                          (and org-id (equal org-id (plist-get unit :org-id)))
                          (and duplicate (equal relative (plist-get unit :relpath))
                               (not (plist-get unit :org-id))
                               (or (equal duplicate (org-llm-wiki-source-duplicate-section uid relative))
                                   (string-match-p
                                    (concat "\\`" (regexp-quote (concat "org:" relative "#" duplicate "/"))
                                            "[0-9]+\\'") uid))))
                  (setq ambiguous t)))
             (plist-get scan :units))
    (and (stringp id) (stringp relative) (stringp hash)
         (not (file-name-absolute-p relative))
         (not (member ".." (split-string relative "/")))
         (let ((part (directory-file-name root)) (safe t))
           (dolist (component (split-string relative "/"))
             (setq part (concat (file-name-as-directory part) component))
             (when (file-symlink-p part) (setq safe nil)))
           safe)
         (not (gethash id (plist-get scan :units)))
         (let ((entry (assoc relative (plist-get scan :files))))
            (if entry
                (and (not (plist-get (cdr entry) :error))
                     (file-regular-p candidate)
                     (equal (plist-get (cdr entry) :raw-hash)
                            (org-llm-wiki-sha256-file candidate)))
              (or (org-llm-wiki-source-path-excluded-p relative)
                   (and (not (file-exists-p candidate))
                        (not (file-symlink-p candidate))))))
         (not ambiguous))))

(defun org-llm-wiki-reconcile--ledger-p (id page)
  "Return non-nil if a completed create ledger proves ownership of ID and PAGE."
  (let ((dir (org-llm-wiki--path "_meta/org-llm-wiki/runs")) found)
    (when (file-directory-p dir)
      (dolist (name (directory-files dir nil "\\`[0-9a-f]\\{64\\}\\'"))
        (let ((entry (condition-case nil
                         (org-llm-wiki--read (format "_meta/org-llm-wiki/runs/%s/manifest.sexp" name))
                       (error nil))))
          (when (and (equal (plist-get entry :id) id)
                     (equal (plist-get entry :path) (plist-get page :path))
                     (equal (plist-get entry :hash) (plist-get page :hash))
                     (equal (or (plist-get entry :sources) (list (plist-get (plist-get entry :unit) :unit-id)))
                            (or (plist-get page :ledger-sources) (plist-get page :sources))))
            (setq found t)))))
    found))

(defun org-llm-wiki-reconcile--all-removed-p (state sources scan)
  "Return whether every entry in SOURCES is provably removed in SCAN."
  (and sources
       (cl-every (lambda (unit)
                   (let ((old (cdr (assoc unit (plist-get state :units)))))
                     (and old (org-llm-wiki-reconcile--deleted-p unit old scan))))
                 sources)))

(defun org-llm-wiki-reconcile--archive-applicable-p (manifest state scan sources)
  "Validate the removal decision in MANIFEST against STATE and SCAN."
  (and (equal (plist-get manifest :policy) (plist-get scan :policy))
       (if-let* ((detached (plist-get manifest :detached)))
           (let* ((uid (plist-get detached :unit-id))
                  (old (cdr (assoc uid (plist-get state :units))))
                  (now (gethash uid (plist-get scan :units))))
             (and (member uid sources) old now
                  (or (null (remove uid sources))
                      (org-llm-wiki-reconcile--all-removed-p state (remove uid sources) scan))
                  (eq (plist-get now :status) 'ok)
                  (equal detached (org-llm-wiki--unit-metadata now))
                  (not (equal (plist-get old :effective-hash)
                              (plist-get detached :effective-hash)))))
         (org-llm-wiki-reconcile--all-removed-p state sources scan))))

(defun org-llm-wiki-reconcile--fresh (manifest state sources)
  "Recheck MANIFEST against a fresh scan before proceeding with SOURCES."
  (unless (org-llm-wiki-reconcile--archive-applicable-p
           manifest state (org-llm-wiki-reconcile--scan state) sources)
    (error "Archive source decision is no longer current")))

(cl-defun org-llm-wiki-reconcile--finish (manifest)
  "Complete archive MANIFEST, checking every recovery checkpoint."
  (let* ((state (org-llm-wiki--state))
         (id (plist-get manifest :id))
         (sources (or (plist-get manifest :sources)
                      (list (plist-get manifest :unit))))
         (rel (plist-get manifest :path)) (hash (plist-get manifest :hash))
          (approved (plist-get manifest :approved-hash))
          (live (or approved hash))
         (archive-rel (plist-get manifest :archive))
         (token (plist-get manifest :token))
         (page (cdr (assoc id (plist-get state :pages))))
         (target (org-llm-wiki--path rel))
         (archive (org-llm-wiki--path archive-rel)))
    (unless (and (memq (plist-get manifest :version) '(1 2))
                 (or (not approved)
                      (and (stringp approved) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" approved)))
                  (equal archive-rel (format "_archive/reconciled/%s/page.org" token))
                 (stringp hash) (string-match-p "\\`[0-9a-f]\\{64\\}\\'" hash)
                 (equal (plist-get manifest :root-id) (plist-get state :root-id)))
      (error "Invalid archive transaction"))
    ;; If the state checkpoint already committed, only verify archive and target.
    (if (not page)
        (unless (and (file-regular-p archive) (not (file-exists-p target))
                     (equal live (org-llm-wiki-sha256-file archive)))
          (error "Committed archive no longer matches"))
      (unless (and (equal rel (plist-get page :path))
                   (equal hash (plist-get page :hash))
                   (equal sources (plist-get page :sources))
                   (or approved (not (or (plist-get page :manual) (plist-get page :manual-edited))))
                    (= 1 (cl-count rel (plist-get state :pages) :test #'equal
                                   :key (lambda (entry) (plist-get (cdr entry) :path))))
                   (org-llm-wiki-reconcile--ledger-p id page))
        (error "Page ownership or baseline changed"))
      (let ((scan (org-llm-wiki-reconcile--scan state)))
        (unless (org-llm-wiki-reconcile--archive-applicable-p manifest state scan sources)
          (org-llm-wiki--restore-page target live nil nil archive nil)
          (when (and (file-regular-p archive) (file-equal-p target archive))
            (delete-file archive))
          (cl-return-from org-llm-wiki-reconcile--finish 'retired)))
      (when (or (get-file-buffer target) (file-locked-p target))
        (error "Page has a buffer or file lock"))
      (cond
       ((file-exists-p target)
        (unless (and (file-regular-p target) (equal live (org-llm-wiki-sha256-file target)))
          (error "Page has been modified"))
        (if (file-exists-p archive)
            (unless (equal (file-attribute-file-identifier (file-attributes target))
                           (file-attribute-file-identifier (file-attributes archive)))
              (error "Archive identity mismatch"))
          (make-directory (file-name-directory archive) t)
          (setq archive (org-llm-wiki--path archive-rel))
          (add-name-to-file target archive nil))
        (org-llm-wiki-reconcile--fresh manifest state sources)
        (unless (and (equal live (org-llm-wiki-sha256-file target))
                     (equal live (org-llm-wiki-sha256-file archive))
                     (not (get-file-buffer target)) (not (file-locked-p target)))
          (error "Page changed during archiving"))
        (delete-file target))
       ((not (and (file-regular-p archive) (equal live (org-llm-wiki-sha256-file archive))))
        (error "Missing target and archive")))
      (org-llm-wiki-reconcile--fresh manifest state sources)
      (org-llm-wiki--save (format "_meta/org-llm-wiki/runs/%s/reconcile.sexp" token) manifest)
      (setq state (plist-put state :pages (assoc-delete-all id (plist-get state :pages))))
      (when-let* ((detached (plist-get manifest :detached))
                  (uid (plist-get detached :unit-id)))
        (unless (cl-some (lambda (entry)
                           (and (not (plist-get (cdr entry) :withdrawn))
                                (member uid (plist-get (cdr entry) :sources))))
                         (plist-get state :pages))
          (setf (plist-get state :units)
                (cons (cons uid detached) (assoc-delete-all uid (plist-get state :units))))))
      (org-llm-wiki--persist-state state))))

(defun org-llm-wiki-reconcile--recover ()
  "Resume all staged archive manifests; leave evidence in place on failure."
  (let ((dir (org-llm-wiki--path org-llm-wiki-reconcile--transactions)))
    (make-directory dir t)
    (dolist (file (directory-files dir nil "\\`[^.]"))
      (unless (string-match-p "\\`[0-9a-f]\\{64\\}\\.sexp\\'" file)
        (error "Unknown reconciliation transaction"))
      (let* ((relative (concat org-llm-wiki-reconcile--transactions "/" file))
             (manifest (org-llm-wiki--read relative)))
        (unless (equal file (concat (plist-get manifest :token) ".sexp"))
          (error "Reconciliation transaction identity mismatch"))
        (org-llm-wiki-reconcile--finish manifest)
        (delete-file (org-llm-wiki--path relative))))))

(defun org-llm-wiki-reconcile--ready-p (id page)
  "Return non-nil if ID and PAGE can be archived without a conflict."
  (condition-case nil
      (let ((target (org-llm-wiki--path (plist-get page :path))))
        (and (org-llm-wiki-reconcile--ledger-p id page)
             (not (or (plist-get page :manual) (plist-get page :manual-edited)))
             (not (get-file-buffer target)) (not (file-locked-p target))
             (file-regular-p target)
             (equal (plist-get page :hash) (org-llm-wiki-sha256-file target))))
    (error nil)))

(defun org-llm-wiki-reconcile--stage (id page sources state &optional detached approved-hash)
  "Persist an archive transaction for ID, PAGE and SOURCES from STATE.
DETACHED is the current unit metadata for explicit detachment.
APPROVED-HASH is the saved version explicitly reviewed for archiving."
  (let* ((token (secure-hash 'sha256 (format "%s:%s:%s" id (float-time) (random))))
         (manifest (list :version 2 :token token :id id :sources sources :detached detached
                          :approved-hash approved-hash
                         :path (plist-get page :path) :hash (plist-get page :hash)
                         :archive (format "_archive/reconciled/%s/page.org" token)
                         :root-id (plist-get state :root-id) :policy (org-llm-wiki-source-policy-hash)))
         (path (format "%s/%s.sexp" org-llm-wiki-reconcile--transactions token)))
    (org-llm-wiki--write (org-llm-wiki--path path) (concat (prin1-to-string manifest) "\n") t)
    (prog1 (org-llm-wiki-reconcile--finish manifest)
      (delete-file (org-llm-wiki--path path)))))

(defun org-llm-wiki-reconcile-archive-review (state id)
  "Return metadata for an orphan archive review of ID in STATE, or nil."
  (let* ((page (cdr (assoc id (plist-get state :pages))))
         (path (plist-get page :path))
         (sources (plist-get page :sources)))
    (when (and page sources (not (plist-get page :evidence))
               (org-llm-wiki-reconcile--ledger-p id page)
               (= 1 (cl-count path (plist-get state :pages) :test #'equal
                              :key (lambda (entry) (plist-get (cdr entry) :path)))))
      (let* ((scan (org-llm-wiki-reconcile--scan state))
             (target (org-llm-wiki--path path)))
        (when (and (file-regular-p target)
                   (org-llm-wiki-reconcile--all-removed-p state sources scan))
          (list :page-id id :path path :reason 'archive-conflict
                :base-hash (plist-get page :hash)
                :current-hash (org-llm-wiki-sha256-file target)
                :source-fingerprint
                (org-llm-wiki-sha256-string
                 (prin1-to-string
                  (list (plist-get scan :root-id) (plist-get scan :policy)
                        (mapcar (lambda (uid) (assoc uid (plist-get state :units))) sources))))))))))

(defun org-llm-wiki-reconcile-approve-archive (record)
  "Revalidate and archive the saved orphan version in reviewed RECORD."
  (org-llm-wiki-reconcile--recover)
  (let* ((state (org-llm-wiki--state))
         (id (plist-get record :page-id))
         (page (cdr (assoc id (plist-get state :pages))))
         (fresh (org-llm-wiki-reconcile-archive-review state id)))
    (unless (and fresh
                 (cl-loop for (key value) on fresh by #'cddr
                          always (equal value (plist-get record key))))
      (user-error "The saved page or its source status changed; refresh the archive review"))
    (let ((target (org-llm-wiki--path (plist-get page :path))))
      (when (or (find-buffer-visiting target) (file-locked-p target))
        (user-error "Close the page and resolve file locks before archiving")))
    (when (eq 'retired (org-llm-wiki-reconcile--stage
                        id page (plist-get page :sources) state nil
                        (plist-get record :current-hash)))
      (user-error "Sources changed before archiving"))))

(defun org-llm-wiki-reconcile--record-move (id page updated state scan translate)
  "Record new source ownership for unchanged PAGE after a proven move."
  (let* ((path (plist-get page :path))
         (hash (plist-get page :hash))
         (sources (plist-get updated :sources))
         (pins (mapcar (lambda (uid)
                         (cons (funcall translate uid)
                               (or (cdr (assoc uid (plist-get page :source-hashes)))
                                   (plist-get (cdr (assoc uid (plist-get state :units)))
                                              :effective-hash))))
                       (plist-get page :sources))))
    (when (and (not (or (plist-get page :evidence) (plist-get page :manual)))
               (= 1 (cl-count path (plist-get state :pages) :test #'equal
                              :key (lambda (entry) (plist-get (cdr entry) :path))))
               (= (length sources) (length (delete-dups (copy-sequence sources))))
               (cl-every (lambda (pin)
                           (let ((now (gethash (car pin) (plist-get scan :units))))
                             (and (cdr pin) (eq (plist-get now :status) 'ok)
                                  (equal (cdr pin) (plist-get now :effective-hash)))))
                         pins)
               (condition-case nil
                   (and (stringp hash)
                        (equal hash (org-llm-wiki-sha256-file (org-llm-wiki--path path))))
                 (error nil)))
      (let* ((ledger (list :version 1 :id id :path path :hash hash
                           :sources sources :source-hashes pins
                           :manual-edited (plist-get page :manual-edited)
                           :root (plist-get scan :root) :root-id (plist-get scan :root-id)
                           :policy (plist-get scan :policy)))
             (key (org-llm-wiki-sha256-string (prin1-to-string ledger))))
        (org-llm-wiki--save (format "_meta/org-llm-wiki/runs/%s/manifest.sexp" key) ledger)))))

(defun org-llm-wiki-reconcile--migrate (state scan &optional scope)
  "Checkpoint uniquely matched moves from SCAN, limiting to SCOPE if non-nil."
  (when (equal (plist-get state :policy) (plist-get scan :policy))
    (let* ((units (plist-get state :units))
           (current (plist-get scan :units))
           (diff (org-llm-wiki-source-plan-diff units current))
           (root (plist-get scan :root))
           (mapping (make-hash-table :test 'equal)))
      (dolist (move (plist-get diff :moved))
        (let* ((old-id (plist-get move :old-unit-id))
               (old (cdr (assoc old-id units)))
               (new (plist-get move :unit))
               (old-path (plist-get old :relpath))
               (org-id (plist-get old :org-id))
               (identity (if org-id :org-id :effective-hash)))
          (when (and (or (null scope) (equal scope old-path) (equal scope (plist-get new :relpath)))
                     (eq (plist-get new :status) 'ok)
                     (equal org-id (plist-get new :org-id))
                     (= 1 (cl-count (plist-get old identity) units :test #'equal
                                    :key (lambda (entry) (plist-get (cdr entry) identity))))
                     (or (equal old-path (plist-get new :relpath))
                         (let ((path (expand-file-name old-path root)))
                           (and (file-in-directory-p path root)
                                (not (file-exists-p path)) (not (file-symlink-p path))))))
            (puthash old-id new mapping))))
      (unless (zerop (hash-table-count mapping))
        (let ((fresh (org-llm-wiki-reconcile--scan state)))
          (unless (and (equal (plist-get scan :files) (plist-get fresh :files))
                       (equal (plist-get scan :policy) (plist-get fresh :policy))
                       (= (hash-table-count current) (hash-table-count (plist-get fresh :units)))
                       (cl-loop for id being the hash-keys of current using (hash-values unit)
                                always (equal (org-llm-wiki--unit-metadata unit)
                                              (org-llm-wiki--unit-metadata
                                               (gethash id (plist-get fresh :units))))))
            (error "Source snapshot changed during move reconciliation")))
        (dolist (entry (plist-get state :pages))
          (let* ((page (cdr entry))
                 (translate (lambda (uid)
                              (or (plist-get (gethash uid mapping) :unit-id) uid)))
                 (sources (mapcar translate (plist-get page :sources))))
            (unless (or (plist-get page :withdrawn) (equal sources (plist-get page :sources)))
              (let ((updated (copy-sequence page)))
                (setf (plist-get updated :sources) sources
                      (plist-get updated :source-hashes)
                      (mapcar (lambda (pair) (cons (funcall translate (car pair)) (cdr pair)))
                              (plist-get page :source-hashes)))
                ;; Preserve the original creation ledger and page bytes.  Its
                ;; source list proves ownership of this exact historical body.
                (when (org-llm-wiki-reconcile--ledger-p (car entry) page)
                   (org-llm-wiki-reconcile--record-move (car entry) page updated state scan translate)
                  (setf (plist-get updated :ledger-sources)
                        (or (plist-get page :ledger-sources) (plist-get page :sources))))
                (setcdr entry updated)))))
        (setf (plist-get state :units)
              (mapcar (lambda (pair)
                        (if-let* ((new (gethash (car pair) mapping)))
                            (let ((metadata (org-llm-wiki--unit-metadata new)))
                              ;; A moved-and-edited unit remains dirty.
                              (setf (plist-get metadata :effective-hash)
                                    (plist-get (cdr pair) :effective-hash))
                              (cons (plist-get new :unit-id) metadata))
                          pair)) units))
        (org-llm-wiki--persist-state state))))
  state)

(defun org-llm-wiki-reconcile--run (&optional scope)
  "Perform conservative reconciliation under the lock, limited to SCOPE."
  (let ((state (org-llm-wiki--state)) (archived 0) (pending nil))
    (org-llm-wiki--suppress state)
    (setq state (org-llm-wiki--state))
    (org-llm-wiki-reconcile--recover)
    (setq state (org-llm-wiki--state))
    (let ((scan (org-llm-wiki-reconcile--scan state)))
      (setq state (org-llm-wiki-reconcile--migrate state scan scope))
      (dolist (entry (copy-sequence (plist-get state :pages)))
        (let* ((id (car entry)) (page (cdr entry)) (sources (plist-get page :sources))
               (affected (cl-some (lambda (unit)
                                    (let ((old (cdr (assoc unit (plist-get state :units))))
                                          (now (gethash unit (plist-get scan :units))))
                                      (and (or (null scope) (equal scope (plist-get old :relpath))
                                                (equal scope (plist-get now :relpath)))
                                            (or (null old) (null now) (not (eq (plist-get now :status) 'ok))
                                          (not (equal (or (cdr (assoc unit (plist-get page :source-hashes)))
                                                          (plist-get old :effective-hash))
                                                      (plist-get now :effective-hash)))))))
                                  sources)))
          (when (and affected (not (plist-get page :withdrawn)))
             (cond
              ((plist-get page :evidence)
               ;; Do not send the historical question or answer for rebuilding.
               (setcdr (assoc id (plist-get state :pages)) (plist-put page :withdrawn t))
               (org-llm-wiki--persist-state state))
              ((and (org-llm-wiki-reconcile--all-removed-p state sources scan)
                      (= 1 (cl-count (plist-get page :path) (plist-get state :pages)
                                    :key (lambda (p) (plist-get (cdr p) :path)) :test #'equal))
                     (org-llm-wiki-reconcile--ready-p id page))
                (progn (org-llm-wiki-reconcile--stage id page sources state)
                       (cl-incf archived)
                       (setq state (org-llm-wiki--state))))
              (t (push id pending))))))
      ;; Do not retire source baselines: later reconciliation and recovery need them.
      (list :archived archived :pending (nreverse pending) :suppressed t))))

(defun org-llm-wiki-reconcile-retire-deletions (&optional scope)
  "Reconcile confirmed deletions under the existing core lock.
Clear suppression only after all remaining processed units validate."
  (let* ((result (org-llm-wiki-reconcile--run scope))
         (state (org-llm-wiki--state))
         (scan (org-llm-wiki-reconcile--scan state))
         (referenced (cl-mapcan (lambda (entry)
                                  (unless (plist-get (cdr entry) :withdrawn)
                                     (copy-sequence (plist-get (cdr entry) :sources))))
                                (plist-get state :pages)))
         (units (cl-remove-if
                 (lambda (entry)
                   (when (and (or (null scope) (equal scope (plist-get (cdr entry) :relpath)))
                               (not (member (car entry) referenced)))
                     (let ((now (gethash (car entry) (plist-get scan :units))))
                       (if now
                           (not (equal (plist-get now :effective-hash)
                                       (plist-get (cdr entry) :effective-hash)))
                         (org-llm-wiki-reconcile--deleted-p
                          (car entry) (cdr entry) scan)))))
                 (plist-get state :units))))
    (setf (plist-get state :units) units)
    (unless (plist-get result :pending)
      (let ((next (copy-sequence state)))
        (setf (plist-get next :policy) (plist-get scan :policy)
              (plist-get next :files) (org-llm-wiki--files-metadata (plist-get scan :files)))
        (when (condition-case nil (org-llm-wiki--checked-scan next) (error nil))
          (setf (plist-get next :suppressed) nil)
          (setq state next))))
    (org-llm-wiki--persist-state state)
    (plist-put result :suppressed (plist-get state :suppressed))))

(defun org-llm-wiki-reconcile-deletions ()
  "Archive safe orphan pages; retain global suppression.
Return (:archived COUNT :pending PAGE-IDS :suppressed t).  Errors signal
when the scan, suppression, or transaction recovery cannot be trusted."
  (interactive)
  (let ((result (org-llm-wiki-call-with-lock org-llm-wiki-directory
                                              #'org-llm-wiki-reconcile--run)))
    (when (called-interactively-p 'interactive)
      (message "Wiki reconciliation: %d archived, %d pending; visibility suppressed"
               (plist-get result :archived) (length (plist-get result :pending))))
    result))

(provide 'org-llm-wiki-reconcile)
;;; org-llm-wiki-reconcile.el ends here
