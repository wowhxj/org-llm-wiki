;;; org-llm-wiki-search.el --- Local wiki search primitives -*- lexical-binding: t; -*-

;;; Commentary:
;; The caller supplies already filtered, visible pages and controls when content
;; is sent to the embedding service.  The database is a disposable cache.

;;; Code:
(require 'cl-lib)
(require 'json)
(require 'org)
(require 'org-element)
(require 'sqlite)
(require 'url)
(require 'auth-source)
(require 'subr-x)
(require 'org-llm-wiki-gptel)

(defgroup org-llm-wiki-search nil "Wiki search." :group 'org)
(defcustom org-llm-wiki-embedding-backend
  '(:kind openai-compat :url "http://127.0.0.1:3425/v1/embeddings"
    :model "text-embedding-3-large" :key magpie)
  "Embedding backend.  :key may be a string, function, or the symbol magpie."
  :type 'plist)
(defcustom org-llm-wiki-search-top-k 10 "Maximum number of pages returned." :type 'integer)
(defconst org-llm-wiki-search--chunk-version "2")

(defun org-llm-wiki-search-open (root)
  "Open the derived search database below wiki ROOT."
  (unless (sqlite-available-p) (error "Emacs SQLite support is required"))
  (let* ((parent (expand-file-name "_meta" root))
         (dir (expand-file-name "org-llm-wiki" parent))
         (file (expand-file-name "search.sqlite" dir))
         (_ (when (cl-some #'file-symlink-p
                           (list parent dir file (concat file "-wal")
                                 (concat file "-shm") (concat file "-journal")))
              (error "Symlink in Wiki search database path")))
         (_ (make-directory dir t))
         (db (sqlite-open file)))
    (sqlite-execute db "PRAGMA foreign_keys=ON")
    (dolist (sql '("CREATE TABLE IF NOT EXISTS documents (id TEXT PRIMARY KEY, path TEXT NOT NULL, title TEXT NOT NULL, type TEXT, tags TEXT NOT NULL, hash TEXT NOT NULL)"
                   "CREATE TABLE IF NOT EXISTS chunks (id TEXT PRIMARY KEY, page_id TEXT NOT NULL REFERENCES documents(id) ON DELETE CASCADE, heading TEXT, line INTEGER, text TEXT, hash TEXT, embedding BLOB, embedding_key TEXT)"
                   "CREATE VIRTUAL TABLE IF NOT EXISTS chunks_fts USING fts5(id UNINDEXED, text)"
                   "CREATE TABLE IF NOT EXISTS links (source_id TEXT NOT NULL REFERENCES documents(id) ON DELETE CASCADE, target TEXT NOT NULL, heading TEXT, line INTEGER, link_text TEXT, snippet TEXT)"
                   "CREATE INDEX IF NOT EXISTS links_target ON links(target)"
                    "CREATE TABLE IF NOT EXISTS heading_ids (id TEXT NOT NULL, page_id TEXT NOT NULL REFERENCES documents(id) ON DELETE CASCADE, line INTEGER NOT NULL)"
                    "CREATE INDEX IF NOT EXISTS heading_ids_id ON heading_ids(id)"))
      (sqlite-execute db sql))
    db))

(defun org-llm-wiki-search-close (db)
  "Close DB."
  (sqlite-close db))

(defun org-llm-wiki-search--tokens (text)
  "Normalize TEXT into English words and overlapping CJK bigrams."
  (let ((normalized (downcase (or text ""))) (start 0) tokens)
    (while (string-match "[[:alnum:]]+" normalized start)
      (let ((word (match-string 0 normalized)))
        (setq start (match-end 0))
        (dolist (run (split-string
                      (replace-regexp-in-string "[\u3400-\u9fff]+" " |\\&| " word) " " t))
          (if (string-prefix-p "|" run)
              (let ((han (substring run 1 -1)))
                (dotimes (i (max 1 (1- (length han))))
                  (push (substring han i (min (length han) (+ i 2))) tokens)))
            (push run tokens)))))
    (nreverse tokens)))

(defun org-llm-wiki-search--fts-text (text)
  (mapconcat #'identity (org-llm-wiki-search--tokens text) " "))

(defun org-llm-wiki-search--chunks (page)
  "Split PAGE's filtered Org body into heading-scoped chunks."
  (with-temp-buffer
    (insert (or (plist-get page :body) ""))
    (let ((tree (org-element-parse-buffer)) chunks)
      (cl-labels ((add (beg end heading line)
                    (let ((text (string-trim (buffer-substring-no-properties beg end))))
                      (unless (string-empty-p text)
                        ;; Split at paragraphs, retaining precise source line positions.
                        (let ((pos beg) (limit end))
                          (while (< pos limit)
                            (let ((stop (min limit (+ pos 900))))
                              (when (< stop limit)
                                (save-excursion
                                  (goto-char stop)
                                  (when (re-search-backward "\n[ \t]*\n\\|\n" (min stop (+ pos 400)) t)
                                    (setq stop (match-end 0)))))
                              (let ((part (string-trim (buffer-substring-no-properties pos stop))))
                                (unless (string-empty-p part)
                                  (push (list :heading heading :line (if (= pos beg) line (line-number-at-pos pos)) :text part) chunks)))
                              (setq pos stop))))))))
        (let ((first (org-element-map tree 'headline (lambda (h) (org-element-property :begin h)) nil t)))
          (add (point-min) (or first (point-max)) "" 1))
        (org-element-map tree 'headline
          (lambda (h)
            (let* ((beg (org-element-property :begin h))
                   (section (car (org-element-contents h)))
                   (end (if (eq (org-element-type section) 'section)
                            (org-element-property :end section)
                          (save-excursion (goto-char beg) (line-end-position))))
                   (path (let ((node h) parts)
                           (while node
                             (push (org-element-property :raw-value node) parts)
                             (setq node (org-element-lineage node '(headline))))
                           (mapconcat #'identity parts " / "))))
              (add beg end path (line-number-at-pos beg))))))
      (nreverse chunks))))

(defun org-llm-wiki-search--links (page)
  "Extract id and file links from the visible body of PAGE."
  (with-temp-buffer
    (insert (or (plist-get page :body) ""))
    (let (links)
      (org-element-map (org-element-parse-buffer) 'link
        (lambda (link)
          (let ((type (org-element-property :type link)))
            (when (member type '("id" "file"))
              (let* ((pos (org-element-property :begin link))
                     (head (org-element-lineage link '(headline) t))
                     (target (org-element-property :path link))
                     (desc (buffer-substring-no-properties pos (org-element-property :end link)))
                     (snippet (save-excursion (goto-char pos) (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))
                (setq target
                      (if (equal type "id") (concat "id:" target)
                        (concat "file:" (file-relative-name
                                         (expand-file-name target (file-name-directory (concat "/" (plist-get page :path))))
                                         "/"))))
                  (push (list target (if head (org-element-property :raw-value head) "")
                            (line-number-at-pos pos) desc snippet) links))))))
      (nreverse links))))

(defun org-llm-wiki-search--heading-ids (body)
  "Return heading IDs and line numbers in filtered Org BODY."
  (with-temp-buffer
    (insert body)
    (org-element-map (org-element-parse-buffer) 'node-property
      (lambda (property)
        (when (equal (org-element-property :key property) "ID")
          (when-let* ((heading (org-element-lineage property '(headline))))
            (list (org-element-property :value property)
                  (line-number-at-pos (org-element-property :begin heading)))))))))

(defun org-llm-wiki-search-clear (db)
  "Clear all derived search rows from DB in a single transaction."
  (sqlite-execute db "BEGIN")
  (condition-case err
      (progn
        (sqlite-execute db "DELETE FROM chunks_fts")
        (sqlite-execute db "DELETE FROM documents")
        (sqlite-execute db "COMMIT"))
    (error (sqlite-execute db "ROLLBACK") (signal (car err) (cdr err)))))

(defun org-llm-wiki-search-remove-page (db id)
  "Remove page ID and its outgoing links and vectors from DB."
  (sqlite-execute db "DELETE FROM chunks_fts WHERE id IN (SELECT id FROM chunks WHERE page_id=?)" (list id))
  (sqlite-execute db "DELETE FROM documents WHERE id=?" (list id)))

(defun org-llm-wiki-search-index-page (db page)
  "Index PAGE plist in DB without sending its contents over the network.
PAGE has :id, wiki-relative :path, :title, :type, :tags, :body and :hash."
  (let* ((id (plist-get page :id)) (path (plist-get page :path))
         (title (plist-get page :title)) (body (or (plist-get page :body) ""))
         (hash (or (plist-get page :hash) (secure-hash 'sha256 body)))
         (chunks (or (org-llm-wiki-search--chunks page)
                     (list '(:heading "" :line 1 :text ""))))
         (links (org-llm-wiki-search--links page))
         (old (sqlite-select db "SELECT hash,embedding,embedding_key FROM chunks WHERE page_id=? AND embedding IS NOT NULL" (list id))))
    (unless (and (stringp id) (stringp path) (not (file-name-absolute-p path))
                 (not (member ".." (split-string path "/"))) (stringp title))
      (error "Invalid page id, wiki-relative path, or title"))
    (sqlite-execute db "BEGIN")
    (condition-case err
        (progn
          (org-llm-wiki-search-remove-page db id)
          (sqlite-execute db "INSERT INTO documents VALUES (?,?,?,?,?,?)"
                          (list id path title (format "%s" (or (plist-get page :type) ""))
                                (json-serialize (vconcat (plist-get page :tags))) hash))
          (cl-loop for chunk in chunks for n from 0 do
                   (let* ((text (plist-get chunk :text))
                          (prefix (format "[%s] %s | %s | %s\n%s" (or (plist-get page :type) "") title
                                          (plist-get chunk :heading) (mapconcat #'identity (plist-get page :tags) ", ") text))
                          (sha (secure-hash 'sha256 prefix))
                          (cid (secure-hash 'sha256 (format "%s:%s:%s" id n sha)))
                          (saved (cl-find sha old :key #'car :test #'equal)))
                     (sqlite-execute db "INSERT INTO chunks VALUES (?,?,?,?,?,?,CAST(? AS BLOB),?)"
                                     (list cid id (plist-get chunk :heading) (plist-get chunk :line) prefix sha (nth 1 saved) (nth 2 saved)))
                     (sqlite-execute db "INSERT INTO chunks_fts (id,text) VALUES (?,?)" (list cid (org-llm-wiki-search--fts-text prefix)))))
          (dolist (link links)
            (sqlite-execute db "INSERT INTO links VALUES (?,?,?,?,?,?)" (cons id link)))
          (dolist (heading (org-llm-wiki-search--heading-ids body))
             (sqlite-execute db "INSERT INTO heading_ids VALUES (?,?,?)"
                             (list (car heading) id (cadr heading))))
           (sqlite-execute db "COMMIT"))
      (error (sqlite-execute db "ROLLBACK") (signal (car err) (cdr err))))))

(defun org-llm-wiki-search-pages (db)
  "List indexed pages in DB as plists with :id, :path, :title and :hash."
  (mapcar (lambda (row)
            (cl-destructuring-bind (id path title hash) row
              (list :id id :path path :title title :hash hash)))
          (sqlite-select db "SELECT id,path,title,hash FROM documents ORDER BY title COLLATE NOCASE,path")))

(defun org-llm-wiki-search-backlinks (db target)
  "Return incoming links to TARGET page ID or wiki-relative path in DB."
  (mapcar (lambda (row) (cl-destructuring-bind (id path title heading line text snippet hash) row
                          (list :id id :path path :title title :heading heading :line line
                                :link-text text :snippet snippet :hash hash)))
          (sqlite-select
           db (concat "WITH target_page AS (SELECT id,path FROM documents WHERE id=? OR path=?) "
                      "SELECT d.id,d.path,d.title,l.heading,l.line,l.link_text,l.snippet,d.hash "
                      "FROM links l JOIN documents d ON d.id=l.source_id WHERE l.target=? "
                      "OR l.target IN (SELECT id FROM target_page UNION SELECT path FROM target_page "
                      "UNION SELECT 'file:' || path FROM target_page "
                      "UNION SELECT 'id:' || id FROM target_page p "
                      "WHERE NOT EXISTS (SELECT 1 FROM heading_ids h WHERE p.id=h.id) "
                      "UNION SELECT 'id:' || h.id FROM heading_ids h JOIN target_page p ON p.id=h.page_id "
                      "WHERE (SELECT COUNT(*) FROM heading_ids WHERE id=h.id)=1 "
                      "AND NOT EXISTS (SELECT 1 FROM documents WHERE id=h.id)) ORDER BY d.title,l.line")
           (list target target target))))

(defun org-llm-wiki-search-heading-locations (root id)
  "Read indexed heading ID locations under ROOT without creating a database."
  (let* ((parent (expand-file-name "_meta" root))
         (dir (expand-file-name "org-llm-wiki" parent))
         (file (expand-file-name "search.sqlite" dir)))
    (when (and (file-regular-p file)
               (not (cl-some #'file-symlink-p
                             (list parent dir file (concat file "-wal")
                                   (concat file "-shm") (concat file "-journal")))))
      (let ((db (sqlite-open file t t)))
        (unwind-protect
            (when (sqlite-select db "SELECT 1 FROM sqlite_master WHERE type='table' AND name='heading_ids'")
              (sqlite-select db (concat "SELECT p.id,p.path,p.hash,h.line FROM heading_ids h "
                                        "JOIN documents p ON p.id=h.page_id WHERE h.id=? "
                                        "UNION ALL SELECT id,path,hash,NULL FROM documents WHERE id=?")
                             (list id id)))
          (sqlite-close db))))))

(defun org-llm-wiki-search--embedding-key ()
  (secure-hash 'sha256 (prin1-to-string (list (plist-get org-llm-wiki-embedding-backend :kind)
                                              (plist-get org-llm-wiki-embedding-backend :url)
                                              (plist-get org-llm-wiki-embedding-backend :model)
                                              (plist-get org-llm-wiki-embedding-backend :dimensions)
                                              org-llm-wiki-search--chunk-version))))

(defun org-llm-wiki-search--key ()
  (let ((key (plist-get org-llm-wiki-embedding-backend :key)))
    (cond ((functionp key) (funcall key)) ((stringp key) key)
          ((eq key 'magpie)
           (or (getenv "MAGPIE_API_KEY")
               (let* ((url (url-generic-parse-url (plist-get org-llm-wiki-embedding-backend :url)))
                      (entry (car (auth-source-search :host (url-host url) :require '(:secret) :max 1)))
                      (secret (plist-get entry :secret)))
                 (if (functionp secret) (funcall secret) secret)))))))

(defun org-llm-wiki-search--normalize (vector)
  (let ((norm (sqrt (cl-loop for x across vector sum (* x x)))))
    (unless (> norm 0) (error "Zero embedding"))
    (vconcat (mapcar (lambda (x) (/ (float x) norm)) (append vector nil)))))

(defun org-llm-wiki-search--pack-vector (vector)
  "Encode normalized VECTOR as little-endian IEEE 754 Float32 bytes."
  (let ((bytes (make-string (* 4 (length vector)) 0)))
    (cl-loop for x across vector for offset from 0 by 4 do
             (pcase-let* ((`(,fraction . ,exponent) (frexp (abs x)))
                          (bits (if (or (= x 0) (< exponent -125))
                                    (round (ldexp fraction (+ exponent 149)))
                                  (+ (ash (+ exponent 125) 23)
                                     (round (ldexp fraction 24))))))
               (when (< x 0) (setq bits (logior bits #x80000000)))
               (dotimes (i 4)
                 (aset bytes (+ offset i) (logand (ash bits (* -8 i)) 255)))))
    bytes))

(defun org-llm-wiki-search--vector-similarity (vector bytes)
  "Score normalized VECTOR against little-endian Float32 BYTES."
  (when (= (* 4 (length vector)) (length bytes))
    (cl-loop for x across vector for offset from 0 by 4 sum
             (let ((bits 0))
               (dotimes (i 4)
                 (setq bits (logior bits (ash (aref bytes (+ offset i)) (* 8 i)))))
               (let* ((exponent (logand (ash bits -23) 255))
                      (mantissa (logand bits #x7fffff))
                      (value (if (= exponent 0)
                                 (ldexp (float mantissa) -149)
                               (ldexp (float (+ mantissa #x800000)) (- exponent 150)))))
                 (* x (if (= 0 (logand bits #x80000000)) value (- value))))))))

(defun org-llm-wiki-search--embed (text callback)
  "Asynchronously embed TEXT and call CALLBACK with vector or nil."
  (when (fboundp 'org-llm-wiki--background-callback)
    (setq callback (org-llm-wiki--background-callback callback)))
  (let (done timer buffer)
    (cl-labels ((finish (vector)
                  (unless done
                    (setq done t)
                    (when timer (cancel-timer timer))
                    (when (buffer-live-p buffer)
                      (when-let* ((process (get-buffer-process buffer)))
                        (ignore-errors (delete-process process)))
                      (ignore-errors (kill-buffer buffer)))
                    (funcall callback vector))))
      (condition-case nil
          (let* ((backend org-llm-wiki-embedding-backend)
                 (ollama (eq (plist-get backend :kind) 'ollama))
                 (key (org-llm-wiki-search--key))
                 (url-request-method "POST")
                 (url-request-extra-headers
                  (append '(("Content-Type" . "application/json"))
                          (when key (list (cons "Authorization" (concat "Bearer " key))))))
                 (payload (append (list :model (plist-get backend :model) :input text)
                                  (when (plist-get backend :dimensions)
                                    (list :dimensions (plist-get backend :dimensions)))))
                 (url-request-data (encode-coding-string (json-serialize payload) 'utf-8))
                 (timeout org-llm-wiki-request-timeout))
            (unless (and (numberp timeout) (> timeout 0))
              (error "Invalid request timeout"))
            (setq timer (run-at-time timeout nil
                                     (lambda () (finish nil))))
            (setq buffer
                  (url-retrieve
                   (plist-get backend :url)
                   (lambda (status)
                     (unless done
                       (let ((response-buffer (current-buffer)) vector)
                         (condition-case nil
                             (unless (or (plist-get status :error)
                                         (not (and (boundp 'url-http-response-status)
                                                   (<= 200 url-http-response-status 299))))
                               (goto-char (point-min))
                               (when (re-search-forward "\r?\n\r?\n" nil t)
                                 (let* ((json (json-parse-buffer :object-type 'plist :array-type 'array))
                                        (raw (if ollama (aref (plist-get json :embeddings) 0)
                                               (plist-get (aref (plist-get json :data) 0) :embedding))))
                                   (setq vector (org-llm-wiki-search--normalize raw)))))
                           (error nil))
                         (when (buffer-live-p response-buffer)
                           (ignore-errors (kill-buffer response-buffer)))
                         (finish vector)))) nil t t)))
        (error (finish nil))))))

(defun org-llm-wiki-search-embed-page (db id callback &optional guard expected-hash)
  "Asynchronously update missing vectors for page ID, then call CALLBACK.
CALLBACK receives `ok' or `failed'.  GUARD, when non-nil, checks visibility
and versions before every network request and before storing each response.
EXPECTED-HASH, when non-nil, pins requests to that indexed page version."
  (let ((rows (sqlite-select db "SELECT c.id,c.hash,c.text,d.hash FROM chunks c JOIN documents d ON d.id=c.page_id WHERE c.page_id=? AND (c.embedding IS NULL OR c.embedding_key IS NULL OR c.embedding_key<>?)" (list id (org-llm-wiki-search--embedding-key))))
        (key (org-llm-wiki-search--embedding-key)))
    (cl-labels ((next (remaining failed)
                  (if (null remaining) (funcall callback (if failed 'failed 'ok))
                    (let ((row (car remaining)))
                      (if (condition-case nil
                               (and (or (null expected-hash) (equal expected-hash (nth 3 row)))
                                    (or (null guard) (funcall guard))
                                    (equal key (org-llm-wiki-search--embedding-key))
                                    (sqlite-select db "SELECT 1 FROM documents WHERE id=? AND hash=?"
                                                   (list id (nth 3 row))))
                             (error nil))
                           (org-llm-wiki-search--embed
                            (nth 2 row)
                           (lambda (vector)
                             (if (condition-case nil
                                      (when (and (or (null guard) (funcall guard))
                                                 (equal key (org-llm-wiki-search--embedding-key)))
                                        (when vector
                                     (sqlite-execute db "UPDATE chunks SET embedding=CAST(? AS BLOB),embedding_key=? WHERE id=? AND hash=? AND EXISTS (SELECT 1 FROM documents d WHERE d.id=chunks.page_id AND d.hash=?)"
                                                     (list (org-llm-wiki-search--pack-vector vector) key (nth 0 row) (nth 1 row) (nth 3 row))))
                                        t)
                                    (error nil))
                                  (next (cdr remaining) (or failed (null vector)))
                                (funcall callback 'failed))))
                        (funcall callback 'failed))))))
      (next rows nil))))

(defun org-llm-wiki-search--rows (db filters &optional vector-key)
  (let ((type (plist-get filters :type)) (tags (plist-get filters :tags)))
    (cl-remove-if-not
     (lambda (row)
       (and (or (null type) (equal (format "%s" type) (nth 3 row)))
            (cl-every (lambda (tag) (member tag (json-parse-string (nth 4 row) :array-type 'list))) tags)))
     (sqlite-select db "SELECT d.id,d.path,d.title,d.type,d.tags,c.id,c.heading,c.line,c.text,CASE WHEN c.embedding_key=? THEN c.embedding END,d.hash FROM chunks c JOIN documents d ON d.id=c.page_id ORDER BY c.id" (list vector-key)))))

(defun org-llm-wiki-search--result (row score)
  (list :id (nth 0 row) :path (nth 1 row) :title (nth 2 row) :type (nth 3 row)
        :tags (json-parse-string (nth 4 row) :array-type 'list)
        :heading (nth 6 row) :line (nth 7 row) :snippet (nth 8 row)
        :hash (nth 10 row) :score score))

(defun org-llm-wiki-search--keyword (db query rows)
  (let* ((tokens (delete-dups (org-llm-wiki-search--tokens query)))
         (expr (mapconcat (lambda (s) (concat "\"" s "\"")) tokens " OR ")))
    (when tokens
      (let ((ranks (sqlite-select db "SELECT id FROM chunks_fts WHERE chunks_fts MATCH ? ORDER BY bm25(chunks_fts)" (list expr)))
            (by-id (make-hash-table :test 'equal)) result)
        (dolist (row rows) (puthash (nth 5 row) row by-id))
        (dolist (rank ranks) (when-let* ((row (gethash (car rank) by-id))) (push row result)))
        (nreverse result)))))

(defun org-llm-wiki-search--semantic (rows vector)
  (let (scored)
    (dolist (row rows)
      (when (nth 9 row)
        (when-let* ((score (org-llm-wiki-search--vector-similarity vector (nth 9 row))))
          (push (cons score row) scored))))
    (mapcar #'cdr (sort scored (lambda (a b) (> (car a) (car b)))))))

(defun org-llm-wiki-search--fuse (lists &optional additional-hits)
  "RRF fuse ranked chunk LISTS and aggregate by page.
When ADDITIONAL-HITS is non-nil, retain up to two more chunks per page."
  (let ((scores (make-hash-table :test 'equal)) (chunks (make-hash-table :test 'equal)) results)
    (dolist (rows lists)
      (cl-loop for row in rows for rank from 1 do
               (let* ((cid (nth 5 row)) (score (+ (gethash cid scores 0.0) (/ 1.0 (+ 60 rank)))))
                 (puthash cid score scores) (puthash cid row chunks))))
    (maphash (lambda (cid row) (push (cons (gethash cid scores) row) results)) chunks)
    (setq results (sort results (lambda (a b) (> (car a) (car b)))))
    (let ((pages (make-hash-table :test 'equal))
          (limit (max 0 org-llm-wiki-search-top-k)) output)
      (dolist (item results)
        (let* ((row (cdr item)) (id (car row)) (page (gethash id pages)))
          (cond
           (page
            (when (and additional-hits (< (length (plist-get page :additional-hits)) 2))
              (push (org-llm-wiki-search--result row (car item)) (plist-get page :additional-hits))))
           ((< (hash-table-count pages) limit)
            (let ((hit (org-llm-wiki-search--result row (car item))))
              (when additional-hits (setq hit (plist-put hit :additional-hits nil)))
              (puthash id hit pages)
              (push hit output))))))
      (when additional-hits
        (dolist (page output)
          (setf (plist-get page :additional-hits) (nreverse (plist-get page :additional-hits)))))
      (nreverse output))))

(defun org-llm-wiki-search-request (db query mode callback &optional filters)
  "Search DB for QUERY in MODE and call CALLBACK with (RESULTS STATUS).
MODE is keyword, semantic or hybrid; STATUS is `ok', `fts-only', or
`error' if the database closes before an asynchronous response.
FILTERS may have :type and :tags (all tags must match).  A non-nil
:additional-hits includes up to two more ranked chunks per page.  Keyword search
calls back synchronously; semantic modes may call back asynchronously."
  (unless (memq mode '(keyword semantic hybrid)) (error "Unknown search mode: %s" mode))
  (cl-labels ((finish (status &optional vector key)
                ;; Read after the network response to exclude pages removed
                ;; or reindexed while the request was in flight.
                (let* ((rows (org-llm-wiki-search--rows db filters key))
                       (semantic (and vector (org-llm-wiki-search--semantic rows vector)))
                       (keyword (unless (and semantic (eq mode 'semantic))
                                  (org-llm-wiki-search--keyword db query rows))))
                  (funcall callback (org-llm-wiki-search--fuse (list keyword semantic) (plist-get filters :additional-hits))
                           (if semantic 'ok status)))))
    (let ((key (org-llm-wiki-search--embedding-key)))
      (cond ((eq mode 'keyword) (finish 'ok))
            ((and (not (string-blank-p query))
                  (sqlite-select db "SELECT 1 FROM chunks WHERE embedding_key=? AND embedding IS NOT NULL LIMIT 1" (list key)))
             (org-llm-wiki-search--embed
              query (lambda (vector)
                      (condition-case nil
                          (if (and vector (equal key (org-llm-wiki-search--embedding-key)))
                              (finish 'fts-only vector key)
                            (finish 'fts-only))
                        (sqlite-error (funcall callback nil 'error))))))
            (t (finish 'fts-only))))))

(provide 'org-llm-wiki-search)
;;; org-llm-wiki-search.el ends here
