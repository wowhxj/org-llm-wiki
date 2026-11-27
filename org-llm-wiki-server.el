;;; org-llm-wiki-server.el --- Loopback wiki reader -*- lexical-binding: t; -*-

;;; Commentary:
;; A deliberately narrow HTTP service.  Published content is available only
;; while every page in the publication manifest is still current.

;;; Code:
(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url-util)
(require 'org-llm-wiki-html)
(require 'org-llm-wiki-search)

(declare-function org-llm-wiki-pages-current-p "org-llm-wiki" (root versions))

(defvar org-llm-wiki-server--process nil)
(defvar org-llm-wiki-server--root nil)
(defvar org-llm-wiki-server--db nil)
(defvar org-llm-wiki-server--token nil)
(defvar org-llm-wiki-server--port nil)
(defvar org-llm-wiki-server--clients nil)
(defconst org-llm-wiki-server--max-request 16384)
(defconst org-llm-wiki-server--max-file (* 8 1024 1024))

(defun org-llm-wiki-server--random-token ()
  "Generate a session token using the operating system CSPRNG."
  (unless (and (file-readable-p "/dev/urandom") (not (file-remote-p "/dev/urandom")))
    (error "Secure random source unavailable"))
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (unless (and (file-executable-p "/bin/dd")
                 (zerop (call-process "/bin/dd" nil (list t nil) nil
                                      "if=/dev/urandom" "bs=32" "count=1"))
                 (= (buffer-size) 32))
      (error "Secure random source failed"))
    (mapconcat (lambda (b) (format "%02x" b)) (string-to-list (buffer-string)) "")))

(defun org-llm-wiki-server--reply (client status type body)
  "Send CLIENT a bounded response with STATUS, TYPE and BODY."
  (when (process-live-p client)
    (let ((bytes (if (multibyte-string-p body) (encode-coding-string body 'utf-8 t) body)))
      (process-send-string client
                           (concat (format "HTTP/1.1 %s\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\nCache-Control: no-store\r\nX-Content-Type-Options: nosniff\r\nContent-Security-Policy: default-src 'self'; object-src 'none'; base-uri 'none'; frame-ancestors 'none'\r\nReferrer-Policy: no-referrer\r\n\r\n" status type (string-bytes bytes)) bytes))
      (delete-process client))))

(defun org-llm-wiki-server--reject (client &optional status)
  (org-llm-wiki-server--reply client (or status "400 Bad Request") "text/plain; charset=utf-8" "Request rejected"))

(defun org-llm-wiki-server--with-current (fn)
  "Run FN with the manifest while holding the core lock, or fail closed."
  (unless (and org-llm-wiki-server--root
               (fboundp 'org-llm-wiki-call-with-lock)
               (fboundp 'org-llm-wiki-pages-current-p))
    (error "Wiki visibility coordination unavailable"))
  (org-llm-wiki-call-with-lock
   org-llm-wiki-server--root
   (lambda ()
     (let* ((site (expand-file-name "_site/" org-llm-wiki-server--root))
            (manifest (org-llm-wiki-html--manifest site))
            (pages (plist-get manifest :pages)))
       (unless (and (equal (plist-get manifest :version) 1)
                    (plist-member manifest :pages) (plist-member manifest :pending)
                    (null (plist-get manifest :pending))
                    (listp pages) (listp (plist-get manifest :files))
                    (org-llm-wiki-pages-current-p org-llm-wiki-server--root pages))
         (error "Publication is stale or unavailable"))
       (funcall fn manifest)))))

(defun org-llm-wiki-server--static (client path)
  "Send published PATH to CLIENT only if its entire snapshot is current."
  (org-llm-wiki-server--with-current
   (lambda (manifest)
     (let* ((site (file-name-as-directory (file-truename (expand-file-name "_site/" org-llm-wiki-server--root))))
            (relative (if (equal path "/") "index.html" (substring path 1)))
            (file (expand-file-name relative site)))
       (unless (and (member relative (plist-get manifest :files))
                    (not (string-match-p "\\(?:\\`\\|/\\)\\.\\.?\\(?:/\\|\\'\\)" relative))
                    (not (string-match-p "[\\\\\0]" relative))
                    (file-regular-p file)
                    (file-in-directory-p (file-truename file) site)
                    (<= (file-attribute-size (file-attributes file)) org-llm-wiki-server--max-file))
         (error "Not a published file"))
       (let ((body (with-temp-buffer (set-buffer-multibyte nil)
                                    (insert-file-contents-literally file) (buffer-string)))
             (type (cond ((string-suffix-p ".html" file) "text/html; charset=utf-8")
                         ((string-suffix-p ".js" file) "application/javascript; charset=utf-8")
                         ((string-suffix-p ".css" file) "text/css; charset=utf-8")
                         (t "application/octet-stream"))))
         ;; The file is already a byte string; preserve the bytes.
         (org-llm-wiki-server--reply client "200 OK" type body))))))

(defun org-llm-wiki-server--search (client body)
  "Handle search BODY for CLIENT; callbacks validate again before sending."
  (let* ((json-object-type 'alist) (json-array-type 'list)
         (data (json-read-from-string (decode-coding-string body 'utf-8)))
         (query (alist-get 'query data)) (mode (alist-get 'mode data))
         (raw-filters (alist-get 'filters data))
         (type (alist-get 'type raw-filters)) (tags (alist-get 'tags raw-filters))
         (filters (list :type type :tags tags)))
    (unless (and (stringp query) (<= 1 (length query) 1000)
                 (member mode '("keyword" "semantic" "hybrid"))
                 (or (null type) (and (stringp type) (<= (length type) 100)))
                 (listp tags) (<= (length tags) 20)
                 (cl-every (lambda (tag) (and (stringp tag) (<= (length tag) 100))) tags))
      (error "Invalid search"))
    (org-llm-wiki-server--with-current (lambda (_manifest) t))
    (let ((root org-llm-wiki-server--root) (db org-llm-wiki-server--db))
      (org-llm-wiki-search-request
       db query (intern mode)
       (lambda (results status)
         (when (and (process-live-p client) (eq db org-llm-wiki-server--db)
                    (equal root org-llm-wiki-server--root))
           (condition-case nil
               (progn
                 (when (eq status 'error) (error "Search unavailable"))
                 (org-llm-wiki-server--with-current
                (lambda (manifest)
                  (let ((pages (plist-get manifest :pages)))
                    (unless (cl-every (lambda (r)
                                        (cl-find-if (lambda (p)
                                                      (and (equal (plist-get r :id) (plist-get p :id))
                                                           (equal (plist-get r :path) (plist-get p :path))
                                                           (equal (plist-get r :hash) (plist-get p :hash)))) pages)) results)
                      (error "Search index is stale"))
                    (org-llm-wiki-server--reply
                     client "200 OK" "application/json; charset=utf-8"
                     (json-encode `((status . ,(symbol-name status))
                                    (results . ,(vconcat (mapcar
                                                          (lambda (r) `((id . ,(plist-get r :id))
                                                                        (path . ,(plist-get r :path))
                                                                        (title . ,(plist-get r :title))
                                                                        (heading . ,(or (plist-get r :heading) ""))
                                                                        (line . ,(or (plist-get r :line) 1))
                                                                        (snippet . ,(or (plist-get r :snippet) "")))) results))))))))))
             (error (org-llm-wiki-server--reject client "503 Service Unavailable"))))) filters))))

(defun org-llm-wiki-server--handle (client request)
  "Parse and dispatch a complete REQUEST from CLIENT."
  (let* ((parts (split-string request "\r\n\r\n"))
         (head (car parts)) (body (mapconcat #'identity (cdr parts) "\r\n\r\n"))
         (lines (split-string head "\r\n"))
         (request-line (car lines)) headers)
    (unless (string-match "\\`\\(GET\\|POST\\) \\(/[^ ]*\\) HTTP/1\\.[01]\\'" request-line) (error "Invalid request line"))
    (let ((method (match-string 1 request-line)) (target (match-string 2 request-line)))
      (dolist (line (cdr lines))
        (unless (string-match "\\`\\([A-Za-z0-9-]+\\):[ \t]*\\([^\r\n]*\\)\\'" line) (error "Invalid header"))
        (let ((name (downcase (match-string 1 line))) (value (string-trim (match-string 2 line))))
          (when (assoc name headers) (error "Duplicate header"))
          (push (cons name value) headers)))
      (let ((host (format "127.0.0.1:%d" org-llm-wiki-server--port)))
        (unless (and (equal (cdr (assoc "host" headers)) host)
                     (or (null (assoc "origin" headers))
                         (equal (cdr (assoc "origin" headers)) (concat "http://" host)))
                     (not (assoc "transfer-encoding" headers))
                     (not (equal (cdr (assoc "sec-fetch-site" headers)) "cross-site")))
          (error "Invalid origin"))
        (cond
         ((and (equal method "GET") (equal target "/api/session"))
          (org-llm-wiki-server--with-current
           (lambda (_) (org-llm-wiki-server--reply client "200 OK" "application/json; charset=utf-8"
                                                  (json-encode `((token . ,org-llm-wiki-server--token)))))))
         ((and (equal method "POST") (equal target "/api/search")
               (equal (cdr (assoc "origin" headers)) (concat "http://" host))
               (equal (cdr (assoc "x-wiki-token" headers)) org-llm-wiki-server--token)
               (equal (cdr (assoc "content-type" headers)) "application/json"))
          (org-llm-wiki-server--search client body))
         ((and (equal method "GET") (equal target "/online-search.html"))
          (org-llm-wiki-server--with-current
           (lambda (_) (org-llm-wiki-server--reply client "200 OK" "text/html; charset=utf-8"
            "<!doctype html><html lang=\"zh\"><head><meta charset=\"utf-8\"><title>本地搜索</title></head><body><main><h1>本地搜索</h1><p>查询发送到本机服务；语义及混合搜索可能发送查询到 embedding 服务。</p><form id=\"form\"><label>查询 <input id=\"query\" required maxlength=\"1000\"></label><label>模式 <select id=\"mode\"><option value=\"keyword\">关键词</option><option value=\"semantic\">语义</option><option value=\"hybrid\">混合</option></select></label><label>类型 <select id=\"type\"><option value=\"\">全部</option></select></label><label>标签 <select id=\"tag\"><option value=\"\">全部</option></select></label><button>搜索</button></form><p id=\"status\" role=\"status\"></p><ul id=\"results\"></ul><p><a href=\"search.html\">离线搜索</a></p></main><script src=\"search-data.js\"></script><script src=\"online-search.js\"></script></body></html>"))))
         ((and (equal method "GET") (equal target "/online-search.js"))
          (org-llm-wiki-server--with-current
           (lambda (_) (org-llm-wiki-server--reply client "200 OK" "application/javascript; charset=utf-8"
            "'use strict';const f=document.getElementById('form'),s=document.getElementById('status'),r=document.getElementById('results');const q=document.getElementById('query'),ty=document.getElementById('type'),ta=document.getElementById('tag'),pages=window.WIKI_DATA||[];function options(el,values){for(const value of [...new Set(values.filter(Boolean))].sort()){const o=document.createElement('option');o.value=o.textContent=value;el.append(o)}}options(ty,pages.map(p=>p.type));options(ta,pages.flatMap(p=>p.tags));document.addEventListener('keydown',e=>{if(e.key==='/'&&!e.ctrlKey&&!e.metaKey&&!e.altKey&&!e.target.closest('input,textarea,select,[contenteditable]')){e.preventDefault();q.focus()}});let serial=0;f.addEventListener('submit',async e=>{e.preventDefault();const n=++serial;r.replaceChildren();s.textContent='搜索中…';try{const a=await fetch('api/session',{cache:'no-store'});if(!a.ok)throw Error();const {token}=await a.json();const b=await fetch('api/search',{method:'POST',headers:{'Content-Type':'application/json','X-Wiki-Token':token},body:JSON.stringify({query:q.value.trim(),mode:document.getElementById('mode').value,filters:{...(ty.value?{type:ty.value}:{}),tags:ta.value?[ta.value]:[]}})});if(!b.ok)throw Error();const d=await b.json();if(n!==serial)return;for(const x of d.results){const li=document.createElement('li'),a=document.createElement('a');const url=x.path.replace(/\\.org$/i,'.html').split('/').map(encodeURIComponent).join('/');a.href=pages.find(p=>p.heading===x.heading&&p.url.split('#')[0]===url)?.url||url+'#content';a.textContent=x.title;li.append(a,document.createTextNode(' — '+x.heading+' '+x.snippet));r.append(li)}s.textContent=(d.status==='fts-only'?'语义不可用，已降级为关键词。 ':'')+d.results.length+' 个结果'}catch(_){if(n===serial)s.textContent='服务不可用或索引待更新。'}});"))))
         ((and (equal method "GET") (not (string-match-p "[?#]" target)))
          (unless (not (string-match-p "%\\(?:[^0-9A-Fa-f]\\|[0-9A-Fa-f]\\(?:[^0-9A-Fa-f]\\|$\\)\\|$\\)" target))
            (error "Invalid encoding"))
          (org-llm-wiki-server--static client (decode-coding-string (url-unhex-string target) 'utf-8)))
         (t (error "Unsupported request")))))))

(defun org-llm-wiki-server--filter (client chunk)
  "Accumulate bounded HTTP CHUNK from CLIENT."
  (condition-case nil
      (let* ((data (concat (or (process-get client 'request) "") chunk))
             (boundary (string-match "\r\n\r\n" data)))
        (when (> (string-bytes data) org-llm-wiki-server--max-request) (error "Request too large"))
        (process-put client 'request data)
        (when boundary
          (let* ((header (substring data 0 boundary))
                 (case-fold-search t)
                 (length-value (if (string-match "\r\nContent-Length:[ \t]*\\([0-9]+\\)[ \t]*\r\n" (concat header "\r\n"))
                                   (string-to-number (match-string 1 (concat header "\r\n"))) 0))
                 (expected (+ boundary 4 length-value)))
            (when (> expected org-llm-wiki-server--max-request) (error "Request too large"))
            (when (> (string-bytes data) expected) (error "Unexpected body"))
            (when (= (string-bytes data) expected)
              (process-put client 'request nil)
              (set-process-filter client #'ignore)
              (org-llm-wiki-server--handle client data)))))
    (error (org-llm-wiki-server--reject client))))

(defun org-llm-wiki-server--accept (_server client _message)
  "Configure accepted CLIENT with limits and a deadline."
  (setq org-llm-wiki-server--clients (cl-remove-if-not #'process-live-p org-llm-wiki-server--clients))
  (if (>= (length org-llm-wiki-server--clients) 16)
      (delete-process client)
    (push client org-llm-wiki-server--clients)
    (set-process-query-on-exit-flag client nil)
    (set-process-coding-system client 'binary 'binary)
    (set-process-filter client #'org-llm-wiki-server--filter)
    (run-at-time 20 nil (lambda (p) (when (process-live-p p) (delete-process p))) client)))

(defun org-llm-wiki-start-html-server (root)
  "Start a loopback-only service for ROOT and return its URL."
  (cl-block org-llm-wiki-start-html-server
   (unless (and (fboundp 'org-llm-wiki-pages-current-p)
               (fboundp 'org-llm-wiki-call-with-lock))
    (error "Wiki visibility and lock integration unavailable"))
  (when (process-live-p org-llm-wiki-server--process)
    (if (equal (file-truename root) org-llm-wiki-server--root)
        (progn
          (org-llm-wiki-server--with-current #'ignore)
          (cl-return-from org-llm-wiki-start-html-server
            (format "http://127.0.0.1:%d/" org-llm-wiki-server--port)))
      (error "A wiki service is already running")))
  (let ((token (org-llm-wiki-server--random-token)) (db nil) (server nil))
    (condition-case err
        (progn
          (setq org-llm-wiki-server--root (file-truename root))
          (org-llm-wiki-server--with-current (lambda (_) t))
          (setq db (org-llm-wiki-search-open root))
          (setq server (make-network-process :name "org-llm-wiki-http" :server t :host "127.0.0.1" :service t :family 'ipv4 :coding 'binary :noquery t :log #'org-llm-wiki-server--accept))
          (setq org-llm-wiki-server--process server org-llm-wiki-server--db db
                org-llm-wiki-server--token token org-llm-wiki-server--port (process-contact server :service))
          (format "http://127.0.0.1:%d/" org-llm-wiki-server--port))
      (error (when server (delete-process server)) (when db (org-llm-wiki-search-close db))
             (setq org-llm-wiki-server--root nil) (signal (car err) (cdr err)))))))

(defun org-llm-wiki-stop-html-server ()
  "Stop the wiki server and close its database."
  (interactive)
  (when (process-live-p org-llm-wiki-server--process) (delete-process org-llm-wiki-server--process))
  (dolist (client org-llm-wiki-server--clients) (when (process-live-p client) (delete-process client)))
  (when org-llm-wiki-server--db (org-llm-wiki-search-close org-llm-wiki-server--db))
  (setq org-llm-wiki-server--process nil org-llm-wiki-server--clients nil
        org-llm-wiki-server--db nil org-llm-wiki-server--root nil
        org-llm-wiki-server--port nil org-llm-wiki-server--token nil))

(provide 'org-llm-wiki-server)
;;; org-llm-wiki-server.el ends here
