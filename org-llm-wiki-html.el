;;; org-llm-wiki-html.el --- Build a static Org wiki -*- lexical-binding: t; -*-

;;; Commentary:
;; Build only from caller-supplied, already filtered and visible snapshots.
;; ROOT is the wiki root; generated files live in ROOT/_site.  The manifest is
;; private bookkeeping, not a source of page content or visibility decisions.

;;; Code:
(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'ox-html)
(require 'url-util)

(defvar org-llm-wiki-html-site-title "Org LLM Wiki")
(defvar org-llm-wiki-html--pages nil)
(defvar org-llm-wiki-html--current nil)
(defvar org-llm-wiki-html--catalog nil)

(defun org-llm-wiki-html--generated-anchor (name count)
  "Return the generated anchor for occurrence COUNT of heading NAME."
  (format "h-%s-%d" (substring (secure-hash 'sha256 name) 0 16) count))

(defun org-llm-wiki-html--escape (s)
  "Escape S as HTML text."
  (replace-regexp-in-string
   "\"" "&quot;" (org-html-encode-plain-text (format "%s" (or s ""))) t t))

(defun org-llm-wiki-html--path (path)
  "Validate wiki-relative Org PATH and return its HTML path."
  (unless (and (stringp path) (not (file-name-absolute-p path))
               (string-match-p "\\.org\\'" path)
               (not (string-match-p "[\\\\\000-\037]" path))
               (cl-every (lambda (part) (not (member part '("" "." ".."))))
                         (split-string path "/")))
    (error "Invalid wiki page path: %S" path))
  (concat (file-name-sans-extension path) ".html"))

(defun org-llm-wiki-html--output (site path)
  "Resolve manifest PATH inside SITE, rejecting links and escapes."
  (unless (and (stringp path) (not (file-name-absolute-p path))
               (not (string-match-p "[\\\\\000-\037]" path))
               (cl-every (lambda (p) (not (member p '("" "." ".."))))
                         (split-string path "/")))
    (error "Unsafe site path: %S" path))
  (let ((current (directory-file-name site)))
    (when (file-symlink-p current) (error "Site is a symlink: %s" current))
    (dolist (part (split-string path "/"))
      (setq current (concat (file-name-as-directory current) part))
      (when (file-symlink-p current) (error "Site path is a symlink: %s" current)))
    current))

(defun org-llm-wiki-html--manifest (site)
  "Read SITE manifest, rejecting invalid or unreadable data."
  (let ((file (org-llm-wiki-html--output site ".manifest.sexp")))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((read-eval nil) (data (read (current-buffer))))
          (unless (and (eq (plist-get data :version) 1)
                       (listp (plist-get data :files)))
            (error "Invalid HTML manifest"))
          data)))))

(defun org-llm-wiki-html--write (file text)
  "Write TEXT atomically to FILE."
  (make-directory (file-name-directory file) t)
  (let ((tmp (make-temp-file (expand-file-name ".wiki-tmp-" (file-name-directory file)))))
    (unwind-protect
        (progn (let ((coding-system-for-write 'utf-8-unix))
                 (write-region text nil tmp nil 'silent))
               (rename-file tmp file t))
      (when (file-exists-p tmp) (delete-file tmp)))))

(defun org-llm-wiki-html--save-manifest (site data)
  "Save DATA in SITE."
  (org-llm-wiki-html--write (org-llm-wiki-html--output site ".manifest.sexp")
                            (concat (prin1-to-string data) "\n")))

(defun org-llm-wiki-html-withdraw-stale (root pages)
  "Withdraw an existing site if any exported page differs from PAGES."
  (let* ((site (expand-file-name "_site" root))
         (manifest (org-llm-wiki-html--manifest site)))
    (when (and (plist-get manifest :files)
               (or (plist-get manifest :pending)
                   (cl-some
                    (lambda (exported)
                      (let ((page (cl-find (plist-get exported :id) pages
                                           :key (lambda (p) (plist-get p :id)) :test #'equal)))
                        (not (and page
                                  (equal (plist-get exported :path) (plist-get page :path))
                                  (equal (plist-get exported :hash) (plist-get page :hash))))))
                    (plist-get manifest :pages))))
      ;; Page text can also appear in the offline search index and backlinks.
      (org-llm-wiki-html-purge root nil))))

(defun org-llm-wiki-html-purge (root page-ids)
  "Unpublish derived outputs in ROOT after withdrawal of PAGE-IDS.
All registered outputs are removed because any may contain backlinks or
aggregated text.  Failures signal an error and retain a pending manifest."
  (let* ((site (expand-file-name "_site/" root))
         (manifest (org-llm-wiki-html--manifest site)))
    (when manifest
      (setq manifest (plist-put manifest :pending (delete-dups
                                                  (append page-ids (plist-get manifest :pending)))))
      (org-llm-wiki-html--save-manifest site manifest)
      (dolist (path (plist-get manifest :files))
        (let ((file (org-llm-wiki-html--output site path)))
          (when (file-exists-p file) (delete-file file))))
      (org-llm-wiki-html--save-manifest site (plist-put manifest :files nil)))
    t))

(defun org-llm-wiki-html--url (from to)
  "Return a URL from page FROM to page TO."
  (mapconcat #'url-hexify-string
             (split-string (file-relative-name (org-llm-wiki-html--path (plist-get to :path))
                                               (or (file-name-directory (org-llm-wiki-html--path (plist-get from :path))) "./")) "/") "/"))

(defun org-llm-wiki-html--id-target (id)
  "Return the unique (PAGE-ID . ANCHOR) for ID in the export catalog."
  (let (matches)
    (pcase-dolist (`(,page-id ,_path ,headings) org-llm-wiki-html--catalog)
      (when (equal id page-id) (push (cons page-id nil) matches))
      (pcase-dolist (`(,_name ,anchor ,heading-id) headings)
        (when (equal id heading-id) (push (cons page-id anchor) matches))))
    (when (= (length matches) 1) (car matches))))

(defun org-llm-wiki-html--local-link-url (link)
  "Resolve Org file or ID LINK against the current export snapshot."
  (let* ((type (org-element-property :type link))
         (path (org-element-property :path link))
         (search (org-element-property :search-option link))
         (id-target (and (equal type "id") (org-llm-wiki-html--id-target path)))
         (target (cond
                  (id-target
                   (cl-find (car id-target) org-llm-wiki-html--pages
                            :key (lambda (page) (plist-get page :id)) :test #'equal))
                  ((and (equal type "file") (not (file-name-absolute-p path))
                        (not (string-prefix-p "~" path)))
                   (let* ((from (plist-get org-llm-wiki-html--current :path))
                          (directory (concat "/wiki/" (file-name-directory from)))
                          (resolved (file-relative-name (expand-file-name path directory) "/wiki/")))
                     (cl-find resolved org-llm-wiki-html--pages
                              :key (lambda (page) (plist-get page :path)) :test #'equal))))))
    (when target
      (let ((url (org-llm-wiki-html--url org-llm-wiki-html--current target)))
        (cond
         ((cdr id-target) (concat url "#" (url-hexify-string (cdr id-target))))
         ((not search) url)
         (t
          (let* ((headings (caddr (assoc (plist-get target :id) org-llm-wiki-html--catalog)))
                 (name (substring search (min 1 (length search))))
                 (anchor (cond ((string-prefix-p "*" search) (cadr (assoc name headings)))
                               ((string-prefix-p "#" search)
                                (cadr (cl-find name headings :key #'cadr :test #'equal))))))
            (when anchor (concat url "#" (url-hexify-string anchor))))))))))

(defun org-llm-wiki-html--link (link desc _info)
  "Export LINK with DESC, limiting links to known pages and safe URLs."
  (let* ((type (org-element-property :type link))
         (local (member type '("file" "id")))
         (label (or desc (if local "链接"
                           (org-llm-wiki-html--escape (org-element-property :raw-link link)))))
         (url (cond (local (org-llm-wiki-html--local-link-url link))
                    ((member type '("https" "http" "mailto"))
                     (concat type ":" (org-element-property :path link))))))
    (if url (format "<a href=\"%s\">%s</a>" (org-llm-wiki-html--escape url) label) label)))

(defun org-llm-wiki-html--drop (&rest _args)
  "Drop potentially active Org export elements."
  "")

(org-export-define-derived-backend 'org-llm-wiki-safe-html 'html
  :translate-alist '((link . org-llm-wiki-html--link)
                     (export-block . org-llm-wiki-html--drop)
                     (export-snippet . org-llm-wiki-html--drop)
                     (keyword . org-llm-wiki-html--drop)
                     (inline-babel-call . org-llm-wiki-html--drop)
                     (babel-call . org-llm-wiki-html--drop)))

(defun org-llm-wiki-html--prepare-body ()
  "Strip export directives from the temporary buffer and enter Org mode."
 (goto-char (point-min))
 (while (re-search-forward "^[ \t]*#\\+\\(?:INCLUDE\\|SETUPFILE\\|MACRO\\|BIND\\|HTML_HEAD\\|HTML_HEAD_EXTRA\\|ATTR_HTML\\|OPTIONS\\):.*$" nil t)
   (replace-match ""))
 (goto-char (point-min))
 (while (re-search-forward "{{{[^}\n]*}}}" nil t) (replace-match ""))
 (org-mode)
 (goto-char (point-min)))

(defun org-llm-wiki-html--heading-anchors (&optional install)
  "Return (NAME ANCHOR ID) for each heading.  Install anchors if INSTALL."
  (let ((counts (make-hash-table :test 'equal)) anchors)
    (org-map-entries
     (lambda ()
       (let* ((name (org-get-heading t t t t))
              (count (1+ (gethash name counts 0)))
              (custom (org-entry-get nil "CUSTOM_ID"))
              (anchor (if (and custom (string-match-p "\\`[[:alnum:]_.:-]+\\'" custom))
                          custom (org-llm-wiki-html--generated-anchor name count))))
         (puthash name count counts)
         (when (and install (not (equal anchor custom)))
           (org-entry-put nil "CUSTOM_ID" anchor))
         (push (list name anchor (org-entry-get nil "ID")) anchors)))
     nil nil)
    (nreverse anchors)))

(defun org-llm-wiki-html--body (page)
  "Safely export PAGE's filtered Org body."
  (let ((org-llm-wiki-html--current page)
        (org-export-use-babel nil)
        (org-export-allow-bind-keywords nil)
        (org-export-before-processing-functions nil)
        (org-export-before-parsing-functions nil)
        (org-export-filter-parse-tree-functions nil)
        (org-export-global-macros nil)
        (org-html-htmlize-output-type nil)
        (org-export-with-broken-links t)
        (org-mode-hook nil)
        (org-inhibit-startup t))
    (with-temp-buffer
      (insert (plist-get page :body))

       (org-llm-wiki-html--prepare-body)
       (org-llm-wiki-html--heading-anchors t)
       (org-export-as 'org-llm-wiki-safe-html nil nil t
                     '(:with-toc t :section-numbers nil :with-author nil :with-date nil)))))

(defun org-llm-wiki-html--document (title content prefix)
  "Wrap CONTENT under TITLE; PREFIX locates the site root."
  (format "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width\"><title>%s</title><link rel=\"stylesheet\" href=\"%sstyle.css\"></head><body><header><a href=\"%sindex.html\">%s</a> · <a href=\"%ssearch.html\">离线关键词搜索</a></header><main id=\"content\">%s</main></body></html>"
          (org-llm-wiki-html--escape title) prefix prefix
          (org-llm-wiki-html--escape org-llm-wiki-html-site-title) prefix content))

(defun org-llm-wiki-html--json (value)
  "Encode VALUE as JavaScript-safe JSON."
  (let ((json-encoding-pretty-print nil))
    (replace-regexp-in-string
     "[<>&\u2028\u2029]"
     (lambda (s) (format "\\u%04x" (aref s 0)))
     (json-encode value) t t)))

(defun org-llm-wiki-html--search-fragments (page path body)
  "Extract searchable heading fragments from exported BODY of PAGE at PATH."
  (let ((start 0) matches result
        (url (mapconcat #'url-hexify-string (split-string path "/") "/")))
    (while (string-match "<h[2-6][^>]* id=\"\\([^\"]+\\)\"[^>]*>\\(.*?\\)</h[2-6]>" body start)
      (push (list (match-beginning 0) (match-end 0) (match-string 1 body)
                  (replace-regexp-in-string "<[^>]+>" "" (match-string 2 body))) matches)
      (setq start (match-end 0)))
    (setq matches (nreverse matches))
    (while matches
      (let* ((entry (pop matches))
             (end (if matches (caar matches) (length body)))
             (text (replace-regexp-in-string "<[^>]+>" " " (substring body (nth 1 entry) end))))
        (push `((title . ,(plist-get page :title)) (heading . ,(nth 3 entry))
                (url . ,(concat url "#" (url-hexify-string (nth 2 entry))))
                (type . ,(format "%s" (or (plist-get page :type) "")))
                (tags . ,(vconcat (plist-get page :tags))) (text . ,text)) result)))
    (nreverse result)))

(defun org-llm-wiki-html--write-stage (stage path text)
  "Write TEXT at PATH within STAGE."
  (org-llm-wiki-html--write (org-llm-wiki-html--output stage path) text))

(defconst org-llm-wiki-html--render-version 3)
(defconst org-llm-wiki-html--body-start "<!-- wiki-body-start -->")
(defconst org-llm-wiki-html--body-end "<!-- wiki-body-end -->")

(defun org-llm-wiki-html--link-catalog (pages)
  "Describe visible targets and their heading anchors in PAGES."
  (mapcar
   (lambda (page)
     (with-temp-buffer
       (let ((org-mode-hook nil) (org-inhibit-startup t))
         (insert (plist-get page :body))
         (org-llm-wiki-html--prepare-body)
         (list (plist-get page :id) (plist-get page :path)
               (org-llm-wiki-html--heading-anchors)))))
   (sort (copy-sequence pages) (lambda (a b) (string< (plist-get a :id) (plist-get b :id))))))

(defun org-llm-wiki-html--render-key (page backlinks catalog)
  "Fingerprint inputs affecting PAGE, including BACKLINKS and link CATALOG."
  (let ((case-fold-search t))
    (secure-hash 'sha256
                 (prin1-to-string
                  (list org-llm-wiki-html--render-version org-llm-wiki-html-site-title
                        (mapcar (lambda (key) (plist-get page key))
                                '(:id :path :title :type :tags :body))
                        (mapcar (lambda (p) (list (plist-get p :path) (plist-get p :title))) backlinks)
                        (when (string-match-p "\\(?:id\\|file\\):" (plist-get page :body)) catalog))))))

(defun org-llm-wiki-html--cached-body (site path old key)
  "Read verified rendered body for PATH when OLD matches KEY."
  (let ((file (org-llm-wiki-html--output site path)))
    (when (and (equal key (plist-get old :render-key)) (file-regular-p file))
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally file)
        (when (equal (secure-hash 'sha256 (current-buffer)) (plist-get old :html-hash))
          (goto-char (point-min))
          (when (search-forward org-llm-wiki-html--body-start nil t)
            (let ((start (point)))
              (when (search-forward org-llm-wiki-html--body-end nil t)
                (decode-coding-string
                 (buffer-substring-no-properties start (- (point) (length org-llm-wiki-html--body-end)))
                 'utf-8-unix)))))))))

(defun org-llm-wiki-html--directory (pages entries)
  "Render the homepage from visible PAGES and typed directory ENTRIES."
  (let ((tags (sort (delete-dups (cl-loop for page in pages append
                                         (copy-sequence (plist-get page :tags)))) #'string<)))
    (concat "<h1>目录</h1><p id=\"local-search\" hidden></p>"
            (when tags
              (concat "<nav aria-label=\"标签\">"
                      (mapconcat (lambda (tag)
                                   (format "<a href=\"search.html#tag=%s\">%s</a>"
                                           (url-hexify-string tag) (org-llm-wiki-html--escape tag)))
                                 tags " · ")
                      "</nav>"))
            (mapconcat (lambda (group)
                         (concat "<h2>" (org-llm-wiki-html--escape
                                         (if (string-empty-p (car group)) "其他" (car group)))
                                 "</h2><ul>" (mapconcat #'cdr (cdr group) "") "</ul>"))
                       (seq-group-by #'car entries) "")
            "<script src=\"search.js\"></script>")))

(defun org-llm-wiki-html-build (root pages &optional force)
  "Publish PAGES snapshots under ROOT/_site.
Each plist has :id, wiki-relative :path, :title, :type, :tags, :body,
:hash, and optional :backlinks (page IDs or plists with :id).
PAGES is the complete visible snapshot.  FORCE rebuilds every page.
Errors leave a pending manifest so cleanup can be retried."
  (let* ((site (expand-file-name "_site/" root))
         (org-llm-wiki-html--pages pages)
         (org-llm-wiki-html--catalog (org-llm-wiki-html--link-catalog pages))
         (ids (make-hash-table :test 'equal))
         (paths (make-hash-table :test 'equal))
         (files '("index.html" "search.html" "search-data.js" "search.js" "style.css"))
         (stage nil) entries search-data old plans published reusable)
    (dolist (page pages)
      (let ((id (plist-get page :id)) (path (org-llm-wiki-html--path (plist-get page :path))))
        (unless (and (stringp id) (not (string-empty-p id))
                     (stringp (plist-get page :title)) (stringp (plist-get page :body))
                     (listp (plist-get page :tags))) (error "Invalid page: %S" id))
        (when (or (gethash id ids) (gethash path paths) (member path files))
          (error "Duplicate or reserved page: %s" path))
        (puthash id t ids) (puthash path t paths) (push path files)))
    (make-directory root t)
    (setq old (org-llm-wiki-html--manifest site))
    (dolist (path files)
      (when (and (file-exists-p (org-llm-wiki-html--output site path))
                 (not (member path (plist-get old :files))))
        (error "Refusing to overwrite unmanaged site file: %s" path)))
    (let ((catalog org-llm-wiki-html--catalog)
          (old-pages (make-hash-table :test 'equal))
          (by-id (make-hash-table :test 'equal)))
      (dolist (page (plist-get old :pages)) (puthash (plist-get page :id) page old-pages))
      (dolist (page pages) (puthash (plist-get page :id) page by-id))
      (dolist (page pages)
        (let* ((id (plist-get page :id))
               (path (org-llm-wiki-html--path (plist-get page :path)))
               (previous (gethash id old-pages))
               (backlinks (delq nil (mapcar (lambda (item)
                                              (gethash (if (stringp item) item (plist-get item :id)) by-id))
                                            (plist-get page :backlinks))))
               (key (org-llm-wiki-html--render-key page backlinks catalog))
               (cached (and (not force) (not (plist-get old :pending))
                            (member path (plist-get old :files))
                            (org-llm-wiki-html--cached-body site path previous key))))
          (when cached (push path reusable))
          (push (list page path backlinks key cached (plist-get previous :html-hash)) plans))))
    (make-directory site t)
    ;; Journal the union before withdrawing stale pages and aggregate outputs.
    (org-llm-wiki-html--save-manifest
     site (list :version 1 :files (delete-dups (append files (plist-get old :files) nil))
                :pending '(building)))
    (dolist (path (plist-get old :files))
      (unless (member path reusable)
        (let ((file (org-llm-wiki-html--output site path)))
          (when (file-exists-p file) (delete-file file)))))
    (setq stage (make-temp-file (expand-file-name ".wiki-site-stage-" root) t))
    (unwind-protect
        (progn
          (pcase-dolist (`(,page ,path ,backlinks ,key ,cached ,cached-hash) (nreverse plans))
            (let ((body (or cached (org-llm-wiki-html--body page)))
                  (html-hash cached-hash))
              (unless cached
                (let* ((prefix (mapconcat (lambda (_) "../") (butlast (split-string path "/")) ""))
                       (extra (concat "<h1>" (org-llm-wiki-html--escape (plist-get page :title)) "</h1>"
                                      "<p>" (org-llm-wiki-html--escape (plist-get page :type)) " · "
                                      (mapconcat #'org-llm-wiki-html--escape (plist-get page :tags) ", ") "</p>"
                                      org-llm-wiki-html--body-start body org-llm-wiki-html--body-end
                                      "<h2>反链</h2><ul>"
                                      (mapconcat
                                       (lambda (p) (format "<li><a href=\"%s\">%s</a></li>"
                                                           (org-llm-wiki-html--escape (org-llm-wiki-html--url page p))
                                                           (org-llm-wiki-html--escape (plist-get p :title))))
                                       backlinks "") "</ul>"))
                       (html (org-llm-wiki-html--document (plist-get page :title) extra prefix)))
                  (org-llm-wiki-html--write-stage stage path html)
                  (setq html-hash (secure-hash 'sha256 (encode-coding-string html 'utf-8-unix)))))
              (push (list :id (plist-get page :id) :path (plist-get page :path) :hash (plist-get page :hash)
                          :render-key key :html-hash html-hash) published)
              (push (cons (or (plist-get page :type) "")
                           (format "<li><a href=\"%s\">%s</a> — %s · %s%s</li>"
                            (mapconcat #'url-hexify-string (split-string path "/") "/")
                            (org-llm-wiki-html--escape (plist-get page :title))
                            (org-llm-wiki-html--escape (plist-get page :type))
                            (mapconcat #'org-llm-wiki-html--escape (plist-get page :tags) ", ")
                             (if-let* ((summary (plist-get page :summary)))
                                 (concat " — " (org-llm-wiki-html--escape summary)) ""))) entries)
              (push `((title . ,(plist-get page :title)) (url . ,(concat (mapconcat #'url-hexify-string (split-string path "/") "/") "#content"))
                      (type . ,(format "%s" (or (plist-get page :type) "")))
                      (tags . ,(vconcat (plist-get page :tags)))
                      (heading . "") (text . ,(replace-regexp-in-string "<[^>]+>" " " body))) search-data)
              (dolist (fragment (org-llm-wiki-html--search-fragments page path body))
                (push fragment search-data))))
          (org-llm-wiki-html--write-stage
            stage "index.html"
            (org-llm-wiki-html--document org-llm-wiki-html-site-title
                                        (org-llm-wiki-html--directory pages (nreverse entries)) ""))
          (org-llm-wiki-html--write-stage stage "search.html" (org-llm-wiki-html--document "离线关键词搜索" "<h1>离线关键词搜索</h1><p>此页面仅提供离线关键词搜索；语义搜索需要在 Emacs 中运行 org-llm-wiki-open-html。</p><p id=\"local-search\" hidden></p><label for=\"q\">关键词</label> <input id=\"q\" type=\"search\"> <label for=\"type\">类型</label> <select id=\"type\"><option value=\"\">全部</option></select> <label for=\"tag\">标签</label> <select id=\"tag\"><option value=\"\">全部</option></select><p id=\"count\" role=\"status\"></p><ul id=\"results\"></ul><script src=\"search-data.js\"></script><script src=\"search.js\"></script>" ""))
          (org-llm-wiki-html--write-stage stage "search-data.js" (concat "window.WIKI_DATA=" (org-llm-wiki-html--json (vconcat (nreverse search-data))) ";\n"))
          (org-llm-wiki-html--write-stage stage "search.js" "'use strict';const nav=document.getElementById('local-search');if(nav&&location.protocol==='http:'&&location.hostname==='127.0.0.1'){const a=document.createElement('a');a.href='online-search.html';a.textContent='打开本地服务搜索';nav.append(a);nav.hidden=false}const q=document.getElementById('q'),r=document.getElementById('results'),c=document.getElementById('count'),ty=document.getElementById('type'),ta=document.getElementById('tag');if(q){function options(select,values){for(const value of [...new Set(values.filter(Boolean))].sort()){const o=document.createElement('option');o.value=value;o.textContent=value;select.append(o)}}options(ty,window.WIKI_DATA.map(p=>p.type));options(ta,window.WIKI_DATA.flatMap(p=>p.tags));const tag=new URLSearchParams(location.hash.slice(1)).get('tag');if(tag&&[...ta.options].some(o=>o.value===tag))ta.value=tag;function update(){const s=q.value.trim().toLocaleLowerCase();r.replaceChildren();let n=0;if(s||ty.value||ta.value)for(const p of window.WIKI_DATA){if((s||!p.heading)&&(!ty.value||p.type===ty.value)&&(!ta.value||p.tags.includes(ta.value))&&[p.title,p.heading,p.type,...p.tags,p.text].join(' ').toLocaleLowerCase().includes(s)){n++;const li=document.createElement('li'),a=document.createElement('a'),snippet=p.text.replace(/\\s+/g,' ').trim();a.href=p.url;a.textContent=p.title+(p.heading?' / '+p.heading:'');li.append(a,document.createTextNode(' — '+p.type+' '+p.tags.join(', ')+' '+snippet.slice(0,160)));r.append(li)}}c.textContent=n+' 个结果'}for(const input of [q,ty,ta])input.addEventListener('input',update);document.addEventListener('keydown',e=>{if(e.key==='/'&&!e.ctrlKey&&!e.metaKey&&!e.altKey&&!e.target.closest('input,textarea,select,[contenteditable]')){e.preventDefault();q.focus()}});update()}")
          (org-llm-wiki-html--write-stage stage "style.css" "body{font:16px/1.65 system-ui,sans-serif;max-width:72rem;margin:auto;padding:1rem}header{border-bottom:1px solid #bbb;padding:1rem 0}main{max-width:54rem}pre{overflow:auto;background:#eee;padding:1rem}a{color:#0645ad}input{font:inherit}img{max-width:100%}")
          (dolist (path files)
             (unless (member path reusable)
               (let ((dest (org-llm-wiki-html--output site path)))
                 (make-directory (file-name-directory dest) t)
                 (rename-file (org-llm-wiki-html--output stage path) dest nil))))
           (org-llm-wiki-html--save-manifest site (list :version 1 :files files :pending nil
                                                        :pages (nreverse published)))
          site)
      (when (and stage (file-directory-p stage)) (delete-directory stage t)))))

(provide 'org-llm-wiki-html)
;;; org-llm-wiki-html.el ends here
