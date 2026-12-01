# org-llm-wiki

[简体中文](README.zh-CN.md)

Build a searchable, editable wiki from your Org notes in Emacs. The package reads `~/org/` and writes linked Org pages to `~/org-wiki/`. Later digests reconcile edits, moves, and deletions, withdraw pages whose evidence becomes private, and flag conflicts with manual edits for review.

## Install

Requires Emacs 30.1 or newer with SQLite and FTS5 support, Git, and a configured [gptel](https://github.com/karthink/gptel) backend. Make gptel 0.9.9.6 or newer available through your package archives or install it first.

```emacs-lisp
(use-package org-llm-wiki
  :vc (:url "https://github.com/wowhxj/org-llm-wiki" :rev :newest)
  :demand t
  :custom
  (org-llm-wiki-source-directory "~/org/")
  (org-llm-wiki-directory "~/org-wiki/")
  (org-llm-wiki-auto-embed nil))
```

Keep the source and wiki directories separate. For a first run, point the source directory at a small folder of sample notes.

## Initialize

1. Create the source directory if it does not exist, and load the package in Emacs.
2. Run `M-x org-llm-wiki-init` to create the wiki directories, `index.org`, `SCHEMA.org`, and `log.org`. Existing files are preserved. Initialization does not scan notes or call a model.
3. Put a sample Org file under the source directory and run `M-x org-llm-wiki-ingest-file` to process it. Eligible excerpts are sent to your configured gptel backend.
4. Check `M-x org-llm-wiki-status` and open `index.org` in the wiki directory. When ready, use `M-x org-llm-wiki-digest` to process the whole source tree.

## Configuration

The following block lists all package options and their defaults, plus the HTML site title. Copy only the settings you want to change after the `use-package` form. The install example sets `org-llm-wiki-auto-embed` to `nil`; keep that value if you want automatic digestion to use keyword recall only.

```emacs-lisp
(require 'org-llm-wiki)
(require 'rx)

;; Paths and privacy
(setq org-llm-wiki-source-directory "~/org/"
      org-llm-wiki-directory "~/org-wiki/"
      org-llm-wiki-source-include-regexp nil ; Optional relative-path allowlist
      org-llm-wiki-source-exclude-regexp
      (rx (or (seq (or string-start "/") ".")
              ".assets/"
              (seq (or string-start "/") "_archive" (or "/" string-end))
              (seq "_archive.org" string-end)
              (seq (or string-start "/") "#" (+ nonl) "#")
              (seq ".#" (+ nonl))
              (seq "~" string-end)
              (seq ".org.gpg" string-end)))
      org-llm-wiki-include-tags nil ; For example, '("wiki")
      org-llm-wiki-exclude-tags '("private" "secret" "no_llm" "crypt"))

;; Embedding and search
(setq org-llm-wiki-embedding-backend
      '(:kind openai-compat
        :url "http://127.0.0.1:3425/v1/embeddings"
        :model "text-embedding-3-large"
        :key magpie)
      org-llm-wiki-auto-embed t
      org-llm-wiki-search-top-k 10) ; Maximum number of pages

;; gptel and question answering
(setq org-llm-wiki-gptel-backend nil ; Use the gptel default backend
      org-llm-wiki-gptel-model nil   ; Use the gptel default model
      org-llm-wiki-query-model nil   ; Use the Wiki generation model
      org-llm-wiki-request-timeout 120) ; Seconds

;; Source units and request budgets (UTF-8 bytes)
(setq org-llm-wiki-unit-max-bytes 24576          ; Target unit size
      org-llm-wiki-unit-hard-max-bytes 98304     ; Split oversized blocks at line boundaries
      org-llm-wiki-ingest-context-page-limit 8   ; Existing pages in ingest context
      org-llm-wiki-ingest-context-max-bytes 98304
      org-llm-wiki-rebuild-input-bytes 98304
      org-llm-wiki-rebuild-max-batches 16)       ; Summary requests per page rebuild

;; HTML and scheduling
(setq org-llm-wiki-html-auto-build t
      org-llm-wiki-html-site-title "Org LLM Wiki")
(setopt org-llm-wiki-daily-time "03:00"          ; Local time
        org-llm-wiki-schedule-enabled nil)       ; Set to t to opt in on startup
```

For another embedding backend, edit `:url` and `:model`. `:kind` accepts `openai-compat` or `ollama`. Set `:dimensions` only if the backend supports it. `:key` accepts a string, a function returning the key, or `magpie`, which checks `MAGPIE_API_KEY` and then `auth-source`. After changing the embedding model, run `M-x org-llm-wiki-index-embeddings` to build vectors for the new model.

## Use

| Command (`M-x`) | What it does |
| --- | --- |
| `org-llm-wiki-ingest-file` | Process one Org file in the same detached worker used by `org-llm-wiki-digest`. |
| `org-llm-wiki-digest` | Start a detached Emacs worker for the entire source tree. The worker continues after the interactive Emacs exits. |
| `org-llm-wiki-search` / `org-llm-wiki-backlinks` | Find pages and inspect incoming links in Emacs. |
| `org-llm-wiki-query` | Ask a question using retrieved wiki excerpts. Save a cited answer with `C-c C-s`. |
| `org-llm-wiki-progress` | Show the current or most recent digest phase, scan progress, and recent events. |
| `org-llm-wiki-abort` | Request a safe stop, including from a newly opened Emacs. The next digest resumes from saved units. |
| `org-llm-wiki-status` / `org-llm-wiki-conflicts` | Check pending work and review changes that need a decision. |
| `org-llm-wiki-open-html` | Open the local browser reader. The exported `_site/index.html` also works directly from disk with offline keyword search. |
| `org-llm-wiki-schedule-mode` | Opt in to daily digestion while Emacs is running. |

Digestion sends eligible note excerpts to your gptel backend. The tags `private`, `secret`, `no_llm`, and `crypt` exclude content. Set `org-llm-wiki-include-tags` to restrict ingestion to tagged content. The example disables automatic embeddings. To use semantic or hybrid search, configure `org-llm-wiki-embedding-backend` (Magpie by default) and run `M-x org-llm-wiki-index-embeddings`. Embedding requests can send wiki text or search queries to that backend.
