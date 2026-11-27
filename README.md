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

## Use

| Command (`M-x`) | What it does |
| --- | --- |
| `org-llm-wiki-ingest-file` | Start with one Org file under the source directory. |
| `org-llm-wiki-digest` | Process the source tree and reconcile existing wiki pages. |
| `org-llm-wiki-search` / `org-llm-wiki-backlinks` | Find pages and inspect incoming links in Emacs. |
| `org-llm-wiki-query` | Ask a question using retrieved wiki excerpts. Save a cited answer with `C-c C-s`. |
| `org-llm-wiki-status` / `org-llm-wiki-conflicts` | Check pending work and review changes that need a decision. |
| `org-llm-wiki-open-html` | Open the local browser reader. The exported `_site/index.html` also works directly from disk with offline keyword search. |
| `org-llm-wiki-schedule-mode` | Opt in to daily digestion while Emacs is running. |

Digestion sends eligible note excerpts to your gptel backend. The tags `private`, `secret`, `no_llm`, and `crypt` exclude content. Set `org-llm-wiki-include-tags` to restrict ingestion to tagged content. The example disables automatic embeddings. To use semantic or hybrid search, configure `org-llm-wiki-embedding-backend` (Magpie by default) and run `M-x org-llm-wiki-index-embeddings`. Embedding requests can send wiki text or search queries to that backend.
