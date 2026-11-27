# org-llm-wiki

[English](README.md)

在 Emacs 中把 Org 笔记整理成可搜索、可编辑的 Wiki。默认从 `~/org/` 只读读取笔记，将带链接的 Org 页面写到 `~/org-wiki/`。后续消化会对账来源修改、移动和删除，下架因来源转为私有而失去依据的页面，并提示审阅与人工改动的冲突。

## 安装

需要 Emacs 30.1 或更新版本（支持 SQLite 和 FTS5）、Git，以及配置好后端的 [gptel](https://github.com/karthink/gptel)。请先安装 gptel 0.9.9.6 或更新版本，或确保软件包源能提供它。

```emacs-lisp
(use-package org-llm-wiki
  :vc (:url "https://github.com/wowhxj/org-llm-wiki" :rev :newest)
  :demand t
  :custom
  (org-llm-wiki-source-directory "~/org/")
  (org-llm-wiki-directory "~/org-wiki/")
  (org-llm-wiki-auto-embed nil))
```

来源目录和 Wiki 目录应各自独立。首次运行时，可以先把来源目录设为只含几份样例笔记的目录。

## 使用

| 命令（`M-x`） | 用途 |
| --- | --- |
| `org-llm-wiki-ingest-file` | 先处理来源目录中的一份 Org 文件。 |
| `org-llm-wiki-digest` | 消化来源目录并对账已有 Wiki 页面。 |
| `org-llm-wiki-search` / `org-llm-wiki-backlinks` | 在 Emacs 中搜索 Wiki 或查看当前页的反链。 |
| `org-llm-wiki-query` | 基于检索到的 Wiki 片段提问，用 `C-c C-s` 保存带出处的答案。 |
| `org-llm-wiki-status` / `org-llm-wiki-conflicts` | 查看待处理事项或审阅冲突。 |
| `org-llm-wiki-open-html` | 用浏览器打开本地阅读站点。也可直接打开导出的 `_site/index.html` 做离线关键词搜索。 |
| `org-llm-wiki-schedule-mode` | 在 Emacs 运行期间启用每日消化。 |

消化会将通过过滤的笔记片段发给配置的 gptel 后端。`private`、`secret`、`no_llm` 和 `crypt` 标签会排除内容。可用 `org-llm-wiki-include-tags` 限定允许消化的标签。示例关闭了自动向量化。要使用语义或混合搜索，请配置 `org-llm-wiki-embedding-backend`（默认 Magpie），再运行 `M-x org-llm-wiki-index-embeddings`。向量请求可能会发送 Wiki 正文或搜索词。
