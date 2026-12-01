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

## 初始化

1. 如果来源目录还不存在，先创建它，然后在 Emacs 中加载软件包。
2. 运行 `M-x org-llm-wiki-init`，创建 Wiki 目录、`index.org`、`SCHEMA.org` 和 `log.org`。已有文件会保留。初始化不会扫描笔记或调用模型。
3. 在来源目录中放一份样例 Org 文件，运行 `M-x org-llm-wiki-ingest-file` 并选中该文件。通过过滤的片段会发送给配置的 gptel 后端。
4. 用 `M-x org-llm-wiki-status` 查看结果，并打开 Wiki 目录下的 `index.org`。确认效果后，可运行 `M-x org-llm-wiki-digest` 消化整个来源目录。

## 配置

下方列出软件包的全部配置项及默认值，另附可修改的 HTML 站点标题。把需要调整的设置复制到 `use-package` 配置之后即可。安装示例将 `org-llm-wiki-auto-embed` 设为 `nil`，希望自动消化只用关键词召回时请保留该值。

```emacs-lisp
(require 'org-llm-wiki)
(require 'rx)

;; 路径与隐私
(setq org-llm-wiki-source-directory "~/org/"
      org-llm-wiki-directory "~/org-wiki/"
      org-llm-wiki-source-include-regexp nil ; 可选的相对路径白名单
      org-llm-wiki-source-exclude-regexp
      (rx (or (seq (or string-start "/") ".")
              ".assets/"
              (seq (or string-start "/") "_archive" (or "/" string-end))
              (seq "_archive.org" string-end)
              (seq (or string-start "/") "#" (+ nonl) "#")
              (seq ".#" (+ nonl))
              (seq "~" string-end)
              (seq ".org.gpg" string-end)))
      org-llm-wiki-include-tags nil ; 例如 '("wiki")
      org-llm-wiki-exclude-tags '("private" "secret" "no_llm" "crypt"))

;; Embedding 与搜索
(setq org-llm-wiki-embedding-backend
      '(:kind openai-compat
        :url "http://127.0.0.1:3425/v1/embeddings"
        :model "text-embedding-3-large"
        :key magpie)
      org-llm-wiki-auto-embed t
      org-llm-wiki-search-top-k 10) ; 最多返回的页面数

;; gptel 与问答
(setq org-llm-wiki-gptel-backend nil ; 继承 gptel 默认后端
      org-llm-wiki-gptel-model nil   ; 继承 gptel 默认模型
      org-llm-wiki-query-model nil   ; 沿用 Wiki 生成模型
      org-llm-wiki-request-timeout 120) ; 秒

;; 来源单元和请求预算（UTF-8 字节）
(setq org-llm-wiki-unit-max-bytes 24576          ; 单元切分目标
      org-llm-wiki-unit-hard-max-bytes 98304     ; 超限块按行拆分
      org-llm-wiki-ingest-context-page-limit 8   ; 摄取时参考的已有页面数
      org-llm-wiki-ingest-context-max-bytes 98304
      org-llm-wiki-rebuild-input-bytes 98304
      org-llm-wiki-rebuild-max-batches 16)       ; 每页重建的摘要请求上限

;; HTML 与每日调度
(setq org-llm-wiki-html-auto-build t
      org-llm-wiki-html-site-title "Org LLM Wiki")
(setopt org-llm-wiki-daily-time "03:00"          ; Emacs 所在机器的本地时间
        org-llm-wiki-schedule-enabled nil)       ; 设为 t 时启动即启用调度
```

更换 embedding 后端时，修改 `:url` 和 `:model`。`:kind` 支持 `openai-compat` 和 `ollama`，后端支持时可设置 `:dimensions`。`:key` 可填字符串、返回密钥的函数或 `magpie`。`magpie` 优先读取 `MAGPIE_API_KEY`，再查 `auth-source`。换模型后运行 `M-x org-llm-wiki-index-embeddings` 为新模型构建向量。

## 使用

| 命令（`M-x`） | 用途 |
| --- | --- |
| `org-llm-wiki-ingest-file` | 使用与 `org-llm-wiki-digest` 相同的独立后台进程，处理来源目录中的一份 Org 文件。 |
| `org-llm-wiki-digest` | 启动独立的 Emacs 进程消化整个来源目录，退出前台 Emacs 后仍会运行。 |
| `org-llm-wiki-search` / `org-llm-wiki-backlinks` | 在 Emacs 中搜索 Wiki 或查看当前页的反链。 |
| `org-llm-wiki-query` | 基于检索到的 Wiki 片段提问，用 `C-c C-s` 保存带出处的答案。 |
| `org-llm-wiki-progress` | 查看当前或最近一次消化的阶段、扫描进度和事件。 |
| `org-llm-wiki-abort` | 请求安全停止消化，重启前台 Emacs 后也可操作。再次消化会从已保存的单元接续。 |
| `org-llm-wiki-status` / `org-llm-wiki-conflicts` | 查看待处理事项或审阅冲突。 |
| `org-llm-wiki-open-html` | 用浏览器打开本地阅读站点。也可直接打开导出的 `_site/index.html` 做离线关键词搜索。 |
| `org-llm-wiki-schedule-mode` | 在 Emacs 运行期间启用每日消化。 |

消化会将通过过滤的笔记片段发给配置的 gptel 后端。`private`、`secret`、`no_llm` 和 `crypt` 标签会排除内容。可用 `org-llm-wiki-include-tags` 限定允许消化的标签。示例关闭了自动向量化。要使用语义或混合搜索，请配置 `org-llm-wiki-embedding-backend`（默认 Magpie），再运行 `M-x org-llm-wiki-index-embeddings`。向量请求可能会发送 Wiki 正文或搜索词。
