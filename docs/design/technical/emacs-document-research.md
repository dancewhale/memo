# Emacs 文档同步调研

2026-12-25。承接 [Go 组件调研](go-document-research.md) 和 D36、D37。以下是实验和候选设计，尚未决定客户端与同步方式。

## 复用选择

优先试用 Emacs 自带的 Eglot。Go 在初始化响应中声明 textDocumentSync.change 为 1（全量）或 2（增量），同一套客户端可以对照两者。优先使用公开配置和独立 TCP 连接。Eglot 内部函数仅用于定位实现和实验。两套客户端均为 GPL 系列许可，复制源码前需另行核对分发义务。

| 核查项 | [Eglot 1.27 源码](https://github.com/emacs-mirror/emacs/blob/6e3df2a4b3e9156cd738b64e08fc28116071f42c/lisp/progmodes/eglot.el) | [lsp-mode 10.0.1 源码](https://github.com/emacs-lsp/lsp-mode/blob/0670e5531bb8caaafd58dc2c2aa228ea36b5a78d/lsp-mode.el) |
|---|---|---|
| 已有后台服务 | eglot-server-programs 支持主机和端口 | lsp-tcp-connection 默认启动命令，再连接端口。接入既有服务需另配连接 |
| 编辑通知 | [记录变化](https://github.com/emacs-mirror/emacs/blob/6e3df2a4b3e9156cd738b64e08fc28116071f42c/lisp/progmodes/eglot.el#L3041)并[合并发送](https://github.com/emacs-mirror/emacs/blob/6e3df2a4b3e9156cd738b64e08fc28116071f42c/lisp/progmodes/eglot.el#L3208)，无法可靠记录时可回退全文 | [支持两种同步](https://github.com/emacs-lsp/lsp-mode/blob/0670e5531bb8caaafd58dc2c2aa228ea36b5a78d/lsp-mode.el#L5138)，全量可防抖 |
| 位置单位 | 可协商 UTF-32、UTF-8、UTF-16 | 同样支持三种编码 |
| 回写版本 | [转换编辑时校验版本](https://github.com/emacs-mirror/emacs/blob/6e3df2a4b3e9156cd738b64e08fc28116071f42c/lisp/progmodes/eglot.el#L4330)，需确认目标仍受管理 | [校验 documentChanges](https://github.com/emacs-lsp/lsp-mode/blob/0670e5531bb8caaafd58dc2c2aa228ea36b5a78d/lsp-mode.el#L4632)，空版本、0 和 -1 都可跳过比较 |

## 本地实验

使用临时解包的 Arch Emacs 31.1（自带 Eglot 1.24.31）运行批处理。Python 在回环地址模拟常驻 LSP 服务，协商 UTF-32。仅切换同步类型，每步显式触发 Eglot 发送待处理变更，服务端接收全文或逐条应用范围，再与解除缩窄后取出的 Buffer 全文比对。

初始文本为三行「* TODO 主题」「正文😀X」「* 次条」，文件末尾有换行。

| 检查点 | 全量 | 增量 |
|---|---|---|
| 打开文件 | 一致 | 一致 |
| 缩窄到第二行，在 emoji 后插入「增」、换行和「改」 | 一致 | 一致 |
| 解除缩窄并撤销 | 一致 | 一致 |
| 末尾追加「草稿」，不保存 | 一致 | 一致 |
| eglot-reconnect 后重新发送 didOpen | 一致 | 一致 |

另在临时 Buffer 将版本设为 3，调用 Eglot 的编辑应用函数提交版本 0 的替换。收到 jsonrpc-error，原文保持不变。该项只测试函数，未覆盖完整 workspace/applyEdit 链路。

手动重连时模拟服务未及时关闭旧套接字，Eglot 警告后清理连接并成功重连。未测崩溃自动恢复、真实 Go 服务、lsp-mode 运行行为、自然防抖延迟或大文件性能。

## 间接 Buffer 实验

2026-12-29，在临时 Emacs 31.1 批处理环境打开 tiny.org，用 `make-indirect-buffer` 创建两个间接 Buffer。对三个 Buffer 取 `(or (buffer-base-buffer buf) buf)`，再取访问路径并调用 `file-truename`，去重后得到一个文件。

缩窄第一个间接 Buffer 并插入一个汉字，基础 Buffer 增加一个字符，第二个间接 Buffer 未缩窄且全文与基础 Buffer 相同。关闭第一个间接 Buffer 后，另两个仍存活。未保存文件，未接入 Eglot 或 Go。

## 间接 Buffer 与 Eglot 同步实验

2026-12-29，在 Arch Emacs 31.1（自带 Eglot 1.24.31）批处理环境用 Python 经 stdio 模拟 LSP 服务，协商 UTF-32 和增量同步 `change: 2`。基础 Buffer 打开 tiny.org，按 `org-get-indirect-buffer` 的实际调用 `(make-indirect-buffer base name 'clone)` 创建两个缩窄到不同子树的间接 Buffer，在基础 Buffer 和各间接 Buffer 中交替编辑并显式触发 `eglot--signal-textDocument/didChange`，记录实际发送消息。

- 克隆的间接 Buffer 继承 `eglot--managed-mode`、change hooks、`eglot--docver`、`eglot--cached-server`、`eglot--TextDocumentIdentifier-cache` 以及创建瞬间未发送的 `eglot--recent-changes`；`eglot--managed-buffers` 只包含基础 Buffer。
- 非克隆间接 Buffer 不继承 managed mode 和基础 Buffer 的 change hooks；在基础 Buffer 注册的 Eglot 钩子不会因间接 Buffer 编辑触发，编辑完全漏发。
- 三个 Buffer 各自递增版本，对同一 URI 连续发送三条 `version: 1` 的 `didChange`。基础 Buffer 有 pending 修改时克隆出的间接 Buffer 会把旧修改再次发送，同一文本片段出现两次。
- 关闭一个间接 Buffer 触发其 `kill-buffer-hook` 中的 `didClose`，关闭的是基础文档 URI，尽管基础 Buffer 和其他间接 Buffer 仍存活。
- 源码中 `eglot--TextDocumentIdentifier` 会回退取 `(buffer-file-name (buffer-base-buffer))`，`workspace/applyEdit` 通过 `find-file-noselect` 落到基础 Buffer，全量同步会先 `widen`；这些不足以解决变更跟踪和版本流问题。各 Buffer 分开记录增量还存在跨视图位置过期风险。

本实验未覆盖 `change: 1` 的完整全量链路（版本流问题相同）、完整 `workspace/applyEdit` 链路、自然 idle 定时器、真实 Go 服务、性能和后续增量归并实现。由此确认 D116：当前由基础 Buffer 唯一会话并以递增版本全文回退同步，未来目标为统一增量归并。

## 对 Go 服务的约束与待验证项

- D36 要求 shutdown 和 exit 只结束对应 LSP 会话。多个项目连接可以共享后端索引。LSP 项目和 D32 的个人工作空间分别管理。
- Eglot 每次 didOpen 将版本归零，批量变更时版本可能跳号。Go 应按连接、文档 URI、打开批次和版本识别快照，关闭时取消旧任务。仅凭 URI 和版本无法排除重开后同版本的旧操作。
- Go 回写优先使用带版本的 documentChanges。必须验证已关闭、重开、未受管理和两个客户端同时打开同一文件时的行为。若标准回写不足以验证打开批次，评估自定义请求。断线不授权直接写磁盘。
- UTF-32 适合本次 Emacs 实验。Go 需将行内码点数转换为字节偏移。若采用前轮的字节列工具，应协商 UTF-8 并另测。不能直接混用。
- 限定受管 Org 目录，验证 eglot-stay-out-of 对原有补全、Xref、Flymake 的影响，尤其要测试源码块编辑。Org 间接 Buffer 的适配按 D116 设计，需专项验收识别范围、同步触发、全文回退性能与未来增量归并。
- 候选方案为增量优先、打开与重连时全量、按需解析。全量作为对照。性能、索引刷新和业务 RPC 独立决策。
