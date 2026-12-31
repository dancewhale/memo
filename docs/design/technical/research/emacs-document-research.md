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

## 文档重开与迟到编辑实验

2026-12-29，沿用 Arch Emacs 31.1（Eglot 1.24.31）和 Python 模拟 LSP 服务。第一次打开 tiny.org，编辑至 V2，内容为 `BA* TODO 主题...`；关闭后重开同一 URI，Eglot 再次发送 `didOpen version: 0`，编辑至 V2，内容为 `DC* TODO 主题...`。此时模拟服务端发送 `workspace/applyEdit`，携带旧批次的 `TextDocumentEdit`：URI 相同、`version: 2`，在行首插入 `OLD-EDIT:`。

Eglot 返回 `{"applied": true}`，新 Buffer 变为 `OLD-EDIT:DC* TODO 主题...`，`eglot--docver` 从 2 变为 3。

核对源码：`eglot--signal-textDocument/didOpen` 每次将 `eglot--docver` 重置为 0；`eglot--apply-text-edits` 只检查服务端给出的版本是否等于当前 Buffer 的 `eglot--docver`，没有连接、批次或会话信息。

本实验未覆盖真实 Go 服务、Memo RPC 延迟和自定义会话令牌消息；业务请求的会话歧义由源码与协议分析确认。由此确认 D117：保留 Go 内部打开批次，在批次之上增加由 Go 生成、经自定义 LSP 消息下发的文档会话令牌，Live 业务请求和编辑回写都校验令牌。

## Eglot 自定义扩展点与内部接口核查

2026-12-29，在相同 Emacs 31.1（Eglot 1.24.31）环境用模拟服务验证自定义方法分派。服务在 `didOpen` 后依次发送 `memo/documentSession` 通知和 `memo/applyEdit` 请求；Elisp 通过 `cl-defmethod eglot-handle-notification` 与 `cl-defmethod eglot-handle-request` 注册处理方法。Eglot 正确依次调用两个处理函数，通知中的 URI 和令牌被接收，请求返回 `{"applied": true}`，无需 Advice 或修改 Eglot 源码。

核对源码，`eglot-handle-notification` 与 `eglot-handle-request` 属于 Eglot 公开 Elisp API 的 `cl-defgeneric` 扩展点；`eglot-uri-to-path`、`eglot-path-to-uri`、`eglot-range-region` 和 `eglot-region-range` 也在公开 API 段内。以下能力缺少等效公开接口，需要依赖内部变量或函数：

- 主动立即发送待处理编辑（D103）：`eglot--signal-textDocument/didChange`；
- 强制全文同步（D101）：`eglot--recent-changes`、`eglot--docver` 和发送函数；
- 令牌校验后的编辑应用（D117、D118）：`eglot--docver`、`eglot--apply-text-edits`；
- 间接 Buffer 的 Eglot 状态清理（D116）：`eglot--managed-mode` 及其本地状态。

由此确认 D118：固定自定义协议消息，并把所有 Eglot 内部依赖集中封装在独立适配模块，启动时检查所需内部符号。

## 适配模块同步操作实验

2026-12-29，在相同 Emacs 31.1（Eglot 1.24.31）与模拟增量 LSP 环境验证 D101、D103 和 D116 的具体接入方式。

- **D103 立即发送**：基础 Buffer 编辑后未等待 idle timer 时服务端尚未收到消息；调用 `eglot--signal-textDocument/didChange` 后立即收到增量 `didChange`，版本递增。Eglot 无公开 flush 接口。
- **D101 撤销后全文恢复**：用 `atomic-change-group` 应用两处修改并在第二处模拟失败。回滚后文本正确，但 change hooks 使 `eglot--docver` 从 1 增至 5，`eglot--recent-changes` 留下正向和反向的增量记录；若按普通方式发送只会得到增量撤销。设置 `eglot--recent-changes` 为 `:emacs-messup`、递增版本并立即调用发送函数后，服务端收到不带 range 的完整文本 `didChange`，版本为 6。另验证在 `:emacs-messup` 状态下调用 `eglot--after-change` 会递增版本一次并设置 Eglot idle timer。
- **D116 间接视图原型**：对克隆出的两个间接 Buffer 调用 `eglot--managed-mode -1`，基础 Buffer 仍由 Eglot 管理；安装编辑钩子后，在间接 Buffer 1 编辑触发全文 `didChange` V1，基础 Buffer 普通编辑触发增量 V2，间接 Buffer 2 编辑触发全文 V3；关闭间接 Buffer 不发送 `didClose`，基础 Buffer 文本包含全部子树，未编辑视图缩窄保持。归一化后间接 Buffer 仍残留 `flymake-after-change-function` 等克隆继承的次要模式回调，需按 D119 区分 Eglot 安装的回调和用户原有模式。
- **留待验证**：适配模块内的定时器取消、切换文档或快速连续操作时的防抖、真实 Go 服务和业务 RPC 端到端行为。

由此确认 D119：适配模块统一提供立即发送、撤销后全文恢复、间接视图标记与归一化、令牌编辑应用，并固定内部接口清单。

## 适配模块组合原型验证

2026-12-29，在相同 Emacs 31.1（Eglot 1.24.31）与模拟增量 LSP 环境把 D117、D118、D119 的接口组合成临时 Elisp 原型验证，未修改仓库实现。

- 令牌通知：服务在 `didOpen` 后发送 `memo/documentSession`，原型处理后基础 Buffer 绑定令牌 `tok-1`。
- 编辑回写：合法令牌与 V0 的 `memo/applyEdit` 返回 `applied: true` 并插入文本；错误令牌返回 `stale-session`，错误版本返回 `version-mismatch`，多文档非法编辑返回 `invalid-edit`，失败时 Buffer 保持不变。
- D103 立即发送：编辑后等待发送前服务端 `didChange` 数为 0；调用适配模块立即发送后服务端收到合并的增量 `didChange`，版本为 V2，随后 idle 定时器不重复发送。
- D101 撤销后全文恢复：`atomic-change-group` 失败回滚后文本恢复，版本从 V2 推进到 V7 并发送不带 range 的完整文本 `didChange`。回滚产生的反向增量未先发送。
- D116 间接视图：归一化后两个间接 Buffer 的 `eglot--managed-mode` 为 nil，基础 Buffer 仍为 t。间接 Buffer 1 编辑后基础 Buffer 标记 `:emacs-messup`、版本推进并设置 Eglot idle timer；立即发送得到全文 V8。基础 Buffer 普通编辑得到增量 V9。关闭间接 Buffer 1 后 `didClose` 数为 0，基础 Buffer 文本包含全部子树与修改。
- 令牌重开：关闭并重开文档后收到新令牌 `tok-2`，旧令牌 `tok-1` 的编辑请求返回 `stale-session`，新令牌请求正常应用。

未覆盖：真实 Go 服务、`not-open` 与 `apply-failed` 响应、natural idle timer 自动触发（批处理仅验证设置定时器和立即发送）、Flymake/ElDoc 用户模式保留的完整验收，以及生产适配模块实现。

## Eglot Unix 套接字 LSP 端点实验

2026-12-29，在 Arch Emacs 31.1（Eglot 1.24.31）批处理环境用 Python 在 Unix 域套接字上模拟 LSP 服务。Elisp 将 `eglot-server-programs` 的 org-mode 项设为带类的 CONS CONTACT：

```elisp
(cons 'org-mode
      (cons 'eglot-lsp-server
            (list :process
                  (lambda (&optional _conn)
                    (make-network-process
                     :name "memo-lsp"
                     :family 'local
                     :service socket-path
                     :coding 'binary
                     :noquery t)))))
```

`eglot--guess-contact` 将类识别为 `eglot-lsp-server`，`:process` 作为初始化参数传递。连接成功后 Eglot 依次发送 `initialize`、`initialized`、`textDocument/didOpen` 和 `workspace/didChangeConfiguration`，Buffer 进入 `eglot--managed-mode`；调用 `eglot-shutdown` 时发送 `shutdown` 和 `exit`。全程不需要修改 Eglot 源码或使用 Advice。

注意 `eglot-server-programs` 的条目需使用点对形式 `(MODES . CONTACT)`，否则 CONTACT 会被多包一层。

由此确认 D123：Go 服务同时监听独立的 LSP Unix 域套接字，Emacs 通过公开 CONTACT 的 `:process` 连接已有 Go 服务，`shutdown`/`exit` 只结束当前 LSP 连接。

## 对 Go 服务的约束与待验证项

- D36 要求 shutdown 和 exit 只结束对应 LSP 会话。多个项目连接可以共享后端索引。LSP 项目和 D32 的个人工作空间分别管理。
- Eglot 每次 didOpen 将版本归零，批量变更时版本可能跳号。Go 应按连接、文档 URI、打开批次和版本识别快照，关闭时取消旧任务。仅凭 URI 和版本无法排除重开后同版本的旧操作。
- Go 回写优先使用带版本的 documentChanges。实验确认重开后同版本的旧回写会被 Eglot 接受，D117 决定在自定义编辑请求中携带会话令牌并校验；仍需验证未受管理和两个客户端同时打开同一文件时的行为。断线不授权直接写磁盘。
- UTF-32 适合本次 Emacs 实验。Go 需将行内码点数转换为字节偏移。若采用前轮的字节列工具，应协商 UTF-8 并另测。不能直接混用。
- 限定受管 Org 目录，验证 eglot-stay-out-of 对原有补全、Xref、Flymake 的影响，尤其要测试源码块编辑。Org 间接 Buffer 的适配按 D116 设计，需专项验收识别范围、同步触发、全文回退性能与未来增量归并。
- 候选方案为增量优先、打开与重连时全量、按需解析。全量作为对照。性能、索引刷新和业务 RPC 独立决策。业务 RPC 协议经过本地实验后由 D120 确定为 JSON-RPC 2.0 over Unix 域套接字，见 [Memo RPC 协议](../protocols.md)。
