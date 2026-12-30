# 技术方案：Go 后端模块与验证切片

[核心总体架构](../core.md) · [决策登记表](../decisions.md) · [需求基线](../PIM-Requirements.md) · [Memo RPC 协议](rpc.md) · [交互与可编程扩展](interaction.md)

## 模块边界（D124）

Go 后端保持单进程，以 Go 包和明确依赖方向划分模块，不拆分为多个微服务。Org 原文和领域原始记录是权威，索引是可重建派生数据（D77）。

| 模块（建议包） | 职责 | 主要依赖 |
|---|---|---|
| `cmd/memo`、`internal/config` | 前台进程入口、配置、套接字路径、日志、信号处理、优雅退出 | 各模块 |
| `internal/jsonrpc` | JSON-RPC 2.0 编解码、`Content-Length` 分帧、请求 ID、通知、错误结构 | 标准库 |
| `internal/transport/lsp` | LSP Unix 套接字、连接与文档生命周期、`memo/documentSession`、`memo/applyEdit` | document、jsonrpc |
| `internal/transport/rpc` | Memo RPC Unix 套接字、`memo/initialize`、`memo/reportOpenFiles`、`memo/cancel`、业务方法分发 | app/domain、document、jsonrpc |
| `internal/document` | 文档会话、打开批次、令牌、Live 快照、版本等待与取消、增量/全文应用、打开文件保护、真实路径匹配、原版本读取、写回协调 | org、model、存储/平台接口 |
| `internal/index` | 来源版本与覆盖状态、解析任务、版本校验提交、扫描/增量更新、全量重建切换、统一节点索引、查询基础能力 | org、storage、model |
| `internal/org` | Org 子集解析、标题/属性/正文/日志位置、源码保留式局部编辑、稳定 ID 识别 | 无 |
| `internal/model` | SourceRef、Node/File 身份、内容范围、Kind、查询结果与覆盖状态等共享类型 | 无 |
| `internal/domain/<领域>` | 任务/项目、工作日志/时间线、问题/判断、关系/笔记等领域规则、查询聚合、操作前提与 D90 比较 | model、document/index 接口 |
| `internal/app` 或 `internal/operation` | 单目标 Saved→Live 重试/确认（D89–D96）、批量分组/部分成功/撤销恢复（D97–D101）、跨文件保存报告（D47） | domain、document、index |
| `internal/storage` 与适配器 | 原始业务记录和派生索引存储接口与实现；保持原始数据与索引隔离 | 标准库、数据库驱动 |
| `internal/adapter` | 文件监听/扫描、`emacsclient` 检测与原生清单（D109–D115）、AI/材料服务适配、外部命令 | 平台接口 |

### 依赖方向

```text
transport/lsp、transport/rpc
        ↓
     app/operation
        ↓
domain ─────────→ document
  ↓                  ↓
index ─────────→ org / model
  ↓                  ↓
storage / platform adapters
```

- `transport` 负责协议 DTO 转换，不承担业务规则和存储实现细节。
- `domain` 不导入 `transport`、`jsonrpc` 或 Eglot 相关代码。
- `document` 不依赖具体领域类型；领域通过文档服务接口和 SourceRef/版本操作文档。
- `index`、`document` 不反向依赖领域层。
- 存储、文件系统、`emacsclient`、AI 服务通过接口或适配器隔离；存储的具体选型仍待确认。
- 现有 `golib` 按 D33 重新评估，可有选择复用独立能力，不自动继承旧模块耦合。

## 验证切片（D124）

推荐顺序：**S1 → S2 → S3（S2 与 S3 可在 S1 后并行）→ S4 → S5**。

| 切片 | 范围 | 通过条件 |
|---|---|---|
| **S1 进程与双协议骨架** | 前台服务、两个 Unix 套接字、JSON-RPC 公共层、`memo/initialize`、`memo/reportOpenFiles`、`memo/cancel`、断线重连、LSP 端点和 Eglot `:process` 连接 | D120–D123 验收原型；Emacs 可从 scratch Buffer 调用 Memo RPC，同时 Eglot 可连接 LSP 端点；一个连接断开不影响另一连接和进程 |
| **S2 只读索引与领域查询** | Org 解析、统一 Node 索引、Saved 查询、任务/项目/日志/时间线基础查询、覆盖状态、增量与全量重建等价 | 真实 Org 样例的 Saved 查询符合预期；重建后结果一致；覆盖缺口报告符合 D78–D86 |
| **S3 文档 Live 协作与 Eglot 适配** | 文档会话/批次/令牌/Live 快照、版本等待与取消、立即发送、撤销后全文恢复、间接 Buffer 归一化与全文回退、Eglot 适配模块 | D37、D38、D101、D103、D105、D116–D119 的组合原型验收 |
| **S4 写入安全闭环** | 单目标修改 D87–D96、`memo/applyEdit` 令牌校验、批量分组/部分成功/组内撤销 D97–D101、跨文件保存 D47 | 只写一次、保留草稿、冲突拒绝、回滚与报告正确；打开文件回写和未打开文件写入路径均可检验 |
| **S5 存储隔离、重建与外部适配** | 原始数据与派生索引隔离、异步索引/扫描兜底、重建双索引切换、备份恢复、AI 会话与材料适配 | 清空派生索引后从原始数据重建得到一致结果；索引失败不阻止原文保存；外部适配遵循授权边界 |

验收条目见 [Go 后端模块与切片验收（D124）](interaction.md#go-后端模块与切片验收d124待实现)。

## S1 进程与双协议骨架细化（D125）

### 包结构

```text
cmd/memo/main.go
internal/config/config.go
internal/socket/unix.go
internal/jsonrpc/conn.go
internal/jsonrpc/protocol.go
internal/transport/rpc/server.go
internal/transport/rpc/protocol.go
internal/transport/lsp/server.go
internal/transport/lsp/protocol.go
```

S1 暂不实现 document、index、domain、storage 业务逻辑，测试使用内存桩。

### JSON-RPC 底层与分发

使用 `github.com/sourcegraph/jsonrpc2 v0.2.5`（MIT，Go 1.12），保留现有 Go 1.23.4 基线。`internal/jsonrpc` 在其上封装：

- 通知在读取循环中串行按序处理，保证 LSP 文档通知不乱序；
- 请求在独立 goroutine 中并发处理，响应按请求 ID 关联；
- 按 ID 注册取消函数，`memo/cancel` 取消对应上下文；
- 响应写入串行化；
- 连接关闭取消全部在途请求，迟到响应丢弃；
- 消息大小上限可配置，首版默认 16 MiB。

未采用 `creachadair/jrpc2 v1.3.6`，因其要求 Go 1.26。

### 配置与套接字

配置优先级：

1. 命令行 `--rpc-socket`、`--lsp-socket`；
2. 环境变量 `MEMO_RPC_SOCKET`、`MEMO_LSP_SOCKET`；
3. 默认 `${XDG_RUNTIME_DIR}/memo/memo.sock`、`${XDG_RUNTIME_DIR}/memo/lsp.sock`；
4. `XDG_RUNTIME_DIR` 未设置且无覆盖时启动报错。

`internal/socket` 统一实现 D122、D123 的权限、活动实例检查、失效套接字清理、异常保护和退出清理；两个监听器任一失败时停止另一个并清理。

### 实现状态（原型）

集成实现：`cmd/memo` 按配置打开原始数据根与索引管理，启动初始同步与周期扫描/核对并订阅文档保存事件更新索引；`internal/api` 按 D130 注册业务 RPC 方法（查询/修改/批量/差异）；`internal/domain` 操作按 D131 提供首批操作字段；`elisp/memo.el` 作为 Emacs 入口加载 Memo 模块并提供 `memo-mode`/`C-c m` 命令前缀；`elisp/memo-rpc.el` 使用 `jsonrpc.el` 实现握手、打开清单上报、请求超时/取消、断线状态与指数退避重连；`elisp/memo-ui.el` 提供任务视图（完成、状态切换、视图内转项目、截止日期展示、状态/项目过滤与确认流程、专注视图入口）、候选视图（候选任务/项目展示与转正）、时间线视图（日期/项目/任务/标签过滤与分页）、项目树视图、诊断视图（任务/项目类型-状态冲突、任务下项目违规、重复 Org ID、未知 KIND 诊断）、覆盖状态详情视图、源位置跳转、当前标题关系补写、候选转正与任务转项目命令；`internal/domain/content` 提供 Direct/Record/Subtree 内容范围计算，并通过临时 RPC `memo/index/sync|rebuild` 与 Emacs `memo-ui-sync`/`memo-ui-rebuild` 命令（运行期间显式恢复索引）；临时 RPC `memo/query/record` 与 Emacs 记录视图（`memo-ui-record`，任务视图 `v`）展示 Record 片段与排除记录；任务专注视图（`memo-ui-task-focus`，任务视图 `f`）聚合任务计划日期/属性、记录内容、子任务与按任务过滤的时间线，并提供完成/状态切换/添加进度操作：按独立记录边界（Project/Task/Worklog/Journal/Question/Judgment/Note）排除嵌套记录并返回不连续片段与排除项（D56–D58、D67）；未知 KIND 暂按普通节点处理，默认策略仍待开放问题确认。`internal/domain/relation` 提供 `Query` 语义关系正反向查询（`incoming`/`outgoing`，目标缺失/重复状态，普通 `id:` 与未注册类型过滤）与临时 RPC `memo/query/relations`；`memo-ui.el` 提供 `memo-ui-relations` 关系视图（来源跳转、目标解析与状态）；`internal/domain/journal`、临时 RPC `memo/query/journals` 与 Emacs 日记创建/浏览命令（`memo-ui-add-journal`、`memo-ui-journals`，候选 `CREATED` 日期）；`internal/domain/search` 与临时 RPC `memo/query/search` 提供 Saved 子串搜索原型（标题/正文/属性/标签/链接，可选 kind/tag/limit），`memo-ui.el` 提供搜索结果视图与 D96 按需版本差异视图与本地添加工作进度命令（Org 标题与任务视图入口，后者自动关联 TARGET_ID）以及本地创建正式任务/项目命令（`memo-ui-add-task`/`memo-ui-add-project`，生成 Org ID 并写入 KIND）（原型使用 `OCCURRED`/`CREATED`/`TARGET_ID` 候选字段与 `org-id-new` 生成 ID，保存后经扫描/保存事件更新索引）。`internal/domain/task` 还提供 `task.set-state` 通用状态切换原型操作（`TODO`/`DOING`/`WAITING`/`DONE`/`CANCELLED`）、`node.promote` 原型操作（已有 ID 的任务/项目候选写入 KIND）与 `task.convert-project` 原地转项目操作（校验任务祖先/项目后代，修改 KIND、TODO 状态并清除 NEXT）；`memo-ui.el` 相应提供 `memo-ui-promote-node` 与 `memo-ui-convert-to-project` 命令，并注册 Memo Org TODO 关键字。对应的联调脚本为 `elisp/test/run-rpc-test.sh`（含服务端退出后自动退避重连、重启后重新握手与清单上报）、`elisp/test/run-ui-test.sh` 与 `elisp/test/run-e2e-test.sh`（真实 Go 服务 + Eglot + Memo RPC + UI 全链路：草稿保留、Live 回写、确认流程与保存后索引更新）。

S5 原型位于 `internal/config`（数据根/索引根优先级）、`internal/storage/raw`（`records/<domain>/<id>.json` 单记录版本原子写入、内容寻址 blob）与 `internal/storage/session`（D76/D129 候选会话存储：JSONL 会话条目、按顺序材料 blob 引用、独立版本化人工结论）与 临时会话 RPC `memo/session/list|load|conclude` 与 Emacs 会话列表/详情/人工结论编辑视图；`internal/app/ai.go`（受控提交编排：显式选材校验、调用前记录不可变材料与用户条目、原始回复追加、同一提交项重试去重）、`internal/index`（管理代号目录、`Observe` 合并更新、后台退避重试、SQLite 代号重建与查询引用切换、覆盖与作用域状态、原始记录索引）及 `internal/adapter`（文件扫描、`emacsclient` 探测与原生清单、AI/材料授权最小边界）；测试覆盖清空索引重建一致、备份恢复、扫描/重试/版本竞争、重建切换与旧代号清理、失败保留旧索引及外部适配失败语义。

S4 原型位于 `internal/domain/op`（`Check`/`Compare`/`Plan` 契约）、`internal/domain/task/ops.go`（任务完成）、`internal/domain/relation/ops.go`（关系链接补写）、`internal/app`（单目标 Saved→Live 重试/确认/D94 确认后比较、批量分组部分成功与跨文件报告、D96 版本差异）及 `internal/document`（`memo/applyEdit` UTF-32 换算与在途门控、D91 原版本缓存、未打开文件原子替换、恢复等待）；`internal/transport/lsp` 实现 `document.EditorClient` 发出服务端 `memo/applyEdit` 请求。测试覆盖 D87–D103、D47、D110 的写入闭环、一次性重试、草稿保留与持久化状态。

S3 原型位于 `internal/document`（会话令牌、不可变快照、版本等待/取消、D101 恢复等待、解析缓存、保存事件）与 `internal/transport/lsp`（`memo/documentSession` 下发、文档生命周期接入）；`elisp/memo-eglot-adapter.el` 集中封装 D119 内部接口，`elisp/test/run-adapter-test.sh` 通过模拟 LSP 服务验证立即发送、间接视图全文同步、撤销后全文恢复与 `memo/applyEdit` 校验/回滚。

S2 原型位于 `internal/org`（子集解析器）、`internal/model`、`internal/index`（MemoryStore/SQLiteStore）、`internal/domain/{task,timeline,outline}` 与 `cmd/memo-index` 临时 CLI；测试覆盖中文/emoji/CRLF、块内标题、字节范围、抽屉/计划/LOGBOOK/链接、增量与全量重建一致、解析失败保留旧索引、任务/项目树/候选/诊断、工作日志归属与时间线筛选、完成事件与 CLOSED 回退。

S1 原型已位于仓库根模块：`cmd/memo`、`internal/config`、`internal/socket`、`internal/jsonrpc`、`internal/transport/{rpc,lsp}`，单元测试覆盖 D125 协议与并发/取消/超限行为；已用 Emacs 31.1 `jsonrpc.el` 和 Eglot 公开 `:process` CONTACT 与真实二进制联调，SIGTERM 清理套接字、重复启动拒绝和 Eglot 断开不影响服务均已验证。

### 最小协议行为

- Memo RPC：`memo/initialize`（协议版本 1，不兼容返回 `-32602` 且 `data` 含 `{"supported":[1]}`）、`memo/reportOpenFiles`（校验绝对路径，按连接保存，返回 `{}`）、`memo/cancel`（按 ID 取消）。
- LSP：`initialize` 返回 `positionEncoding: "utf-32"`、`textDocumentSync: {openClose: true, change: 2, save: true}` 和服务信息；处理 `initialized`；`shutdown`/`exit` 只结束当前连接；接受 `didOpen`、`didChange`、`didClose`、`didSave` 并保持连接内最小文档状态和版本顺序。S1 不生成 Live 快照、不发送 `memo/documentSession`、不处理 `memo/applyEdit`。

## S5 存储隔离、重建与外部适配接口（D129）

### 目录与配置

- 原始数据根默认 `${XDG_DATA_HOME:-~/.local/share}/memo`：`records/<domain>/...` 保存独立业务原始记录，`blobs/sha256/<hash>` 保存不可变材料快照。
- 派生索引根默认 `${XDG_CACHE_HOME:-~/.cache}/memo/index`：`active` 为当前索引代号指针，`index-<generation>.sqlite` 为各代号 SQLite。
- 覆盖优先级：命令行 `--data-dir`、`--index-dir` > 环境变量 `MEMO_DATA_DIR`、`MEMO_INDEX_DIR` > 默认路径。Org 文件保留原路径，不复制进数据目录。
- 原始记录写入同目录临时文件，`fsync` 后重命名；blob 按哈希写一次。备份复制 Org 文件、原始数据根和配置，排除索引根；首版不提供专用备份工具。索引根被清空后报告尚未就绪并重建。

### 原始记录接口

`internal/storage/raw` 提供按领域 `Get`、带预期版本的 `Put`、完整枚举 `Enumerate`（记录 ID 与版本）以及 `PutBlob`/`GetBlob`。独立记录版本为单条记录内递增整数，随内容原子写入；只有完整枚举成功才认定记录已删除。

AI 会话候选：会话目录内 JSONL 保存用户输入、实际提交材料引用与顺序、范围、原始回复；人工结论单独文件并独立版本化，不覆盖原始回复；材料通过内容寻址 blob 引用。具体消息与元数据字段待 A1（D76）。

### 索引更新、重试与覆盖

- 来源版本：Org 为保存内容 SHA-256；独立记录为 `(recordID, 版本整数)`；删除仅在确认不存在后交接。
- `internal/index` 的 `Observe` 接收来源身份、版本和变更类型（新增/更新/删除）的集合，按来源合并为最新所需版本。工作协程读取来源并在提交前核实版本（D81），事务内替换该来源记录并提交版本；失败保留上次成功结果并标记过期。
- 无持久化队列：待更新 = 最新已知保存版本与已索引版本之差，重启靠启动扫描（D79）与记录枚举（D80）恢复。
- 后台按来源指数退避（初版 1 秒起、翻倍、上限约 60 秒，可配置），不受 D92 限制。扫描与枚举间隔默认可配置为 30 秒、60 秒。首版扫描每次全量计算哈希，不依赖 mtime/size 捷径。
- 覆盖状态按来源记录已索引/过期（原因）/错误，查询按范围汇总为完整、含过期来源、重建中、尚未就绪（D85）。

### 全量重建与切换

- 每次构建使用新代号与独立 SQLite 文件；查询入口持有当前代号并引用计数，在途查询用完旧代号后释放文件。
- 触发：启动时索引缺失、结构或解析规则版本不匹配、显式重建请求。
- 重建期间旧索引继续服务并报告重建中；记录重建开始后每个来源的最新所需版本或删除为待补齐集合。新索引扫描与枚举完成后，待补齐集合补齐且各来源等于最新所需版本时，在“接收变更与切换共用一次锁”内再次确认并交换当前代号；切换前变化先补齐，切换后变化路由新索引；补齐失败保留旧索引。无可用旧索引时查询明确返回尚未就绪。
- 运行中外部清空索引不保证即时感知；写失败报告索引不可用，通过显式重建或重启恢复。

### 外部适配边界

- `internal/adapter` 定义文件监听/扫描、`emacsclient` 检测与原生清单、AI 会话与材料服务接口；S5 用测试替身和受控最小实现验证。
- 检测失败视为状态未知（D109），不自动启动 Emacs；目录不可读保留旧索引并报告不完整。
- A1–A3 决定前，AI 与材料适配只处理用户显式选材和人工保存的会话，不自动查全库、不发未授权内容、不执行外部命令。调用前先把实际提交材料写入不可变 blob 并记录来源，失败重试按同一提交项去重。Foliole MCP 等具体集成仅保留接口，待按版本验证后接入。

验收见 [S5 存储隔离、重建与外部适配验收（D129）](interaction.md#s5-存储隔离重建与外部适配验收d129待实现)。
