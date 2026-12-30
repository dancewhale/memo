# 技术方案：Memo RPC 协议与传输

[核心总体架构](../core.md) · [决策登记表](../decisions.md) · [需求基线](../PIM-Requirements.md) · [交互与可编程扩展](interaction.md)

## 协议与传输（D120）

业务能力通过独立的 Memo RPC 连接调用，与 LSP 文档协作分离。协议采用 JSON-RPC 2.0，消息使用 UTF-8 JSON 编码，并使用与 LSP 相同的消息头：

```text
Content-Length: <字节数>\r\n
\r\n
<JSON 对象>
```

传输使用本机 Unix 域套接字：

- Go 服务负责创建、监听、权限设置和退出清理；
- 默认路径为 `${XDG_RUNTIME_DIR}/memo/memo.sock`，路径可配置；
- 套接字目录和文件仅允许当前用户访问；
- Emacs 仅作为客户端连接，不启动或停止 Go 服务；
- 一个监听套接字接受多个客户端连接；
- 单连接断开不影响其他客户端连接和 LSP 会话。

## 消息约定

- 自定义方法使用 `memo/` 命名空间，避免与 JSON-RPC 保留方法和 LSP 方法混淆。
- 请求携带 JSON-RPC `id`；响应通过同一 `id` 匹配。
- 请求与通知支持双向发送；业务通知不需要响应。
- 协议级错误使用 JSON-RPC 标准错误对象：`code`、`message`、`data`。
- 业务错误放在 `error.data` 中，具体业务字段由对应领域接口定义。
- 暂不在此文件中固定所有方法的字段结构；各请求和结果的编码在接口设计中补充。

## 两端实现

### Emacs

复用 Emacs 31 内置 `jsonrpc.el`：

- 使用本地套接字建立网络进程，再包装为 `jsonrpc-process-connection`；
- 使用其请求、响应、通知、超时、取消和错误分派机制；
- 不自行编写 JSON 解析、消息分帧和请求 ID 管理；
- 业务层通过 Memo RPC 连接对象调用方法，不直接依赖 LSP 或 Eglot 连接。

### Go

选用 `github.com/sourcegraph/jsonrpc2 v0.2.5`（MIT，Go 1.12，支持 `VSCodeObjectCodec` 的 `Content-Length` 封装和双向请求/通知），保持现有 Go 1.23.4 基线（D125）。`creachadair/jrpc2 v1.3.6` 因要求 Go 1.26 未作为首版选择。

在 `internal/jsonrpc` 中封装：通知按接收顺序串行处理，请求并发处理，按请求 ID 取消，响应写入串行化，连接关闭取消全部在途请求；首版消息大小上限默认 16 MiB，可配置。

## 本地验证

2026-12-29，在 Emacs 31.1 批处理环境使用 Python 在 `AF_UNIX` 套接字上模拟 JSON-RPC 2.0 服务：

- `make-network-process :family 'local :service PATH` 建立本地连接；
- `jsonrpc-process-connection` 包装后执行同步请求，中文和 emoji 文本往返一致；
- 客户端通知正确送达服务端；
- 异步请求超时后收到超时回调；
- 请求未知方法收到标准 `jsonrpc-error`，错误码 `-32601`。

未验证：真实 Go 服务、Go JSON-RPC 库行为、多客户端并发、断线重连、请求取消端到端、长文本和大结果性能、套接字路径权限与服务启动清理。

## 连接生命周期与取消（D121）

### 握手与版本协商

Emacs 建立连接后首先发送：

```json
{
  "jsonrpc": "2.0",
  "id": 1,
  "method": "memo/initialize",
  "params": {
    "protocolVersion": 1,
    "client": { "name": "memo-emacs", "version": "..." }
  }
}
```

Go 成功响应：

```json
{
  "protocolVersion": 1,
  "server": { "name": "memo", "version": "..." }
}
```

协议版本为整数，首版为 1；不兼容变更递增主版本。版本不匹配时 Go 返回错误（建议 `-32602`，`data` 说明支持的版本），Emacs 报告不兼容并不发送业务请求。握手不依赖 LSP，完成前连接不就绪。

### 重连清单上报

握手成功后，Emacs 立即发送：

```json
{
  "jsonrpc": "2.0",
  "id": 2,
  "method": "memo/reportOpenFiles",
  "params": {
    "files": [
      { "path": "/home/user/notes/work.org" }
    ]
  }
}
```

- 每次连接或断线重连都重新握手和上报；
- `files` 只包含访问文件的基础 Buffer，按 D115 真实路径去重，保留当前访问路径的绝对路径；
- Go 按 D113 解析真实路径，异常按 D114 处理，成功返回 `{}`；
- 握手和清单上报都成功后连接才标记为就绪；失败或版本不兼容时保持未就绪并触发重连；
- 多客户端各自独立握手和上报，清单合并保护规则仍待确认。

### 请求取消

```json
{
  "jsonrpc": "2.0",
  "method": "memo/cancel",
  "params": { "id": 15 }
}
```

- Emacs 在请求超时或用户取消（`C-g`、`cancel-on-input`）时发送；
- Go 取消对应请求上下文，停止 D102 等待或后续处理；已取消请求不得继续执行修改；
- 迟到响应由 Emacs 丢弃；取消不影响其他请求和连接。

### D102 等待时限

首版可配置工程默认值：

- Go 等待指定文档会话和版本就绪：默认 2 秒；超时返回同步未完成，不消耗 D92 自动重试次数；
- Emacs 业务请求默认超时：10 秒，长于 Go 等待超时，使 Go 能正常返回同步未完成；
- 等待期间版本推进、会话变化或收到取消时立即结束。

## 服务管理、套接字配置、断线与多客户端（D122）

### 服务管理

Linux / systemd 环境以用户服务 `memo.service` 为参考：

- systemd 负责启动、停止和异常重启；建议 `Restart=on-failure` 和短重启间隔；
- Go 以前台进程运行，不自行守护化，不写 PID 文件或运行锁；日志输出到标准错误，由 journald 收集；
- 收到 SIGTERM/SIGINT 时优雅关闭并清理自己创建的套接字；
- 不使用 socket activation，避免 Emacs 连接套接字间接启动 Go，违反 D36；
- Go 不检查 systemd 状态；其他环境可用等价进程管理者。

### 套接字路径

Go 与 Emacs 共用解析规则：

1. `MEMO_RPC_SOCKET` 环境变量或配置项优先；
2. 否则使用 `${XDG_RUNTIME_DIR}/memo/memo.sock`；
3. `XDG_RUNTIME_DIR` 未设置且无显式覆盖时明确报错，不静默使用 `/tmp` 固定路径。

Go 创建父目录权限 `0700`、套接字权限 `0600`。启动时若路径已存在：可连接说明服务运行中，拒绝重复启动；连接被拒绝视为失效套接字，可清理后监听；无权限或路径异常时报错退出，不自动删除。正常关闭只清理本进程创建的套接字。Emacs 只连接不创建套接字。

### 断线恢复

Emacs 状态包括 `disconnected`、`connecting`、`ready`：

- 检测到连接关闭后立即标记未就绪，取消本地等待并终止在途业务请求，不排队、不重放旧请求；
- LSP 会话不受影响；
- 指数退避重连，初始约 1 秒、每次翻倍、上限约 30 秒，可配置，成功后重置；
- 每次重连重新执行 `memo/initialize` 和 `memo/reportOpenFiles`；
- 重连期间业务调用返回 Memo RPC 不可用。

Go 在单个 Memo RPC 连接断开时取消该连接的在途请求、清除其临时状态和打开清单，保持服务、其他连接和 LSP 会话运行。

### 多客户端打开清单

Go 按 Memo RPC 连接保存打开文件声明：

- 每次 `memo/reportOpenFiles` 替换该连接此前清单；
- 连接断开时移除该连接清单；
- 文件保护集合取所有仍连接客户端清单、活跃 LSP 文档会话和状态未知文档的并集；
- 任一来源认为文件打开或状态未知时禁止独立写盘，所有来源确认未打开才允许独立校验写入；
- 后到清单不得把已有就绪 Live 快照的文档退回等待同步状态；
- 多客户端同时编辑同一文件时的 Live 会话选择和 LSP/RPC 关联仍待后续确认。

## 验收与后续

验收见 [业务 RPC 协议验收（D120）](interaction.md#业务-rpc-协议验收d120待实现)、[Memo RPC 连接与请求生命周期验收（D121）](interaction.md#memo-rpc-连接与请求生命周期验收d121待实现) 和 [Memo RPC 服务与重连验收（D122）](interaction.md#memo-rpc-服务与重连验收d122待实现)。

以下内容另行确认：

- 多客户端同时编辑同一文件的 Live 会话选择和 LSP/RPC 关联；
- D102 等待时限默认值的实测调整。

LSP 端点使用独立 Unix 套接字并由 Eglot 连接已有 Go 服务，见 D123。

## 业务 RPC 方法与字段（D130）

在 D120–D125 的连接生命周期上，业务方法沿用 JSON-RPC 2.0 与 `memo/` 命名空间，协议版本仍为 1。查询、修改与差异调用把业务状态（含拒绝、跳过、待确认、失败）放在正常 `result` 中；JSON-RPC error 仅用于协议错误、参数结构无法解析、未知方法或内部错误。结果不包含展示文案。

### 查询

| 方法 | 参数 | 结果 |
|---|---|---|
| `memo/query/outline` | 无 | `{outline, coverage}`，大纲节点包含 `node`、`file`、`children` |
| `memo/query/tasks` | 无 | `{tasks, taskCandidates, projects, projectCandidates, projectTrees, diagnostics, coverage}` |
| `memo/query/timeline` | 可选 `date`、`from`、`to`、`projectOrgId`、`taskOrgId`、`tag` | `{entries, coverage}`，条目 `kind` 为 `worklog` 或 `completion`；完成事件含 `occurrenceId`（D138） |
| `memo/query/coverage` | 可选 `scope`（Org 真实路径或 `record:domain/id` 数组） | `{coverage}` |

覆盖状态取值为 `complete`、`partial`、`rebuilding`、`not_ready`，问题来源包含状态与原因。索引未就绪或重建中仍返回正常结果和对应覆盖状态。日期筛选使用 YYYY-MM-DD 闭区间；无日期过滤时包含日期未知条目，有日期过滤时排除。

### 修改与差异

- `memo/modify`：参数为 D128 绑定结构；返回 D128 结果（`category`、`reason`、`persistence`、`confirmation`、`readBasis`）。绑定字段：`operation`、`target{kind,orgId?,nodeSeq?}`、`realPath`、`accessPath?`、`readMode`（`saved`/`live`）、`savedHash?`、`session?{session,version}`、`params?`、`preconditions?`、`confirm?`、`basisHash?`。
- `memo/modifyBatch`：参数 `{items:[Bind]}`，返回 `{items:[Result], documents:[DocumentReport]}`；文档报告字段为 `realPath`、`status`（`persisted`/`buffer-only`/`save-failed`/`failed`/`rejected`/`not-modified`）、`reason?`、`appliedItems`。
- `memo/diff`：参数 `realPath`、`originalHash`、`confirmHash`，返回 `originalAvailable`、`confirmAvailable`、`currentChanged`、`currentHash`、`reason`、`diff`、`confirmContent`；不可用时用 `confirm-unavailable` 或 `original-unavailable`。

原因码集合与 D128/D130 一致。Emacs 客户端 `elisp/memo-rpc.el` 封装以上方法与 D121/D122 生命周期。

### 首批操作字段（D131）

- `task.complete`：无参数；必要前提 `preconditions.expectedState` 必填并等于当前任务 TODO 状态，`KIND` 必须为 `task`；比较 `title`、`kind`、`todoKeyword`；仅将 TODO 关键字替换为 `DONE`。
- `relation.add`：参数 `relation`（`memo-material-for`、`memo-supports`、`memo-counters`、`memo-judgment-for`）、`targetOrgId`、可选 `description`（不含方括号）；同关系同来源同目标已存在时 `duplicate`；比较 `title`、`kind`；在直接正文末尾追加关系链接并补齐换行。
- `task.set-state`（D132）：参数 `state` 为 `TODO`/`DOING`/`WAITING`/`DONE`/`CANCELLED`；必要前提 `preconditions.expectedState` 必填且匹配当前状态，`KIND` 必须为 `task`；比较 `title`、`kind`、`todoKeyword`；仅替换 TODO 关键字，目标状态与当前相同返回 `already-done`。
- `node.promote`（D132、D134）：参数 `kind`（`task`/`project`）；必要前提 `preconditions.expectedState` 必填且匹配当前状态，候选 `KIND` 为空；目标用已有 `orgId`，缺 ID 候选可用绑定版本内的临时 `nodeSeq`；比较 `title`、`kind`、`todoKeyword`；在同一计划中写入 `KIND`，缺 ID 时生成 UUID 并补写 `:ID:` 属性。
- `memo/index/sync` / `memo/index/rebuild`（原型，字段待正式确认）：触发当前配置 Org 根与原始记录域的按需同步或全量重建，返回 `{started, reason?, coverage}`；重建进行中返回 `started: false, reason: "rebuild-in-progress"`。
- `memo/session/list` / `memo/session/load` / `memo/session/conclude`（D133，字段待 A1 确认）：列出原始会话记录、读取 JSONL 条目与人工结论、保存带预期版本的人工结论（版本冲突返回 `saved: false, reason: version-conflict`）。
- `memo/query/nodes`（D133）：参数 `kind` 必填，可选 `tag`、`limit`（默认 100）；返回 `{kind, items:[{node, file}], coverage}`。
- `memo/query/record`（D133）：参数 `realPath`、`orgId`；按 Saved 文件解析并返回节点 Direct/Record/Subtree 字节范围、Record 文本片段与排除的独立记录列表（D56–D58、D67）。
- `memo/query/journals`（D133、D136）：可选参数 `date`、`from`、`to`、`tag`；返回 `{items, coverage}`，条目为 `KIND: journal` 节点及其文件与归类日期（优先 `DATE`，缺失回退 `CREATED`），按日期/时间排序。
- `memo/query/search`（D133）：参数 `query` 必填，可选 `kind`、`tag`、`limit`（默认 50）；返回 `{items, coverage}`，按标题/直接正文/属性/标签/链接做大小写不敏感子串匹配并返回命中字段与正文片段；正文取自 Saved 文件字节（不搜索未保存编辑），中文分词索引与性能仍按 T3 待验证。
- `memo/query/relations`（D133）：参数 `orgId` 必填，可选 `relation` 与 `direction`（`incoming`/`outgoing`/`both`，默认 `both`）；返回 `{items, coverage}`，条目含方向、已注册 `memo-*` 关系类型、来源节点位置、目标 Org ID、解析到的目标节点与 `ok`/`missing`/`ambiguous` 状态。普通 `id:` 链接与未注册 `memo-` 类型不计入（D61–D63）。
- `task.convert-project`（D132、D135）：无参数；必要前提 `preconditions.expectedState` 必填且匹配当前任务状态，`KIND` 为 `task`，无正式任务祖先（D53）且无项目后代；比较 `title`、`kind`、`todoKeyword`；原地将 `KIND` 改为 `project`、TODO 状态改为 `PROJ` 并移除 `NEXT` 与 `AVAILABLE_FROM` 整行属性。

验收见 [业务 RPC 与首批操作字段验收（D130、D131）](interaction.md#业务-rpc-与首批操作字段验收d130d131原型已实现)。

