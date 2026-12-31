# 技术规范：传输协议与接口

[核心总体架构](../core.md) · [决策登记表](../decisions.md) · [需求基线](../requirements.md) · [文档协作](documents.md) · [后端模块](backend.md) · [实现状态](../status.md)

本文定义 Go 服务与 Emacs 之间的两个独立端点：LSP 文档协作端点与 Memo RPC 业务端点，包括传输、生命周期、协议方法、业务方法字段和操作约定。

## 1. 总体约束

- 两个端点由同一单进程 Go 服务监听不同 Unix 域套接字；共享进程内文档服务与领域服务，但业务 RPC 不依赖 LSP 初始化、当前 Buffer 或 LSP 连接保持。
- Emacs 只作为客户端连接，不启动或停止 Go 服务；Go 负责创建、权限设置和清理套接字。
- 协议底层采用 JSON-RPC 2.0，UTF-8 JSON，消息头使用与 LSP 相同的 `Content-Length: <字节数>\r\n\r\n<JSON>` 封装。
- 自定义方法使用 `memo/` 命名空间；请求携带 JSON-RPC `id`，通知无 `id`；协议级错误使用标准 JSON-RPC 错误对象（`code`/`message`/`data`），业务错误细节放在 `error.data`。
- 首版消息大小上限默认 16 MiB，可配置；Go 侧使用 `sourcegraph/jsonrpc2 v0.2.5` 并由 `internal/jsonrpc` 封装，保持 Go 1.23.4 基线；Emacs 复用内置 `jsonrpc.el`，不自写 JSON 编解码或分帧。
- `internal/jsonrpc` 语义：通知按接收顺序串行处理；请求在独立 goroutine 并发处理，响应按 ID 关联；支持按请求 ID 取消；响应写入串行化；连接关闭取消全部在途请求；消息超限时关闭连接。

## 2. 套接字与服务管理

两个端点的套接字路径、全部配置参数与默认值见 [backend.md](backend.md#2-配置与运行)（已由 `MEMO_RPC_SOCKET`/`MEMO_LSP_SOCKET` 或 `--rpc-socket`/`--lsp-socket` 覆盖 `${XDG_RUNTIME_DIR}/memo/memo.sock` 与 `lsp.sock`）。

- 路径优先级：命令行参数 > 环境变量 > 默认路径；`XDG_RUNTIME_DIR` 未设置且两个路径均无覆盖时启动报错，不静默使用 `/tmp` 固定路径。
- Go 创建套接字父目录权限 `0700`、套接字权限 `0600`。启动时路径已存在且可连接则拒绝重复启动；连接被拒绝视为失效套接字可清理后监听；无权限或路径异常时报错退出，不自动删除。
- 正常关闭（`SIGTERM`/`SIGINT`）优雅清理本进程创建的套接字；两个监听器任一个失败时清理另一个。
- 服务由外部进程管理器（如 systemd 用户服务）前台运行，日志输出到标准错误；不自行守护化、不写 PID 文件或运行锁，不使用 socket activation；`Restart=on-failure` 由进程管理者负责。
- Go 不检查 systemd 状态；其他环境可使用等价进程管理者。

## 3. Memo RPC 连接生命周期

### 3.1 握手与版本协商

连接建立后 Emacs 首先发送：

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

Go 成功返回：

```json
{
  "protocolVersion": 1,
  "server": { "name": "memo", "version": "..." }
}
```

- 协议版本为整数，首版为 1；不兼容变更递增主版本。
- 版本缺失或不匹配返回 `-32602`，`data` 包含 `{"supported":[1]}`；Emacs 报告不兼容且不发送业务请求。
- 握手不依赖 LSP；完成并成功上报打开清单前连接不就绪。

### 3.2 重连清单上报

握手成功后 Emacs 发送：

```json
{
  "jsonrpc": "2.0",
  "id": 2,
  "method": "memo/reportOpenFiles",
  "params": {
    "files": [ { "path": "/home/user/notes/work.org" } ]
  }
}
```

- 每次连接或断线重连都重新握手并重新上报；`files` 只包含访问文件的基础 Buffer，按真实路径去重，保留当前访问路径的绝对路径（D115）；无文件 Buffer 和间接 Buffer 重复项不包含。
- Go 校验非空绝对路径，拒绝非法参数；解析真实路径并按 D113/D114 处理；成功返回 `{}`。
- Go 按连接保存清单，后续上报替换该连接此前清单，连接断开移除；文件保护规则见 [documents.md](documents.md#5-协作状态与写保护)。
- 握手和清单上报都成功后 Emacs 标记连接就绪；失败保持未就绪并触发重连。

### 3.3 请求取消

```json
{
  "jsonrpc": "2.0",
  "method": "memo/cancel",
  "params": { "id": 15 }
}
```

- Emacs 在请求超时、用户取消（`C-g`、`cancel-on-input`）时发送；Go 取消对应请求上下文，停止 D102 等待或后续处理，已取消请求不得继续执行修改。
- 迟到响应由 Emacs 丢弃；取消不影响其他请求和连接。

### 3.4 等待时限

- Go 等待指定文档会话和版本就绪默认 2 秒；超时返回同步未完成，不消耗 D92 自动重试次数。
- Emacs 业务请求默认超时 10 秒（长于 Go 等待超时），通过 `memo-rpc-request-timeout` 可配置；Go 等待时限可配置。
- 等待期间版本推进、会话变化或收到取消时立即结束。

### 3.5 断线恢复

- Emacs 连接状态：`disconnected`、`connecting`、`ready`（本地另有断开停止后的 `closed` 状态）。
- 检测到连接关闭立即标记未就绪，取消本地等待并终止在途业务请求，不排队、不重放旧请求；LSP 会话不受影响。
- 指数退避重连：初始约 1 秒、每次翻倍、上限约 30 秒，可配置，成功后重置；每次重连重新握手与上报清单；重连期间业务调用明确返回不可用。
- Go 在单个 Memo RPC 连接断开时取消该连接在途请求、清除其临时状态和打开清单，保持服务、其他连接与 LSP 会话。

### 3.6 多客户端

- 一个监听套接字接受多个客户端；各自独立握手、上报清单，连接断开互不影响。
- 打开文件保护取所有仍连接客户端清单、活跃 LSP 文档会话与状态未知文档的并集（见 [documents.md](documents.md)）。
- 多客户端同时编辑同一文件时的 Live 会话选择与 LSP/RPC 关联规则见[开放问题](../open-questions.md)。

## 4. LSP 端点

- 独立 Unix 套接字 `lsp.sock`；Eglot 通过公开 `(eglot-lsp-server . (:process FUNCTION))` CONTACT 形式连接已有 Go 服务；`FUNCTION` 建立本地进程连接；服务未启动时 Eglot 报告连接失败，不启动 Go 服务；无需修改 Eglot 源码或 Advice。
- 支持的最小标准 LSP 子集：
  - `initialize`：返回 `capabilities.positionEncoding: "utf-32"`、`textDocumentSync: {openClose: true, change: 2, save: true}` 与服务信息 `memo`；处理 `initialized`；
  - `textDocument/didOpen`：建立文档会话批次、生成令牌，并在同一连接发送 `memo/documentSession` 自定义通知；
  - `textDocument/didChange`：增量（UTF-32 范围）或全文更新，版本严格递增；
  - `textDocument/didSave`：触发保存事件桥接索引；
  - `textDocument/didClose`：结束文档批次并使令牌失效；
  - `shutdown`/`exit`：只结束当前连接，不影响 Go 服务、其他 LSP 连接或 Memo RPC；`exit` 关闭当前连接。
- 文档服务语义与令牌校验见 [documents.md](documents.md)。
- LSP 自定义通知：

```json
{
  "jsonrpc": "2.0",
  "method": "memo/documentSession",
  "params": {
    "textDocument": { "uri": "file:///home/user/work.org" },
    "session": "<token>"
  }
}
```

  Go 处理 `didOpen` 后在下发该通知；Elisp 收到前不发送依赖该文档的 Live 业务请求；收到后将令牌绑定到基础 Buffer，间接 Buffer 共用；找不到仍打开的基础 Buffer 时忽略。关闭、重开、断线重连和基础 Buffer 销毁时清除旧令牌（D117、D118）。

- LSP 自定义请求 `memo/applyEdit`：

```json
{
  "session": "<token>",
  "edit": {
    "documentChanges": [
      {
        "textDocument": { "uri": "file:///home/user/work.org", "version": 7 },
        "edits": [ { "range": {"start": {"line":0,"character":0}, "end": {...}}, "newText": "..." } ]
      }
    ]
  }
}
```

  只接受单份文档的 WorkspaceEdit；响应 `{"applied": true, "persistence": "persisted"|"buffer-only"|"save-failed"}` 或 `{"applied": false, "failureReason": "stale-session"|"version-mismatch"|"not-open"|"invalid-edit"|"apply-failed"}`；令牌/版本/编辑非法或应用失败时 Buffer 保持不变；应用、持久化回报、门控与恢复语义见 [documents.md](documents.md#7-memoapplyedit-的应用语义)。

- 多个 LSP 客户端连接并存，各自维护独立会话与打开批次；`shutdown`/`exit` 只结束该连接。

## 5. 业务 RPC 方法

### 5.1 约定

- 查询、修改与差异调用把业务状态（含拒绝、跳过、待确认、失败）放在正常 `result` 中；JSON-RPC error 仅用于协议错误、参数结构无法解析、未知方法或内部错误；结果不包含展示文案。
- 覆盖状态取值为 `complete`、`partial`、`rebuilding`、`not_ready`，并附不完整来源列表；索引未就绪或重建中仍返回正常结果和对应状态。
- 日期筛选使用 `YYYY-MM-DD` 闭区间；无日期过滤时包含日期未知条目，有日期过滤时排除。
- 修改请求绑定结构与结果分类见 [documents.md](documents.md#4-修改绑定与写前校验)。

### 5.2 查询方法

| 方法 | 参数 | 结果 |
|---|---|---|
| `memo/query/outline` | 无 | `{outline, coverage}`；大纲节点含 `node`、`file`、`children` |
| `memo/query/tasks` | 无 | `{tasks, taskCandidates, projects, projectCandidates, projectTrees, diagnostics, coverage}` |
| `memo/query/timeline` | 可选 `date`、`from`、`to`、`projectOrgId`、`taskOrgId`、`tag` | `{entries, coverage}`；条目 `kind` 为 `worklog` 或 `completion`；完成事件含 `occurrenceId`/`key`（D138） |
| `memo/query/coverage` | 可选 `scope`（Org 真实路径或 `record:domain/id` 数组） | `{coverage}` |
| `memo/query/relations` | `orgId` 必填；可选 `relation`、`direction`（`incoming`/`outgoing`/`both`，默认 `both`） | `{items, coverage}`；条目含方向、已注册 `memo-*` 类型、来源节点位置、目标 Org ID、解析到的目标节点与 `ok`/`missing`/`ambiguous` 状态；普通 `id:` 与未注册类型不计入 |
| `memo/query/search` | `query` 必填；可选 `kind`、`tag`、`limit`（默认 50） | `{items, coverage}`；大小写不敏感子串匹配标题/直接正文/属性/标签/链接，返回命中字段与正文片段；只搜索 Saved 文件字节 |
| `memo/query/journals` | 可选 `date`、`from`、`to`、`tag` | `{items, coverage}`；`KIND: journal` 节点、文件与归类日期（优先 `DATE`，缺失回退 `CREATED`），按日期/时间排序 |
| `memo/query/record` | `realPath`、`orgId` | 按 Saved 文件解析，返回节点 Direct/Record/Subtree 字节范围、Record 文本片段与排除的独立记录列表（D56–D58、D67） |
| `memo/query/nodes` | `kind` 必填；可选 `tag`、`limit`（默认 100） | `{kind, items:[{node, file}], coverage}` |

### 5.3 修改、批量与差异

- `memo/modify`：参数为 [documents.md](documents.md#41-绑定结构) 定义的 Bind 结构；返回 `category`、`reason`、`persistence`、`confirmation`、`readBasis` 等结果字段。
- `memo/modifyBatch`：参数 `{items:[Bind]}`；返回 `{items:[Result], documents:[DocumentReport]}`；文档报告字段 `realPath`、`status`（`persisted`/`buffer-only`/`save-failed`/`failed`/`rejected`/`not-modified`）、`reason?`、`appliedItems`。
- `memo/diff`：参数 `realPath`、`originalHash`、`confirmHash`；返回 `originalAvailable`、`confirmAvailable`、`currentChanged`、`currentHash`、`reason`、`diff`、`confirmContent`；不可用时用 `confirm-unavailable` 或 `original-unavailable`。
- 结果类别、原因码与持久化状态见 [documents.md](documents.md#64-结果模型)。

### 5.4 操作字段

操作名、参数与业务语义的规范位置如下；必要前提、比较字段与编辑语义定义在 [data-model.md](data-model.md) 对应章节，协议只传递参数与结果：

| 操作 | 参数 | 业务规范 |
|---|---|---|
| `task.complete` | 无 | [任务操作语义](data-model.md#53-任务操作语义) |
| `task.set-state` | `state`（`TODO`/`DOING`/`WAITING`/`DONE`/`CANCELLED`） | [任务操作语义](data-model.md#53-任务操作语义) |
| `node.promote` | `kind`（`task`/`project`） | [候选转正](data-model.md#33-候选转正) |
| `task.convert-project` | 无 | [任务层级与转项目](data-model.md#34-任务层级与转项目) |
| `relation.add` | `relation`、`targetOrgId`、可选 `description`（不含方括号） | [语义关系链接](data-model.md#72-语义关系链接) |

### 5.5 索引与会话方法

- `memo/index/sync` / `memo/index/rebuild`：触发当前配置 Org 根与原始记录域的按需同步或全量重建，返回 `{started, reason?, coverage}`；重建进行中返回 `started: false, reason: "rebuild-in-progress"`。
- 会话原始记录条目与材料引用字段以 [backend.md](backend.md#33-ai-会话原始存储) 为准；`memo/session/list`：列出原始会话记录摘要（`sessionId`、`version`）。
- `memo/session/load`：参数 `sessionId`；返回 JSONL 条目（`seq`、`submissionId`、`type`：`user-input`/`raw-reply`、`text`、`materials`）与独立人工结论及版本。
- `memo/session/conclude`：参数 `sessionId`、`text`、可选 `expectedVersion`；保存带预期版本的人工结论；版本冲突返回 `saved: false, reason: "version-conflict"`。
- 会话消息与元数据的具体字段见[开放问题](../open-questions.md)；AI 授权边界见 [integrations.md](integrations.md)。

## 6. 验收要点

- **协议基础**：经 Unix 套接字使用 JSON-RPC 2.0 + Content-Length；中文、emoji、长文本往返一致；通知送达；未知方法返回 `-32601`；业务错误在 `error.data`；Emacs 使用 `jsonrpc.el` 完成请求/响应/超时/取消；多客户端断开互不影响；套接字权限与清理符合第 2 节（D120、D122）。
- **连接生命周期**：握手版本 1 成功/非法版本拒绝且不发送业务请求；每次重连重新握手与上报清单；未就绪不发送业务请求；清单参数校验、按真实路径去重；`memo/cancel` 停止等待且不执行修改；等待默认 2 秒/请求 10 秒超时行为符合约定（D121）。
- **服务与重连**：systemd 前台运行、Emacs 退出不停止服务；重复启动拒绝、失效套接字清理、权限异常不自动删除；RPC 断开不重放旧请求、LSP 会话继续、指数退避重连；多客户端清单并集保护（D122）。
- **LSP 端点**：双套接字并存；Eglot `:process` 连接、`initialize` 能力（UTF-32、增量同步、保存）、`didOpen/Change/Save/Close` 版本顺序；`shutdown`/`exit` 只关闭当前连接；多 LSP 客户端独立；Go 重启后重建连接（D123、D125）。
- **令牌与自定义消息**：`didOpen` 下发 `memo/documentSession`；单文档 WorkspaceEdit 校验与失败原因码符合第 4 节；Eglot 内部符号缺失明确报不兼容；应用/持久化/门控/恢复行为验收见 [documents.md](documents.md#10-验收要点)（D117–D119）。
- **业务方法字段**：各查询返回约定字段与覆盖状态；`memo/modify`/`modifyBatch`/`diff` 返回结构化结果且业务状态不表现为 JSON-RPC error；各操作前提、比较字段与编辑语义符合第 5.4 节；未知操作/参数按约定拒绝且不写入（D130–D135、D138）。
