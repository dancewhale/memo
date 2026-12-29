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

### 最小协议行为

- Memo RPC：`memo/initialize`（协议版本 1，不兼容返回 `-32602` 且 `data` 含 `{"supported":[1]}`）、`memo/reportOpenFiles`（校验绝对路径，按连接保存，返回 `{}`）、`memo/cancel`（按 ID 取消）。
- LSP：`initialize` 返回 `positionEncoding: "utf-32"`、`textDocumentSync: {openClose: true, change: 2, save: true}` 和服务信息；处理 `initialized`；`shutdown`/`exit` 只结束当前连接；接受 `didOpen`、`didChange`、`didClose`、`didSave` 并保持连接内最小文档状态和版本顺序。S1 不生成 Live 快照、不发送 `memo/documentSession`、不处理 `memo/applyEdit`。
