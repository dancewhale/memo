# 技术规范：Go 后端模块边界与基础设施

[核心总体架构](../core.md) · [决策登记表](../decisions.md) · [需求基线](../requirements.md) · [协议](protocols.md) · [索引](indexing.md) · [文档与写入](documents.md) · [实现状态](../status.md)

本文定义 Go 后端的模块划分、依赖方向、存储/原始记录接口与外部适配边界。具体协议见 [protocols.md](protocols.md)，索引细节见 [indexing.md](indexing.md)，实现进度与偏差见 [status.md](../status.md)。

## 1. 总体结构

Go 后端保持单进程，以 Go 包和明确依赖方向划分逻辑模块，不拆分为微服务。核心领域和数据接口不依赖 transport、Elisp、Eglot 或具体存储；Org 原文和领域原始记录是权威，索引是可重建派生数据（D77）。

| 模块 | 职责 | 主要依赖 |
|---|---|---|
| `cmd/memo`、`internal/config` | 前台进程入口、配置解析、套接字路径、日志、信号处理、优雅退出 | 各模块 |
| `internal/jsonrpc`、`internal/socket` | JSON-RPC 2.0 编解码、`Content-Length` 分帧、请求/通知/取消/消息上限；Unix 套接字权限、活动实例检查、失效清理与退出清理 | 标准库、JSON-RPC 库 |
| `internal/transport/lsp` | LSP Unix 套接字、连接与文档生命周期、`memo/documentSession`、`memo/applyEdit` | document、jsonrpc |
| `internal/transport/rpc` | Memo RPC Unix 套接字、`memo/initialize`、`memo/reportOpenFiles`、`memo/cancel`、业务方法分发 | api/app/domain、document、jsonrpc |
| `internal/api` | 业务 RPC 方法注册与 DTO 转换、查询快照与索引操作入口、保存事件桥接、周期同步调度 | app、domain、index、document、transport/rpc |
| `internal/document` | 文档会话、打开批次、令牌、Live 快照、版本等待/取消、增量/全文应用、打开文件保护、真实路径匹配、原版本读取、写回协调与恢复等待 | org、model、存储/平台接口 |
| `internal/index` | 来源版本与覆盖状态、解析任务、版本校验提交、扫描/增量更新、全量重建切换、统一节点索引与查询基础能力、SQLite/Memory 存储 | org、storage/raw、model |
| `internal/org` | 带 UTF-8 字节偏移的 Org 子集解析器、标题/属性/正文/LOGBOOK/链接/时间戳位置 | 无 |
| `internal/model` | SourceRef、File/Node 身份、内容范围、Kind、查询结果与覆盖状态等共享类型 | 无 |
| `internal/domain/<领域>` | 任务/项目、工作日志/时间线、问题/判断、关系/笔记、日记、搜索、内容范围等领域规则、查询聚合、操作 `Check`/`Compare`/`Plan` 前提与比较 | model、index/document 接口 |
| `internal/domain/op` | 领域操作三阶段契约与通用目标查找/字段比较 | org、model、document 的编辑类型定义 |
| `internal/app` | 单目标 Saved→Live 重试/确认（D89–D96）、批量分组/部分成功/撤销恢复（D97–D101）、跨文件保存报告（D47）、AI 显式提交编排 | domain、document、storage |
| `internal/storage/raw` | 原始业务记录与内容寻址 blob 的原子版本化存储（`records/<domain>/<id>.json`、`blobs/sha256/`） | 标准库 |
| `internal/storage/session` | AI 会话 JSONL 条目、材料引用与独立版本化人工结论的原始记录格式 | storage/raw |
| `internal/adapter` | 文件扫描、`emacsclient` 检测与原生打开文件清单、AI/材料服务适配接口与受控实现 | 平台接口、标准库 |

### 依赖方向

```text
transport/lsp、transport/rpc、api
              ↓
        app / operation
              ↓
domain ─────────────→ document ─────→ org / model
  ↓                        ↓
index ───────────────→ org / model
  ↓
storage/raw → 文件系统（原始记录）
adapter → 平台/外部服务
```

约束（D124）：

- `transport` 负责协议 DTO 转换，不承担业务规则与存储实现细节。
- `domain` 不导入 `transport`、`jsonrpc` 或 Eglot 相关代码；只读 `Check`/`Compare`/`Plan`，不访问会话锁、文件或协议。
- `document` 不依赖具体领域类型；领域通过文档服务接口和 SourceRef/版本操作文档。
- `index`、`document` 不反向依赖领域层。
- 存储、文件系统、`emacsclient`、AI 服务通过接口或适配器隔离；不存在模块循环依赖。
- `golib`（legacy）按 D33 重新评估，不复用其模块耦合；现有新代码位于 `cmd/`、`internal/`、`elisp/`。

## 2. 配置与运行

配置优先级：命令行参数 > 环境变量 > 默认值。

| 参数 | 环境变量 | 默认值 | 说明 |
|---|---|---|---|
| `--rpc-socket` | `MEMO_RPC_SOCKET` | `${XDG_RUNTIME_DIR}/memo/memo.sock` | Memo RPC 套接字 |
| `--lsp-socket` | `MEMO_LSP_SOCKET` | `${XDG_RUNTIME_DIR}/memo/lsp.sock` | LSP 套接字 |
| `--max-message-bytes` | `MEMO_MAX_MESSAGE_BYTES` | 16 MiB | JSON-RPC 消息大小上限 |
| `--data-dir` | `MEMO_DATA_DIR` | `${XDG_DATA_HOME:-~/.local/share}/memo` | 原始数据根 |
| `--index-dir` | `MEMO_INDEX_DIR` | `${XDG_CACHE_HOME:-~/.cache}/memo/index` | 派生索引根 |
| `--org-root`（可重复） | `MEMO_ORG_ROOTS` | 无 | 受管 Org 根目录；环境变量用路径分隔符（Linux `:`）分隔 |
| `--raw-domain`（可重复） | `MEMO_RAW_DOMAINS` | `sessions` | 参与索引核对的原始记录域；环境变量用 `,` 分隔 |
| `--scan-interval` | `MEMO_SCAN_INTERVAL` | `30s` | Org 全量扫描兜底间隔 |
| `--reconcile-interval` | `MEMO_RECONCILE_INTERVAL` | `60s` | 原始记录域核对间隔 |

- `XDG_RUNTIME_DIR` 未设置且套接字路径均无覆盖时启动报错；显式覆盖两个路径时可启动。
- 数据目录与索引目录必须为绝对路径；`--org-root` 必须为绝对路径。
- 进程由外部进程管理者启动与重启；Go 前台运行，`SIGTERM`/`SIGINT` 优雅关闭并清理套接字（详见 [protocols.md](protocols.md)）。

## 3. 原始记录与 blob 存储

### 3.1 目录布局

- 原始数据根：`records/<domain>/<id>.json` 保存独立业务原始记录；`blobs/sha256/<hash>` 保存不可变材料快照。
- 派生索引根：`active` 指向当前代号，`index-<generation>.sqlite` 与 meta 文件保存各代号索引。
- 备份复制 Org 文件、原始数据根与配置，排除索引根；索引根被清空后报告尚未就绪并重建。

### 3.2 原始记录接口

`internal/storage/raw` 提供：

- `Get(domain, id)`：读取单条原始记录（含版本号与内容）；
- `Put(domain, id, expectedVersion?, data)`：带预期版本校验的原子写入；每次成功写入版本递增；版本不符返回版本冲突；
- `Enumerate(domain)`：完整枚举记录 ID 与版本；任一条读取/解析失败返回错误，调用方不得将部分枚举视为完整（D80）；
- `PutBlob(data)` / `GetBlob(hash)`：按 SHA-256 内容寻址，写一次、不可变。

写入同目录临时文件、`fsync` 后重命名，记录文件权限 `0600`、目录 `0700`。独立记录版本为单条记录内递增整数，随内容原子写入；只有完整枚举成功才认定记录已删除。

### 3.3 AI 会话原始存储

`internal/storage/session` 在 raw store 之上实现会话原始记录格式：

- `DomainSessions = "sessions"`：每会话一个 JSONL 原始记录，条目字段 `seq`、`submissionId`、`type`（`user-input`/`raw-reply`）、`text`、`materials`（按提交顺序的 `MaterialRef`：`order`、`blobHash`、`sourcePath`、`range`）；
- `DomainConclusions = "session-conclusions"`：人工结论单独记录、独立版本化，不覆盖原始回复；
- 材料内容通过内容寻址 blob 引用，保存提交时的不可变快照；
- `Append` 原子追加条目并递增记录版本；`PutConclusion` 支持预期版本冲突检测；`Load` 返回有序条目与版本。

### 3.4 AI 提交编排与适配边界

`internal/app/ai.go` 提供受控提交编排：

- 仅接受用户显式选择的材料（`UserSelected`）与人工发起的会话/提交 ID；校验失败返回未授权或参数错误（D129、D137）。
- 调用 AI 适配器前先把实际提交材料写入不可变 blob 并记录来源、顺序、范围；再追加用户输入条目；调用后追加原始回复。
- 同一 `submissionID` 重试不重复存储材料或追加用户/回复条目：已记录原始回复时直接返回（去重），失败重试不重复提交（D129）。
- 原始回复与人工结论分开保留；不归档底层模型请求/响应、隐藏提示词、模型名、token 计数或供应商请求 ID（D137 A1）。
- 默认仅显式选材，不允许 Agent 主动查询全库、自动外发、写文件或执行系统命令；所有写入须预览确认，系统命令默认关闭（D137 A2/A3）。
- AI 服务商/模型客户端适配器（`adapter.AIAdapter`）与材料服务接口（`adapter.MaterialService`，如 Foliole/MCP）仅定义边界与受控占位；具体客户端、模型选型与 Foliole 集成验证见[开放问题](../open-questions.md)与 [research/go-ai-research.md](research/go-ai-research.md)。
- 具体模型调用、选材 UI 与材料读取的接口范围及会话字段细化见[开放问题](../open-questions.md)。

## 4. 外部适配与安全边界

- 文件扫描（`adapter.OrgScanner`）：遍历受管 Org 根目录，返回绝对真实路径列表与完整性标记；目录不可读时 `complete=false`，调用方保留旧索引并报告覆盖不完整。
- `emacsclient` 探测（`adapter.EmacsProbe`）：
  - `Probe`：固定 Elisp 表达式检查 Emacs 可达性、Memo 可发现/加载/运行状态，带超时、不自动启动 Emacs；
  - `NativeOpenFiles`：固定 Elisp 表达式一次返回当前 Emacs 实例全部打开文件的基础 Buffer 绝对路径；
  - 受限：固定表达式不拼接外部输入；检测失败/超时报告未知，不视为"文件未打开"。
- 外部适配器只固化接口与受控实现；A1–A3 决策前不开放自动查库、外发或命令执行（D137）。
- 平台/外部服务通过接口注入，测试使用替身覆盖失败模式。

## 5. 质量约束

- 保存优先与最终一致性：原文保存不等待索引；索引故障不回滚保存（NFR-03、D78）。
- 可替换与可维护：Elisp 编排与 Go 业务分离，基础/组合能力共享规则，外部依赖经适配器集中封装（NFR-05、D104、D124）。
- 数据可控与可恢复：可读开放格式，原始数据与派生索引隔离，索引可清空重建；换机无需迁移旧索引（NFR-02、D77、D129）。
- 实现状态、测试覆盖与已知偏差不在本文记录，统一见 [status.md](../status.md)。
