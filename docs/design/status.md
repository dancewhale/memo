# 实现状态与验证追踪

[需求基线](requirements.md) · [核心架构](core.md) · [规范文档](README.md) · [使用指南](../USAGE.md)

本文是**唯一的实现与验证状态来源**：记录每项需求/设计对应的代码位置、测试验证、当前状态和已知偏差。规范文档只描述目标设计；本文记录实现与目标的差距。

> 基线日期：2026-12-31。最近一次验证：`make build`、`go vet ./...`、`go test ./... -count=1`、`go test -race ./... -count=1` 全部通过；`make test-elisp` 四个集成测试（adapter / RPC / UI / e2e）全部通过。

## 1. 状态定义

| 状态 | 含义 |
|---|---|
| **未实现** | 尚无对应代码 |
| **原型/部分实现** | 有可用代码但缺少完整规则、边界或 UI/接口；或仅底层实现未接入 |
| **已实现（单元测试）** | 代码完整并有单元测试覆盖主要规则，缺少真实集成验证 |
| **已实现（集成测试）** | 有真实 Go 服务与 Emacs/协议集成测试覆盖 |
| **偏离/已知缺陷** | 行为与当前规范不一致或存在已确认缺陷，需修复或走设计变更 |

“已实现”仅表示代码与测试状态，不代表需求已完成验收；验收标准以主题规范和 workflows 为准。

## 2. 需求追踪矩阵

### 2.1 功能需求

| 需求 | 规范位置 | 实现位置 | 测试/验证 | 状态 | 差距/备注 |
|---|---|---|---|---|---|
| R-DATA-01 Org 与物理大纲 | [data-model.md](technical/data-model.md) | `internal/org`, `internal/domain/outline` | `org/parser_test.go`, `outline/outline_test.go` | 已实现（单元测试） | 解析子集固定 6 个 TODO 状态；自定义 TODO 待定 |
| R-DATA-02 身份与按需 ID | [data-model.md](technical/data-model.md#2-节点文件与身份) | `internal/org`, `internal/index`, `internal/domain/task/promote.go`, `elisp/memo-org.el` | `parser_test.go`, `promote_test.go`, `document/service_test.go` | 部分实现 | 缺 ID 候选转正已实现；`memo-org-promote-node` 仍要求已有 ID（与 D134 不一致）；文件级 Org ID 仅存储/诊断，无按需写入入口 |
| R-DATA-03 单一 Kind 与识别 | [data-model.md](technical/data-model.md#3-业务类型kind) | `internal/org/parser.go`, `internal/domain/task/task.go` | `task/task_test.go`, `task/diagnostics_test.go`, `task/archive_test.go` | 已实现（单元测试） | 候选/冲突/未知 KIND/归档诊断；未知 KIND 默认策略待开放问题 |
| R-DATA-04 内容范围与 Record 边界 | [data-model.md](technical/data-model.md#4-内容范围与-record-边界) | `internal/domain/content/record.go`, `internal/api/api.go` | `content/record_test.go`, `api/api_test.go`, UI 测试 | 已实现（集成测试） | Record 片段/排除项及记录视图；父任务日志中 Judgment 原地展开未实现（D71） |
| R-DATA-05 来源引用与保存边界 | [data-model.md](technical/data-model.md#23-引用与快照), [documents.md](technical/documents.md#9-跨文件保存与按需-id-补写) | `internal/document`, `internal/app` | `app/app_test.go`, `document/apply_test.go` | 部分实现 | 跨文件写入/草稿保留/持久化报告有底层；Selection/Snapshot 业务模型与 UI 尚未完整实现 |
| R-DATA-06 关系与统一查询 | [data-model.md](technical/data-model.md#7-关系与问题判断) | `internal/domain/relation`, `internal/api`, `elisp/memo-org.el` | `relation/query_test.go`, `api/api_test.go` | 部分实现 | 已注册 `memo-*` + `id:` 正反向查询和 `relation.add` 已实现；动态候选与关系类型扩展流程未实现 |
| R-DATA-07 查询方式 | [documents.md](technical/documents.md#3-读取语义与等待) | `internal/api`, `internal/document` | `app_test.go`, `api_test.go` | 部分实现 | Saved 查询与 Live 快照/等待有实现；SQL 直接查询与自然语言查询未实现 |
| R-DATA-08 索引更新/覆盖/重建 | [indexing.md](technical/indexing.md) | `internal/index/manager.go`, `internal/api` | `index/manager_test.go`, `index/index_test.go` | 已实现（集成测试） | 索引更新/覆盖/重建切换有测试；`LoadDataset` 未包单事务，并发写时存在快照一致性风险（见第 4 节） |
| R-TASK-01 项目与任务区分 | [data-model.md](technical/data-model.md#5-任务与项目) | `internal/domain/task/task.go` | `task/task_test.go` | 已实现（单元测试） | 项目树/子项目/项目无任务状态已实现 |
| R-TASK-02 任务能力范围 | [data-model.md](technical/data-model.md#52-状态next日期优先级场景与归档) | `internal/org`, `internal/domain/task`, `elisp/memo-ui.el` | `task/*_test.go`, UI 测试 | 部分实现 | NEXT/AVAILABLE_FROM/CONTEXTS 仅解析保留，任务视图无展示/过滤；依赖（DEPENDS）未解析/未查询；重复任务未实现；`SCHEDULED` 早于 `AVAILABLE_FROM` 冲突提示未实现；归档过滤已实现（D138） |
| R-TASK-03 日期与手动选择 | [data-model.md](technical/data-model.md#52-状态next日期优先级场景与归档) | `internal/domain/task`, `internal/domain/timeline` | `task_test.go`, `timeline_test.go` | 部分实现 | 日期解析与展示实现；日期冲突提示与自动选择禁止（无自动排序）符合；手动 Next 无 UI 展示 |
| R-TASK-04 父子与并行语义 | [data-model.md](technical/data-model.md#51-项目与任务) | `internal/domain/task/task.go` | `task_test.go` | 部分实现 | 父子状态独立/归属已实现；父任务完成时未完成子任务提示未实现（D20） |
| R-TASK-05 分布、归属与转正 | [data-model.md](technical/data-model.md#33-候选转正) | `internal/domain/task`, `internal/api`, `elisp/memo-org.el` | `task/promote_test.go`, UI 测试 | 部分实现 | 候选转正（有/无 ID）、归属计算、集中查询已实现；Refile 未实现；创建默认写入当前 Org 文件而非默认 Inbox；Org 命令 `memo-org-promote-node` 不支持无 ID 候选 |
| R-TASK-06 层级约束与转项目 | [data-model.md](technical/data-model.md#34-任务层级与转项目) | `internal/domain/task/convert.go`, `task.go` | `task/convert_test.go`, `task_test.go`, UI 测试 | 已实现（集成测试） | 诊断与 task.convert-project（清除 NEXT/AVAILABLE_FROM）已实现；Refile 未实现 |
| R-TASK-07 任务专注视图 | [workflows/tasks.md](workflows/tasks.md#专注与续写) | `elisp/memo-ui.el` (`memo-ui-task-focus`) | UI 测试 | 部分实现 | 正文/属性/子任务/时间线已实现；D71 判断原地展开未实现；历史未按日期分组 |
| R-TIME-01 日志归属与汇总 | [data-model.md](technical/data-model.md#61-工作日志) | `internal/domain/timeline` | `timeline/timeline_test.go` | 已实现（单元测试） | 直接归属/父子项目汇总/移动归属按当前树计算 |
| R-TIME-02 时间归类与日期 | [data-model.md](technical/data-model.md#62-日期分类) | `internal/domain/timeline/timeline.go`, `internal/domain/journal/journal.go` | `timeline_test.go`, `journal_test.go`, UI 测试 | 已实现（集成测试） | `OCCURRED`→`CREATED`、日记 `DATE`→`CREATED` 已实现；任务视图/专注视图补记时间入口未透传 `OCCURRED` |
| R-TIME-03 时间线事件范围 | [data-model.md](technical/data-model.md#63-完成事件) | `internal/domain/timeline/timeline.go`, `internal/domain/task/logbook.go` | `timeline_test.go`, `task/complete_test.go` | 偏离/已知缺陷 | 事件派生、occurrence ID、CLOSED 回退、归档过滤已实现；`completionLogEdit` 在嵌套子任务有 LOGBOOK 时会把新记录写入子任务抽屉（第 4 节缺陷 2） |
| R-TIME-04 时间线浏览与筛选 | [workflows/timeline.md](workflows/timeline.md) | `elisp/memo-ui.el` (`memo-ui-timeline`) | UI 测试 | 部分实现 | 日期/区间/项目/任务/标签过滤与分页、跳转已实现；未按日期分组、无复盘选材；过滤命令未绑定按键 |
| R-JOURNAL-01 独立日记存储 | [data-model.md](technical/data-model.md#6-工作日志日记与时间线) | `internal/domain/journal`, `elisp/memo-org.el` | `journal_test.go`, UI 测试 | 已实现（集成测试） | 日记与工作日志物理分离、多篇/天 |
| R-JOURNAL-02 写作/浏览/复盘 | [workflows/journal.md](workflows/journal.md) | `elisp/memo-org.el` (`memo-org-add-journal`), `elisp/memo-ui.el` (`memo-ui-journals`) | UI 测试 | 部分实现 | 创建、列表、过滤、跳转已实现；无应用内连续阅读/写作编辑/图片/区间复盘选材 UI |
| R-JOURNAL-03 片段与关联 | [data-model.md](technical/data-model.md#4-内容范围与-record-边界) | 同上 + `internal/domain/content`, `relation` | `record_test.go`, UI 测试 | 部分实现 | Record 边界与稳定 ID/关系基础已实现；片段选择与跨入口引用 UI 未完整实现 |
| R-QUESTION-01 随手记录与长期问题 | [workflows/questions.md](workflows/questions.md) | `elisp/memo-org.el` (`memo-org-add-question`), `elisp/memo-ui.el` (`memo-ui-questions`) | UI 测试 | 部分实现 | 创建 Question 与列表/搜索/跳转已实现；重访流程 UI 未实现 |
| R-QUESTION-02 主动关联与动态发现 | [data-model.md](technical/data-model.md#71-关系模型) | `internal/domain/relation` | `relation/query_test.go` | 部分实现 | 已确认关系查询/补写已实现；动态候选发现与确认流程未实现 |
| R-QUESTION-03 材料/支持/反例/判断关联 | [data-model.md](technical/data-model.md#72-语义关系链接) | `internal/domain/relation`, `internal/domain/task`, `elisp/memo-org.el`, `elisp/memo-ui.el` | UI 测试, `relation/query_test.go` | 部分实现 | 四类关系解析/正反向查询/单条 relation.add/创建 Judgment 关联已实现；批量确认补写与候选 UI 未实现，批量 RPC 后端可用 |
| R-QUESTION-04 正式 Judgment 与演进 | [data-model.md](technical/data-model.md#73-问题与判断) | `internal/org`, `internal/domain/content`, `task` | `record_test.go`, UI 测试 | 部分实现 | KIND judgment、Record 边界、跨文件移动关系解析已实现；原地确认普通小节为 Judgment 的命令/演进 UI 未实现 |
| R-QUESTION-05 重访流程与辅助 | [workflows/questions.md](workflows/questions.md) | — | — | 未实现 | 重访面板/提示/材料复习调度与 Foliole 闭环未实现 |
| R-AI-01 独立 AI 会话 | [workflows/ai.md](workflows/ai.md) | `internal/storage/session`, `internal/app/ai.go`, `internal/api` | `session/session_test.go`, `app/ai_test.go`, UI 测试 | 部分实现 | 会话原始存储/人工结论/列表详情 RPC 与视图已实现；无 AI 客户端、模型切换或选材提交入口 |
| R-AI-02 选材与可追溯 | [integrations.md](technical/integrations.md) | `internal/app/ai.go`, `internal/storage/raw`, `session` | `ai_test.go`, `session_test.go`, `raw_test.go` | 部分实现 | 显式选材校验、材料 blob 快照、重试去重、原始回复/人工结论分离后端已实现；选材 UI、材料正文读取 RPC/展示、检索/导出未实现 |
| R-AI-03 Agent/工具边界 | [integrations.md](technical/integrations.md#3-授权与安全边界) | `internal/adapter/adapter.go`, `internal/app/ai.go` | `adapter/adapter_test.go`, `ai_test.go` | 部分实现 | 授权校验与受控接口已实现；无 Agent/工具执行实现（按设计默认关闭） |
| R-INT-01 Emacs 交互与 Org 编辑 | [interaction.md](technical/interaction.md) | `elisp/memo-ui.el`, `elisp/memo-org.el`, `elisp/memo-modify.el`, `elisp/memo.el` | UI/e2e 测试 | 部分实现 | 视图/命令/修改流程已实现；`C-c m` 前缀绑定失效（第 4 节缺陷 1）；ETAF 未验证；M-x 命令未全部绑定键 |
| R-INT-02 续接与工作空间 | [workflows/resumption.md](workflows/resumption.md), [workflows/workspaces.md](workflows/workspaces.md) | — | — | 未实现 | 无工作空间/续接实现 |
| R-INT-03 Elisp/Go 分工 | [interaction.md](technical/interaction.md), [backend.md](technical/backend.md) | 整个 `internal/`、`elisp/` | 全量测试 | 已实现（集成测试） | 模块依赖方向符合设计；见状态表备注 |
| R-INT-04 独立服务与通信边界 | [protocols.md](technical/protocols.md), [documents.md](technical/documents.md#5-协作状态与写保护) | `cmd/memo`, `internal/socket`, `jsonrpc`, `transport/*`, `document` | `socket/*_test.go`, `jsonrpc/*_test.go`, `transport/*_test.go`, `document/*_test.go`, RPC/e2e 测试 | 已实现（集成测试） | 握手/重连/取消/令牌/LSP/写保护已实现；`reportOpenFiles` 仅连接时上报（第 4 节缺陷 3）；部分 D106–D116 场景仅有单元测试，缺真实多客户端/故障注入集成测试 |
| R-INT-05 Saved/Live 与写前校验 | [documents.md](technical/documents.md) | `internal/app`, `internal/document`, `internal/domain/{op,task,relation}` | `app/app_test.go`, `app/batch_test.go`, `document/apply_test.go`, e2e 测试 | 已实现（集成测试，有缺陷/边界） | 单目标、确认、重试、批量、回滚、diff 后端已实现；Emacs 批量 UI 未实现；`nodeSeq` 目标结构变化校验不足（第 4 节缺陷 4）；部分单测覆盖边界（D96 diff 简化行差） |
| R-INT-06 跨来源与扩展 | [interaction.md](technical/interaction.md#3-交互与视图原则) | `elisp/memo-ui.el`, `internal/adapter` | UI 测试 | 部分实现 | 多视图读取/修改/关系/搜索框架可用；跨来源组合视图、共享组件抽象与外部数据源未实现 |
| R-SEARCH-01 中文精确子串 | [indexing.md](technical/indexing.md#7-检索与性能) | `internal/domain/search/search.go`, `internal/api` | `search/search_test.go`, UI 测试 | 部分实现 | Saved 连续子串匹配（标题/直接正文/属性/标签/链接）已实现；无 FTS/trigram 索引，性能未用真实语料验证；线性扫描每次读取文件 |
| R-SEARCH-02 排序与扩展 | [indexing.md](technical/indexing.md#7-检索与性能) | — | `search_test.go`（仅命中过滤） | 未实现 | 无相关性排序、同义词、语义召回/重排；异步更新节流与防抢焦点未接入真实 UI |

### 2.2 非功能需求

| 需求 | 规范位置 | 验证情况 | 状态 | 差距/备注 |
|---|---|---|---|---|
| NFR-01 性能与规模 | [indexing.md](technical/indexing.md#73-性能测量) | `index/perf_test.go`（合成语料，可选运行） | 部分实现 | 1000 文件合成测试：重建约 1.22s、Dataset 加载约 0.30s、最坏搜索约 0.05s；1 万文件规模未验证，每次查询全量加载是风险点 |
| NFR-02 数据可控与可恢复 | [indexing.md](technical/indexing.md#1-权威数据与派生索引), [backend.md](technical/backend.md#3-原始记录与-blob-存储) | `index/manager_test.go`, `raw/raw_test.go` | 已实现（单元测试） | 目录布局/原始记录/blob/索引可重建已验证；无专用备份工具（按设计首版不提供） |
| NFR-03 保存优先与最终一致性 | [indexing.md](technical/indexing.md#4-更新扫描与一致性) | `index/index_test.go`, `manager_test.go` | 已实现（单元测试） | 异步/重试/stale/重建切换有测试；保存事件到索引的真实集成见 RPC/e2e 测试 |
| NFR-04 可追溯性 | [integrations.md](technical/integrations.md), [data-model.md](technical/data-model.md#7-关系与问题判断) | `session_test.go`, `ai_test.go`, `relation/query_test.go` | 部分实现 | 关系来源与从原始记录重建已实现；AI 会话检索/导出与完整历史还原 UI 未实现 |
| NFR-05 可替换与可维护 | [backend.md](technical/backend.md), [interaction.md](technical/interaction.md#6-eglot-适配模块与扩展边界) | 全量测试；`memo-eglot-adapter` 兼容检查测试 | 部分实现 | 模块边界与适配器已落实；Eglot 内部接口兼容风险、外部依赖选型待定 |
| NFR-06 编辑安全与多入口一致 | [documents.md](technical/documents.md) | `document/*_test.go`, `app/*_test.go`, e2e 测试 | 偏离/已知缺陷 | 写前校验、草稿保留、令牌/回滚已实现并有 e2e；存在第 4 节缺陷 2/3/4，以及部分 UI 入口绕过写校验的本地写入命令 |
| NFR-07 隐私与授权 | [integrations.md](technical/integrations.md#3-授权与安全边界) | `adapter/adapter_test.go`, `ai_test.go` | 已实现（单元测试） | 显式选材/无自动外发/无命令执行边界已实现；具体 AI 客户端未接入 |
| NFR-08 中文与输入体验 | [indexing.md](technical/indexing.md#73-性能测量) | `org/parser_test.go`, UI 测试（中文/emoji/缩窄基础） | 部分实现 | 解析与基础编辑中文/emoji 有测试；防抖/过期结果忽略/后台不抢焦点未系统验证 |

## 3. 关键设计主题覆盖情况

| 主题 | 规范 | 实现/测试位置 | 状态 |
|---|---|---|---|
| JSON-RPC 公共层、双套接字与配置 | [protocols.md](technical/protocols.md), [backend.md](technical/backend.md) | `internal/jsonrpc`, `internal/socket`, `internal/config`, `cmd/memo` | 已实现（单元/集成） |
| LSP 最小子集与 Eglot 适配 | [protocols.md](technical/protocols.md#4-lsp-端点), [documents.md](technical/documents.md) | `internal/transport/lsp`, `elisp/memo-eglot-adapter.el`, adapter/e2e 测试 | 已实现（集成）；间接 Buffer/断线场景以单元/模拟为主 |
| 文档会话令牌/Live 快照/恢复等待 | [documents.md](technical/documents.md#2-文档会话与-live-快照) | `internal/document`, `elisp/memo-eglot-adapter.el` | 已实现（单元+adapter 测试） |
| 写前校验/确认/批量/差异 | [documents.md](technical/documents.md) | `internal/domain/op`, `internal/app`, `internal/domain/{task,relation}` | 已实现（单元/集成）；批量仅 RPC |
| 索引解析/覆盖/重建/存储隔离 | [indexing.md](technical/indexing.md) | `internal/org`, `internal/index`, `internal/storage/raw` | 已实现（单元/集成） |
| 业务 RPC 查询/操作方法 | [protocols.md](technical/protocols.md#5-业务-rpc-方法) | `internal/api`, `elisp/memo-rpc.el`（传输/生命周期）, `elisp/memo-api.el`（业务方法与数据处理） | 已实现（集成）；部分字段仍为原型约定 |
| Elisp 模块边界（RPC/API/修改/Org/UI） | [interaction.md](technical/interaction.md), [USAGE.md](../USAGE.md) | `elisp/memo-rpc.el`, `elisp/memo-api.el`, `elisp/memo-modify.el`, `elisp/memo-org.el`, `elisp/memo-eglot-adapter.el`, `elisp/memo-ui.el` | 已实现（集成） |
| Emacs 视图与命令 | [interaction.md](technical/interaction.md), [USAGE.md](../USAGE.md) | `elisp/memo-ui.el`, `elisp/memo-org.el`, `elisp/memo.el` | 部分实现；见第 2 节与第 4 节 |
| AI 会话存储与提交编排 | [integrations.md](technical/integrations.md), [backend.md](technical/backend.md#3-原始记录与-blob-存储) | `internal/storage/session`, `internal/app/ai.go`, `internal/api` | 部分实现（无 AI 客户端/选材 UI） |

## 4. 已知缺陷与偏差

1. **`C-c m` 命令前缀未生效**（`elisp/memo.el`）：`(define-key map (kbd "C-c m") 'memo-command-map)` 绑定了符号而非 keymap 值，`key-binding` 对 `C-c m t` 返回 `nil`。修复：改为 `(define-key map (kbd "C-c m") memo-command-map)` 或用户配置覆盖。现有测试只检查 `memo-command-map` 内部按键，未覆盖前缀键。
2. **完成日志可能写入子任务的 LOGBOOK**（`internal/domain/task/logbook.go`）：`completionLogEdit` 在 `[HeadingRange.End, SubtreeRange.End)` 整棵子树内搜索 `:LOGBOOK:`，未在子标题处停止；当前任务无 LOGBOOK 而后代有 LOGBOOK 时，新完成记录会被插入后代抽屉（已用单测复现）。需限制在当前节点直接区段并补回归测试。
3. **打开文件清单只在连接/重连时上报**（`elisp/memo-rpc.el`）：`memo/reportOpenFiles` 只在握手后发送一次；之后新打开的、未被 Eglot 管理的 Buffer 不会更新 Go 的打开清单，存在独立写盘覆盖 Buffer 草稿的风险。需在打开/关闭 Buffer 时重新上报或服务端结合状态处理。
4. **无 ID 候选的 `nodeSeq` 目标未显式校验结构变化**（`internal/domain/op/op.go`）：`FindNode` 按当前解析结果的数组下标取节点，`CompareByFields` 通常能发现标题/状态变化，但未按 D134 显式判定结构变化导致目标不可对应；`Check` 也不校验原目标身份。
5. **`memo-org-promote-node` 与 D134 不一致**（`elisp/memo-org.el`）：Org 内命令仍拒绝无 ID 候选并提示等待 ID 格式定案，而候选视图与后端已支持无 ID 候选转正。
6. **任务/专注视图添加进度不支持补记时间**（`elisp/memo-org.el`, `elisp/memo-ui.el`）：`memo-org-add-progress-for-task` 已有 `occurred` 参数，但任务视图 `memo-ui-add-progress` 与专注视图 `memo-ui-focus-add-progress` 的交互未提供/透传 `OCCURRED`；仅 `memo-org-add-worklog` 支持补记。
7. **多处视图/交互不完整**：
   - 过滤命令（`memo-ui-tasks-filter`、`memo-ui-timeline-filter`、`memo-ui-journals-filter`）与本地创建命令未绑定快捷键，只能 `M-x`；
   - 搜索/节点列表的 `kind`/`tag`/`limit` 只能编程调用；
   - 覆盖状态 buffer 无刷新命令（`memo-ui-refresh` 未覆盖该模式）；
   - 确认流程不自动提供差异查看入口；批量修改无 Emacs UI；
   - 会话结论编辑仅单行 `read-string`；材料 blob 无读取 RPC/展示。
8. **本地创建命令绕过写前校验**（`elisp/memo-org.el`）：`memo-org-add-task`/`project`/`journal`/`note`/`question`/`judgment`/`worklog` 直接修改当前 Buffer 并 `save-buffer`，不经过 Go 写校验；在存在草稿或多入口并发时需注意。
9. **索引读取快照一致性风险**：`SQLiteStore.LoadDataset` 分多次查询未包事务，并发 `ApplyFile` 可能造成跨版本混合数据集；`MemoryStore` 用读锁保证一致，两实现语义不完全一致。
10. **规模性能风险**：每次 RPC 查询全量加载数据集到内存；搜索按文件读取磁盘；缺少 `org_id`/`kind`/链接目标等 SQL 索引和 FTS/trigram。1 万文件目标需优化。
11. **D71 判断原地展开、D20 父任务完成提示、D18 日期冲突提示未实现**；`NEXT`/`CONTEXTS`/依赖无查询与 UI。
12. **文档与代码细节漂移**：`docs/USAGE.md` 记录了当前按键和限制；本文件为状态权威，后续实现变更同步更新本文而非规范文档。

## 5. 后续待办（按优先级）

### 5.1 测试调整阶段（先修复正确性/安全）

1. 修复 `C-c m` 前缀绑定并补按键分发测试。
2. 修复 `completionLogEdit` 子树搜索范围并补嵌套 LOGBOOK 回归测试。
3. 补充打开/关闭 Buffer 时的打开清单上报与写保护测试；覆盖非 Eglot 管理 Buffer 场景。
4. 为 `node.promote` 的 `nodeSeq` 目标补充结构变化/标题变化不可比较校验与测试。
5. 为 `SQLiteStore.LoadDataset` 增加只读事务快照并测试并发查询/更新一致性。
6. 对齐 `memo-org-promote-node` 无 ID 候选行为；为任务/专注视图添加进度补记 `OCCURRED` 透传。
7. 补端到端测试覆盖：多客户端、LSP 断线/重启清单、间接 Buffer 编辑、确认期间变化、批量修改（RPC↔UI）、锁冲突/错误路径；验证 D101 撤销后 Eglot 全文同步的触发、Org Hook/撤销历史与未打开文件安全替换。

### 5.2 功能补齐

- 依赖/CONTEXTS/Next 展示与查询、Refile、重复任务、父任务完成提示、日期冲突提示。
- Timeline 日期分组与复盘选材；日记在应用内浏览/编辑/复盘；搜索中文索引与相关性；批量修改 UI；判断原地展开；工作空间/续接。
- AI 客户端、显式选材提交 UI、材料读取展示、会话检索/导出；Foliole/MCP 验证后接入。
- 后续演进：评估专用备份/恢复工具（D129 首版不提供，仅保留目录布局与手工复制要求）。

### 5.3 规模与检索优化

- 为高频查询下推 SQL 或增加数据集缓存；补 `org_id`/`kind`/links 索引；设计中文 FTS/trigram 索引方案。
- 用真实语料统计节点数量、语料规模、图片用量与目标机器规格；实测首屏、搜索首批、保存后更新与常用查询延迟，校准 NFR-01 与 D102 等待时限默认值；补充现有小样本之外的行为验证（中文双字索引、层级汇总、Eglot 同步、裸 Org ID 自定义链接）。

## 6. 变更维护

- 实现新增/修复后，更新本文件对应行状态、测试位置与缺陷列表。
- 若实现与规范不一致，先判断是修实现还是走设计变更（修改主题规范 + 在 decisions.md 新增/修订 D 编号），再同步本文件；不要在规范文档中写状态。
- 验证命令：`make test`、`make race`、`make build`、`make test-elisp`；性能冒烟：`MEMO_PERF_FILES=1000 go test ./internal/index -run TestPerfSmoke -v`。
