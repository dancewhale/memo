# docs 文档整合与重构方案

> 状态：方案草案，待确认后执行。日期：2026-12-31。
> 目标：把基于问答式讨论逐步积累的设计文档，整合成“像没有经过问答、直接成文”的规范文档；消除重复、过时状态与相互矛盾，让设计变更能够局部化，并方便对照实现和验收。

## 1. 现状诊断

当前 `docs/design/` 共约 3700 行设计文档，另有 `docs/USAGE.md` 与三份 `docs/*.org` 旧笔记。主要问题有四类。

### 1.1 问答过程残留

- `technical/interaction.md` 开头为“既有决定与早期候选”，包含“交互与扩展设计（提案）”“仍待讨论（T4）”等讨论性表述。
- `technical/documents.md` 开头为“文档写入分工（D37）与一致性提案”，正文仍有“SQLite 候选”“建议实现”“待确认（T4）”。
- `workflows/*.md` 大量使用“当前困难与需求”“建议工作流与验收”“候选验收”“待讨论”等问答阶段语言；`tasks.md`、`timeline.md` 中已定案的规则仍写“规则已确认，待实现”。
- `technical/rpc.md` 混入“本地验证（2026-12-29）”实验记录和“验收与后续”中的待确认事项。
- `open-questions.md` 保留了已由 D137/D138 决定的 A1–A3、T2 等条目，还混入实现待办。
- `handoff.md` 是讨论续接文档，含 56 行“接续时要保留的边界”摘要表，重复 `decisions.md` 与 `core.md`。

### 1.2 同一规则多处重复、状态散落

- 一条决策的规范内容同时出现在 `decisions.md`、`PIM-Requirements.md`、`core.md`（第 5 节摘要表）、`handoff.md` 和对应 `technical/`/`workflows/` 文档中，修改时需同步多处。
- `technical/documents.md` 与 `technical/interaction.md` 基本按 D 编号堆叠“XX 验收（Dxx，待实现/待验证/原型已实现）”，`workflows/*.md` 又写一遍用户验收例。
- `technical/backend.md` 的“实现状态（原型）”长段落与 `handoff.md`、`docs/USAGE.md` 重复；同文件不同章节各有一遍 S1–S5 实现状态。
- `core.md` 第 5 节决定摘要、第 6 节关键流程与 `technical/*` 大量重叠；第 9 节再次汇总阶段状态。
- 需求文档第 5.7 节把 D87–D139 的细节整段复述进 R-INT-04/05，已经偏离“需求基线”职责。

### 1.3 过时状态与矛盾

- 状态写在标题和正文中，且大多已过时：例如 `technical/documents.md`、`interaction.md` 中 D78–D86、D87–D103、D117–D123 等大量标“待实现/待验证”，实际代码与测试已有原型实现；而 `docs/USAGE.md` 又记录了更准确的可用性。标题里的“待实现/原型已实现”还使自动锚点变化，链接容易失效。
- `PIM-Requirements.md` 仍把 `AVAILABLE_FROM`/`CONTEXTS`/`ARCHIVE` 称为“候选字段”，把时间/日记字段称为候选，但 D132、D135、D136、D138 已正式定案。
- `technical/backend.md` 写“存储的具体选型仍待确认”“模块（建议包）”，但实际已有 `internal/index` SQLite/Memory 等明确实现；同文件的“S1 暂不实现 document/index…”与下面的原型实现说明并存。
- `technical/rpc.md` 第 91–112 行仍写“清单合并保护规则仍待确认”，而同文件 D122 段落已规定按连接保存并取并集。
- `open-questions.md` 第 2 节标题“授权与安全（A1–A3）”下实际写“已由 D137 定案”，第 3 节同样写“已由 D138 定案”，已解决问题未移出。
- `current-architecture.md` 描述的是迁移前的 legacy 架构（EPC/golib/FSRS），共 474 行，与当前新架构无关且尚留在设计目录根下；`docs/design.org`、`record.org`、`emacs-module.org` 是更早的 gRPC/emodule 个人笔记，与现状矛盾。
- `implementation-plan.md` 是未排期提案，与当前“初始版本已完成、进入测试调整”的阶段不符。

### 1.4 责任边界不清

当前 `README.md` 规定“决策单一来源在 decisions.md”，但技术细节、协议字段、验收例又被拆进 decisions；需求和架构文档也承担了规范定义；实现状态没有唯一位置。结果是没有一份文档能独立回答“当前规范是什么”，也没有一份能回答“实现到哪了”。

## 2. 目标与原则

### 2.1 目标文档体系

按职责分为六类，每类只有一个权威位置：

| 文档类别 | 回答的问题 | 唯一权威位置 | 不应包含 |
|---|---|---|---|
| 需求基线 | 为什么做、范围是什么、需求编号 | `PIM-Requirements.md` | 技术细节、实现状态、方案论证 |
| 总体架构 | 系统如何分层、领域模型与不变量 | `core.md` | 决策摘要表、阶段状态、详细协议字段 |
| 主题规范 | 某一领域当前应采用什么规范 | `technical/*.md` | 讨论过程、候选措辞、实现完成度 |
| 场景验收 | 用户可观察的行为与端到端验收 | `workflows/*.md` | 内部实现步骤、实现状态 |
| 决策记录 | 何时、为何做了这个决定，被谁修订 | `decisions.md` | 完整规范复述、大段验收例 |
| 实现状态 | 当前代码实现了什么、验证到哪、差距是什么 | `status.md`（新增） | 目标规范本身 |
| 未决问题 | 还有哪些设计问题没有决定 | `open-questions.md` | 已解决问题、纯实现待办 |
| 术语 | 概念的统一名称与定义 | `glossary.md` | 规范细节 |
| 调研证据 | 实验过程、候选比较与外部调研 | `technical/research/*.md` | 当前规范（只作为依据被引用） |

### 2.2 写作原则

1. **读起来像直接成文**：只用陈述句描述当前有效设计；删除“曾讨论/提案/候选/建议/待确认/已确认/问答”等过程性表述。需要保留的理由写成“理由”或“约束”段落，不保留问答格式。
2. **规范与状态分离**：规范文档只描述“应该怎样”；“是否实现、是否验证、何时完成、已知缺陷”统一写入 `status.md`。标题和正文不再出现“待实现/待验证/原型已实现”。
3. **单一权威、链接引用**：同一规则只在一个主题规范文档中完整定义；其他文档用链接引用，不复制条文。需求写 `R-*` 并链接规范；规范写 D 编号并链接 `decisions.md`。
4. **标题稳定**：文档标题和小节标题使用主题名称（如“写入前校验”“批量修改”），不带 D 编号、状态词或日期；决策锚点继续使用 `<a id="dXX"></a>` 固定锚点。
5. **决策记录只记录决定**：`decisions.md` 保留 D01–D139 编号和稳定锚点，每条只含状态、日期、决定结论、理由/约束、取代/相关链接；字段表、算法、协议结构、验收用例移到主题规范。
6. **未决问题只放未决**：已由决策解决的问题从 `open-questions.md` 删除；纯“代码还没写/待测试”进入 `status.md`，不进入开放问题。
7. **历史归档只读**：旧版设计、legacy 架构说明、调研过程与过时笔记移入 `archive/`，不再参与导航和交叉链接维护。

## 3. 目标目录结构

```text
docs/
├── USAGE.md                          # 用户使用指南（保留；删除与 status.md 重复的状态描述，改为链接）
├── design/
│   ├── README.md                     # 文档导航、职责、阅读顺序、变更维护约定
│   ├── requirements.md               # 由 PIM-Requirements.md 重命名并精简
│   ├── core.md                       # 总体架构与领域模型（精简）
│   ├── glossary.md                   # 术语表（保留并补全）
│   ├── decisions.md                  # ADR 决策记录（保留路径与 D 锚点，精简）
│   ├── open-questions.md             # 仅未决设计问题
│   ├── status.md                     # 新增：需求/规范 -> 实现/测试/差距 追踪矩阵
│   ├── technical/
│   │   ├── data-model.md             # 新增：Org 数据约定、身份、Kind、属性、日期、内容范围、关系、任务与时间线语义
│   │   ├── documents.md              # 文档会话、同步、Live/Saved、写前校验、确认、批量、跨文件保存、写保护
│   │   ├── indexing.md               # 新增：Org 解析器子集、索引模型、更新/重建/覆盖、搜索、性能约束
│   │   ├── protocols.md              # 由 rpc.md 扩展：Memo RPC + LSP 端点、方法名与字段、生命周期
│   │   ├── backend.md                # Go 模块边界、依赖方向、存储布局、原始记录、AI 编排、适配器边界
│   │   ├── interaction.md            # Emacs 交互规范、视图行为、确认展示、Eglot 适配边界
│   │   ├── integrations.md           # AI 会话、材料快照、授权边界、外部材料服务
│   │   └── research/                 # 调研与实验证据（非规范）
│   │       ├── emacs-document-research.md
│   │       ├── go-document-research.md
│   │       └── go-ai-research.md
│   ├── workflows/                    # 按用户入口组织的场景与验收
│   │   ├── tasks.md
│   │   ├── timeline.md
│   │   ├── journal.md
│   │   ├── questions.md
│   │   ├── ai.md
│   │   ├── resumption.md
│   │   └── workspaces.md
│   └── archive/
│       ├── 2026-12-28-v0/            # 现有归档，保持只读
│       ├── legacy/
│       │   ├── current-architecture.md   # 由 design 根移入
│       │   ├── design.org                # docs 根旧笔记
│       │   ├── record.org
│       │   └── emacs-module.org
│       └── implementation-plan.md    # 旧提案归档
```

> 文件重命名不是必须：若优先减少一次断链，可保留 `PIM-Requirements.md`、`rpc.md` 原名；但职责与内容仍按上表调整。建议本次一次性完成改名并用脚本全量更新链接。

## 4. 内容归并方案

### 4.1 `requirements.md`（原 `PIM-Requirements.md`）

保留：

- 背景与目标、使用入口与核心场景、范围与边界、约束与假设。
- 功能需求 `R-DATA-*`、`R-TASK-*`、`R-TIME-*`、`R-JOURNAL-*`、`R-QUESTION-*`、`R-AI-*`、`R-INT-*`、`R-SEARCH-*` 与非功能需求 `NFR-*`。
- 每条需求只保留：编号、需求陈述、必要边界、关联决策编号、规范/验收链接。

迁出：

- 所有协议字段、实现步骤、验收步骤（归 `technical/*` 或 `workflows/*`）。
- 状态标注（归 `status.md`）。删除“候选表达”“待实现”等过时措辞，字段/语义以 `data-model.md` 与 `decisions.md` 为准。
- 第 5.7 节中 D87–D139 的整段复述压缩为需求条目 + 链接到 `documents.md`、`protocols.md`、`interaction.md`。

### 4.2 `core.md`

保留：

- 架构目标、约束、系统上下文、责任划分、架构原则。
- 核心领域模型（文档/节点/身份、Kind 与 Record 边界、关系、引用/选择/快照、任务与项目模型、时间线与完成事件、独立业务记录与索引）。
- 关键运行流程的**概览图/步骤**（保存→索引、查询→覆盖、修改→写安全、重建切换、AI 提交），只写流程骨架并链接主题规范；不再复述每个字段/原因码。
- 质量属性与机制映射、技术方案映射（只作导航）。

删除/迁出：

- 第 5 节“关键架构决策摘要”整表删除（由 `decisions.md` 承担，需要时在文中引用 D 编号）。
- 第 6 节中与 `documents.md`、`protocols.md`、`indexing.md` 重复的协议细节删除，改为链接。
- 第 9 节阶段状态与决策罗列删除，由 `status.md`/`handoff` 清理替代。

### 4.3 `decisions.md`

保留 D01–D139 编号、固定锚点、状态、确认日期；每条压缩为：

```markdown
<a id="d134"></a>
### D134 · 无 Org ID 候选的 ID 生成与转正目标

- **状态**：生效 · **确认日期**：2026-12-30
- **决定**：节点 ID 统一使用 RFC 4122 UUID；缺 ID 候选允许通过绑定版本内的 `target.nodeSeq` 转正，并在同一计划写入 `:ID:` 与 `:KIND:`。
- **理由/边界**：避免要求用户手工补 ID；`nodeSeq` 仅在该文档版本内有效。
- **规范位置**：[数据模型](technical/data-model.md#候选转正与-id-生成)
- **相关**：D44、D46、D50、D55、D128、D130、D132。
```

迁移：

- D130–D139 等条目中的 RPC 字段表、操作前提/编辑语义、日期规则、任务语义细节移入 `protocols.md`、`data-model.md`、`documents.md`；决策条目只留结论与理由。
- 已被修订/取代条目保留原编号，标注状态与替代决策（如 D03 → D33，D54/D132 被 D135 修订的部分）。
- 删除残留的“待定：……见 Dxxx”式旧状态；若已解决则改为链接规范，未解决则移入 `open-questions.md`。
- 保留“确认日期”作为历史信息，但规范文档不再写日期。

### 4.4 主题规范 `technical/*`

按主题而非 D 编号组织；每个主题文档内部统一采用“职责与边界 → 规范 → 不变量与验收要点 → 相关决策/场景”的结构。

| 目标文档 | 来源内容（合并后删除原处重复） |
|---|---|
| `data-model.md` | `PIM-Requirements.md` 5.1–5.5 中的模型细节；`technical/documents.md` 的节点身份、文件身份、来源引用、类型识别、内容范围、Record 边界、关系查询/持久化/链接、关系写入与查询、判断边界与演进；`decisions.md` 的 D41–D68、D134–D138 中业务字段/语义规则（`KIND`、属性、日期 `OCCURRED`/`CREATED`/`TARGET_ID`/`DATE`、任务状态/NEXT/CONTEXTS/ARCHIVE、完成事件 occurrence ID、关系链接格式） |
| `documents.md` | `technical/documents.md` 的文档写入分工、同步、按需补写、跨文件保存；`technical/interaction.md` 的写入前校验、单目标修改、转入 Live 重试、按操作比较、原版本读取、重试上限/分工、确认期间变化、结构化确认、长正文差异、批量修改、分组/撤销/恢复、等待同步、主动发送、文档会话/令牌/间接 Buffer/写保护 D105–D119；`decisions.md` D87–D103、D105–D119 的规则抽取 |
| `indexing.md` | `technical/documents.md` 的统一节点索引与重建、索引交接、异步更新、遗漏恢复、独立记录恢复、并发更新、全量重建切换/收尾、存储隔离；`technical/backend.md` 的 S2/S5 索引与存储布局、扫描/重试/覆盖/重建；`technical/documents.md` 的 S2 解析器与索引原型（转为当前规范，不再写“原型”）；搜索与性能 T3 现状约束 |
| `protocols.md` | `technical/rpc.md` 全部协议内容（删除“本地验证”过程，移入 research；删除与 D122 矛盾的“待确认”）；`technical/interaction.md` 的通信边界、RPC 生命周期/服务管理/LSP 端点/S1 最小协议；`technical/backend.md` 的 D125 协议细化；`decisions.md` D120–D125、D130–D133 中的方法名/字段表（抽取到本文件） |
| `backend.md` | `technical/backend.md` 的模块边界、依赖方向、原始记录接口、外部适配边界、AI 编排边界；删除各段“实现状态（原型）”长段落与“建议包/仍待确认”措辞；S1–S5 切片作为历史验证计划移入 `archive/implementation-plan.md` 或 `status.md` 验证记录 |
| `interaction.md` | `technical/interaction.md` 的工作流分工、工作情境与编辑器上下文、交互与扩展规范、读取语义（用户可观察部分）、Emacs 视图/命令/确认展示/适配模块边界；删除“既有决定与早期候选”“提案”措辞；实现状态移出 |
| `integrations.md` | 现有 `technical/integrations.md`；合并 AI 授权边界 D137 的规范表述与材料/会话要求；移除“候选实现/待确认”过程性内容；Foliole/MCP 未验证项移入 `open-questions.md` 或 research |

### 4.5 场景文档 `workflows/*`

统一结构：

```markdown
# 任务与项目

## 范围与入口
## 行为规范（用户可观察）
## 验收场景
## 相关设计
```

- 已确认的行为改写为陈述句；删除“当前困难与需求”“建议工作流”“候选验收”“待讨论”。
- 验收场景按端到端用户故事保留，系统内部验收要点放主题规范，避免同一验收写两遍；场景文档可链接主题规范中的不变量。
- 未决定的内容全部移到 `open-questions.md`，正文只留一句“未决事项见开放问题”。
- `questions.md` 中大量示例可保留为规范示例（帮助理解），但去掉“假设场景/可以”等讨论语气，并确保与 `data-model.md` 的关系/判断规则一致，不重复定义规则。

### 4.6 调研与归档

- `technical/emacs-document-research.md`、`go-document-research.md`、`go-ai-research.md` 移入 `technical/research/`；`rpc.md` 的本地验证、`backend.md`/`documents.md` 的实验验证记录一并移入对应 research 文档，规范文档只保留结论与引用。
- `current-architecture.md` 移入 `archive/legacy/current-architecture.md`；`docs/design.org`、`docs/record.org`、`docs/emacs-module.org` 移入 `archive/legacy/`（只读保留）。
- `implementation-plan.md` 移入 `archive/`。
- `handoff.md` 拆分：有价值的下一轮建议移入 `status.md` 的“后续待办/下一步”；其余（决策摘要表、讨论约定、阶段状态）删除，迁移完成后删除 `handoff.md`，或仅保留一页“当前迭代与阅读入口”并链到 `status.md`。
- `archive/2026-12-28-v0/` 保持不动，不参与链接检查和导航维护。

### 4.7 `status.md` 设计（新增）

目的：唯一的“实现/验证状态”来源，供测试调整和对照实现使用。

建议结构：

1. 状态定义：`未实现`、`原型/部分实现`、`已实现（单元测试）`、`已实现（集成测试）`、`与设计偏离/已知缺陷`。
2. 需求追踪表（按 `R-*`/`NFR-*`）：

| 需求 | 规范位置 | 实现位置 | 测试/验证 | 状态 | 差距/备注 |
|---|---|---|---|---|---|
| R-TASK-01 | `technical/data-model.md#...` | `internal/domain/task` | `task_test.go` | 已实现（单元） | ... |

3. 关键设计条目追踪（按主题/D 编号可选）：文档协作、写安全、索引重建、RPC、Emacs 视图等，链接到规范与测试。
4. 已知缺陷与偏差清单（从 `docs/USAGE.md` 已知问题与代码审查合并，保留可复现信息）。
5. 后续迭代待办（原 `handoff.md` 下一轮建议 + `open-questions.md` 中实现待办）。

`docs/USAGE.md` 的“可用性边界与已知问题”保留用户视角摘要，状态细节链接 `status.md`，避免两处独立维护。

## 5. 需要同时修正的矛盾与过时点

执行整合时逐项以当前代码和 D01–D139 为准核对：

1. `PIM-Requirements.md` R-TASK-02：`AVAILABLE_FROM`/`SCHEDULED`/`DEADLINE`/`CONTEXTS`/`ARCHIVE` 已非候选；按 D132/D135/D138 改为正式语义。
2. `PIM-Requirements.md` R-TIME-02 的“待实现”与 D69/D136 字段规则；`OCCURRED`/`CREATED`/`TARGET_ID`、日记 `DATE`/`CREATED` 统一归 `data-model.md`。
3. `PIM-Requirements.md` 中所有“待实现/待验证/原型”标记移入 `status.md`；链接锚点改为稳定主题标题。
4. `core.md` 第 5 节决策表与 `handoff.md` 决策摘要表删除；阶段状态移入 `status.md`。
5. `technical/documents.md` “一致性提案”“SQLite 候选”“建议实现”：改为定案规范；已实现部分不再写“原型”，未实现约束写入 `status.md`。
6. `technical/interaction.md` “既有决定与早期候选”“交互与扩展设计（提案）”改为规范陈述；“仍待讨论”中已决策的删除，未决的进 `open-questions.md`。
7. `technical/backend.md` “建议包/存储选型仍待确认/S1 暂不实现/实现状态（原型）”按当前规范和 `status.md` 重写。
8. `technical/rpc.md` 删除“清单合并保护规则仍待确认”（D122 已定）；“本地验证”移入 research；方法字段以 D130–D133 抽出的统一表为准。
9. `open-questions.md` 删除已解决的 A1–A3、T2 等段落；只保留真正未决问题（现有 Q6b–Q6e、场景细节、工作空间细节、T3/T4 中未决部分、材料复习/存储边界等），并逐条标注影响文档与是否阻塞实现。
10. `workflows/*.md` 中“建议/候选/待讨论”统一改写或迁移；“待实现”标签删除。
11. `current-architecture.md`、`docs/*.org` 移入归档；`README.md` 不再把 legacy 现状文档列作当前设计参考。
12. `decisions.md` 中 `待定`/`见 Dxxx` 旧状态清理；被后续决策修订的条目（如 D54 与 D135、D132 与 D135、D34 的“待定”等）更新状态与替代关系。

## 6. 分阶段实施计划

建议每次只处理一个主题文档，每步可单独审阅，避免“一次大改”产生新的矛盾。

### 阶段 0：建立基线与映射（不改正文）

- 创建 `status.md` 的空白骨架与追踪表模板。
- 生成“旧文档章节 → 新文档位置 → R/D 编号”映射表（可放本计划附录或临时清单）。
- 运行全量链接/锚点检查，记录现有断链。

### 阶段 1：目录与归档迁移（保留 git 历史）

- `git mv` 调研文档到 `technical/research/`；legacy 说明与旧笔记到 `archive/legacy/`；`implementation-plan.md` 到 `archive/`。
- 更新 `README.md` 导航与职责表；新增目标目录占位文件（先迁移标题）。
- 不改正文内容，只修路径链接。

### 阶段 2：拆分主题规范并去重

按依赖顺序执行：

1. `data-model.md`：先确定业务模型与字段规范，作为其他文档引用基准。
2. `documents.md`：合并文档协作、写安全、确认/批量、令牌/适配边界与写保护。
3. `indexing.md`：合并解析器、索引、覆盖、重建、存储隔离、搜索与性能约束。
4. `protocols.md`：合并 RPC/LSP 协议与业务方法字段。
5. `backend.md`：只留 Go 模块边界、依赖方向、存储/适配边界。
6. `interaction.md`：只留 Emacs 交互与视图规范。
7. `integrations.md`：AI 会话/材料/授权规范。
8. `decisions.md`：抽取细节到上述文档后精简条目，保留编号与锚点。
9. `workflows/*.md`：统一为“范围/行为/验收场景/相关设计”，删除问答措辞与重复规则。
10. `requirements.md`：最后回写精简需求与正确链接，确保每条 R-* 可追踪到规范与验收。

### 阶段 3：清理状态与开放问题

- 完成 `status.md`：按需求/主题登记实现位置、测试、状态、差距，合并 `docs/USAGE.md` 的已知缺陷与 `handoff.md` 建议。
- 重写 `open-questions.md`：只留未决问题，逐条链接影响文档。
- 删除/精简 `handoff.md`，更新 `docs/USAGE.md` 指向 `status.md`。

### 阶段 4：维护机制与检查

- 更新 `README.md` “写作与维护约定”：
  - 需求只写 R-*/NFR-*；规范只写当前设计；决策只写决定与理由；状态只写 `status.md`；未决只写 `open-questions.md`；调研只写 research。
  - 新增或修改规则时的更新顺序：主题规范 → 需求（若有范围变化）→ 决策（若改变既定决定，新增 D 编号）→ 验收场景 → `status.md` → 必要时 `USAGE.md`。
  - 正文禁止出现过程性状态词（候选/提案/待确认/待实现/待验证/原型已实现）；状态只在 `status.md` 使用。
  - 标题不使用 D 编号与状态；D 锚点固定在 `decisions.md`。
- 提供检查脚本（可加入 Makefile 的 `docs-check`）：
  - 检查 Markdown 相对链接与锚点是否有效；
  - 检查非 archive/research 文档是否出现禁用状态词；
  - 检查 `status.md` 是否覆盖所有 `R-*`/`NFR-*` 与关键词条；
  - 检查 D 编号引用是否存在于 `decisions.md`；
  - 检查术语是否在 `glossary.md` 定义（可定期人工核对）。
- 建立章节模板：`technical/*.md`、`workflows/*.md`、`status.md` 表头固定，减少风格漂移。

## 7. 验收标准

文档调整完成后应满足：

1. **无问答残留**：非 archive/research 文档中不再出现“候选/提案/待确认/待讨论/建议实现/当前困难/早期尝试/答/问”等过程性表述（必要时保留“约束/理由”）。
2. **单一来源**：每条规范只有一个完整定义位置；其他位置均为链接；修改一个主题规则不需要改超过 3 个文档（主题规范、需求链接、status）。
3. **需求可追踪**：每个 `R-*`/`NFR-*` 有规范/验收链接；`status.md` 有对应状态与实现/测试位置；无孤儿 D 编号引用。
4. **状态唯一**：实现状态只出现在 `status.md` 和面向用户的 `USAGE.md` 摘要；设计文档标题与小节无状态后缀。
5. **无过时矛盾**：第 5 节列出的矛盾项全部处理；`decisions.md` 中被修订条目状态与替代关系明确。
6. **导航清晰**：`README.md` 中每个文档的职责、阅读顺序、变更维护规则与实际目录一致；archive/research 不参与当前规范导航。
7. **检查通过**：链接/锚点检查、禁用词检查、需求覆盖检查全部通过。

## 8. 后续维护约定（拟写入 `README.md`）

- 新决定：先在 `open-questions.md` 确认 → 在 `decisions.md` 新增 D 编号（只写决定/理由/影响）→ 更新唯一主题规范 → 更新需求/验收场景 → 更新 `status.md` → 从 `open-questions.md` 移除问题。
- 修改既有设计：直接改主题规范；若改变已确认决定，新增决策并标注取代关系，禁止只改一处或多处复述。
- 实现变化：只更新 `status.md`（及必要时 `USAGE.md`），不改设计文档来迁就实现；若实现偏离设计，记录偏差并决定修实现或走设计变更。
- 文档审阅：以主题为单位审阅（一份规范 + 对应验收场景 + status 行），避免跨多个按决策编号堆叠的文档核对。
