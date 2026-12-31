# Go AI 交互项目调研

2026-12-28。服务于 [D09、D33–D39、D76–D79](../../decisions.md)、[AI 工作流](../../workflows/ai.md) 与 [AI 集成方案](../integrations.md)。版本、许可证和活跃度于 2026-12-28 通过 GitHub API 与 Go 模块代理核对。本文只记录候选与取舍建议，没有确定依赖或会话存储方案。

## 需求约束

需要的能力和边界：

- 独立会话为主，支持多模型、多服务商和切换（D09）。主要使用 DeepSeek、Claude 和 Codex。
- 只发送用户确认过的材料，保存实际输入、来源、顺序、范围与可还原内容，分开保存原始回复和人工结论（D76）。
- 原始业务记录与派生索引物理隔离，可从原始记录重建索引（D77）。
- Go 为常驻本地服务，负责外部适配、业务规则和后台自动化；Elisp 负责交互、选材和 Org 编辑（D33–D36）。
- 当前不部署或训练本地模型。工具执行、全库读取和文件修改的授权尚未确定（A1–A3）。
- 希望普通扩展小而可读，不为通用插件框架预留复杂度。

因此需要区分三层：**模型调用/Agent 运行库**、**会话领域与来源记录**、**外部协议适配**。没有找到能同时满足 D76 的现成 Go 会话服务；第三层可以复用，第二层应自建。

## 候选项目

### 模型与 Agent 框架（可直接作为 Go 库引入）

| 项目 | 核查版本与许可证 | 可复用能力 | 主要代价或边界 |
|---|---|---|---|
| [cloudwego/eino](https://github.com/cloudwego/eino) | v0.9.24，Apache-2.0，Go 1.18 基线，约 1.4 万星，2026-12 活跃 | [eino-ext](https://github.com/cloudwego/eino-ext) 已提供 OpenAI、Claude、DeepSeek、Gemini、Ollama、OpenRouter 等 ChatModel 适配；组件包含 Tool、Retriever；ADK 提供工具循环、多 Agent、中断与恢复、`CheckPointStore`；compose 支持工作流图；callbacks 可接观测 | 框架抽象较多，工作流图对个人工作流可能过重；核心仍是 0.x；会话持久化不是 D76 所需的材料快照与人工结论模型 |
| [charmbracelet/fantasy](https://github.com/charmbracelet/fantasy) | v0.48.6，Apache-2.0，Go 1.27，约 1100 星，2026-12 活跃 | 统一多服务商接口，含 Anthropic、OpenAI、`openaicompat`、OpenRouter、Google、Bedrock 等；Agent、工具调用、流式与重试；Crush 使用它作为模型/Agent 层，OpenAI 兼容层可接 DeepSeek | 面向 Agent 生成，不提供会话持久化和来源快照；0.x API 仍会变化；会提高 Go 最低版本 |
| [google/adk-go](https://github.com/google/adk-go) | v2.11.0，Apache-2.0，Go 1.26.12，约 9100 星，2026-12 活跃 | 代码优先的 Agent 工具包；内置 Gemini、Anthropic、OpenAI 模型；`mcptoolset`、工具确认；session/event 模型与内存、数据库、Vertex 后端；多 Agent 工作流 | 优化方向偏 Gemini 和部署型 Agent；session 事件模型服务于运行状态，不能直接当来源记录存储；依赖和体量较大 |
| [tmc/langchaingo](https://github.com/tmc/langchaingo) | v0.1.18，MIT，Go 1.26，约 9800 星，2026-12 活跃 | 覆盖面广：多家 LLM、chains、agents、memory、vectorstores、文档加载器；模块图裁剪后只引入所需包 | 0.x，抽象偏 Python LangChain，部分组件质量与维护节奏不一；对只做多模型调用和来源保存偏重 |
| [genkit-ai/genkit（Go SDK）](https://github.com/genkit-ai/genkit) | Go 模块 v1.15.0，Apache-2.0，Go 1.25 | 统一生成 API、flow、工具调用、prompt 文件、插件与观测 | 主要面向应用 flow；会话来源模型同样需自建；本次未深入核对 Go 包细节 |
| [maximhq/bifrost](https://github.com/maximhq/bifrost)（`core` 模块） | core v1.21.0，Apache-2.0，Go 1.27.4，约 1.1 万星 | 统一 23+ 服务商的 OpenAI 兼容网关，支持故障转移、负载均衡、语义缓存、MCP gateway；`core` 可作为库嵌入 | 面向网关服务，依赖多、体量大；个人单用户本地服务引入独立网关收益有限，可与框架对比后再决定 |

### 服务商 SDK 与协议客户端

| 项目 | 核查版本与许可证 | 用途 |
|---|---|---|
| [openai/openai-go](https://github.com/openai/openai-go) | v3.111.0（v3），Apache-2.0，官方 | OpenAI 及兼容接口（DeepSeek 等）；流式、工具调用和原始响应可见 |
| [anthropics/anthropic-sdk-go](https://github.com/anthropics/anthropic-sdk-go) | v2.27.0（v2），Apache-2.0，官方 | Claude Messages API；流式、工具调用 |
| [modelcontextprotocol/go-sdk](https://github.com/modelcontextprotocol/go-sdk) | v1.9.1，MIT 向 Apache-2.0 过渡，Go 1.25，官方与 Google 合作维护 | MCP 客户端/服务端；可作为 Foliole 材料服务的客户端。优先于社区实现 |
| [mark3labs/mcp-go](https://github.com/mark3labs/mcp-go) | v1.10.0，MIT，约 9300 星 | 另一套成熟的 MCP Go 实现；若只用客户端，官方 SDK 与最新协议支持更直接 |
| [coder/acp-go-sdk](https://github.com/coder/acp-go-sdk) | v0.20.0，Apache-2.0，0.x 有破坏性升级 | Agent Client Protocol 的 Go SDK。可让 Go 作为客户端接入 Claude Code、Codex 适配器等外部 Agent；只能看到 ACP 会话事件，不能保证取得底层每次模型请求 |
| [ollama/ollama](https://github.com/ollama/ollama) | MIT | 本地模型运行与客户端。当前决定不部署本地模型，仅当未来需要离线模型时考虑；其接口也兼容 OpenAI |

### 可借鉴但不能直接作为库引入

| 项目 | 核查信息 | 可借鉴内容 | 注意 |
|---|---|---|---|
| [charmbracelet/crush](https://github.com/charmbracelet/crush) | 约 3 万星，Go，FSL-1.1-MIT（源码可用、非 OSI 开源），主要代码在 `internal/` | 会话/消息 SQLite 表与迁移、上下文压缩和检查点、权限确认、MCP 管理、ACP、Agent 循环、按项目组织工具 | 不能导入 `internal` 包，许可限制也不适合直接复制代码；仅参考结构与行为。模型/Agent 层使用的是 Apache-2.0 的 Fantasy |
| [danielmiessler/Fabric](https://github.com/danielmiessler/Fabric) | 约 4.5 万星，MIT，Go 1.26，活跃 | 可复用 prompt “pattern” 的组织方式、多服务商接入、REST server 与命令行共用能力 | 以 CLI 与 `internal/` 为主，不是可嵌入的会话库；状态和来源保存能力简单 |
| [presbrey/aichat](https://github.com/presbrey/aichat) | 22 星，MIT，最后推送 2025-07 | 很薄的统一 chat 封装 | 规模小、近期不活跃，不建议作为依赖 |
| [charmbracelet/mods](https://github.com/charmbracelet/mods)、[gptscript-ai/gptscript](https://github.com/gptscript-ai/gptscript) | 均已归档（2026 年） | 历史设计参考 | 不再引入 |

### 后续检索相关（暂不选型）

- 向量检索可用 [chromem-go](https://github.com/philippgille/chromem-go)（MPL-2.0，嵌入式、零第三方依赖）或 SQLite 的 `sqlite-vec` 绑定。当前应先完成来源快照和索引重建，语义召回在需要时再评估。
- Emacs 侧已记录的 gptel、agent-shell 适合作为现成聊天/ACP 客户端对照；它们不解决 Go 侧的 D76 来源与快照存储。

## 建议的分层与组合

1. **模型调用层先用最小可替换接口。** 在 Go 领域层定义自己的 `Model`/`Chat` 接口（输入消息、工具定义、材料引用，输出流事件与原始响应），具体实现可选：
   - 追求控制力与精确记录原始请求/响应：先用官方 Go SDK（`openai-go/v3` 接 DeepSeek 等兼容接口，`anthropic-sdk-go/v2` 接 Claude），自行实现很薄的重试与流式封装。
   - 需要统一多服务商、Agent 工具循环：评估 Eino 或 Fantasy。Eino 对 DeepSeek/Claude/OpenAI 适配齐全，且有工作流、HITL、检查点与回调，适合工作流内调用和后续 Agent；Fantasy 更小、更聚焦，但 0.x 且要求 Go 1.27。
2. **会话领域自建。** 用户输入、提交材料（来源 SourceRef、范围、顺序、快照/不可变版本）、原始回复、人工结论分开保存，原始记录使用追加写入的 JSONL 或独立原始表；检索统一索引从原始记录派生并可重建（D76、D77）。Agent 框架的 session/event 或 checkpoint 只作为运行状态，不能作为来源记录的唯一副本。设计可参考 Crush 的会话/消息存储拆分和 ADK 的 event/Service 抽象，但不复制受限代码。
3. **MCP 作为材料服务与工具适配。** 接入 Foliole 时在 Go 侧用官方 MCP SDK 做客户端，并把“取下一条材料/提交评分”的幂等与重试纳入业务层；执行前核对实际安装版本的工具定义。
4. **外部 Coding Agent 单独评估。** 若需要复用 Claude Code/Codex 等已有 Agent，可比较 Elisp 的 agent-shell（ACP 客户端）与 Go 的 `coder/acp-go-sdk`。先明确 A1：ACP 只能拿到可见会话事件；若要记录底层每次模型请求，仍需在模型调用层记录或接受 A1 放宽为可见往来。
5. **不引入独立 AI 网关作为首版组件。** Bifrost 等网关适合多服务商路由、缓存和故障转移；当前本地单用户服务直接调用或经框架适配即可，减少进程和依赖面。

## 建议先验证的实验

1. 用 Go 1.27 临时模块分别接入 Eino、Fantasy 与官方 SDK，以 DeepSeek（OpenAI 兼容）和 Claude 各跑一次流式请求，比较依赖数量、构建时间、错误与重试行为。
2. 确认能否在调用边界完整取得：实际发送的消息与顺序、系统提示与工具定义、原始流式响应/完成原因。若框架隐藏了原始请求，记录方案必须补回调或改用 SDK。
3. 用固定样例模拟 D76 验收：材料修改/删除后重开会话、从空索引重建检索、查看原始回复与人工结论。确认候选框架的运行状态与会话来源存储解耦。
4. 核对 Go 基线升级影响：`golib/go.mod` 当前为 Go 1.23.4；Fantasy/Bifrost 要求 1.27，ADK Go 要求 1.26.12，Eino 兼容较低版本，官方 SDK 与 MCP SDK 需分别核对。
5. Foliole MCP 实测取决于实际安装版本，验证取下一条材料、提交评分以及失败重试不重复评分。

## 倾向结论

- **可直接引入的候选**：Eino（综合能力最强且符合 DeepSeek/Claude 用法）、Fantasy（轻量多服务商与 Agent）、官方服务商 SDK（最小依赖、最易精确留痕）、官方 MCP Go SDK（Foliole/工具接入）；外部 Agent 可选 ACP Go SDK。
- **只借鉴、不导入**：Crush（会话存储、权限与压缩结构）、Fabric（pattern 组织）、ADK/Eino 的 session 与 checkpoint 设计。
- **必须自研**：AI 会话来源记录、材料选材与快照、人工结论与原始回复分离、可重建索引、权限与授权边界（A1–A3）。
