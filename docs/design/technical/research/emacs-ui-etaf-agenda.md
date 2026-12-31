# Emacs UI 重构调研：ETAF Agenda 与 Memo 任务工作台

2026-12-31 · 技术调研与候选方案，不改变现行规范。对应 [交互规范](../interaction.md)、[ETAF 选型问题](../../open-questions.md)、[任务工作流](../../workflows/tasks.md) 与 [R-INT-01、NFR-01](../../requirements.md)。

**建议先用 `etaf` + `etaf-ui` 做一个可独立打开的只读任务工作台，保留现有命令与 Org 编辑器。** 借鉴 Agenda 的单 Buffer 分栏、语义主题、键盘焦点和状态投影，不依赖 `etaf-agenda` 本身，不迁移其 SQLite、任务规则或撤销栈。第一轮验证的是「找任务 → 看详情 → 跳到原文 → 原位返回」，而不是一次替换所有视图。

关键证据：本地批处理下，500 和 5,000 条中文任务的虚拟列表首次都只调用了 24 次行渲染函数。但将 5,000 条任务倒序后，选中 ID 没变，选中行却不可见。**选择谁**和**让它出现在视口哪里**必须分开处理。图形 Emacs 下的字体、缩放、焦点和真实 RPC 延迟仍需独立验证。

## 1. 调研范围与依赖

| 对象 | 核对版本 | 依据 |
|---|---|---|
| Agenda | 0.2.2，`c5b6eb6` | [入口、依赖与公开边界](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/etaf-agenda.el#L1-L51)；[应用说明](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/README.md) |
| ETAF 核心仓 | `33aa160` | [包职责](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/README.zh-CN.md)；下表为本次实际检出的包版本，不是通用最低要求 |
| Memo | `a2f23de` | 以该版本 `elisp/` 源码分析交互；项目进度以 [status.md](../../status.md) 为准 |

Agenda 是 **Emacs Lisp 文本应用**。页面用 Elisp 表达式声明，布局和交互最终落在 Emacs Buffer 上，不需要浏览器、DOM、JavaScript 或独立前端进程。一个 pane 是画布内的逻辑区域，不是 Emacs Window。侧栏、列表、详情可以独立交互，同时保留原生 mode line，真正编辑 Org 时再进入普通 Buffer。

| 层次 | 实测检出版本 | 在渲染链路中的职责 |
|---|---|---|
| `etaf-ui` | 0.3.27 | 成品控件，如分栏拖柄、输入框、徽标、虚拟列表；Agenda 也自行组合任务行等业务组件 |
| `etaf` | 0.3.33 | `etaf-view`、`etaf-define-component`、响应式状态、应用生命周期、焦点和事件分派 |
| `ebox` | 3.1.26 | 保留盒子树，布局、绘制，增量更新受影响的盒子及 Buffer 行；通过文本属性承载原生交互 |
| `ecss` / `ekp` | 0.1.8 / 1.0.15 | 样式层叠与计算 / 段落断行。支持 CSS 式属性不意味着应用在执行 Web CSS |

Agenda 包头声明 Emacs ≥ 29.1、`etaf` ≥ 0.3.29、`etaf-ui` ≥ 0.3.24。实际试验使用上表整组版本；例如这版 `etaf-ui` 自身要求 `etaf` ≥ 0.3.31。Memo 试验时应记录整组版本，不能只锁 Agenda 的最低依赖。其 README 提到的 `etaf-db` 在此版已[合入 etaf](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/etaf/etaf.el#L2724-L2737)，是 [Agenda 本地存储](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-store.el#L1-L31)所用能力，不是 Memo 画任务行需要接入的数据库。

源码依据：[ETAF 挂载到 Ebox](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/etaf/lisp/etaf-runtime.el#L146-L178) · [Ebox 增量发布](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/ebox/ebox.el#L15-L27) · [Ebox 原生交互](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/ebox/README.zh-CN.md) · [etaf-ui 公开组件目录](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/etaf-ui/etaf-ui.el)。下文引用上游内部函数只为解释实现，不是建议调用的 API。

## 2. Agenda 如何组织前端

### 2.1 从打开应用到移动一行

```text
etaf-agenda-open
  ├─ 创建或复用应用实例：store + snapshot + refs
  ├─ 构造 handlers（快捷键）与 actions（组件回调）
  └─ etaf-app-open → etaf-agenda-view → shell
         ├─ topbar / sidebar / 当前页面 / inspector / footer
         └─ 视口变化 → :on-fit → 批量更新宽、高 → 重新计算布局

键盘或点击 → handler / action → 更新选择等 ref
  → 依赖该 ref 的组件更新 → Ebox 发布变更 → 必要时滚动、聚焦
```

- **生命周期**：[入口](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-app.el#L51-L143)先检查同一文件是否已打开，命中就复用，而不是每次重新挂载。框架的 [`etaf-app-open`](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/etaf/etaf.el#L3388-L3449)默认会先关闭同名应用，且 `:display t` 直接使用选中窗口。Memo 应显式决定复用、实例名和窗口展示函数，不能只换一个 Buffer 名就假设返回位置会保留。
- **状态与投影**：[model](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-model.el#L326-L390)把 `:snapshot`、页面、输入、选中、抽屉、尺寸等拆成 `etaf-ref`。[plan](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-model.el#L591-L670)按快照身份和筛选等参数缓存当前页计算结果。列表容器可以不跟踪瞬态选中和编辑值，让行组件自己读。这样移动光标不必重做整页分组。Memo 也应让快照替换与选择变化走不同路径。
- **提交后的动作**：[shell](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-views.el#L34-L80)用 `etaf-computed` 和 `etaf-watch :flush 'post` 等到新节点已挂载再滚动或进入输入框。筛选改变时重置滚动有独立逻辑，不能把刷新、切页、从 Org 返回都当成「回到第一行」。

### 2.2 布局、视觉与键盘

[布局函数](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-layout.el#L16-L113)统一计算列数和行预算；[根组件](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-views.el#L256-L353)用纵向 Flex 放顶栏、内容和底栏，在内容区用横向 Flex 排列各 pane。`ch` 是字符宽度单位，`lh` 是行高单位，`px` 用于精确分配。`etaf-display-metrics` 和窗口可用像素决定列数，不能直接拿整个 Frame 的宽度。

| Agenda 视口 | 实际布局策略 | Memo 值得借鉴的部分 |
|---|---|---|
| ≥126 列 | 默认左导航 + 主区，详情按需打开；日历另有日程栏 | 项目筛选与列表可共存，不为关闭的详情预留空白 |
| 88–125 列 | 收起左栏，仍可并列显示详情 | 把项目入口移到顶栏，保留当前筛选文字 |
| <88 列 | 主区单列；打开详情后替换主区 | 返回时恢复选择与滚动，不额外拆 Window |
| ≤25 行 | 另设紧凑模式，与宽度分档独立 | 压缩装饰性留白，保留来源、覆盖状态和退出提示 |

**行的稳定性比边框更重要。** [任务行](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-views-atoms.el#L396-L489)把选择指示、状态标记、标题与尾部信息分开，为选中标记预留固定空间，未选中时填空。先核算尾部信息再裁剪标题。列表的 `:key` 用于保持条目身份；`:ref` 用于定位控件。主区 `:pane`、`:on-direction`、行的 `:role` 与 `:on-press` 让焦点和激活不必依赖文本所在行。

**颜色表达角色，按键表同时生成帮助。** [主题适配](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-theme.el#L16-L50)通过 `etaf-define-app-theme` 将表面、正文、选中、警告等语义色映射到控件，根组件提供主题。布局以底色和留白分层，而非给每个区域画框。[键表](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-keys.el#L18-L48)将动作映射为 `(键 函数 标签)`，同时服务按键分发和 `?`。`Tab`、方向键、`Esc` 等走框架协议，应用通过 `:on-dismiss` 逐层退出。

### 2.3 两处不能直接照搬

1. **长列表。** Agenda 的[分组预算](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-model.el#L449-L471)按组分配预览行，`section-limit` 默认 16，可展开更多；[今日页](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-views-today.el#L190-L249)按条目 ID 建行。它不是把全部任务交给虚拟列表。Memo 的全量任务页可另试 [`etaf-ui-virtual-list`](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/etaf-ui/etaf-ui.el#L1087-L1114)，首版固定一行高；分组概览才采用「预览 + 展开」。
2. **搜索。** Agenda [将输入与生效查询拆开](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/lisp/etaf-agenda-model-nav.el#L187-L203)，交互模式下非空输入防抖 60 ms，批处理和清空时立即更新。这只能减少触发次数。Memo 的 RPC 还会超时、乱序和断线，不能用同一个计时器解决。

## 3. 本地验证

GNU Emacs 31.1，`-Q --batch`，隔离 HOME，两个上游仓按第 1 节提交检出。只加载源码目录，不安装到用户 Emacs，不访问个人 Org 文件。

| 验证 | 结果 | 不能由此推出 |
|---|---|---|
| [Agenda ERT](https://github.com/emacs-taf/etaf-agenda/blob/c5b6eb656be697c8c7ec32beed89c6aa84633efa/tests/etaf-agenda-tests.el) | 43/43 通过，含导航、详情退出、窄屏、搜索、主题、快捷键 | GUI 实际色彩、中文字体宽度、输入法体验 |
| [虚拟列表 ERT](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/etaf-ui/tests/etaf-ui-virtual-list-tests.el) | 6/6 通过，含 5,000 行、动态高度、滚动锚点、键盘和空态 | 全量 RPC、JSON 解码、筛选和建索引的耗时也恒定 |
| 自建中文列表实验 | 两个不同名的未显示 Buffer 使用相同的 `:ref 'tasks`，选择和激活独立；关闭 A 后 B 仍能移动 | 同一 Buffer 在两个不同宽度的图形窗口中能独立布局 |

### 中文任务与重排实验

复现条件：`etaf-app-open` 设置 `:display nil`、固定视口 96 × 24；每个实例独立持有数据和选中值两个 ref。生成向量，每行 `:orgId` 为 `t0`、`t1` …，标题为 `搜索服务·分词任务 %04d`。`etaf-ui-virtual-list` 高 20 行、`:item-height 1`、`:overscan 4`，以 `:orgId` 为 `:item-key`，初选 `t0`。渲染函数计数，并给选中行加 `> `。聚焦列表后通过实际 `key-binding` 调用命令。

| 操作 | 观察 |
|---|---|
| 打开 A（5,000 行）、B（500 行） | 两者首次 `render-item` 各调用 24 次，首行中文可读 |
| A 按 End、RET；B 按 ↓、RET | 分别激活 `t4999`、`t1`；`etaf-scroll-offset` 分别为 4980、0 |
| 将 A 的数据 ref 替换为倒序向量，保持 `selected-key` | 仍选 `t4999`，偏移仍为 4980，Buffer 可见文本中找不到该选中行 |
| 调用 `(etaf-scroll-to runtime 'tasks 0)` | `t4999` 在首行重新可见；关闭 A 后 B 再按 ↓、RET 激活 `t2` |

原因与[该版选择跟随逻辑](https://github.com/emacs-taf/etaf/blob/33aa1603d417788438e5ca3714001d26b814abda/packages/etaf-ui/lisp/etaf-ui-virtual-list.el#L469-L493)一致：自动跟随以选中键变化为触发条件。**建议把上述倒序用例作为 Memo 的回归测试**，不修改 ETAF 私有状态。24 是行回调次数，不是毫秒数，也不是对完整页面复杂度的承诺。

上游测试复跑方法（Bash，两个仓库为同级目录，分别检出上述提交）：

```bash
test_home="$(mktemp -d)"
p="$PWD/etaf/packages"
paths=(-L "$p/ecss" -L "$p/ekp" -L "$p/ebox" -L "$p/etaf" -L "$p/etaf-ui")
(cd etaf-agenda && HOME="$test_home" emacs -Q --batch "${paths[@]}" -L . \
  -l tests/etaf-agenda-tests.el -f ert-run-tests-batch-and-exit)
HOME="$test_home" emacs -Q --batch "${paths[@]}" -l "$p/etaf-ui/tests/etaf-ui-virtual-list-tests.el" \
  -f ert-run-tests-batch-and-exit
```

## 4. Memo 现有 UI 的改造点

当前 [memo-ui.el](../../../../elisp/memo-ui.el) 约 1,720 行。最影响体验的不是缺少颜色，而是选择、查询和显示位置相互依赖。仅给现有字符串增加 face，无法解决刷新跳行、跨视图返回和详情请求阻塞。

| 入口与源码位置 | 现有行为 | 重构切入点 |
|---|---|---|
| `memo-ui-tasks-mode`、`memo-ui--refresh-tasks`，约 74–185 行 | `tabulated-list-mode` 固定六列，标题 30 列、ID 20 列；本地筛选也重新查任务，打印后回 `point-min` | ID 放详情，标题用剩余宽度；在已加载快照上筛选，刷新按 ID 恢复 |
| `memo-ui--task-at-point`、`memo-ui-complete-task`、`memo-ui-open-entry`，354–419 行 | 用表格 ID 或行属性推断目标；有标题时优先按标题找 Org 原文 | 将从 point 取目标和执行动作分开；同名标题按文件和稳定 ID 定位，定位不唯一时提示，不猜测写入目标 |
| `memo-ui--refresh-task-focus`，1073 行起 | 顺序查询 tasks、record、timeline；后两者出错时转为 nil | 已选行立即展示摘要；显式展开再取正文，历史按需请求；错误与无内容分开显示 |
| `memo-ui--render-timeline`、`memo-ui--refresh-search`，1209、1477 行起 | 时间线缓存全量响应、切片后清空重画；搜索提交后同步等待 | 保留时间线筛选、分页语义，先改行展示；搜索单独改为可取消的异步读取 |
| [memo.el](../../../../elisp/memo.el)、[UI 集成测试](../../../../elisp/test/memo-ui-test.el) | 入口、派生模式、Buffer 名、header line、point 和真实写回都有调用者或断言 | 新入口和新 Buffer 并行；不要把旧模式的测试改成只检查新画面的字符串 |

## 5. 目标体验：任务工作台

以下是 Memo 的交互草图，不是上游截图。首屏优先回答「当前范围是什么、数据可靠吗、下一条要做什么」。工作台只管理自己的画布，不替用户重排其他窗口。

```text
Memo   任务   项目：搜索服务  ·  状态：进行中          Saved  ·  覆盖不完整 2  ·  诊断 1

 项目                任务  3                                      详情  /  已保存
 全部                ▎进行中  A  验证中文双字检索       01-03     验证中文双字检索
 ▸ 搜索服务           进行中  B  补齐超时测试           01-05     搜索服务  ·  A
   文档工具           进行中     整理回归样例                     截止 2027-01-03
 未归项目                                                         正文摘要…
                                                                  排除 1 条独立记录
                                                                  查看原文  /  进入专注

 j/k 移动    / 筛选    i 详情    RET 原文    f 专注    g 刷新    ? 帮助    q 返回
```

- **信息层级**：顶栏显示工作范围、Saved/Live、覆盖和诊断；主行依次为固定选择槽、状态文字、优先级、弹性标题、日期。全项目视角还有空间才显示项目名。ID、完整路径、版本与长标签放详情，窄屏先收起重复元数据，不能截掉风险提示。标题按显示宽度而非字符个数裁剪，完整内容可从详情读取。
- **颜色与密度**：首轮用 `native` 跟随 Emacs，另测一组亮暗主题。正文用前景色，来源和次要信息用弱化色，当前行用选中底色和左侧竖标；焦点面板另有文字或边缘指示。警告和失败同时提供文字，不把颜色当成状态本身。不全局改字号、字体或 mode line。
- **响应式布局**：用第 2 节的断点做起点，按主区实际可用宽度二次决定是否收栏。窄屏举例：`任务 · Saved · 覆盖不完整 2` → 单列列表 → `i` 后单列详情 → `Esc` 回同一行。详情和主列表各自滚动；虚拟列表本身负责纵向滚动，不再嵌套同方向的滚动主区。
- **键盘优先**：`j/k`、方向键移动，`Tab/S-Tab` 换区域，`/` 先用 minibuffer 筛选。与 Agenda 不同，Memo 保留列表 `RET` 跳原文、`f` 进专注、`v` 查 Record、`g` 刷新、`q` 返回，另设 `i` 看只读详情。`Esc` 先退当前输入或浮层，再关详情。`?` 只列当前可用动作。第一轮不显示未接入的写按钮。
- **鼠标与返回**：点击行只选择，点击明确的详情或原文入口才打开；鼠标和快捷键共享同一动作。详情不自动进入「继续任务」。进入 Org 前保存来源窗口、视图、筛选、选中键和行在视口中的位置；从工作台发起的跳转提供显式返回，不改全局 Org 键位。

### 数据不完整时如何显示

按 [索引覆盖规范](../indexing.md) 和 [文档语义](../documents.md) 表达，不使用单一的「没有结果」模板。

| 输入 | 展示与动作 |
|---|---|
| 正在首次加载 / 刷新旧快照 | 区分「正在加载」与「正在刷新，显示上次结果」；后者保留选中与阅读位置 |
| `complete` 且空 | 无筛选时显示当前范围无任务；有筛选时显示无匹配并提供清除筛选 |
| `partial` / `rebuilding` | 显示可用条目和缺口或重建提示，允许查看覆盖详情；空列表也不声称全局无记录 |
| `not_ready` / 请求失败 | 分别显示索引未就绪或失败原因，提供重试、同步入口；不自动重建、不以空快照覆盖旧数据 |
| Record 详情 | 标示来源；实际片段与 `excluded` 分开展示，不用整棵子树代替 Record。Live 内容须显式标会话和版本，不混入 Saved 列表 |

## 6. 建议的代码边界与数据流

保留 [Elisp 模块边界](../interaction.md)。以下文件名仅用于说明候选拆分；先把任务页做通，再从第二个页面提取共用组件，不先造一套 UI 框架。

```text
memo.el / memo-ui.el                 原命令与旧 Buffer；新增独立试验入口
    ├─ memo-ui-model.el              快照 → 行、筛选、选中键、返回锚点（纯 Elisp）
    ├─ memo-ui-actions.el            显式目标 → 查询、跳转、工作流、结果反馈
    │    ├─ memo-api.el → memo-rpc.el → Go
    │    └─ memo-modify.el / memo-org.el → 现有修改、确认与 Org 编辑流程
    └─ memo-ui-etaf.el               按需加载 ETAF，管理挂载、主题、布局、焦点和键表
         └─ memo-ui-etaf-tasks.el    任务列表、行、详情；只读状态并回调动作
```

### 6.1 任务页的最小状态

| 数据 | 所有者与失效时机 |
|---|---|
| 业务快照 | `memo-api-tasks` 的规范化结果，保留 `:tasks`、`:coverage`、`:diagnostics` 和原始文件依据；仅成功查询时替换 |
| 可见行 | 纯函数从快照和筛选生成向量、键到下标及原对象的映射。读 `:node` 的 `:orgId`、`:title`、`:todoKeyword`、`:priority`、`:planning` 和 `:project`；日期复用 `memo-api-planning-date`。不在 Elisp 重算项目归属或重复树范围 |
| 交互状态 | 每实例独立的页面、筛选、`selected-key`、`inspector-key`、焦点区域、滚动锚点、返回栈。多选集合与当前键分开；不能把焦点、当前行和实际选材当成同一件事 |
| 请求状态 | 每实例、每查询通道独立的代次、请求句柄、目标键、加载和错误状态。关闭时取消计时器与本实例请求，不断开共享 RPC |

正式任务用唯一 `orgId` 做键，保留 `realPath`、`accessPath`、`contentHash` 等原始依据；标识缺失、冲突时禁止按标题执行写操作。候选项可能没有 ID，临时行键只能在当前快照内使用。时间线同一任务可有多次事件，应使用事件身份，不能只用任务 ID。不要为每个历史 ID 永久 `intern` 一个符号：列表用稳定标量键，控件只需少数固定 `:ref`。

**刷新算法（固定一行高）**：

1. 记录选中键、旧下标、`行内位置 = 旧下标 − 旧滚动偏移`，区分用户是否主动滚离了选中行。仅移动选中行不发 RPC、不重建行向量。
2. 在同一批更新中替换快照和可见行。仍匹配则保留原键；已消失则选旧下标处的后一条，没有则选末条，空集清空选择。若详情目标消失，关闭详情并明确提示，不能把旧操作转移到新行。
3. 在 `:flush 'post` 后，重排或返回时按新下标恢复位置：`目标偏移 = clamp(新下标 − 行内位置, 0, max(0, 总行数 − 视口行数))`，调用 `etaf-scroll-to`。主动滚离时改用首个可见项作锚点。切换到全新筛选时才有意重置；不在每次绘制后强制拉回。

### 6.2 读取与写入各走一条路径

- **读取**：[memo-api.el](../../../../elisp/memo-api.el) 经 [memo-rpc-request](../../../../elisp/memo-rpc.el#L224-L253) 同步返回。虽然内部用了 `jsonrpc-async-request`，调用方仍在循环等待。首轮允许手动 `g` 查询和显式加载详情；不要在行渲染、方向键或主题切换时调用。需要实时搜索时，由 RPC 层公开可取消的异步接口，API 层沿用响应规范化，组件不直接接触连接。
- **防止旧响应覆盖**：输入改变即递增搜索代次，防抖后发请求；详情请求另用一路代次。仅当实例仍存活、代次相同、查询参数或目标键仍匹配时更新。旧成功和旧错误都丢弃，回调不 `pop-to-buffer`。取消只是节省资源，不能代替代次检查。
- **写入**：从旧的 `memo-ui-complete-task` 等提取接受显式目标的函数，旧命令仍可从 point 取目标调用。新行以用户看到的快照建立 Saved 依据，例如 `task.complete` 带原 `savedHash` 与 `expectedState`，交给 [memo-modify-send-bind](../../../../elisp/memo-modify.el#L127-L150)。`needs-confirmation` 仍由原流程展示和确认；不能静默换用新哈希重试。区分应用结果、持久化状态和索引刷新，不能把 `applied` 等同于 Saved 列表已经更新。
- **原生编辑**：新增进度复用 [memo-org-add-progress-for-task](../../../../elisp/memo-org.el)，长正文回 Org。UI 不直接调 `eglot--`、不写文件、不新增第二套撤销或 SQLite 镜像。跨视图确认、差异展示和重建仍可先复用原入口。

## 7. 迁移顺序与选型依据

| 阶段 | 最小交付 | 判定或回退 |
|---|---|---|
| A：只读对照 | 独立试验命令，按需加载 `etaf` 和 `etaf-ui`，新 Buffer 展示任务、筛选、覆盖、详情、原文跳转和返回；接真实 `memo-api-tasks` | 未安装依赖时原 `M-x memo`、原生 Org 命令照常使用。对比相同 Saved 快照的任务 ID、顺序、状态、截止日和覆盖 |
| B：任务闭环 | 复用显式目标动作，接回 `c` 完成、`s` 状态、`a` 进度，再接候选转正和任务转项目 | 同名、冲突、确认取消、目标消失、未保存内容都不能写错；原集成测试与新画布测试并行 |
| C：第二种列表 | 时间线先保持分页，再试日期分组；搜索接异步。由第二个页面提取共用列表和详情组件 | 验证多事件身份、快速切换和延迟回包。专注、项目树、日记、问题和会话按工作流逐项评估，不强制把所有 Buffer 合成一个 |
| D：决定默认入口 | 比较 ETAF 与原生列表的真实使用结果，再决定是否切换 `memo` | 若 GUI 性能、焦点或可维护性不达标，保留纯模型和动作层，用原生 `tabulated-list-mode` / `special-mode` 加语义 face、动态列和详情窗口；不长期维护两套业务逻辑 |

### 图形 Emacs 验证清单

| [开放问题](../../open-questions.md) | 具体验证方法 |
|---|---|
| 中文长列表 | 500 / 5,000 行并加真实 Saved 数据；中英混排、长项目名、全角标点、emoji、不同字体。测首屏、连续移动、翻页、更新和重排；标题不挤掉日期，选择指示不导致文字抖动 |
| 切换焦点 | 列表 → 详情 → minibuffer → 取消 → 列表；快速切换目标后旧回包不改变焦点。验证按键帮助、鼠标与键盘动作一致，输入中文时快捷键不截获文本 |
| 窗口缩放 | 覆盖 87/88、125/126 列、25/26 行、72 × 20、分屏、`text-scale-adjust`、亮暗切换；关闭详情后仍能看到选中行 |
| 多实例 | 同一 Daemon 的两个 Frame 各开独立实例，使用不同项目筛选。关闭其一不影响另一实例；同一 Buffer 异宽多窗口另测，不承诺同一画布同时适配两种宽度 |
| 热修改 | 重新求值行组件和键表后显式重挂载，保留可序列化视图状态；重复打开、关闭后检查计时器、监听器和旧回调不累积 |
| 返回定位 | 列表末尾开 Org，再返回；期间分别测试重排、移除、刷新失败、窗口已关闭。验证恢复所选目标和相对位置，而非仅比较 Buffer 名 |

性能以 [NFR-01](../../requirements.md) 为对照：首屏约 300 ms、搜索首批约 500 ms、保存后约 1 秒更新是工程目标，不是本次测量结果。分别记录冷启动和常驻 Daemon 下的 RPC、解码、行投影、布局发布与可交互总耗时，保留中位数和 P95。若瓶颈在全量传输，不应用虚拟列表的行数结果为后端性能背书。

**选型结论**：ETAF 值得进入阶段 A，尤其适合在一个窗口内保持列表、上下文和只读详情。是否成为默认前端，取决于上述 GUI 与真实工作流验证。无论最终采用哪种渲染器，先把动作从 point 解耦、按稳定身份恢复位置、把覆盖状态和写入依据保留下来，都能直接改善 Memo 的使用体验。
