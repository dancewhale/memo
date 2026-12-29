# memo 项目现状架构说明

> **现状快照，非目标架构。** 本文只描述既有代码实现，不构成设计依据；目标架构见[核心总体架构](core.md)与[决策登记表](decisions.md)。

> 代码快照：`de79110`（2026-12-23）。文中区分“代码实际行为”和“文档/注释中的描述”，便于后续讨论哪些部分可以复用、哪些边界需要重画。

> **代码位置**：旧 Elisp 与 Go 实现已移动到仓库根目录 `legacy/`；本文中的旧代码路径均相对于 `legacy/`。新后端代码位于根目录 `cmd/`、`internal/`。

## 1. 项目定位与总体结论

memo 是一个运行在 Emacs 中的 Org 阅读与间隔重复工具。用户在 Org 文件中书写结构化笔记，memo 把标题（headline）作为学习和复习的对象，用 FSRS 算法安排复习时间。

当前系统由两个进程组成：

- **Emacs 侧（Elisp）**：提供阅读/复习界面、树形导航、批注与遮盖（cloze）、评分操作。
- **Go 侧（常驻守护进程）**：负责解析 Org、维护 SQLite 数据库、计算复习计划、管理阅读队列、提供查询与同步接口。

磁盘上的 `.org` 文件和 SQLite 数据库同时存在，但职责不同：

- `.org` 文件是用户直接阅读和编辑的原始文本载体。
- SQLite 保存解析后的标题树、属性、标签、批注、FSRS 卡片状态与复习日志。
- 数据库中的内容变化可以回写为整个 Org 文件；文件变化通过导入/同步重新进入数据库。

两张关键的事实需要先指出：

1. **系统没有独立的 Note/Card 表。** 每一条 `Headline`（物理标题或虚拟标题）就是一个可学习对象，`FsrsInfo` 与它一对一关联。
2. **通信不是 gRPC。** `docs/design.org` 中关于 grpc/emodule 的描述已经过时；实际使用的是内嵌的、基于 S 表达式的 EPC/elrpc 实现，Emacs 与 Go 双向各开一个 EPC 端点。

## 2. 总体架构

```
┌──────────────────────────────── Emacs 进程 ────────────────────────────────┐
│ 用户命令 / 界面层                                                           │
│   memo-note.el  memo-buffer.el  memo-treemacs.el  memo-annotation*.el      │
│        │                                                    │              │
│        ▼                                                    ▼              │
│  memo-api.el（RPC 适配、结果解析、memo-note/annotation/file 结构体）        │
│        │                                                                    │
│        ▼                                                                    │
│  memo-bridge.el（启动 Go 进程、同步/异步调用）                              │
│  memo-bridge-epc.el（EPC 客户端/服务端协议）                                │
│        │  TCP: Emacs → Go（调用方法）        ▲ TCP: Go → Emacs（回调）      │
└────────┼─────────────────────────────────────┼──────────────────────────────┘
         ▼                                     │
┌──────────────────────────────── Go 守护进程 ─┼──────────────────────────────┐
│ cmd/main.go + options：参数、单例配置、进程启动                              │
│   ├─ org.Api：文件同步、标题/属性修改、虚拟标题、批注                        │
│   ├─ card.Api：复习、撤销、卡片查询、阅读队列、复习历史导航                 │
│   └─ client.EmacsEpcClient：调用 Emacs 的 eval-in-emacs 等回调              │
│        │                                                                    │
│        ▼                                                                    │
│ 领域与数据访问层                                                            │
│   card/（FSRS 调度）   org/parser（Org 解析）   db/query（查询 DSL）         │
│   db/（文件/标题 CRUD、缓存、阅读队列、批注、备份）                          │
│   import/（文档转换导入）                                                   │
│        │                                                                    │
│        ▼                                                                    │
│ storage/（GORM 模型、初始化）+ storage/dal（生成的数据访问代码）             │
│        │                                                                    │
│        ▼                                                                    │
│  SQLite (.mcache/memo.sqlite 或 --dbpath)       Org 文件（磁盘）             │
└─────────────────────────────────────────────────────────────────────────────┘
```

### 2.1 双进程启动与握手

启动链路由 Emacs 发起（`memo-bridge.el`）：

1. Emacs 启动自己的 EPC 服务端，暴露 `eval-in-emacs`、`get-emacs-vars`、`get-emacs-var` 三个回调方法。
2. Emacs 通过 `start-process` 启动编译出的 Go 可执行文件 `server daemon --emacs-port <port> --dbpath <dir> ...`。
3. Go 侧初始化 SQLite、自动迁移表结构，选择一个空闲端口作为自己的 EPC 服务端。
4. Go 作为客户端连接 Emacs 的 EPC 端口，调用 `eval-in-emacs` 执行 `(memo-bridge--first-start <go-port>)`。
5. Emacs 收到端口后建立到 Go 的 EPC 连接，此后通过 `memo-bridge-call-sync` 等方法调用已注册的 Go 方法。

这条握手的意义是：**Emacs 是进程的启动者和主要调用方，但 Go 也能反向调用 Emacs**，例如数据库修改写回文件后调用 `memo-reload-org` 让已打开的 buffer 重新加载。

### 2.2 RPC 形式与数据约定

- Go 侧用 `epc.MakeMethod(name, handler, ...)` 注册方法；Elisp 侧用字符串方法名调用。参数和返回值按 S 表达式/EPC 规则编码，不是强类型 IDL。
- Go 业务方法普遍返回 `db.Result{Data, Err}`。Elisp 的 `memo--parse-result` 先检查 EPC 层错误，再把 `Err` 转成 `user-error`，其余取出 `Data`。
- 返回值通常是 GORM 结构体或其切片，Elisp 用 alist 按字段名（如 `ID`、`FileID`、`Due`）解析为 `memo-note` 等结构体。
- 调用以同步为主：Emacs 阻塞等待 Go 返回。桥接层保留了异步调用和 deferred 基础设施，但业务 API 基本都走 `memo-bridge-call-sync`。
- 协议没有版本号、方法清单文件或生成代码；方法签名和返回字段由前后端手工保持一致。

## 3. 仓库与模块地图

| 路径 | 语言 | 角色 |
|---|---|---|
| `memo.el` | Elisp | 配置变量、编译/启动/停止 Go server 的入口 |
| `memo-core.el` | Elisp | overlay 基础操作、narrow 到 Org 子树、生成文件 ID |
| `memo-note.el` | Elisp | 评分、暂停/恢复、撤销、查找与阅读下一条 |
| `memo-card.el`, `memo-cloze.el` | Elisp | 卡片隐藏与 cloze 的基础实现 |
| `memo-api.el` | Elisp | 所有 Go RPC 的封装、返回结果解析、数据对象定义 |
| `memo-bridge.el`, `memo-bridge-epc.el` | Elisp | 子进程管理、EPC 客户端/服务端、双向调用 |
| `memo-buffer.el` | Elisp | `*memo-review*` 阅读/复习 buffer、状态浮层、编辑与跳转 |
| `memo-treemacs.el` | Elisp | 基于 treemacs 的文件树/虚拟标题树渲染与导航 |
| `memo-annotation*.el` | Elisp | 批注（高亮、评论、重要、cloze）的展示、编辑与区间调整 |
| `golib/cmd/main.go`, `golib/cmd/options/` | Go | 命令行、配置单例、服务启动 |
| `golib/pkg/org/` | Go | Org 文件/虚拟文件模型、导入同步、修改后回写 |
| `golib/pkg/org/parser/` | Go | Org 词法/语法解析、AST 到存储结构的转换 |
| `golib/pkg/card/` | Go | FSRS 调度、复习/撤销、卡片 API、复习历史导航 |
| `golib/pkg/db/` | Go | 文件/标题/FSRS/批注数据访问、内存缓存、阅读队列 |
| `golib/pkg/db/query/` | Go | 面向笔记的查询字符串解析与查询构造 |
| `golib/pkg/storage/` | Go | GORM 表模型、数据库初始化、Org 序列化 |
| `golib/pkg/storage/dal/` | Go | gorm/gen 生成的数据访问代码 |
| `golib/pkg/import/` | Go | EPUB/Markdown/HTML/PDF 转 Org 的导入流程 |
| `golib/pkg/client/` | Go | 反向调用 Emacs 的 EPC 客户端 |
| `golib/elrpc/` | Go | 内嵌的 EPC 协议实现（当前 `go.mod` 用 replace 指向本地目录） |
| `golib/pkg/index/`, `golib/pkg/logger/` | Go | 未接入的 Bleve 索引实验代码、日志封装 |

## 4. 领域模型与数据设计

### 4.1 核心实体

表结构定义在 `golib/pkg/storage/org.go` 和 `golib/pkg/storage/fsrs.go`。

| 实体 | 关键字段 | 说明 |
|---|---|---|
| `File` | `ID`, `FilePath`, `Hash`, `MetaContent` | 一个普通 Org 文件。`ID` 来自文件头 `:PROPERTIES:` 中的 `:ID:`，是业务主键；`Hash` 用于判断文件是否变更 |
| `Headline` | `ID`, `FileID`, `ParentID`, `Level`, `Order`, `Title`, `Content`, `Weight`, `Source`, `ScheduledType`, 时间字段 | 普通标题或虚拟标题。`FileID` 表示属于哪个物理文件；`HeadlineID` 表示虚拟标题挂靠的物理标题 |
| `Property` | `HeadlineID`, `Key`, `Value` | 除 ID、SOURCE、WEIGHT、SCHEDULE 之外的任意 Org 属性 |
| `Tag` | `HeadlineID`, `Name` | Org 标签 |
| `Clock` | `HeadlineID`, `Start`, `End` | LOGBOOK 中的时间记录 |
| `FsrsInfo` | `HeadlineID`, 嵌入的 FSRS `Card` | 一张卡片当前的全部调度状态：Due、Stability、Difficulty、State、Reps 等 |
| `ReviewLog` | `HeadlineID`, 嵌入的 FSRS `ReviewLog`, 复习前卡片快照字段 | 每次评分的不可变历史；同时保存评分前 Card，供撤销恢复 |
| `Annotation` | `ParentHeadlineID`, `Start`, `End`, `ChildHeadlineID`, `Type`, `Face`, `CommentText` | 存在于阅读视图中的文本批注，不等同于 Org 原文的一部分 |

### 4.2 物理标题与虚拟标题

这是当前模型中最特殊的设计：

- **物理标题**：来自 `.org` 文件，`FileID` 指向所属 `File`，`ID` 通常由 Org 属性显式提供。
- **虚拟标题**：只存在于数据库，不写入任何 Org 文件。它通过 `ParentID` 挂在某个标题下，`HeadlineID` 指向它所属的物理根标题，`FileID` 为空字符串。它有自己的 `ID`、内容和 `FsrsInfo`，因此也参与阅读、复习和统计。

虚拟标题有两种用途：

1. 在阅读界面中基于当前笔记内容创建“子笔记”（`CreateVirtHead`），作为独立卡片。
2. 由批注生成（`CreateHeadlineFromAnnotation`），把批注评论挂成子标题。

虚拟标题会沿 `HeadlineID` 归属到某张物理卡片，缓存查询时通过 `Headline.HeadlineID IN (...)` 一次性把某文件下的虚拟标题合并进来。虚拟标题没有独立的 `File` 记录，其“虚拟文件”由根标题 ID 代表，内容通过把树重新序列化成 Org 文本来提供。

### 4.3 标题属性与“卡片开关”

解析器把 Org 标题上的特殊属性映射为字段：

| Org 属性 | 字段 | 作用 |
|---|---|---|
| `ID` | `Headline.ID` | 业务身份；缺失时生成 UUID |
| `MEMO_NOTE_SOURCE` | `Source` | 来源链接 |
| `MEMO_NOTE_WEIGHT` | `Weight` | 排序权重，默认 50 |
| `MEMO_NOTE_SCHEDULE` | `ScheduledType` | `normal` / `suspend`，控制是否参与学习 |

除此之外的属性进入 `Property` 表，可按 key/value 查询。所有标题都会获得 FSRS 状态，但并非所有标题都被某条查询或阅读队列视为“当前可学卡片”；是否可学由查询条件、`ScheduledType` 和 FSRS `State` 共同决定。

### 4.4 文本位置与批注

批注的 `Start`/`End` 是相对于所属标题 `Content` 文本的字符区间，类型有 highlight、comment、important、cloze 四种。批注不进入 Org 文件，也不随文件回写保存；它保存在 SQLite 中，在打开阅读 buffer 时投影为 Emacs overlay。标题内容被外部修改后，原有字符偏移不会自动追踪，需要用户手动调整区间或编辑时重建。

## 5. Go 后端模块设计

### 5.1 进程入口与配置（`cmd/`）

**职责**：解析命令行、初始化全局配置和数据库、选择端口、启动 EPC 服务并注册 API。

**实现思路**：

- `options.ConfigInit()` 返回全局单例配置，参数来自命令行或 `MEMO_*` 环境变量。
- `appstart` 依次执行：初始化日志 → 打开 SQLite 并 `AutoMigrate` 所有表 → 设置生成的 DAL 默认实例 → 查找空闲端口 → 启动 elrpc 服务 → 创建 `OrgApi`、`CardApi` 并注册方法 → 建立到 Emacs 的客户端 → 通知 Emacs 连接 Go 端口 → 阻塞等待连接。
- 数据库默认在 `~/.mcache/memo.sqlite`，可通过 `--dbpath` 或 `MEMO_DB_PATH` 修改。
- `test` 子命令保留着调试代码，不是正式功能入口。

### 5.2 EPC 通信层（`golib/elrpc/` 与 `pkg/client/`）

**职责**：在 Emacs 与 Go 之间传递方法调用和值；同时支持 Go 作为服务端（被 Emacs 调用）和客户端（调用 Emacs）。

**实现思路**：

- `elrpc` 是 EPC 协议的 Go 实现，包含 S 表达式编码器、解码器、解析器、RPC 服务端和客户端。它通过 TCP 传送带长度前缀的消息。
- Go 注册处理函数后由 `StartServerWithPort` 监听；Emacs 的 epc 客户端按方法名发起调用并接收返回值。
- 反向通道由 `pkg/client.EmacsEpcClient` 封装，核心能力是 `EvalInEmacs`：把方法名和参数格式化成一段 Elisp S 表达式，通过 Emacs 的 `eval-in-emacs` 回调执行。文件写回后的 `memo-reload-org` 就是这样触发的。
- 目前这是仓库内自行维护的协议实现，`go.mod` 通过 `replace` 指向本地 `./elrpc`；其测试也是仓库中仅有的 Go 自动化测试。

### 5.3 卡片与复习领域（`pkg/card/`）

**职责**：提供面向 Emacs 的卡片 API，执行 FSRS 评分、撤销、初始化和“今日已复习”导航。

**关键设计**：

- 包级变量 `Scheduler = fsrs.NewFSRS(fsrs.DefaultParam())` 是唯一的调度器，参数使用默认值，没有在数据库或配置中持久化。
- 评分值在 API 边界是字符串 `Again/Hard/Good/Easy`，进入领域层后转成 `fsrs.Rating`。
- 复习前检查卡片是否到期；到期才调用 `Scheduler.Repeat(card, now)` 得到四个评分分支，把所选分支写回 `FsrsInfo`，同时把包含评分前快照的 `ReviewLog` 插入数据库，两步在同一事务中完成。
- 撤销只允许撤销“今天该标题最新的一条复习记录”：用日志中保存的评分前快照恢复 `FsrsInfo`，并物理删除该日志。这避免了反向计算 FSRS 状态。
- 新导入标题的 FSRS 记录是异步补齐的：`ScanInitFsrs` 启动 goroutine，查找没有 `FsrsInfo` 的标题并逐条创建初始卡片，然后清空缓存。
- “今日已复习列表”是包级内存缓存：从当天的 `ReviewLog` 取唯一 `HeadlineID`，按复习时间排序；复习或撤销会使缓存失效，下一次导航重新查询。前后翻页通过一个全局索引实现。

**API 层**（`card/api.go`）主要分三类：

1. 复习：`ReviewNote`, `UndoReviewNote`, `GetNextReviewCard`, `GetPreviousReviewCard`。
2. 新卡阅读队列：`GetFileHasNewCard`, `GetNextNewCard`, `GetPreviousNewCard`, `GetNextFileNewCard`, `GetPreviousFileNewCard`, `SetCurrentNewCard`。
3. 查询与结构展示：`FindNote`, `FindNoteList`, `GetFileByFileID`, `GetFileChildrenCard`, `GetFirstFileHeadCard`, `GetHeadChildrenCard`, `GetHeadChildrenVirtCard`, `GetHeadContentByID`, `GetHeadFilePath`。

API 本身较薄，主要做参数校验、调用领域函数或缓存、把结果装入 `db.Result`。

### 5.4 Org 解析、导入与回写（`pkg/org/`）

#### 解析器

**职责**：把 Org 文本转换为可供数据存储的标题树和文件元数据。

**实现思路**：

- 手写词法分析，把每行识别为 headline、任务时间、drawer、关键字/注释或普通段落；以递归下降方式按标题层级构造 Section/Headline AST。
- 解析器保留标题的标题文本、TODO 状态、优先级、标签、属性 drawer、计划/截止/完成时间、LOGBOOK、正文，以及文件级别的元内容和 `ID`。
- `SqlWriter` 把 AST 写成 `storage.File` 和 `storage.Headline`：递归建立父子关系，按同级出现顺序生成 `Order`，把属性拆到 `Property/Tag/Clock`，并通过 `options` 中定义的属性名识别 memo 专有字段。
- 文件必须包含文件级 ID，否则导入返回 `MissFileID` 并跳过。标题如果没有 ID 会生成 UUID，但该 ID 只在当时生成，回写后才会固化到文件，存在重新解析时身份变化的可能。

#### 文件模型与数据库增量同步（`org/file.go`, `org/headcache.go`）

**职责**：加载文件、判断是否需要重新解析、比较磁盘与数据库中的标题并更新数据库。

**实现思路**：

- 先计算文件内容的 MD5。如果数据库已有相同 hash 的文件且不强制刷新，直接使用数据库中的结果；否则重新解析。
- 写入数据库前，对解析得到的标题逐条计算“标题文本序列化结果”的 hash，与数据库中同一文件的标题比较：hash 变化则更新，新增则创建，数据库中已不存在的标题从文件中“解绑/删除”。属性、标签、LOGBOOK 先按标题整体替换再保存标题。
- 文件记录只在路径、hash 或强制刷新时更新。所有写操作之后都会让相关的内存文件缓存失效并尝试重建。
- `UploadFile` 和 `UploadFilesUnderDir` 是批量同步入口；单文件上传完成后可触发 FSRS 初始化，目录批量同步则在最后统一初始化。

#### 修改与回写

**职责**：让 Emacs 修改标题、内容、属性后能持久化并反映到 Org 文件。

**实现思路**：

- `UpdateOrgHeadTitle/Content/Property` 先更新数据库，再启动后台 goroutine，在文件级互斥锁下调用 `ExportOrgFileToDisk`。
- 导出不是局部 patch，而是从数据库读取文件及完整标题树，通过 `storage.Headline.String()` 重新拼出整个 Org 文本，与内存中 hash 比较后整体覆盖文件，并通过反向 EPC 让 Emacs revert 已打开的 buffer。
- 因为导出按固定顺序输出标题、时间计划、属性、LOGBOOK 和正文，写入后的文件是数据库模型的一种规范形式；解析器不认识的 Org 语法细节不会再出现在回写结果中。
- 标题修改的 goroutine 与“重新计算标题 hash”的 goroutine 是分开的，没有统一事务包裹数据库修改、文件写入和 hash 更新。

#### 虚拟文件

虚拟文件不是独立磁盘文件。`UploadVirtFile` 把一段 Org 文本解析成挂在某个根标题下的虚拟标题集合，再更新数据库；`GetVirtfileContent` 把该根标题及其虚拟子树序列化成 Org 文本返回，供 UI 展示和编辑。

### 5.5 缓存、统计与卡片发现（`pkg/db/filecache.go`）

**职责**：为界面和队列提供按文件组织的标题树、每张卡片的 FSRS 信息，以及等待、到期、超期等聚合统计，避免每次查询都重建完整树。

**实现思路**：

- `FileHeadlineCache` 保存一个文件的 `RootHeads` 树、`HeadMap`（ID → 节点）和文件级统计。
- 构建时先查该文件的所有物理标题并左连接 FSRS，再查挂在这些标题下的虚拟标题；随后建立父子关系、按 `Order` 排序，并把物理子节点和虚拟子节点分到两个数组。每个节点先计算自己的统计，再自底向上累加为子树统计。
- 节点状态分成：`State=0` 视为等待学习的新卡；已学习但 Due 落在当天或之前分别计入“今日待复习”和“超期”。`NeedReview` 根据到期时间设置。
- 全局管理器按文件 ID 缓存，默认有效期 10 小时（注释写 5 分钟，以代码值为准）；另有全局 `headCacheMap` 支持仅凭标题 ID 找节点。缓存失效按文件删除，再异步重建。
- `GetFileHasNewCard` 直接从数据库查询存在新卡（State=0）的文件 ID，作为阅读队列的输入。

这里的聚合统计写回节点的 `HeadlineWithFsrs` 字段，因此同一个对象既包含单张卡片信息，也包含子树汇总信息。

### 5.6 新卡阅读队列（`pkg/db/queue.go`）

**职责**：维护“还没有学过、按阅读顺序看”的队列，与 FSRS 到期复习队列相互独立。

**实现思路**：

- 队列是进程内单例，保存每个含新卡文件的 `FileCardList`：一个双向链表，节点是标题 ID，外加当前索引、过期时间和是否读完标记。
- 初始化时找出所有包含新卡的文件，用缓存中的 `RootHeads` 深度优先展开：先当前节点，再物理子节点，再虚拟子节点，子节点均按 `Order` 排序。这形成与文章结构一致的阅读顺序。
- `NextNewCard`/`PreviousNewCard` 在当前文件的链表中前后移动，并用 `isCardNew` 跳过已经不新的卡片（`FSRS.State != 0` 或暂停）。到文件边界时由 API 切换到下一个/上一个含新卡的文件。
- 文件链表有独立过期时间，过期后在保持原当前位置的前提下重建。队列本身不持久化当前文件/标题位置；重启后从第一个含新卡文件开始，但 Elisp 可通过 `SetCurrentNewCard` 显式定位（书签恢复也走这个接口）。
- 查询“没有新卡的文件”或判断是否读完时，需要区分“列表为空”和“列表有内容但都被跳过”两种情况；当前实现主要以前后扫描返回空字符串表示无结果。

### 5.7 查询子系统（`pkg/db/query/`）

**职责**：给检索和可配置的“下一条”提供一个小型查询 DSL。

**实现思路**：

- 输入是字符串列表，每条形如 `filter:<field>:<value>` 或 `order:<field>:<direction>`，解析为 `QueryUnit`，再按顺序转换成策略对象。
- `QueryBuilder` 持有生成的 `CardDB`，始终先连接 `FsrsInfo`，然后依次应用过滤和排序策略；策略直接给 GORM 查询追加条件，最后执行扫描得到 `HeadlineWithFsrs` 列表。
- 支持按文件、父节点、祖先、标签、属性、类型、状态、到期时间、ID 过滤，以及按权重、Due、层级、出现顺序或随机排序；过滤值支持逗号列表。
- 祖先过滤不是 SQL 递归查询，而是先在内存中按父子关系展开祖先 ID 集合再 `IN` 查询。随机排序与多字段排序有互斥校验。
- `FindNote` 取结果第一条并补全缓存信息，`FindNoteList` 返回多条。查询返回的是原始 `HeadlineWithFsrs`，不带缓存中的子树统计。

### 5.8 批注存储（`pkg/db/annotation.go`, `pkg/org/api.go`）

**职责**：持久化阅读区的文本批注和批注评论，支持批量调整区间，以及由批注派生虚拟标题。

**实现思路**：

- 批注以所属标题 ID 和字符区间定位，属性包括类型、显示 face、评论文本和可选的子标题 ID。
- 原始被批注文本不单独保存，读取时按区间从当前标题内容截取。
- 更新接口分为整条更新、只更新区间、批量更新区间、只更新评论；都以数据库更新为主，不触发 Org 文件回写。
- `CreateHeadlineFromAnnotation` 在批注还没有子标题时创建一个虚拟标题并把评论写入其内容，之后再次调用则更新那个虚拟标题的内容。这个能力与虚拟标题模型耦合。

### 5.9 文档导入（`pkg/import/`）

**职责**：把外部文档转换为可被 memo 导入和同步的 Org 文件。

**实现思路**：

- 根据扩展名选择转换途径：EPUB/MOBI/Markdown/HTML 调用 `pandoc` 转 Org，PDF 先用 `pdftotext` 提取文本再写入临时文件，之后统一做后处理。
- 转换产生的媒体文件先放到临时目录，再把链接改写为相对于最终目录 `media/` 的路径，最后把临时 Org 移入工作区下的 `book/` 或 `article/`。
- 导入只负责生成 Org 文件并返回目标路径；真正写入数据库仍由后续的 `UploadFile` 完成，二者是两步流程。

### 5.10 数据备份与辅助模块

- `pkg/db/fsrs_backup.go` 支持导出/导入 FSRS 数据与 Org 标题数据、清空 FSRS 状态；备份写入固定备份目录下的 JSON 文件，导入时会校验结构并在事务中恢复，随后清缓存。管理接口主要供命令行内部使用，当前没有对应的 Emacs 命令。
- `pkg/storage/dal/` 由 gorm/gen 生成，封装各表的类型安全查询。文档查询和批注查询普遍使用生成 DAL；另有一些路径直接使用 GORM 或 `storage.Engine.Save`，数据访问风格并不统一。
- `pkg/index/` 是一个未接入的 Bleve 示例，`go.mod` 仍保留 Bleve 依赖，但项目中没有建立或查询真实索引的调用链。
- `pkg/logger` 封装 zap，日志级别和数据库日志级别都来自同一个命令行参数。

## 6. Emacs 前端模块设计

### 6.1 运行时与桥接

- `memo.el` 定义目录、数据库路径、日志级别等用户变量，并提供编译 server、启动/停止后台进程的入口。
- `memo-bridge.el` 管理 Emacs EPC 服务端、Go 子进程生命周期和调用封装；它还实现了 `memo-reload-org` 等供 Go 回调的函数。
- `memo-bridge-epc.el` 是从外部 EPC 客户端移植而来的完整实现，包含带长度头的消息收发、deferred 调度、方法注册和错误回传。它既承担协议栈，也承担异步任务队列。由于业务层几乎只用同步接口，deferred 机制更多是被同步等待循环消费。
- 启动失败、Go 进程退出、连接断开通过进程 sentinel 和连接对象状态处理；用户手动停止或退出 Emacs 时会终止 Go 进程。

### 6.2 API 适配与内存模型

`memo-api.el` 是 Elisp 与 Go 的唯一业务边界：

- 定义 `memo-note`、`memo-annotation`、`memo-file` 三个 `cl-defstruct`，并提供 alist/返回值到结构体的构造器。
- 把每个 Go 方法包成一个 `memo-api--*` 函数，统一调用 `memo-bridge-call-sync`，用 `memo--parse-result` 解包错误和 `Data`，再由调用方转换为结构体。
- 同步文件、更新属性、批注 CRUD、阅读导航、应用查询等能力都从这里暴露。
- 当前数据结构以“展示需要什么就放什么”为主：`memo-note` 同时容纳标题字段、虚拟关系、FSRS 状态、子树统计和路径，前端其他模块直接读取这些字段。

### 6.3 阅读与复习界面

**`memo-buffer.el`** 创建并维护专用的 `*memo-review*` buffer：

- 打开笔记时，通过 API 取标题的 `Content`，插入 buffer 并切到 `org-mode`，保存当前 `memo-note` 为 buffer 局部变量。
- 顶部 header line 显示标题；额外创建一个跟随滚动的浮层 overlay 显示统计状态（等待、到期、超期、权重等）。
- 使用 posframe 提供标题/内容/新子笔记的临时编辑框；保存时调用对应更新接口。内容保存采用整段替换，标题保存后会更新本地对象并刷新树节点。
- 支持从阅读 buffer 跳到原始 Org 位置（按 ID 定位并 narrow 到子树），或打开 `Source` 链接。
- buffer 注册了书签构造函数，书签保存笔记 ID 和文件 ID；恢复时重新打开笔记并调用 `SetCurrentNewCard` 恢复阅读位置。
- 复习/暂停/恢复等命令位于 `memo-note.el`，只是对 API 的薄封装；评分后如果当前在复习 buffer，会刷新树上的节点状态。

**`memo-treemacs.el`** 在侧边窗口显示两个 treemacs 树：

- 一个按物理文件标题树展示文件结构，另一个展示当前物理卡片下的虚拟子笔记树。
- 节点标签包含标题、状态、数量等信息，节点 key 由标题 ID/路径组成；支持展开、回车跳转、右键操作、书签和刷新。
- 打开某张卡片时会同时渲染两棵树，并在 review buffer 中打开内容。树的节点数据来自 Go 返回的 `memo-note` 及其子节点 JSON/alist，而不是在 Elisp 中重新计算聚合。

“新卡阅读”和“到期复习”是两条界面入口：新卡通过阅读队列和文件树浏览；到期复习通过查询或今日已复习列表前后翻动。二者最终都落到同一个 review buffer 和同一个评分接口。

### 6.4 批注与 cloze

- `memo-annotation.el` 为当前 buffer 建立三张映射：按笔记 ID 缓存批注、按批注 ID 查对象、按批注 ID 查 overlay。进入 `memo-annotation-mode` 时拉取该标题全部批注并生成 overlay；模式关闭时清除 overlay 与缓存。
- 创建/删除/编辑评论/显示评论都直接调用对应 RPC；overlay 修改后用批量或单条接口把新的字符区间写回数据库。评论编辑通过 posframe 完成。
- `memo-annotation-type.el` 定义批注类型、可选 face 以及类型到样式的映射，还实现 cloze 类型批注的遮盖/恢复显示：遮盖时用占位文本替换被批注区域，显示时恢复原文。
- `memo-annotation-region.el` 是一个独立的区间调整 minor mode，支持按字符或按行扩张/收缩当前批注的 overlay 范围，确认后调用批量区间更新接口，取消则恢复原 overlay 属性。
- `memo-note-cloze-toggle` 只遍历当前 buffer 中的 cloze overlay 并切换隐藏状态，属于纯前端展示，不改数据库。

### 6.5 查找与基础编辑能力

- `memo-note.el` 提供下一张/上一张新卡、下一文件/上一文件、按 `memo-note-query-next` 查询笔记等命令；查询字符串直接传给 Go 的查询解析器。
- `memo-core.el` 提供 overlay 创建/删除、narrow 到当前 Org 子树、为文件生成 ID 等底层函数。
- `memo-card.el` 和 `memo-cloze.el` 提供基于正则和 overlay 的简单隐藏/显示机制及 cloze 交互命令；它们与批注系统中的 cloze 类型是两套并存的实现，前者更偏早期的基础能力。
- `memo-annotation-region.el` 依赖 `ov`，界面还依赖 `treemacs`、`posframe`、`olivetti`、`org-tidy` 等外部包。

## 7. 关键业务流程

### 7.1 同步 Org 文件到数据库

1. 用户在 Emacs 调用同步命令，Elisp 传文件路径和 force 标志给 `UploadFile`。
2. Go 计算文件 hash，判断是否已有同 hash 文件；没有或强制刷新时解析整份 Org。
3. 解析器得到 AST，`SqlWriter` 生成 `File/Headline` 对象并拆出属性、标签、LOGBOOK。
4. 标题与数据库按 ID 对比，按内容 hash 做增删改；随后更新文件记录。
5. 触发异步 FSRS 初始化，补齐尚无调度状态的标题。
6. 文件缓存被失效，下一次界面查询时重建统计树。

目录同步对每个 `.org` 文件重复上述过程，最后统一初始化 FSRS；缺少文件 ID 或重复标题 ID 的文件会被跳过或报错。

### 7.2 打开并阅读一张新卡

1. Elisp 请求下一张新卡；Go 在阅读队列中沿当前文件链表找下一个 `State=0` 且未暂停的标题。
2. 当前文件没有新卡时，API 切换到下一个含新卡的文件，重复查找。
3. Elisp 用返回的 `memo-note` 定位对应的物理根和虚拟子树，渲染 treemacs 树。
4. 再通过 `GetHeadContentByID` 取正文，打开 review buffer，加载批注 overlay 和状态浮层。
5. 用户评分后调用 `ReviewNote`，该卡离开“新卡”集合，缓存和“今日已复习”列表相应失效。

队列位置只保存在 Go 进程内存中；重启后位置丢失，需要靠 `SetCurrentNewCard` 或书签重新定位。

### 7.3 复习与撤销

1. 查询“到期卡片”可由 `memo-note-query-next` 一类查询完成；Go 查询层按 Due、状态等条件筛选并返回卡片。
2. `ReviewNote` 检查是否到期，调用 FSRS 计算四个调度分支，选择对应评分，更新 `FsrsInfo` 并写入含评分前快照的 `ReviewLog`。
3. 刷新该标题所属文件的缓存；更新今日已复习的导航缓存。
4. `UndoReviewNote` 找当天最近一条该标题的日志，把日志中保存的评分前状态写回卡片并删除日志，再刷新缓存。

### 7.4 创建虚拟子笔记

1. 用户在 review buffer 选中一段文本或通过 posframe 输入内容，命令调用 `CreateVirtHead`。
2. Go 创建带 `HeadlineID` 归属、`ParentID` 指向当前标题的标题记录，并立即初始化 FSRS。
3. 刷新关联文件缓存，将其纳入当前物理卡片的虚拟子树。
4. Elisp 刷新虚拟树并跳到新节点；新节点之后也会作为独立卡片进入新卡队列和查询结果。

### 7.5 批注与 cloze

1. 打开笔记时 Elisp 拉取该标题全部批注，按字符区间创建 overlay。
2. 用户选中区域并选择类型创建批注，写入数据库。
3. 调整区间只更新 `Start/End`；添加或编辑评论更新评论字段。
4. cloze 隐藏只是把对应 overlay 的显示内容换成占位符；是否隐藏由前端状态决定。

### 7.6 修改标题并回写文件

1. Elisp 调用更新标题/内容/属性接口。
2. Go 修改数据库字段（标题还会同步重置缓存中的标题），随后在后台 goroutine 中导出整个文件。
3. 导出从数据库重建 Org 文本，若与已知 hash 不同则覆盖磁盘文件，并反向调用 Emacs reload。
4. 标题内容更新另外触发后台重算标题 hash。用户编辑的格式在重建过程中被规范化。

## 8. 当前架构的耦合与复用边界

以下是对现状的归纳，供讨论重构时定位“可保留的能力”和“需要拆开的依赖”。

### 8.1 主要结构与实现特征

| 特征 | 现状 | 对复用/改造的影响 |
|---|---|---|
| 标题即卡片 | 没有独立的 Note/Card 实体，标题、虚拟标题、FSRS 状态通过 ID 直接关联 | FSRS 算法本身容易独立复用；但“什么算一张卡”的模型与 Org 结构、虚拟标题和 UI 紧密绑定 |
| 双份事实来源 | Org 文件保存文本，数据库保存解析结果和调度状态，通过 hash 和全量重建同步 | 文件导入/回写可以抽取，但必须先明确冲突时以哪边为准，以及回写时允许丢失哪些 Org 格式 |
| 全量序列化回写 | 修改任意字段都会从数据库重新生成整个文件 | 简单直接，但无法保留解析器未建模的语法；任何字段解析遗漏都可能造成回写损失 |
| 字符串型 RPC | 方法名、参数和返回字段都由两端手写约定，无 IDL | 协议层可替换为带 schema 的接口；现有方法清单可作为能力清单，但不宜直接视为稳定 API |
| 进程内状态多 | 调度器参数、阅读队列、已复习导航索引、多种缓存均为全局或包级单例 | 领域算法较易抽离；会话状态需要显式建模或持久化后才能独立于单进程生命周期 |
| 缓存与数据库混用 | 查询、统计、展示数据、FSRS 字段常合并成 `HeadlineWithFsrs`；缓存失效分散在多个写路径 | 复用查询或统计能力时要先分清“持久化数据”“派生统计”“会话导航” |
| 虚拟标题承担多种语义 | 子笔记、批注生成内容共用同一套虚拟标题表示 | 它同时影响查询、队列、缓存和文件导出，是最需要先厘清的一处模型边界 |
| 数据访问风格混合 | 生成 DAL、直接 GORM、GORM `Save` 和手写事务并存 | 存储层有可复用组件，但不存在统一 repository 边界 |
| 后台任务无持久化 | 文件回写和 FSRS 初始化用 goroutine 触发，没有任务表或失败重试 | 这些副作用适合作为重构时重新考虑的边界 |
| 前后端 UI 逻辑交织 | 前端缓存 `memo-note` 并直接驱动 treemacs overlay；后端返回展示所需字段和聚合统计 | 可复用的批注/渲染逻辑需要和后端数据结构解耦后单独评估 |
| 文档与实现漂移 | `docs/design.org` 提到 gRPC、Note/Card 一对一、独立 emodule；实际是 EPC、标题即卡片、无独立模块 | 旧设计文档不能作为接口或数据模型依据 |

### 8.2 可以分别评估复用的能力块

这些块之间没有必须保持现有耦合的理由，重构时可逐个判断保留、重写或替换：

- **FSRS 调度算法封装**：输入 Card、时间和评分，输出新 Card 与 ReviewLog；依赖 `go-fsrs/v3`，与 Org、Emacs 基本无关。复习事务和评分前快照可一起保留，调度器参数与到期判定需要按新需求再定。
- **Org 解析器**：已能识别当前项目用到的标题、属性、时间、标签、LOGBOOK 和正文；它是独立包，但输出直接绑定 `storage` 结构。若新设计的数据模型不同，可复用解析部分、改造映射部分。
- **文件同步与回写**：hash 判断、标题增量比较和全量导出思路清晰；但与数据库实体和 GORM 深度绑定，且回写会规范化文本，需根据新目标决定是否保留。
- **查询 DSL 与查询构造**：语法解析独立于执行，策略链也较清楚；执行层依赖现有表结构。若仍需类似的检索体验，可复用解析思路，重做执行模型。
- **批注与 cloze 前端交互**：批注类型、overlay 管理、区间调整和遮盖显示是相对独立的 UI 能力；目前通过 API 文本区间和数据库耦合，适合在接口稳定后作为独立功能评估。
- **treemacs 展示**：树渲染和导航逻辑可参考，但它依赖后端预先组装好的完整节点数据和统计字段，界面模型变化较大时改造成本高于后端算法。
- **导入转换**：pandoc/pdftotext 调用和媒体路径改写独立于核心业务，输出是 Org 文件，比较容易单独保留或替换。

### 8.3 讨论重构前需要明确的现状问题

后续若与 AI 讨论目标和方案，以下问题会直接决定哪些现状代码值得保留：

1. 新的系统中，Org 文件、数据库和外部来源三者谁是权威数据；写回是否仍是核心能力。
2. 学习对象是否仍等同于 Org 标题；虚拟标题、批注派生卡片是否继续存在。
3. 是否仍以 Emacs 为唯一前端、Go 为本地服务，还是需要独立服务、多客户端或离线能力。
4. 卡片身份、调度参数和复习历史是否需要长期稳定、可迁移、可恢复。
5. 批注是否需要随内容定位而非字符偏移保存，是否需要进入持久化文本。
6. 阅读队列、今日复习导航等会话状态是否需要跨进程重启保留。

## 9. 构建与测试现状

- 构建入口在 `golib/Makefile`：`make build` 会清理并重新生成 DAL，执行 `go mod tidy`，再在仓库根目录生成 `server` 可执行文件。`golib/gen` 通过 `go run` 重新生成 `pkg/storage/dal`。
- `golib` 内可运行的自动化测试集中在 `elrpc` 及其解析器，覆盖编解码、RPC 通信和 S 表达式解析；`pkg/card`、`pkg/db`、`pkg/org`、`pkg/import` 没有对应的单元或集成测试。
- Elisp 侧没有 `ert` 测试套件；`test/` 下的文件是手工调试脚本。
- 运行时依赖包括构建好的 Go server、SQLite 数据库目录、Emacs 相关包，以及导入功能所需的外部命令 `pandoc` 和 `pdftotext`。

## 10. 术语速查

| 术语 | 在本项目中的含义 |
|---|---|
| File | Org 文件在数据库中的记录，以文件级 ID 标识 |
| Headline / head | Org 标题，也是默认的学习对象 |
| Virt head | 只存在于数据库、挂在物理标题下的标题，可独立学习 |
| Note | 在 Elisp 和旧设计文档中泛指学习对象；数据库没有独立 Note 表 |
| Card | FSRS 调度状态（`FsrsInfo` 内嵌的 Card），与标题一对一 |
| New card | FSRS `State=0` 且未暂停的标题，由阅读队列按文章顺序消费 |
| Review card | 已学习且 Due 不晚于当前时间的标题，由查询或到期入口获取 |
| Annotation | 按字符区间附着在标题正文上的批注，独立于 Org 原文保存 |
| Cloze | 对文本区间进行遮盖/显示的能力，批注类型和早期 `memo-cloze` 中各有实现 |
