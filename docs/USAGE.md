# Memo 使用指南（原型版）

> 更新于 2026-12-30。适用于当前仓库 `dev` 分支（最新决策 D139）。
> 目标架构与正式约定见 [docs/design/](design/README.md)；本文面向**实际运行和使用**，并给出当前原型的可用性边界与已知问题。

## 1. 当前定位与总体状态

Memo 是一个本地个人信息管理系统：Go 单进程常驻服务（Memo RPC + LSP 双 Unix 套接字）+ Emacs 31.1 前端（`jsonrpc.el` + Eglot + 若干视图）。

截至本次审查：

- **构建与自动化测试全部通过**：`make build`、`go vet ./...`、`go test ./... -count=1`、`go test -race ./...`，以及 4 个 Emacs 集成脚本（adapter / RPC / UI / e2e）。
- **已可用的核心闭环**：加载 Org 索引 → 查询任务/项目/时间线/日记/搜索/关系/记录 → 在 Emacs 视图中浏览并跳回原文 → 通过带写前校验的 RPC 修改（完成任务、切换状态、转项目、候选转正、补写关系）→ 已打开文档走 LSP 回写并保留草稿，未打开文件原子写盘 → 保存后更新索引。
- **仍为原型/未实现的部分**：AI 实际调用与选材 UI、工作空间与续接、依赖/场景查询、重复任务、Refile、部分 UI 交互细节等，详见[第 8 节](#8-可用性边界与已知问题)。

## 2. 环境与构建

要求：Go 1.23.4+（已在 Go 1.27 验证），Emacs 31.1（依赖其 Eglot 内部接口，已实测）。

```sh
make build          # 生成 bin/memo
make test           # go vet + go test
make race           # go test -race
make test-elisp     # 需要 Emacs 31.1：adapter / RPC / UI / 端到端集成测试
make test-all
```

## 3. 启动与配置 Go 服务

### 3.1 前台手动启动

```sh
export XDG_RUNTIME_DIR=/run/user/$(id -u)
bin/memo \
  --data-dir ~/.local/share/memo \
  --index-dir ~/.cache/memo/index \
  --org-root ~/org
```

启动后会创建两个套接字并打印日志：

```
memo: ... listening rpc=/run/user/1000/memo/memo.sock lsp=/run/user/1000/memo/lsp.sock
```

**必须至少指定一个 `--org-root`**（或 `MEMO_ORG_ROOTS`），否则索引里没有任何受管 Org 文件，各查询为空。启动时若套接字已被活动实例占用会拒绝重复启动；收到 `SIGTERM`/`SIGINT` 会优雅退出并清理自己创建的套接字。

### 3.2 配置项

优先级：命令行参数 > 环境变量 > 默认值。完整配置定义（含原始数据/索引目录与扫描间隔等）见 [backend.md](design/technical/backend.md#2-配置与运行)；下表为使用速查。

| 参数 | 环境变量 | 默认值 | 说明 |
|---|---|---|---|
| `--rpc-socket` | `MEMO_RPC_SOCKET` | `${XDG_RUNTIME_DIR}/memo/memo.sock` | Memo RPC 套接字 |
| `--lsp-socket` | `MEMO_LSP_SOCKET` | `${XDG_RUNTIME_DIR}/memo/lsp.sock` | LSP 套接字（Eglot 连接） |
| `--data-dir` | `MEMO_DATA_DIR` | `${XDG_DATA_HOME:-~/.local/share}/memo` | 原始业务数据根（会话、blob 等） |
| `--index-dir` | `MEMO_INDEX_DIR` | `${XDG_CACHE_HOME:-~/.cache}/memo/index` | 派生索引根（可随时删除重建） |
| `--org-root`（可重复） | `MEMO_ORG_ROOTS` | 无 | 受管 Org 根目录；环境变量用 `:` 分隔 |
| `--raw-domain`（可重复） | `MEMO_RAW_DOMAINS` | `sessions` | 参与索引核对的原始记录域；环境变量用 `,` 分隔 |
| `--scan-interval` | `MEMO_SCAN_INTERVAL` | `30s` | Org 全量扫描兜底间隔 |
| `--reconcile-interval` | `MEMO_RECONCILE_INTERVAL` | `60s` | 原始记录域核对间隔 |
| `--max-message-bytes` | `MEMO_MAX_MESSAGE_BYTES` | `16777216`（16 MiB） | JSON-RPC 单条消息上限 |

注意：

- `XDG_RUNTIME_DIR` 未设置且两个套接字都未显式覆盖时启动报错。
- **Go 服务与 Emacs 必须解析到同一套接字路径**（同一 `XDG_RUNTIME_DIR` 或同一 `MEMO_RPC_SOCKET`/`MEMO_LSP_SOCKET`）。
- 服务由外部进程管理器负责拉起；Emacs 只连接，不会启动或停止服务。

### 3.3 systemd 用户服务示例

```ini
# ~/.config/systemd/user/memo.service
[Unit]
Description=Memo backend service

[Service]
Environment=XDG_RUNTIME_DIR=%t
ExecStart=%h/path/to/memo/bin/memo --org-root %h/org
Restart=on-failure
RestartSec=2

[Install]
WantedBy=default.target
```

```sh
systemctl --user daemon-reload
systemctl --user enable --now memo.service
journalctl --user -u memo -f
```

不要使用 socket activation（那会让 Emacs 连接时间接启动服务，违反设计边界 D36）。

### 3.4 数据目录与备份

- **权威数据**：Org 文件本身，以及 `--data-dir` 下的 `records/`（原始业务记录，如 AI 会话 JSONL、人工结论）和 `blobs/sha256/`（不可变材料快照）。
- **派生索引**：`--index-dir` 可整体删除，重启或执行重建即可恢复，无需备份。
- 备份时复制 Org 文件与 `--data-dir` 即可。

## 4. Emacs 配置

```elisp
(add-to-list 'load-path "/path/to/memo/elisp")
(require 'memo)

;; 推荐：初始化中修复命令前缀绑定（见第 8 节已知问题 1）
(define-key memo-mode-map (kbd "C-c m") memo-command-map)

(memo-mode)          ; 全局 minor mode，前缀 C-c m
;; (memo)            ; 或直接打开任务视图
```

### 4.1 连接 Memo RPC

- 首次执行任何 Memo 视图命令时会自动调用 `memo-rpc-connect` 并完成 `memo/initialize` + `memo/reportOpenFiles` 握手。
- 也可手动 `M-x memo-rpc-connect` / `M-x memo-rpc-disconnect`；状态可用 `(memo-rpc-state)` 查看（`ready` / `connecting` / `disconnected` / `closed`）。
- 断线后按指数退避自动重连（1 秒起、上限 30 秒），不重放旧请求。服务重启后无需重启 Emacs。
- 请求超时默认 10 秒（`memo-rpc-request-timeout`）。

### 4.2 Eglot 连接 LSP（文档协作必需）

“已打开文档的 Live 快照、令牌、`memo/applyEdit` 回写、保存事件”都依赖 Eglot 连接 Go 的 LSP 端点。通过公开的 `:process` CONTACT 连接到已有服务：

```elisp
(defun memo-lsp-connect ()
  (make-network-process :name "memo-lsp" :family 'local
                        :service (memo-rpc-lsp-socket-path)
                        :coding 'binary :noquery t))

(setq eglot-server-programs
      `((org-mode . (:process ,#'memo-lsp-connect))))
```

- 打开 Org 文件触发 Eglot 连接后，Go 会在 `didOpen` 时下发 `memo/documentSession` 令牌，适配模块把令牌绑定到基础 Buffer。
- 若 Eglot 结构变化导致适配器缺少内部符号，加载 `memo-eglot-adapter` 时会发出警告；可用 `M-x memo-ensure-compatible` 检查。
- 间接 Buffer（`clone-indirect-buffer`）由适配模块归一化，与基础 Buffer 共用同一文档会话，编辑以全文形式同步到基础 Buffer。

## 5. Org 数据约定（新格式）

> 本节为使用速查摘要；字段与语义的完整规范见 [data-model.md](design/technical/data-model.md)。

**D139：旧格式不会自动迁移。** 系统只把带新约定的 `:ID:` / `:KIND:` 等结构的节点纳入对应领域视图，旧内容按普通节点保留、可被大纲/搜索看到。扫描永不改写源文件；仅创建或明确操作时才写回。

### 5.1 类型与状态

- `:KIND:` 取值：`project`、`task`、`worklog`、`journal`、`question`、`judgment`、`note`。未声明 KIND 或未知 KIND 不进入正式领域视图（未知 KIND 会产生诊断）。
- 任务状态关键字（解析器固定支持）：`TODO`、`DOING`、`WAITING`、`DONE`、`CANCELLED`；项目状态：`PROJ`。
- 未带 `KIND` 的 `TODO` 等状态标题是**任务候选**，`PROJ` 是**项目候选**；需在候选视图转正后写入 `KIND` 进入正式列表。
- 带 `:ARCHIVE:` 标签的节点及后代不进入活动任务、项目、候选和完成事件视图；搜索、节点列表、记录内容仍可查到。

### 5.2 稳定 ID 与属性

- 正式业务对象和语义关系目标应有 `:ID: <UUID>`。扫描不自动补写；本地创建命令用 `org-id-new` 生成 UUID，Go 在候选缺 ID 转正时生成同格式 v4 UUID。
- 任务：`NEXT`（手动标记）、`AVAILABLE_FROM`、规划行 `SCHEDULED:` / `DEADLINE:` / `CLOSED:`。转项目时会移除 `NEXT` 和 `AVAILABLE_FROM`。
- 工作日志：
  - `TARGET_ID: <任务或项目的 Org ID>`（可省略表示无归属）
  - `OCCURRED: <发生时间>`（优先用于时间线归类）
  - `CREATED: <创建时间>`（缺失 OCCURRED 时回退）
  两者都缺失时归类为“日期未知”，仍可按任务/搜索找回。
- 日记（与工作日志物理分开）：`DATE`（归属日，优先）和 `CREATED`（创建时间，兼容回退）。每天可写多篇。
- 判断：`CREATED`。
- 完成事件：任务完成或 `task.set-state` 切到 `DONE` 时，在节点 `:LOGBOOK:` 追加带稳定 occurrence ID 的记录：
  `- State "DONE" from "TODO" [2026-12-30 Wed 10:20] :MEMO_COMPLETION_ID: <uuid>`。
  旧记录缺少该 ID 时按状态历史/`CLOSED` 回退生成派生键（回退事件不写回原文）。

### 5.3 语义关系链接

写在**来源记录**的直接正文中，目标显式使用 `id:` 来源：

```org
[[memo-material-for:id:q-001][问题标题]]
[[memo-supports:id:judgment-001]]
[[memo-counters:id:judgment-001][反例说明]]
[[memo-judgment-for:id:q-001][关联问题]]
```

已注册类型：`memo-material-for`、`memo-supports`、`memo-counters`、`memo-judgment-for`。普通 `id:` 链接不算语义关系，未注册的 `memo-*` 类型也不计入关系查询。

### 5.4 示例文件

```org
* PROJ [#A] 文档管理服务
DEADLINE: <2026-12-31 Thu>
:PROPERTIES:
:ID: 0b6f5d1e-4c3a-4f7e-9a11-5f2d8c7e1001
:KIND: project
:END:

* TODO [#B] 搜索服务
SCHEDULED: <2026-12-30 Wed 09:00> DEADLINE: <2026-12-31 Thu 18:00>
:PROPERTIES:
:ID: 0b6f5d1e-4c3a-4f7e-9a11-5f2d8c7e1002
:KIND: task
:NEXT: t
:END:

** 双字索引实验 :exp:
:PROPERTIES:
:ID: 0b6f5d1e-4c3a-4f7e-9a11-5f2d8c7e1003
:KIND: worklog
:TARGET_ID: 0b6f5d1e-4c3a-4f7e-9a11-5f2d8c7e1002
:OCCURRED: <2026-12-20 Sun 14:00>
:CREATED: [2026-12-22 Tue 09:00]
:END:
实验正文，可包含 [[memo-material-for:id:0b6f5d1e-4c3a-4f7e-9a11-5f2d8c7e2001][检索问题]]。
```

> 注意：解析器只识别上述六种 TODO 关键字；自定义 `org-todo-keywords` 中的其他状态不会被识别为任务状态。`memo-org-configure-todo-keywords` 在加载 `memo-org` 时会为 Org 注册这六个关键字。

## 6. Emacs 视图与命令

### 6.1 命令前缀 `C-c m`

> **已知问题**：当前 `elisp/memo.el` 中 `(define-key map (kbd "C-c m") 'memo-command-map)` 引用了符号而非 keymap 值，导致 `C-c m` 未真正成为前缀键。按第 4 节在初始化中加入 `(define-key memo-mode-map (kbd "C-c m") memo-command-map)` 即可正常使用以下按键；未修复前请使用 `M-x` 调用同名命令。

| 键（修复后） | 命令 | 说明 |
|---|---|---|
| `C-c m t` | `memo-ui-tasks` | 任务视图 |
| `C-c m o` | `memo-ui-outline` | 节点大纲 |
| `C-c m f` | `memo-ui-task-focus` | 任务专注视图 |
| `C-c m n` | `memo-ui-notes` | Note 列表 |
| `C-c m Q` | `memo-ui-questions` | Question 列表 |
| `C-c m J` | `memo-ui-judgments` | Judgment 列表 |
| `C-c m c` | `memo-ui-candidates` | 任务/项目候选视图 |
| `C-c m p` | `memo-ui-projects` | 项目树 |
| `C-c m l` | `memo-ui-timeline` | 工作时间线 |
| `C-c m j` | `memo-ui-journals` | 个人日记列表 |
| `C-c m s` | `memo-ui-search` | Saved 子串搜索 |
| `C-c m d` | `memo-ui-diagnostics` | 诊断视图 |
| `C-c m b` | `memo-ui-coverage` | 索引覆盖状态 |
| `C-c m r` | `memo-ui-relations` | 语义关系查询 |
| `C-c m S` | `memo-ui-sessions` | AI 会话列表 |
| `C-c m y` | `memo-ui-sync` | 立即同步受管 Org 与原始记录域 |
| `C-c m R` | `memo-ui-rebuild` | 全量重建派生索引 |
| `C-c m q` | `memo-rpc-disconnect` | 断开 RPC 并停止重连 |

### 6.2 各视图内按键

**任务视图 `*Memo Tasks*`**（`memo-ui-tasks-mode`）

| 键 | 命令 | 说明 |
|---|---|---|
| `g` | `memo-ui-refresh` | 刷新 |
| `c` | `memo-ui-complete-task` | 完成任务（带状态前提校验） |
| `s` | `memo-ui-set-state` | 切换 TODO/DOING/WAITING/DONE/CANCELLED |
| `C` | `memo-ui-convert-task-at-point` | 任务原地转项目 |
| `a` | `memo-ui-add-progress` | 为当前任务追加工作日志（本地写入 Org） |
| `v` | `memo-ui-task-record` | 查看该任务的 Record 内容（排除独立子记录） |
| `f` | `memo-ui-task-focus` | 打开任务专注视图 |
| `d` | `memo-ui-diagnostics` | 打开诊断视图 |
| `RET` | `memo-ui-open-entry` | 跳回 Org 原文对应标题 |
| `q` | `quit-window` | 关闭 |
| `M-x memo-ui-tasks-filter` | — | 按状态 / 直接项目 Org ID 过滤（未绑定键） |
| `M-x memo-ui-tasks-clear-filter` | — | 清除过滤条件 |

列表列：State、优先级、标题、直属项目、截止日期、Org ID。**NEXT / AVAILABLE_FROM / CONTEXTS 目前不在此视图展示或过滤。**

**任务专注视图 `*Memo Task Focus*`**

显示任务标题/状态/优先级/标签/ID/文件、直属项目、规划日期（SCHEDULED/DEADLINE/CLOSED）、全部属性、Record 正文片段、子任务树、该任务及后代的任务时间线。

| 键 | 命令 | 说明 |
|---|---|---|
| `g` | `memo-ui-focus-refresh` | 刷新 |
| `c` | `memo-ui-focus-complete` | 完成任务 |
| `s` | `memo-ui-focus-set-state` | 切换状态 |
| `a` | `memo-ui-focus-add-progress` | 追加工作日志 |
| `q` | `quit-window` | 关闭 |

**候选视图 `*Memo Candidates*`**

| 键 | 命令 | 说明 |
|---|---|---|
| `g` | `memo-ui-refresh` | 刷新 |
| `p` | `memo-ui-promote-candidate` | 转正为正式任务/项目；无 Org ID 的候选会由 Go 生成 UUID 并在同一计划写入 ID+KIND |
| `RET` | `memo-ui-open-entry` | 跳回原文 |
| `q` | `quit-window` | 关闭 |

**时间线视图 `*Memo Timeline*`**

| 键 | 命令 | 说明 |
|---|---|---|
| `g` | `memo-ui-refresh` | 刷新 |
| `n` / `p` | `memo-ui-timeline-next-page` / `-prev-page` | 翻页（每页 `memo-ui-timeline-page-size`，默认 50） |
| `RET` | `memo-ui-open-entry` | 跳回原文 |
| `q` | `quit-window` | 关闭 |
| `M-x memo-ui-timeline-date` | — | 按日期（`YYYY-MM-DD`）打开时间线 |
| `M-x memo-ui-timeline-filter` | — | 按日期/区间/项目/任务/标签过滤（交互读取一个 plist，例如 `(:date "2026-12-20")`，再逐项询问） |
| `M-x memo-ui-timeline-clear-filter` | — | 清除过滤 |

条目分 `[worklog]` 与 `[completion]`；完成事件若来自 `CLOSED` 回退会标 `[CLOSED]`。当前为按时间排序的扁平列表（未按日期做分组标题）。

**日记视图 `*Memo Journals*`**

| 键 | 命令 | 说明 |
|---|---|---|
| `g` | `memo-ui-refresh` | 刷新 |
| `RET` | `memo-ui-open-entry` | 跳回原文 |
| `q` | `quit-window` | 关闭 |
| `M-x memo-ui-journals-date` | — | 按日期打开 |
| `M-x memo-ui-journals-filter` | — | 按 date/from/to/tag 过滤 |

**搜索视图 `*Memo Search*`**

| 键 | 命令 | 说明 |
|---|---|---|
| `g` | `memo-ui-refresh` | 重新执行 |
| `RET` | `memo-ui-open-entry` | 跳回原文 |
| `q` | `quit-window` | 关闭 |

搜索针对**已保存**的索引内容与磁盘正文，做大小写不敏感连续子串匹配，字段包括标题、直接正文、属性、标签、链接；返回命中字段与正文片段。`kind`/`tag`/`limit` 参数可在 `M-:` 中调用 `(memo-ui-search "查询" "task" "标签" 20)`。

**其他视图**

- 关系视图 `*Memo Relations*`：`g` 刷新、`RET` 跳转来源、`q` 关闭；`M-x memo-ui-relations` 交互输入 Org ID / 关系类型 / 方向（`both`/`incoming`/`outgoing`）。
- 记录视图 `*Memo Record*`：`g` 刷新（从磁盘 Saved 内容重新解析）、`q` 关闭；显示 Record 片段及被排除的独立子记录。
- 节点列表视图（`*Memo Nodes*`）：展示 `question` / `judgment` / `note` 等 Kind 列表；`g` 刷新、`RET` 跳转、`q` 关闭。默认最多 100 条，无分页。
- 诊断视图 `*Memo Diagnostics*`：列出重复 Org ID、未知 KIND、KIND 与 Org 状态冲突、任务下嵌套项目；`g` 刷新、`RET` 跳转、`q` 关闭。
- 项目树 `*Memo Projects*`：`g` 刷新、`RET` 跳转、`q` 关闭。
- 覆盖状态 `*Memo Coverage*`：显示 `state`（`complete`/`partial`/`rebuilding`/`not_ready`）、是否重建中、不完整来源列表。该 buffer 目前没有 `g` 刷新键，需重新执行 `M-x memo-ui-coverage`。
- 差异视图 `*Memo Diff*`：`g` 刷新、`q` 关闭；`M-x memo-ui-diff` 输入文件路径与两个内容哈希，按 D96 规则展示原版本/确认版本差异与当前是否已变化。
- 会话列表 `*Memo Sessions*`：`g` 刷新、`RET` 打开会话、`q` 关闭。
- 会话详情 `*Memo Session*`：`g` 刷新、`c` 编辑并保存人工结论（单行输入，带版本冲突检测）、`q` 关闭。

### 6.3 创建与编辑命令（均可用 `M-x` 调用）

| 命令 | 适用上下文 | 行为 |
|---|---|---|
| `memo-org-add-task` | 当前访问文件的 Org Buffer | 在文件末尾追加 `* <STATE> 标题`，写入生成的 ID 与 `KIND: task`，随后 `save-buffer`；默认状态 TODO |
| `memo-org-add-project` | Org Buffer | 追加 `* PROJ 标题`，写入 ID 与 `KIND: project` |
| `memo-org-add-journal` | Org Buffer | 追加 `KIND: journal`，写入 `DATE`（可补写日期 `YYYY-MM-DD`，空为当前时间）与 `CREATED` |
| `memo-org-add-note` / `-question` / `-judgment` | Org Buffer | 追加对应 `KIND` 节点；Judgment 可传逗号分隔的问题 Org ID，自动写入 `memo-judgment-for` 链接 |
| `memo-org-add-worklog` | Org Buffer | 追加 `KIND: worklog`，交互输入目标 Org ID（可空=无归属）、标题、正文、`OCCURRED`（Org 时间戳或 `YYYY-MM-DD`，空=当前时间），写入 `CREATED` 并保存 |
| `memo-org-add-relation` | 光标位于带 `:ID:` 的 Org 标题 | 通过 `memo/modify` 的 `relation.add` 在该标题直接正文末尾追加 `[[memo-<关系>:id:<目标>]]` |
| `memo-ui-add-progress` | 任务视图行上 | 为目标任务在指定 Org 文件末尾追加工作日志（交互不询问 `OCCURRED`，总是当前时间） |
| `memo-org-promote-node` | Org 候选标题上 | 就地转正；**要求标题已有 `:ID:`**（无 ID 候选请用候选视图 `p`） |
| `memo-org-convert-to-project` | Org 正式任务标题上 | 就地转项目（KIND→project、状态→PROJ、移除 `NEXT`/`AVAILABLE_FROM`） |
| `memo-ui-record` | 任意 | 输入路径与 Org ID 查看 Record |
| `memo-ui-nodes` | 任意 | 输入 Kind 打开节点列表 |

> 所有 `memo-org-add-*` 创建命令都是**直接在当前 Emacs Buffer 插入并保存**的本地原型路径，不走 Go 的写前校验；请在目标 Org 文件中或明确的目标文件上下文执行，并注意未保存草稿会一并保存。

### 6.4 修改、确认与写安全行为

- 视图内修改（完成任务、切换状态、转项目、候选转正、补写关系）通过 `memo/modify` 发起，绑定目标身份、来源文件、读取模式、`savedHash` 与业务前提（如 `expectedState`）。
- **Saved 请求遇到已打开文档的未保存编辑**时，Go 自动按需读取 Live 快照并比较操作相关字段（标题/KIND/状态）：
  - 依据未变：自动以 Live 会话与版本重试一次；
  - 相关字段变化：返回 `needs-confirmation`，Emacs 显示 `*Memo Confirmation*` 与变化摘要/当前内容，`y-or-n-p` 确认后以所见版本重发；拒绝则不做修改；
  - 原版本依据不可得、目标缺失/重复、已完成、前提不符等：直接拒绝或跳过。
- 修改结果分类：`applied`、`needs-confirmation`、`skipped`（如 `duplicate`）、`rejected`、`failed`；持久化状态 `persisted` / `buffer-only` / `save-failed`。当前 UI 仅以 echo area 提示 `Memo: applied (...)` 等，不弹出详细结果列表。
- **已打开文档**：Go 通过 `memo/applyEdit` 带会话令牌与版本发给 Eglot 适配模块；令牌、版本、范围校验通过后在原 Buffer 原子应用。原本无修改的 Buffer 应用后自动保存（`persisted`）；已有草稿的 Buffer 只改 Buffer 并报告 `buffer-only`，不自动保存；应用异常整体回滚并按 D101 同步全文恢复。
- **未打开文件**：Go 校验磁盘内容哈希后临时文件 + fsync + rename 原子替换；若任何 LSP 会话仍持有该文件、或被 RPC 打开清单/状态未知保护、或 `emacsclient` 探测到 Emacs 已打开该文件，则拒绝独立写盘。
- 修改前 Emacs 会先通过适配模块立即发送该文档待同步的 Eglot 编辑（D103），避免 Saved/Live 版本错位。

### 6.5 索引同步与覆盖状态

- 启动时初始化同步；运行中每 `--scan-interval` 扫描 Org 根目录（按内容哈希全量核对），每 `--reconcile-interval` 核对原始记录域。
- LSP `didSave` 触发保存事件桥接，异步更新对应文件的索引。
- 外部编辑器修改文件由周期扫描兜底，最长等一个扫描周期；需要立即生效时执行 `M-x memo-ui-sync`（或 `C-c m y`）。
- `M-x memo-ui-rebuild`（或 `C-c m R`）在新代号 SQLite 中重建索引，期间旧索引继续服务；重建期间查询覆盖状态为 `rebuilding`。`memo-ui-sync` 的 RPC 返回时更新已排队，解析提交在后台完成。
- 覆盖状态为 `not_ready` 时各查询返回空结果并附带该状态——**不要把空结果当作“没有记录”**；检查 `--org-root` 配置、等待/触发重建。

## 7. 典型工作流

### 7.1 任务与项目

1. 在 Org 文件中用 `M-x memo-org-add-project` / `memo-org-add-task` 创建正式项目/任务并保存；或直接在 Org 写 `TODO` / `PROJ` 标题。
2. `M-x memo-ui-candidates`（或 `C-c m c`）查看候选，选中后 `p` 转正（自动写入 KIND，缺 ID 时生成 UUID）。
3. `M-x memo-ui-tasks` 查看正式任务列表；`c` 完成、`s` 切换状态、`C` 转项目、`RET` 跳回原文、`f` 进入专注视图。
4. 任务视图 `M-x memo-ui-tasks-filter` 按状态或直属项目 Org ID 过滤；过滤条件显示在 header line。
5. 专注视图 `a` 给当前任务追加进度；标题级别的 `M-x memo-org-add-worklog` 可补记 `OCCURRED` 发生时间。

### 7.2 工作时间线

1. 正式任务/项目下（或任意文件）用 `memo-org-add-worklog` 创建 `KIND: worklog`，填写 `TARGET_ID` 与 `OCCURRED`。
2. `M-x memo-ui-timeline` 浏览；`n`/`p` 翻页；`RET` 跳回原文。
3. `M-x memo-ui-timeline-date` 或 `M-x memo-ui-timeline-filter` 按日期、区间、项目（含子项目和后代任务）、任务（含后代任务）、标签筛选。
4. 任务完成事件由正式任务状态自动派生；若任务从未经过系统操作完成，但当前 `DONE` 且有 `CLOSED`，时间线按 `CLOSED` 当日 00:00 合成一条回退事件（不改写原文）。

### 7.3 日记、问题与判断

1. 日记：在 Org Buffer 中 `M-x memo-org-add-journal`（可指定补写日期），`M-x memo-ui-journals` 浏览、过滤、跳转。
2. 问题与笔记：`memo-org-add-question` / `memo-org-add-note`，用 `memo-ui-questions` / `memo-ui-notes` 浏览。
3. 判断：`memo-org-add-judgment` 创建并关联问题 ID；或在日志现场用普通小节写 `KIND: judgment`。
4. 在来源日志/判断正文写 `memo-*` 链接，或用 `memo-org-add-relation`（当前标题需有 ID）补写；用 `memo-ui-relations` 按正向/反向查询。
5. 查看某条记录的 Record 范围及被排除的独立子记录：任务视图 `v`，或 `M-x memo-ui-record`。

### 7.4 搜索

`M-x memo-ui-search` 输入查询词；`RET` 跳回原文。搜索只覆盖已保存内容，先确保已保存并完成索引同步。当前为子串匹配，无相关性排序、同义词或中文分词索引。

### 7.5 AI 会话（仅存储与查看）

目前没有可用的 AI 调用客户端或选材提交 UI；只能查看 `--data-dir/records/sessions/` 中已有的会话原始记录（JSON envelope：`{"version": N, "data": "<base64 编码的 JSONL>"}`，每行是 `session.Entry`：`seq`、`type`（`user-input` / `raw-reply`）、`text`、`materials`）以及独立的 `records/session-conclusions/<id>.json` 人工结论。`M-x memo-ui-sessions` 列表，`RET` 查看条目与材料引用（仅显示 blob 哈希与来源范围，不显示材料正文），`c` 编辑人工结论。

## 8. 可用性边界与已知问题

### 8.1 已可用（有实现且测试通过）

- Go 服务：双 Unix 套接字、权限与单实例检查、配置优先级、JSON-RPC 2.0 分帧/并发/取消/消息上限、握手/打开清单/取消、断线重连不重放、多客户端、优雅退出。
- LSP：Eglot 最小子集（UTF-32 位置、增量/全文变更、保存/关闭）、文档会话令牌、`memo/documentSession`、`memo/applyEdit` 校验与原子回滚、Live 快照与版本等待。
- 解析与索引：UTF-8 字节偏移 Org 子集解析（标题/属性/规划行/LOGBOOK/链接/时间戳/块内标题忽略/CRLF）、Memory/SQLite 索引、增量与全量重建等价、代号切换与旧索引清理、版本校验提交、退避重试、保存桥接、定时扫描/核对、覆盖状态与范围查询、原始记录与 blob 存储。
- 领域查询：大纲、任务/项目/候选/项目树/诊断/归档过滤、时间线（工作日志归属与日期、完成事件 occurrence ID、CLOSED 回退、过滤/分页）、日记、Saved 子串搜索、语义关系正反向查询、Record 边界与排除项、按 Kind 列表、会话列表/详情/结论（原始记录版本冲突检测）。
- 写入操作：`task.complete`、`task.set-state`、`task.convert-project`、`node.promote`（含有/无 Org ID、UUID 生成）、`relation.add`；单目标 Saved→Live 自动重试一次、确认、结构化差异基础信息、批量分组/部分成功/文档级合并应用、D96 按需 diff RPC。
- Emacs：RPC 客户端生命周期、Eglot 适配模块（立即发送、全文恢复、间接 Buffer 归一化、令牌应用/回滚）、任务/候选/专注/项目/时间线/日记/搜索/关系/记录/节点列表/诊断/覆盖/会话/差异视图、本地创建命令、任务状态/完成/转项目/转正/进度/关系操作。

### 8.2 部分实现或原型限制（用户视角摘要，完整状态见 [status.md](design/status.md)）

| 项目 | 现状 |
|---|---|
| 任务 NEXT / AVAILABLE_FROM / CONTEXTS | 属性被解析保留，转项目会清理 NEXT/AVAILABLE_FROM；但任务视图不展示、不筛选，`CONTEXTS` 匹配语义（D138）未实现 |
| 任务依赖（DEPENDS） | 未解析、未查询、无 UI；D138 的取消前置解除依赖规则仅停留在文档 |
| 重复任务 | 未实现（Org repeater 复用与 ID 稳定仍为开放问题） |
| Refile | 未实现；任务移动需手动编辑 Org（按当前树重新计算归属） |
| 父任务完成提示 | `task.complete` 不检查未完成子任务，也不提示（D20 未落实） |
| 日期冲突提示 | `SCHEDULED` 早于 `AVAILABLE_FROM` 不提示（D18 未落实） |
| 继续/取消任务管理 | 无“候选退回/移除 KIND”命令（workflows/tasks.md 中的验收项未实现） |
| 任务归属/创建位置 | 创建命令追加到当前 Org 文件末尾，没有默认 Inbox 配置（D51） |
| 父任务汇总判断展开 | 专注视图仅列 Record 文本与排除项，未支持在日志中原地展开 Judgment（D71） |
| 时间线 | 扁平排序列表而非按日期分组；无“选择材料复盘” |
| 日记 | 仅列表/过滤/跳转与本地创建命令；无应用内连续阅读、写作编辑、图片、区间复盘选材 |
| 搜索 | 线性子串扫描标题/直接正文/属性/标签/链接；无中文分词/trigram 索引、无相关性排序/同义词/语义召回；不搜未保存编辑 |
| 关系 | 仅单条手动补写；无批量确认候选、无动态候选发现；关系解析基于索引快照，索引未同步时结果可能滞后 |
| 批量修改 | `memo/modifyBatch` RPC 与后端编排可用，但 Emacs 侧无批量 UI |
| 差异查看 | `memo/diff` 与独立差异视图可用；确认弹窗不自动提供“查看差异”入口，只展示变化摘要与当前内容 |
| 会话/AI | 仅原始记录读写与人工结论；材料正文 blob 无读取 RPC/UI；无 AI 客户端、无模型调用、无选材提交 UI（`internal/app/ai.go` 仅测试覆盖）；会话未接入统一搜索/列表查询 |
| 节点列表 | 固定 `limit` 默认 100，无分页/排序 |
| 候选转正（Org 命令） | `memo-org-promote-node` 仍要求已有 ID，而候选视图与后端已支持无 ID 候选（D134）；两个入口不一致 |
| 进度补记时间 | 只有 `memo-org-add-worklog` 交互询问 `OCCURRED`；任务视图 `a` 与专注视图 `a` 固定用当前时间，未透传补记时间 |
| 会话结论编辑 | 单行 `read-string` 输入，不支持多行结论编辑 |
| 索引实时性 | 无文件系统事件监听；外部编辑器保存最长约 30 秒后才被扫描发现（可手动 `memo-ui-sync`） |
| 解析子集 | 固定 6 个 TODO 关键字；仅解析标准属性抽屉、规划行、LOGBOOK、方括号链接与时间戳；不处理自定义 TODO 序列、归档子树（ARCHIVE 仅标签过滤）、脚注/表格等业务语义 |
| 旧格式迁移 | 不自动迁移（D139）；旧 Org 内容只能按普通节点浏览/搜索 |
| 覆盖状态刷新 | `memo-ui-refresh` 未覆盖覆盖状态 buffer，需重新执行 `M-x memo-ui-coverage` |

### 8.3 未实现 / 当前不可用（完整状态见 [status.md](design/status.md)）

- 工作空间与中断续接（D31、D32）：无实现。
- AI 服务商/Agent 适配、显式选材提交入口、Foliole/MCP 材料服务：仅有接口与占位，无可用实现。
- 命令执行、外部数据源（文件系统、Git、终端等）集成：无实现。
- 依赖/场景/重复任务/Refile/日程 Agenda 替代：无实现。
- 通用插件/工作流扩展运行时：按范围不建设。

### 8.4 已知缺陷概要

完整缺陷列表、位置、原因与修复建议统一维护在 [docs/design/status.md](design/status.md#4-已知缺陷与偏差)。使用中需特别注意：

- 当前 `C-c m` 命令前缀绑定未生效，按第 4 节配置覆盖后使用，或直接 `M-x` 调用命令。
- 完成带子任务的任务时，若当前任务无 LOGBOOK 而后代任务有 LOGBOOK，完成记录可能写入后代抽屉，使用前请确认原文。
- 打开文件清单仅在 RPC 连接/重连时上报；未由 Eglot 管理的 Buffer 在打开后不会立即进入保护清单，建议保持 Eglot 连接或重连后再进行跨入口修改。

## 9. 故障排查

| 现象 | 排查 |
|---|---|
| 启动报 `XDG_RUNTIME_DIR is not set` | 设置 `XDG_RUNTIME_DIR`，或同时显式指定 `--rpc-socket` 和 `--lsp-socket` |
| `rpc socket: ... address already in use` 类错误 | 已有活动实例（`memo` 拒绝重复启动）；检查已有服务或清理失效套接字（仅连接被拒绝的失效套接字会被自动清理） |
| Emacs 报 `Memo RPC is unavailable (disconnected)` | 检查 Go 服务是否运行、Emacs 与服务是否使用同一 `MEMO_RPC_SOCKET` / `XDG_RUNTIME_DIR`；`M-x memo-rpc-connect` |
| Eglot 连接失败 | 检查 `lsp.sock` 路径一致、服务已启动；确认 `eglot-server-programs` 使用 `:process` 且未让 Emacs 启动服务 |
| Emacs 启动时警告缺少 Eglot 符号 | Emacs/Eglot 版本与适配模块不兼容；当前验证环境为 Emacs 31.1 |
| 视图为空且 header 显示 `coverage: not_ready` | 未配置 `--org-root`，或索引尚未就绪/正在重建；检查服务日志，执行 `M-x memo-ui-sync` 或 `M-x memo-ui-rebuild` |
| 保存 Org 后列表未更新 | 等待保存事件/扫描周期，或执行 `M-x memo-ui-sync`；确认该文件位于 `--org-root` 下 |
| 标题不出现在正式任务/项目列表 | 缺少 `KIND: task`/`project` 时只是候选，到候选视图转正；旧格式不自动迁移（D139）；带 `:ARCHIVE:` 标签会被活动视图过滤 |
| `Memo: rejected (version-conflict)` | 文件已被修改或索引陈旧：先保存 Resolve 草稿，刷新视图后重试；检查是否在外部编辑器修改了文件 |
| `Memo: rejected (precondition-mismatch)` | 任务状态/类型已变化，刷新后重试；确认 `expectedState` 与当前 TODO 状态一致 |
| 修改提示需要确认 | 目标相关字段（标题/KIND/状态）在 Saved 与 Live 间有变化；查看 `*Memo Confirmation*` 与 `*Memo Confirmation*` 确认框，确认后按所见版本重试，拒绝则不修改 |
| 时间线没有完成事件 | 任务需为正式任务；若当前 DONE 且无进入 DONE 的 LOGBOOK 历史，还需有效 `CLOSED` 规划时间；带 `:ARCHIVE:` 的任务不进入活动完成时间线 |
| 工作日志未出现在某天 | 检查 `KIND: worklog`、`OCCURRED`/`CREATED` 时间戳格式；缺失两者会归为日期未知（无日期过滤时可见，按日期过滤时排除）；检查 `TARGET_ID` 是否指向存在的正式任务/项目 Org ID |
| 搜索找不到正文 | 搜索只读已保存文件；先保存并同步索引；只搜直接正文，不含子标题正文 |
| 确认后索引查询报错/异常 | 可用 `memo-ui-rebuild` 重建派生索引；`--index-dir` 可安全清空 |

## 10. 相关文档

- [设计文档导航](design/README.md)
- [需求基线](design/requirements.md)
- [核心总体架构](design/core.md)
- [决策登记表](design/decisions.md)
- [传输协议与接口](design/technical/protocols.md)
- [Go 后端模块与验证切片](design/technical/backend.md)
- [文档协作与写入安全](design/technical/documents.md)
- [数据模型与 Org 约定](design/technical/data-model.md)
- [解析、索引与检索](design/technical/indexing.md)
- [Emacs 交互与适配模块](design/technical/interaction.md)
- [实现状态与验证追踪](design/status.md)
- [开放问题](design/open-questions.md)
