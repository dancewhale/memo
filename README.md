# Memo 重构原型（Go 后端 + Emacs 前端）

本仓库处于重构原型阶段：Go 单进程后端提供 Memo RPC 与 LSP 双端点，Emacs 侧使用 `jsonrpc.el` 与 Eglot 连接。目标架构与已确认决策见 [docs/design/](docs/design/README.md)，最新决策见 [docs/design/decisions.md](docs/design/decisions.md)，实际安装、命令与可用性边界见 [docs/USAGE.md](docs/USAGE.md)。

旧实现（原 Elisp 与 `golib/`）已归档在 [legacy/](legacy/)，不属于新模块。

## 目录结构

| 路径 | 说明 |
|---|---|
| `cmd/memo/` | 前台服务：配置、双 Unix 套接字、RPC/LSP、索引启动同步与周期扫描、保存事件桥接 |
| `cmd/memo-index/` | S2 只读索引临时验证 CLI |
| `internal/config/` | 配置解析（命令行 > 环境变量 > XDG 默认路径） |
| `internal/socket/` | Unix 套接字权限、活动实例检查、失效清理与退出清理 |
| `internal/jsonrpc/` | 基于 `sourcegraph/jsonrpc2 v0.2.5` 的 JSON-RPC 分帧、并发、取消与大小限制封装 |
| `internal/transport/rpc/` | Memo RPC 端点（握手、打开清单、取消、业务方法分发） |
| `internal/transport/lsp/` | LSP 端点（Eglot 最小子集、`memo/documentSession`、`memo/applyEdit`） |
| `internal/document/` | 文档会话/令牌/不可变快照、版本等待、恢复等待、写回与写安全检查、原版本缓存、保存事件 |
| `internal/org/` | 带 UTF-8 字节偏移的 Org 子集解析器 |
| `internal/model/` | 共享索引与查询类型 |
| `internal/index/` | 统一节点索引、SQLite/Memory 存储、原始记录索引、代号级重建切换与覆盖状态 |
| `internal/domain/` | 领域查询与操作：任务/项目、时间线、大纲、关系、搜索、日记、记录边界、判断等 |
| `internal/app/` | 单目标与批量写入编排、AI 显式提交编排 |
| `internal/storage/raw/` | `records/<domain>/<id>.json` 单记录版本原子写入与内容寻址 blob |
| `internal/storage/session/` | AI 会话 JSONL 条目、材料引用与独立版本化人工结论 |
| `internal/adapter/` | 文件扫描、`emacsclient` 探测、AI/材料适配边界 |
| `internal/api/` | 原型业务 RPC 方法（查询/修改/批量/差异/会话） |
| `elisp/` | Emacs 侧：`memo.el` 入口、`memo-rpc.el`（RPC 传输与连接生命周期）、`memo-api.el`（Go 业务调用与响应数据处理）、`memo-modify.el`（修改发送与确认流程）、`memo-org.el`（Org Buffer 命令与就地编辑）、`memo-eglot-adapter.el`、`memo-ui.el`（视图与交互命令） |
| `elisp/test/` | Emacs 与 Go 服务集成测试（adapter / RPC / UI / 端到端） |
| `docs/design/` | 需求、架构、决策、技术方案与验收 |

## 构建与运行

要求：Go 1.23.4+，Emacs 31.1（Eglot 与 `jsonrpc.el`）。

```sh
make build            # 生成 bin/memo
XDG_RUNTIME_DIR=/run/user/$UID bin/memo \
  --data-dir ~/.local/share/memo \
  --index-dir ~/.cache/memo/index \
  --org-root ~/org
```

配置优先级：命令行 > 环境变量 > 默认值。

| 参数 | 环境变量 | 默认 |
|---|---|---|
| `--rpc-socket` | `MEMO_RPC_SOCKET` | `${XDG_RUNTIME_DIR}/memo/memo.sock` |
| `--lsp-socket` | `MEMO_LSP_SOCKET` | `${XDG_RUNTIME_DIR}/memo/lsp.sock` |
| `--data-dir` | `MEMO_DATA_DIR` | `${XDG_DATA_HOME:-~/.local/share}/memo` |
| `--index-dir` | `MEMO_INDEX_DIR` | `${XDG_CACHE_HOME:-~/.cache}/memo/index` |
| `--org-root`（可重复） | `MEMO_ORG_ROOTS` | 无 |
| `--raw-domain`（可重复） | `MEMO_RAW_DOMAINS` | `sessions` |
| `--scan-interval` / `--reconcile-interval` | `MEMO_SCAN_INTERVAL` / `MEMO_RECONCILE_INTERVAL` | `30s` / `60s` |

`XDG_RUNTIME_DIR` 未设置且两个套接字路径均无覆盖时启动报错；`XDG_RUNTIME_DIR` 未设置但显式覆盖了两个路径时可以启动。

## Emacs 侧

```elisp
(add-to-list 'load-path "/path/to/memo/elisp")
(require 'memo)
(memo-mode)   ;; C-c m 命令前缀
(memo)        ;; 打开任务视图
```

`C-c m` 下可用命令：`t` 任务、`o` 大纲、`c` 候选、`p` 项目树、`l` 时间线、`j` 日记、`s` 搜索、`d` 诊断、`b` 覆盖状态、`r` 关系、`f` 任务专注、`n` 笔记、`Q` 问题、`J` 判断、`q` 断开 RPC。

Eglot 通过公开 CONTACT 形式连接 Go 服务：

```elisp
(defun memo-lsp-connect ()
  (make-network-process :name "memo-lsp" :family 'local
                        :service (memo-rpc-lsp-socket-path)
                        :coding 'binary :noquery t))
(setq eglot-server-programs `((org-mode . (:process ,#'memo-lsp-connect))))
```


## 测试

```sh
make test          # go vet + go test ./...
make race          # go test -race ./...
make test-elisp    # 需要 Emacs 31.1：运行 adapter / RPC / UI / 端到端集成测试
make test-all
make docs-check    # 检查设计文档链接、锚点、禁用措辞与需求覆盖
MEMO_PERF_FILES=1000 go test ./internal/index -run TestPerfSmoke -v
```

- 性能冒烟测试使用合成语料，输出重建、增量、数据集加载、搜索与覆盖耗时。
- `elisp/test/run-adapter-test.sh` 使用模拟 LSP 服务验证 D103/D116/D101/D118/D119。
- `elisp/test/run-rpc-test.sh`、`run-ui-test.sh`、`run-e2e-test.sh` 使用真实 Go 服务验证 RPC 生命周期、视图操作、Live 回写与断线重连。

## 当前原型范围与待定事项

已实现 S1–S5 原型与 Emacs 交互入口；大量 RPC/操作字段仍标注为原型，正式决策集中在 `docs/design/decisions.md`（D01–D139）。当前可用功能、原型限制与已知缺陷见 [docs/USAGE.md](docs/USAGE.md)；开放问题（中文搜索索引、依赖/场景查询展示、多客户端协作等）见 [docs/design/open-questions.md](docs/design/open-questions.md)。
