# Go 文档同步与 Org 编辑项目调研

2026-12-24。服务于 [D37](../../decisions.md) 后的同步方案讨论。版本取自 Go 模块代理，近期发布和可公开导入分别核对。本文没有确定同步方式或引入项目依赖。

## 最接近需求的实现

[orgs v0.9.0](https://github.com/ihdavids/orgs/tree/v0.9.0/cmd/oc/commands/lsp)（2026-11-07）在同一项目中提供 Org 服务和 LSP。建议按下面的顺序读代码。

1. [lsp.go](https://github.com/ihdavids/orgs/blob/v0.9.0/cmd/oc/commands/lsp/lsp.go#L353-L379) 处理 didChange，依次应用变更后替换文档。[初始化](https://github.com/ihdavids/orgs/blob/v0.9.0/cmd/oc/commands/lsp/lsp.go#L517) 声明增量同步。
2. [text.go](https://github.com/ihdavids/orgs/blob/v0.9.0/cmd/oc/commands/lsp/text.go) 按版本保存文本和行，首次需要语法树时才解析，换版本后重新按需解析。还实现了 UTF-8、UTF-16 位置换算和局部修改。增量同步可以和整篇解析搭配。
3. [lsp_test.go](https://github.com/ihdavids/orgs/blob/v0.9.0/cmd/oc/commands/lsp/lsp_test.go#L303-L317) 展示非 ASCII 列宽、差异与替换测试。文档类型与关键方法未导出。模块根目录未找到许可证，GitHub API 的 license 为 null。仅参考行为，不复制实现或测试。

[gopls v0.25.0](https://github.com/golang/tools/tree/ec8b6616d10668273a33b0ebd2a529832a179b65/gopls)（2026-12-04，BSD）可作为第二份参考。[changedText](https://github.com/golang/tools/blob/ec8b6616d10668273a33b0ebd2a529832a179b65/gopls/internal/server/text_synchronization.go#L477-L520) 同时接受完整文本和增量列表。每次变更都以应用上一条后的内容换算位置。反方向的 [ApplyEdits](https://github.com/golang/tools/blob/ec8b6616d10668273a33b0ebd2a529832a179b65/gopls/internal/protocol/edits.go#L60) 处理同一快照上的编辑集合。两种操作的坐标基准不同。[Mapper 和测试](https://github.com/golang/tools/tree/ec8b6616d10668273a33b0ebd2a529832a179b65/gopls/internal/protocol) 位于 internal，外部模块无法直接导入。若移植，应保留许可声明并核对依赖。

## 可公开导入的组件

| 模块与核查版本 | 能省去的工作 | 仍需处理 |
|---|---|---|
| [go.lsp.dev/protocol v1.0.1](https://github.com/go-language-server/protocol/tree/v1.0.1)（2026-06-27，BSD-3-Clause，Go 1.26） | LSP 消息类型、编解码、客户端和服务端分发、ApplyEdit 请求 | 文档状态、过期拒绝、重连恢复和磁盘写入。仅在采用 LSP 时值得引入 |
| [github.com/ihdavids/go-org/org](https://github.com/ihdavids/go-org/tree/5b400a241eb7/org)（MIT，Go 1.23） | 标题、状态、属性和位置解析。按 [orgs 的 go.mod](https://github.com/ihdavids/orgs/blob/v0.9.0/go.mod) 固定 v1.6.3-0.20261102064723-5b400a241eb7 | 记录范围、业务归属、定位原始文本中的目标字段、保留其余字节。只按正式标签取最新版可能拿到较早的 v1.6.2 |
| [go.bug.st/lsp/textedits v0.1.3](https://github.com/bugst/go-lsp/blob/v0.1.3/textedits/textedits.go)（2025-03-19，BSD 风格，Go 1.22） | 应用整篇替换、增量变更和范围替换。[Arduino Language Server](https://github.com/arduino/arduino-language-server/blob/d9beb926f939/go.mod) 依赖此模块 | 使用 UTF-8 字节列，事件处理函数只做版本自增。需要检查会话、传入版本、范围顺序和字符边界。与上一套 LSP 类型不同 |

## 本地核查与证据范围

在临时目录用 Go 1.27.5 运行各模块的包测试。protocol 的 go test .、go.bug.st/lsp 的 go test ./textedits、ihdavids/go-org 的 go test ./org 均通过。另在后两者的临时源码中加入观察用例。

- 对字符串「中😀X」调用 textedits.GetOffset，目标为 X 之前。传入列 2、3、7 分别得到字节偏移 8、3、7，均无错误。三个输入分别对应从零开始的字符数、UTF-16 单元数、UTF-8 字节数。正确偏移为 7。Emacs 原生位置还需处理起点与行号。
- 解析第一行「* TODO 中文😀」、属性抽屉、正文、普通子标题和下一条 DONE。读到了 TODO 和 ID，首标题 Pos 为 (0,0)，EndPos 为 (0,17)。这个样例中的结束位置落在标题行，不能直接用于截取整条记录。
- orgs 和 gopls 只查阅了源码与测试。没有验证 Emacs 端开销、并发写入或全库性能。仓库原有 golib/go.mod 声明 Go 1.23.4，采用 protocol 时需调整新模块的 Go 基线。

## 决策建议

用同一组录制的编辑操作比较全量和增量，保持解析和索引策略一致。分别测量 10 KB、100 KB 中文文档的 Emacs 主线程耗时、从输入到 Go 快照可用的 P95 延迟和传输字节数。对多次连续修改、撤销、中文与 emoji、CRLF、缩窄 Buffer、版本跳号、断线重连逐步比对文本。两种方案都要验证旧请求无法覆盖新输入，磁盘变化时不会静默写回。

若主要需求是按命令取最新内容，按需获取也值得作为基准。若需要持续可用的快照，先测防抖全量加按需解析。若出现可感知停顿或持续实时分析需求，再评估增量同步。无论选哪一种，Go 向 Emacs 提交局部编辑都需要精确定位。

Emacs 客户端的源码对照和实测见 [Emacs 文档同步调研](emacs-document-research.md)。
