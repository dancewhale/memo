# 个人日记：写作、浏览与区间复盘

[核心总体架构](../core.md) · [需求基线](../requirements.md) · [数据模型](../technical/data-model.md) · [AI 工作流](ai.md) · [开放问题](../open-questions.md)

关联需求：R-JOURNAL-01–R-JOURNAL-03。

## 范围与入口

个人日记是独立于工作日志的记录入口，借鉴 Day One 的信息架构与阅读体验：首选视觉接近、文字为主，允许少量图片，不建设通用附件或富媒体系统；**不导入、同步或关联 Day One 数据**（D06）。日记与工作日志物理分开，每天可以写多篇（D04、D06）。

## 行为规范

- **写作**：从当天开始新篇或继续已有篇目，固定写作入口和可选提示，保留自由编辑正文空间。
- **字段与日期**：使用 `DATE` 与 `CREATED`，归类与回退规则见 [data-model.md](../technical/data-model.md#62-日期分类)。
- **浏览**：按日期/日历进入摘要列表连续阅读或编辑正文；以文字为主，允许多年记录而不拖慢单篇阅读。
- **片段与关联**：片段可通过稳定 ID 与语义关系关联任务或问题，不复制正文；片段范围与 Record 边界见 [data-model.md](../technical/data-model.md#4-内容范围与-record-边界)。
- **复盘**：按时间段、标签、关键词与搜索范围组合筛选，选择整批、部分篇目或片段交给 AI；明确显示将发送的材料，复盘结论与原始日记分开。

## 验收场景

- 同一天有两篇日记，其中一篇的一个小节关联任务；从任务入口可以读到该小节及其普通下级内容；只选择该片段时不夹带同篇其他私人内容或当天另一篇。
- 按月份和标签复盘时，明确显示将被发送的材料范围；可选择整批、部分或片段提交 AI，结论与原始日记分开保存。
- 补写旧日期日记写入 `DATE` 与 `CREATED`；查询按 `DATE` 归类，旧记录缺失 `DATE` 时回退 `CREATED`。

## 相关设计

- 日记字段与片段边界：[data-model.md](../technical/data-model.md)
- AI 选材与快照：[workflows/ai.md](ai.md)、[integrations.md](../technical/integrations.md)
- 具体写作/浏览操作与复盘结论保存位置的未决事项：[open-questions.md](../open-questions.md)
