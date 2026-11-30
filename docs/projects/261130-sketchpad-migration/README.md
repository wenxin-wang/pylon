# sketchpad-migration

## 目标

sketchpad 从只有一份 README 的新历史开始。旧内容和 PR 保留，和人逐项看过，把值得
继续用的内容整理进 pylon，已有归宿的内容只确认对应关系。

## 背景

sketchpad 原名 khalis，旧内容包括笔记结构、agent 协作、标签检索和权限控制。部分内容
已在 pylon 的 llm-wiki、agent-policy、contained-agent-v2 项目里接着做；旧方案也有被
后来的决定推翻的部分，不能整批当作当前设计搬入。

## 待定

- **tagging 调研的去向。** 建议把 Karl Voit、Tiago Forte 的通用观点和原文来源提炼到
  llm-wiki；旧 Org/手机操作、session 交接留在旧分支。另一选择是只保留旧稿，代价是
  后续检索仍要回旧仓库。等人看过后定。
- **权限和审批简报还缺什么。** 建议按[盘点](content-review-20261130.md)里的对应关系，
  逐项比较已有项目，只补漏掉的需求；保留完整旧稿会带入已被推翻的机器人账号、信箱等方案。
- **本地 ideas 是否继续推进。** 自动审查、陪读、飞书转发只是人的想法；可以保留为候选，
  也可以留在旧笔记里。建议逐项讨论，确定目标后再决定落到哪个现有项目。

## 决定

- 11/30：人确认旧内容没有需要保密的部分，可以整理进公开的 pylon；迁哪些由人逐项定。
- 11/30：旧 `main` 保留为 `khalis-deprecated`；新 `main` 无旧祖先提交，只有
  `README.md`，内容为 `# Workshop for personal works`。

## 文档

- [TODO](TODO.md)：进度。
- [内容盘点](content-review-20261130.md)：初次盘点、与现有文档的对应关系和迁移建议。
- [step-1-handoff](step-1-handoff.md)：来源定位和后续审阅方法。
