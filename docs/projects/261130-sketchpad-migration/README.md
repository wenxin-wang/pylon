# sketchpad-migration

## 目标

sketchpad 从只有一份 README 的新历史开始。旧内容和 PR 保留，和人逐项看过，把值得
继续用的内容整理进 pylon，已有归宿的内容只确认对应关系。

## 背景

sketchpad 原名 khalis，旧内容包括笔记结构、agent 协作、标签检索和权限控制。部分内容
已在 pylon 的 llm-wiki、agent-policy、contained-agent-v2 项目里接着做；旧方案也有被
后来的决定推翻的部分，不能整批当作当前设计搬入。

## 待定

- **权限和审批简报还缺什么。** 建议按[盘点](content-review-20261130.md)里的对应关系，
  逐项比较已有项目，只补漏掉的需求；保留完整旧稿会带入已被推翻的机器人账号、信箱等方案。
  共享 Guix store 和 daemon、让 agent 在盒子里自行装包，已由 v2 的
  [盒子怎么起](../261126-contained-agent-v2/box-design.md#盒子怎么起)承接，无需新增待办。
  旧权限笔记另有“Guix 可选、支持其他基础设施”的设想，不能与自行装包需求混为一项；
  它仍是旧稿的设想，未成为当前项目的决定。
- **本地 ideas 是否继续推进。** 自动审查、陪读、飞书转发只是人的想法；可以保留为候选，
  也可以留在旧笔记里。建议逐项讨论，确定目标后再决定落到哪个现有项目。

## 决定

- 11/30：人确认旧内容没有需要保密的部分，可以整理进公开的 pylon；迁哪些由人逐项定。
- 11/30：旧 `main` 保留为 `khalis-deprecated`；新 `main` 无旧祖先提交，只有
  `README.md`，内容为 `# Workshop for personal works`。
- 11/30：tagging 的通用调研提炼进 llm-wiki；旧客户端操作和 session 记录留在旧分支。
- 11/30：人确认 agent 在盒子里自行安装软件是 v2 的要求；共享宿主 Guix store 和 daemon
  已在 v2 的[盒子设计](../261126-contained-agent-v2/box-design.md#盒子怎么起)中承接。

## 文档

- [TODO](TODO.md)：进度。
- [内容盘点](content-review-20261130.md)：初次盘点、与现有文档的对应关系和迁移建议。
- [step-1-handoff](step-1-handoff.md)：来源定位和后续审阅方法。

## 参考

- [tagging](../../../llm-wiki/tagging.md)：已核对原文的个人标签方法与试用建议。
