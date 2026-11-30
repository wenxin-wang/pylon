# sketchpad-migration

## 目标

sketchpad 从只有一份 README 的新历史开始。和人逐项看过旧内容和 PR，只把值得保留的
新信息整理进 pylon。其余旧稿暂留在 `khalis-deprecated`，之后由人自行清理。

## 背景

sketchpad 原名 khalis，旧内容包括笔记结构、agent 协作、标签检索和权限控制。部分内容
已在 pylon 的 llm-wiki、agent-policy、contained-agent-v2 项目里接着做；旧方案也有被
后来的决定推翻的部分，不能整批当作当前设计搬入。

## 待定

- **执行器的审计要求是否保留。** 旧简报要求宿主执行器写 agent 不可修改的审计日志，
  记录请求者、内容 hash、批准来源和退出码；sudo-tiers 和 v2 的现有设计尚未明确这项。
  可以把这条需求补入 v2，代价是实现时要定日志的存放和访问权限；也可以暂留旧稿，
  以后设计执行器时再定。建议只提炼这条需求，旧稿留在旧分支。
- **本地 ideas 是否继续推进。** 自动审查、陪读、飞书转发只是人的想法；可以保留为候选，
  也可以留在旧笔记里。建议逐项讨论，确定目标后再决定落到哪个现有项目。

## 决定

- 11/30：人确认旧内容没有需要保密的部分，可以整理进公开的 pylon；值得保留的新信息
  与人逐项确定，重复或没有保留价值的旧稿不迁，暂留 deprecated 分支，由人自行清理。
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
