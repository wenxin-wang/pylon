# sketchpad-migration

## 目标

sketchpad 从只有一份 README 的新历史开始。和人逐项看过旧内容和 PR，只把值得保留的
新信息整理进 pylon。其余旧稿暂留在 `khalis-deprecated`，之后由人自行清理。

## 背景

sketchpad 原名 khalis，旧内容包括笔记结构、agent 协作、标签检索和权限控制。部分内容
已在 pylon 的 llm-wiki、agent-policy、contained-agent-v2 项目里接着做；旧方案也有被
后来的决定推翻的部分，不能整批当作当前设计搬入。

## 待定

- **审查与任务委派的归属和流程。** 已保留为待讨论方向：agent 先完成两轮审查，向人
  交付最终效果和设计理由；通过任务委派减少主 agent 的上下文和压缩，候选层级为主 agent
  加一层被委派的 agent，最多两级，避免主 agent 掌握的细节太少。可以先在具体工作中试用，
  成本小但结论未必通用；也可以统一设计协作流程，代价是讨论范围更大。建议先留在本项目，
  确定归属后再讨论审查内容、委派条件和交接方式；尚未成为 workshop 流程。
- **陪读的归属与方式。** 已保留为待讨论方向：agent 带人读文档、书籍和代码，也帮助人
  理解自己项目和 PR 的设计。可以围绕实际项目逐段读，直接帮助审阅；也可以围绕独立主题
  系统学习，但需要另选材料和安排进度。建议开工时从一份人想读懂的材料开始，具体方式和
  归属以后再定。
- **飞书转发的归属与流程。** 已保留为待讨论方向：把某条飞书消息转给指定 agent session，
  或让 session 看到指定消息。可以由人选择 session 后手动转发或交截图，操作直接但需要人
  每次处理；也可以用 bot 辅助转发，减少重复操作，但要定怎样选择目标 session。建议先从
  具体转发场景确定流程，归属和方案以后再定。

## 决定

- 11/30：人确认旧内容没有需要保密的部分，可以整理进公开的 pylon；值得保留的新信息
  与人逐项确定，重复或没有保留价值的旧稿不迁，暂留 deprecated 分支，由人自行清理。
- 11/30：旧 `main` 保留为 `khalis-deprecated`；新 `main` 无旧祖先提交，只有
  `README.md`，内容为 `# Workshop for personal works`。
- 11/30：tagging 的通用调研提炼进 llm-wiki；旧客户端操作和 session 记录留在旧分支。
- 11/30：人确认 agent 在盒子里自行安装软件是 v2 的要求；共享宿主 Guix store 和 daemon
  已在 v2 的[盒子设计](../261126-contained-agent-v2/box-design.md#盒子怎么起)中承接。
- 11/30：旧执行器简报的审计日志要求整理为 v2 的
  [待讨论项](../261126-contained-agent-v2/README.md#待定)，是否采用和具体方案留待 v2 讨论。
- 11/30：审查与任务委派、文档/书籍/代码陪读、飞书消息转发保留为[待讨论方向](#待定)，
  暂记在本项目，归属和具体方式以后再定。

## 文档

- [TODO](TODO.md)：进度。
- [内容盘点](content-review-20261130.md)：初次盘点、与现有文档的对应关系和迁移建议。
- [step-1-handoff](step-1-handoff.md)：来源定位和后续审阅方法。

## 参考

- [tagging](../../../llm-wiki/tagging.md)：已核对原文的个人标签方法与试用建议。
- [飞书 coding agent 调研](../../../llm-wiki/feishu-coding-agent.md)：从飞书驱动 coding
  agent 的路径与限制，尚未选定消息转发流程。
