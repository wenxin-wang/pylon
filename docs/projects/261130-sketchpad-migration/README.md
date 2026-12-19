# sketchpad-migration

## 目标

sketchpad 从只有一份 README 的新历史开始。和人逐项看过旧内容和 PR，只把值得保留的
新信息整理进 pylon。其余旧稿暂留在 `khalis-deprecated`，之后由人自行清理。

## 预期结果

### 近期（整理提议）

按已有决定和收尾待办整理，以下验收标准待人确认。

- 结果：旧内容中人选定保留的信息都有明确去处，陪读和飞书转发也有后续归属，
  迁移项目可以收尾。
- 验收：保留信息能追溯到来源和承接文档；陪读、飞书转发的归属经人决定并有文档
  承接。整理项目用过的知识页后，保留迁移证据并归档本项目。
- 范围：整理已选信息和后续方向的归属；陪读、飞书转发的具体实现由承接工作推进。
  其余旧稿仍留在 `khalis-deprecated`，由人以后自行清理。
- 仍需人决定[陪读的后续归属](#待定)。

## 背景

sketchpad 原名 khalis，旧内容包括笔记结构、agent 协作、标签检索和权限控制。部分内容
已在 pylon 的 llm-wiki、agent-policy、contained-agent-v2 项目里接着做；旧方案也有被
后来的决定推翻的部分，不能整批当作当前设计搬入。

本项目整理跨项目资料，尚无独立领域；被采用的信息由相应项目或资源承接。

## 待定

- **陪读的归属与方式。** 已保留为待讨论方向：agent 带人读文档、书籍和代码，也帮助人
  理解自己项目和 PR 的设计。可以围绕实际项目逐段读，直接帮助审阅；也可以围绕独立主题
  系统学习，但需要另选材料和安排进度。建议开工时从一份人想读懂的材料开始，具体方式和
  归属以后再定。
- 飞书转发的具体流程留给 [agent-connect](../261216-agent-connect/README.md#飞书设想)
  讨论，本项目只跟踪陪读的归属。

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
- 11/30：审查与任务委派由
  [agent-collaboration](../261130-agent-collaboration/README.md) 项目承接；文档/书籍/代码
  陪读、飞书消息转发继续暂记为本项目的[待讨论方向](#待定)，归属和具体方式以后再定。
- 12/19 人提出多选几条飞书消息交给 agent，尝试找回原聊天的上下文。由
  [agent-connect](../261216-agent-connect/TODO.md#飞书账号与聊天追溯) 跟踪验证。

## 文档

- [TODO](TODO.md)：进度。
- [内容盘点](content-review-20261130.md)：初次盘点、与现有文档的对应关系和迁移建议。
- [step-1-handoff](step-1-handoff.md)：来源定位和后续审阅方法。

## 参考

- [tagging](../../../llm-wiki/tagging.md)：已核对原文的个人标签方法与试用建议。
- [飞书 coding agent 调研](../../../llm-wiki/feishu-coding-agent.md)：从飞书驱动 coding
  agent 的路径与限制，尚未选定消息转发流程。
