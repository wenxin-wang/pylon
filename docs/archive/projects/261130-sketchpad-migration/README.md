# sketchpad-migration

## 目标

sketchpad 从只有一份 README 的新历史开始。和人逐项看过旧内容和 PR，只把值得保留的
新信息整理进 pylon。其余旧稿暂留在 `khalis-deprecated`，之后由人自行清理。

## 预期结果

人选定保留的信息能追溯到来源和去处，陪读与飞书转发各有归属。具体实现由后续工作
推进。迁移证据见 [TODO](TODO.md)。

## 背景

sketchpad 原名 khalis，旧内容包括笔记结构、agent 协作、标签检索和权限控制。部分内容
已在 pylon 的 llm-wiki、agent-policy、contained-agent-v2 项目里接着做；旧方案也有被
后来的决定推翻的部分，不能整批当作当前设计搬入。

本项目整理跨项目资料，尚无独立领域；被采用的信息由相应项目或资源承接。

## 决定

- 11/30：人确认旧内容没有需要保密的部分，可以整理进公开的 pylon；值得保留的新信息
  与人逐项确定，重复或没有保留价值的旧稿不迁，暂留 deprecated 分支，由人自行清理。
- 11/30：旧 `main` 保留为 `khalis-deprecated`；新 `main` 无旧祖先提交，只有
  `README.md`，内容为 `# Workshop for personal works`。
- 11/30：tagging 的通用调研提炼进 llm-wiki；旧客户端操作和 session 记录留在旧分支。
- 11/30：人确认 agent 在盒子里自行安装软件是 v2 的要求；共享宿主 Guix store 和 daemon
  已在 v2 的[盒子设计](../../../projects/261126-contained-agent-v2/box-design.md#盒子怎么起)中承接。
- 11/30：旧执行器简报的审计要求交给 v2，见
  [审计与部署](../../../projects/261126-contained-agent-v2/box-design.md#审计与部署)。
- 11/30：审查与任务委派由 [agent-collaboration](../261130-agent-collaboration/README.md) 承接。
- 12/19：人确认文档、书籍和代码陪读留在 sketchpad，pylon 不再跟踪。
- 12/19：把人选中的飞书消息交给指定 agent 会话，尝试找回原聊天上下文。由
  [Agent Connect 草案 #143](https://github.com/wenxin-wang/pylon/pull/143) 跟踪验证。

## 文档

- [TODO](TODO.md)：进度。
- [内容盘点](content-review-20261130.md)：初次盘点、与现有文档的对应关系和迁移建议。
- [step-1-handoff](step-1-handoff.md)：来源定位和后续审阅方法。

## 参考

- [tagging](../../../../llm-wiki/tagging.md)：已核对原文的个人标签方法与试用建议。
- [飞书 coding agent 调研](../../../../llm-wiki/feishu-coding-agent.md)：从飞书驱动 coding
  agent 的路径与限制，尚未选定消息转发流程。
