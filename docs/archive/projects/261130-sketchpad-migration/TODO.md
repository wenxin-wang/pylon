# sketchpad-migration 进度

状态：已完成并归档（2026-12-19）。[选定的材料和后续方向](README.md#预期结果)均有去处。

1. ~~保留旧历史、重建 main~~ 已完成（11/30，按人指示直接调整 sketchpad 分支，无 PR）。
   旧提交 `010e0ca84598ac1105c6155652d5b90c19063978` 保留在 `khalis-deprecated`；
   新 `main` 为 `e007a495a9b75c7f60393900483656d6ce43479e`，只有一个根提交和指定的
   `README.md`。远端默认分支仍为 `main`。PR #1–#3 的目标改为 `khalis-deprecated`；
   PR #4 仍叠在 #3 上。四个 PR 的提交和开放状态均已核对，未合并或关闭。
2. ~~盘点并逐项审阅~~ 已完成（#39、#42）：已读旧主线、四个 PR 的文件、说明和讨论，
   以及一个无 PR 的旧分支；见[内容盘点](content-review-20261130.md)。
   PR #1、#2 和本地 sudo 摘录在 pylon 已有
   对应页面；tagging 已按人的选择提炼。PR #3 的权限笔记已核对：按目的授权、PR 批准、
   运行中增撤由现有项目承接；人确认自行装包是 v2 的要求，共享宿主 Guix store 和 daemon
   已写入[盒子设计](../../../projects/261126-contained-agent-v2/box-design.md#盒子怎么起)，不重复加待办。
   旧稿“Guix 可选”的设想与这项需求分开，未成为新决定。agent-policy 简报的核心需求
   已由现有项目承接；手机 sudo 简报的通道设计已被后续决定取代，回退问题已在
   [sudo-tiers][sudo-tiers] 的待定项中，两份均无需迁入。workspace 盒子和文档布局简报
   已有后续设计或已完成，也不迁入。执行器简报中的快照、批准绑定内容和部署请求已有
   归宿；审计要求已交给 v2。本地 ideas 的三组内容已逐项看过，
   两轮审查与最多两级任务委派、文档/书籍/代码陪读、飞书消息转发均按人的选择保留为
   待讨论方向。
3. ~~按决定提炼保留信息~~ 已完成（#40、#43）：核对来源后保留外部知识，审计要求
   交给 v2，三个待讨论方向记入本项目。来源和去向如下：
   标签调研核对了七篇原文；来源是旧提交
   `010e0ca84598ac1105c6155652d5b90c19063978` 的
   `topics/20261106T154855-tagging.org`。保留通用观点与试用建议，旧客户端操作和
   session 记录留档。
   审计日志的来源为旧 PR #3 提交 `4af847d1a5ca3eea914783f88a2985ebadcdd563` 的
   `outbox/20261114T145848-brief-agent-privileged-executor.org`；去向是 v2 的
   [审计与部署](../../../projects/261126-contained-agent-v2/box-design.md#审计与部署)。
   人已决定保留审计，具体[保存方式](../../../projects/261126-contained-agent-v2/README.md#待定)待定。
   三个待讨论方向的来源为未跟踪的 `20261117T214400-ideas.org` 的“Agent workshop”、
   “Agent 文档、书籍、代码陪读”和“给 Agent 转发飞书消息”三节；审查与任务委派已由
   [agent-collaboration](../261130-agent-collaboration/TODO.md) 承接并完成（#113）。
4. **收尾。** 人确认陪读留在 sketchpad。飞书转发的
   [验证清单](https://github.com/wenxin-wang/pylon/blob/0b04afbcd17a346bc9e53245fff7c52158da373b/docs/projects/261216-agent-connect/TODO.md#飞书账号与聊天追溯)
   已写入 #143 草案，尚未验证真实转发后能否回到原聊天。旧稿仍由人自行清理。

[sudo-tiers]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261116-sudo-tiers/README.md

## 参考

- [标签调研](../../../../llm-wiki/tagging.md)保留了检索方法、词表取舍和试用建议。
