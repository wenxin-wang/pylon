# sketchpad-migration 进度

状态：等人：[飞书转发是否保留](README.md#待定)。

当前：第 2 步。

1. ~~保留旧历史、重建 main~~ 已完成（11/30，按人指示直接调整 sketchpad 分支，无 PR）。
   旧提交 `010e0ca84598ac1105c6155652d5b90c19063978` 保留在 `khalis-deprecated`；
   新 `main` 为 `e007a495a9b75c7f60393900483656d6ce43479e`，只有一个根提交和指定的
   `README.md`。远端默认分支仍为 `main`。PR #1–#3 的目标改为 `khalis-deprecated`；
   PR #4 仍叠在 #3 上。四个 PR 的提交和开放状态均已核对，未合并或关闭。
2. 盘点并逐项审阅：已读旧主线、四个 PR 的文件、说明和讨论，以及一个无 PR 的旧分支；
   见[内容盘点](content-review-20261130.md)。PR #1、#2 和本地 sudo 摘录在 pylon 已有
   对应页面；tagging 已按人的选择提炼。PR #3 的权限笔记已核对：按目的授权、PR 批准、
   运行中增撤由现有项目承接；人确认自行装包是 v2 的要求，共享宿主 Guix store 和 daemon
   已写入[盒子设计](../261126-contained-agent-v2/box-design.md#盒子怎么起)，不重复加待办。
   旧稿“Guix 可选”的设想与这项需求分开，未成为新决定。agent-policy 简报的核心需求
   已由现有项目承接；手机 sudo 简报的通道设计已被后续决定取代，回退问题已在
   [sudo-tiers][sudo-tiers] 的待定项中，两份均无需迁入。workspace 盒子和文档布局简报
   已有后续设计或已完成，也不迁入。执行器简报中的快照、批准绑定内容和部署请求已有
   归宿；审计日志已按人的选择整理为 v2 的待讨论项。本地 ideas 中，两轮审查与最多两级
   任务委派、文档/书籍/代码陪读已按人的选择保留为待讨论方向，暂记在本项目。最后看飞书转发。
3. 按决定迁移：一批一个 PR，转成 pylon 的格式；外部知识核对来源后进 llm-wiki，项目需求
   补进已有项目。每批记来源提交和去向，不重新启用已作废的设计。
   tagging 的产物为 `llm-wiki/tagging.md`，核对了七篇原文；来源是旧提交
   `010e0ca84598ac1105c6155652d5b90c19063978` 的
   `topics/20261106T154855-tagging.org`。保留通用观点与试用建议，旧客户端操作和
   session 记录留档。
   审计日志的来源为旧 PR #3 提交 `4af847d1a5ca3eea914783f88a2985ebadcdd563` 的
   `outbox/20261114T145848-brief-agent-privileged-executor.org`；去向是 v2 的
   [待定项](../261126-contained-agent-v2/README.md#待定)，尚未决定采用。
   审查与任务委派、陪读的来源为未跟踪的 `20261117T214400-ideas.org` 的“Agent workshop”
   和“Agent 文档、书籍、代码陪读”两节；去向是本项目的[待定](README.md#待定)，保留目标和
   候选约束，具体方案和归属以后再定。
4. 收尾：各项去向确定并迁完后，整理知识页并归档本项目。旧稿暂留 deprecated 分支，
   由人之后自行清理。

[sudo-tiers]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261116-sudo-tiers/README.md
