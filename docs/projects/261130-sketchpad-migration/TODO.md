# sketchpad-migration 进度

状态：等人：[权限和审批简报还缺什么](README.md#待定)；接着看 PR #3 的 agent-policy 简报。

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
   旧稿“Guix 可选”的设想与这项需求分开，未成为新决定。接着看 PR #3 的 agent-policy
   简报，其余简报和本地 ideas 继续逐项审阅。
3. 按决定迁移：一批一个 PR，转成 pylon 的格式；外部知识核对来源后进 llm-wiki，项目需求
   补进已有项目。每批记来源提交和去向，不重新启用已作废的设计。
   tagging 的产物为 `llm-wiki/tagging.md`，核对了七篇原文；来源是旧提交
   `010e0ca84598ac1105c6155652d5b90c19063978` 的
   `topics/20261106T154855-tagging.org`。保留通用观点与试用建议，旧客户端操作和
   session 记录留档。
4. 收尾旧 PR：各项去向确定并迁完后，交人决定关闭或保留旧 PR；整理知识页并归档本项目。
