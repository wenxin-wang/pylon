# 旧内容盘点（2026-11-30）

这是初次盘点的建议，尚未成为迁移决定。进度和人的选择见 [TODO](TODO.md)。

## 来源范围

旧主线 `010e0ca84598ac1105c6155652d5b90c19063978` 有 8 个跟踪文件。四个开放 PR 的
最终文件合起来另有 9 个路径，共 17 个。四个 PR 均无评论或审查记录。

| PR | 分支、提交 | 内容 |
|---|---|---|
| #1 | `melodic-tiger`，`105761893d791951042d15688976ae19e92bcf57` | `topics/20261113T053701-model-agency.org`：模型能动性与成本调研 |
| #2 | `flawless-whale`，`decc118b0af701544ca60bbeb0b2a9e487a1aaa5` | `topics/20261113T052548-resident-agent-harness.org`：常驻 agent 选型 |
| #3 | `outbox-v2-workspace-box`，`4af847d1a5ca3eea914783f88a2985ebadcdd563` | 权限笔记、四份简报、一份已完成简报、current 入口；含前置提交 `a2fd57ab09c56a2e6cc9dbc198e756c24a2c24ef` |
| #4 | `design-lab-structure`，`8665b009b5e1bf7f5e2bca5ee95db1c3650b0703` | `TODO.md`：改名和迁移清单，叠在 #3 上的 draft |

另一个无 PR 分支 `merge-current.org-a2ca4a1-2026-11-12_010524` 的独有改动只有
`current.org` 末尾多一个空行；它保留的旧文件名已有后续版本，无新增待迁内容。

## 旧主线

| 文件 | 内容与建议 |
|---|---|
| `20261104T000000-spaces.org` | PARA、Org ID、入口、暴露范围。space 的组织方式保留为旧稿；pylon 已有 workshop 约定，不整份套用 |
| `20261111T161635-spaces-and-agents.org` | 协作设想和待办。信箱、courier、简报/回报机制已在 11/19 作废，见 #4 和 pylon 的 [workshop-design](../261120-workshop-design/README.md)。人工选择摘录再交给 agent、工具承担权限边界的原则可讨论；Orgzly 源码核对可作为旧版本资料，不能直接当作当前行为 |
| `topics/20261106T154855-tagging.org` | 尚无对应页面，最值得先审阅的新材料，见下一节 |
| `current.org` | Emacs、电脑/手机备份、llm-wiki 等兴趣入口，没有方案或实现；不据此新开项目 |
| `inbox/20261106T160000-phone.org` | 手机随手记的占位说明，无实质内容 |
| `README.org` | 旧 space 的用途和暴露范围说明；新 README 已按人指定重建，旧文留档 |
| `AGENTS.md` | Orgzly 格式和人确认后改笔记的约定；pylon 使用自己的 AGENTS 和 workshop skill |
| `.gitignore` | 只有 `/.llm-wiki/`，属于旧布局，无需迁入 |

## 第一项：tagging

旧稿比较了 Karl Voit 的九篇文章和 Tiago Forte 的 tagging 指南，区分外部观点与未采纳的
本地建议。建议保留的核心是：

- 从真实检索需要开始，逐步形成小词表，不预先分类所有材料。
- 标题/全文搜索找已知线索，链接表达具体关系，标签提供反复使用的跨条目入口。
- 同一材料可以出现在多个入口；规范标签含义和同义词，但无需每篇都打标签。
- 用三次真实检索试用，观察是否减少找回成本，再合并、删除或补充标签。

若人选择迁移，外部观点与原文链接整理成一篇 llm-wiki 页面，核对来源后注明日期。
旧稿里的 `mobile`、`interaction` 只是候选，不能变成全局词表；Orgzly 操作未实测，
session ID 和历史交接留在旧分支。

## 四个 PR

**#1 模型调研：已有归宿。** 模型能动性调研 已保存
主要内容，来自 pylon PR #14，见[原项目进度](../261121-llm-wiki/TODO.md)。
建议不重复搬。模型价格、产品能力和社区评价仍是旧稿当时的记录，本次没有重新验证。

**#2 常驻 agent：已有归宿，但三份详细报告缺失。**
常驻 agent 选型页 保存了候选和问题；它也明确写了详细
调研报告没有保存下来。PR 只跟踪 topic，不含引用的三份 `.llm-wiki` 报告。
本次看到的原本地 `.llm-wiki` 也只有 README 和 sudo 摘录，不能靠合并这个 PR 恢复报告。
建议保留现有页面，以后确有选型需求时再研究。

**#3 权限和简报：逐项查缺。** 六份新增文档及建议如下；`current.org` 只增加入口。

| 文件 | 现有归宿与需要看的差别 |
|---|---|
| `20261114T192747-agent_权限控制.org` | 目标是能自行诊断、按目的授权、PR 批准、运行中增撤。大部分已在 [agent-policy](../261120-agent-policy/README.md) 和 [contained-agent-v2](../../../projects/261126-contained-agent-v2/README.md) 接着做；NFS 挂载问题、减少 Guix 绑定、kata/gVisor 等只作为未验证的旧问题和方向，等人决定是否继续 |
| `outbox/20261114T135056-brief-agent-policy-repo.org` | 运行时读策略、批准后生效、失败留旧版已有设计；机器人账号已被 11/26 的 GitHub App 决定取代，给 v1 加第四个策略来源也不再做 |
| `outbox/20261114T145847-brief-sudo-phone-approval.org` | 原方案是自托管 ntfy + PAM、显示命令、拒绝失败、故障回退。uraj 的 sudo-tiers 已改为两级、passkey 签名和 ntfy.sh，并做了原型；不能把旧通道设计重新写成决定 |
| `outbox/20261114T145848-brief-agent-privileged-executor.org` | 请求快照、批准绑定内容 hash、验签后执行、审计值得核对。sudo-tiers 已列出执行器和快照覆盖范围的待定问题；旧稿的 GitHub 审批仓库、Paseo plugin 只是当时方案，先确认还缺哪些验收条件 |
| `outbox/20261115T061439-brief-v2-workspace-box.org` | 路线 A/B、workspace 作为盒子单位、reflink 和手建 worktree 均已有后续。以 pylon 当前 v2 项目为准：盒子对应一件事，Paseo 路线 C，盒子里 clone、用盒子里的 Paseo 建 worktree；旧简报留作历史 |
| `archive/20261114T145849-brief-uraj-doc-layout.org` | 已在 uraj #97–#99 完成；当前约定在 workshop skill，不再迁旧副本 |

sudo-tiers 的核对依据：uraj 的 `docs/projects/261116-sudo-tiers/README.md` 和 `TODO.md`
（本次从其主线读取）；pylon 的 v2 项目也已经把审批通道的后续工作列为需求。

**#4 改名清单：留下线索。** GitHub 改名已发生，重新开始 `main` 的工作本次按人指示
完成；旧清单里本地路径、Orgzly、Emacs、部署配置等修改没有执行。信箱作废和选择性迁移
的结论有后续文档，不需要把这份一次性 TODO 变成 pylon 的活文档。

## 本地补充

这两份不在新 clone 的远端历史中，本次只读盘点：

- `.llm-wiki/raw/20261114-phone-sudo-approval-research.md`：早期 sudo 调研摘录，
  主要内容当时已整理到 sudo 审批调研页。
- 未跟踪的 `20261117T214400-ideas.org`：两轮 agent 审查后交人看、限制委派层数、
  文档/书籍/代码陪读、飞书消息转发。它们是想法，尚不是已采纳的流程或要实施的项目。
  飞书方向已有调研可用。

## 参考

- [模型能动性](../../../../llm-wiki/model-agency.md)
- [常驻 agent 选型](../../../../llm-wiki/resident-agent.md)
- [sudo 审批](../../../../llm-wiki/sudo-approval.md)
- [飞书里的 coding agent](../../../../llm-wiki/feishu-coding-agent.md)
