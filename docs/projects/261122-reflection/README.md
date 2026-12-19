# reflection

## 目标

agent 定期回顾一段时间里的工作，把值得留下的东西整理成 PR 交给人审：外部知识进
llm-wiki，做事方式提到它所属的地方（某个 workshop，或策略仓库里的偏好和全局 skill）。
做完之后，同样的纠正人不用说第二遍。

## 预期结果

### 近期（整理提议）

按已有设计和第 4 步待办整理，以下验收标准待人确认。

- 结果：个人 workshop 的反思能定时运行，把有出处、经核对的改进提成 PR 交给人审，
  并记录读到的时间点，供下一轮接着读。
- 验收：在一个 v2 盒中由 Paseo schedule 完成一次定时触发的反思；只读取本盒的会话
  记录，按[设计](reflection-design.md#产出)核对并提交值得保留的提议。验证整轮结束
  后才推进本盒时间点，失败重试和下一轮读取符合
  [已读规则](reflection-design.md#读什么)。
- 范围：先完成个人 workshop 的自动反思；工作机隔离、日 recap 和周 recap 分别留在
  后续步骤。本阶段的产出仍是提议，由人审阅后决定是否采用。
- 依赖：v2 提供可由定时器启动的盒子、获准的会话记录访问，以及向所属仓库提交 PR
  的能力；具体接入随自动化步骤验证。
- 时间窗口：会话记录有保留期限。宿主上 11/24 00:32 之后尚未读取的遗留记录已在 12/18
  手动补读（[第二轮全扫](reflection-measure-20261218.md)）；后续新记录仍按
  [TODO 第 4 步](TODO.md)处理。盒内自动反思只读本盒记录：如果它在记录到期前还没实际
  运行并覆盖新的来源，就先手动补读。

## 背景

各家 agent 框架都有一个整理记忆的环节（Letta 的 sleep-time 反思、Hermes 的后台
回顾、OpenClaw 的 dreaming），不整理，记忆就会膨胀、过时。workshop 现在只有“每一步
结束时整理”，靠做事的 agent 顺手完成，只看得到自己这一步。

11/22 人和 agent 讨论过一个“全局事务性记忆”：最近关心什么、各处状态、反思结果。
各处状态写在各 workshop 的 `TODO.md` 里，要看时现场读，不用另存；“最近关心什么”是人的
想法，由人写；只有反思结果是 agent 写的记忆，放在这个项目里定。

llm-wiki 项目（已结束）和反思有两处关系，见
[llm-wiki 设计](../../archive/projects/261121-llm-wiki/llm-wiki-design.md)：

- 调研时查到的外部知识，当时就写进 llm-wiki；当时漏写的，llm-wiki 项目定了交给反思去补。
  所以补 llm-wiki 是反思一定要做的事。
- session 笔记沿用了早期 llm-wiki 的做法，由 SessionStart hook 将内容送入上下文。
  盒内 Codex 可用[全局 hook](../../skills.md#盒内-codex-的系统级-hook)加载索引，缺失时由 agent 按 workshop skill 的指示读取。

agent 写进常驻上下文的东西，相当于给以后所有 agent 下指令，所以产出要经人批准；工作相关
的内容不能进个人的仓库。

session 笔记的 hook 安装和全局 skill 分发由 [skills](../../skills.md) 领域维护。
[boxes](../../boxes.md#定时反思) 按宿主 `[reflection]` 配置为每盒创建或更新 Paseo
定时任务。真实定时触发和已读时间点的验收留在本项目。

## 待定

- **日 recap 和周 recap 怎么做**（第 6 步，还没开始）：总结哪些来源（会话记录、PR、各
  `TODO.md` 的变化）；放到哪、怎么送到人面前（文件、飞书消息）；工作机的 recap 和个人的
  怎么分开（工作内容不进个人仓库）。开工时再列选项。

## 决定

- 11/22：开这个项目。反思由定时器触发，不绑在 session 上；范围是“agent 回顾、人审阅”
  这个循环，属于人机合作，不是 agent 之间的合作。
- 11/23：每次全扫过滤后的会话记录，不做线索（第一轮检验下来不值）；读记录用便宜的模型
  （比如 Sonnet）。见[设计](reflection-design.md#为什么不做线索)。
- 11/26：每个 session 一份只放待办的 session 笔记，放在宿主上、不进 git；做成全局 skill，
  要能给 Claude Code 以外的工具用，hook 由 skills 模块装。contained-agent v1 不补挂载，等
  v2。见
  [设计](reflection-design.md#session-笔记)。
- 11/23：每条提议直接提 PR 到它所属的 workshop 或策略仓库，在那个 PR 里商量；对人的观察
  不单设全局记忆，改写成偏好。见[设计](reflection-design.md#产出)。
- 11/24：补 llm-wiki 的 PR 先由另一个 agent 对上游审一轮，再交给人。见
  [设计](reflection-design.md#产出)。
- 11/24：反思提的 PR 都打 `reflection` label；每轮先看以前这些 PR 和审阅意见，已有的、被
  否掉的教训不再提。见[设计](reflection-design.md#产出)。
- 11/23：反思在 contained-agent-v2 的容器里由定时器启动，等 v2。见
  [设计](reflection-design.md#在哪跑)。
- 12/18：反思按盒子各自运行，只读本盒全部持久会话记录，不做跨盒汇总；按会话工作
  目录归属到对应 workshop 和仓库。定时器用盒内 Paseo schedule，默认每月 1 日和 15 日
  09:00（北京时间）。读过的不再读：按消息时间记已读时间点，不按 session；每盒一个
  时间点，放在本盒 `~/.local/state/reflection/read.json`。过滤脚本提升为 agent-policy
  的全局 skill `reflection`，支持 Claude Code、Codex、OpenCode 和 Google Antigravity CLI。
  见[设计](reflection-design.md#读什么)和[在哪跑](reflection-design.md#在哪跑)。
- 11/23：不做汇总各项目状态的脚本，也不默认给每个 session（对目标明确的 session 是干扰）；
  下一步选择规则归 workshop skill，当前结果顺序见[优先顺序](../../priorities.md)。
- 11/23：“最近关心什么”不在这个项目里做：人自己记在 spaces 里；agent 要不要读，等 OpenClaw
  的改进开工时再讨论。
- 11/29：日 recap 和周 recap 记在这个项目里，作为以后的一步（第 6 步）。

## 文档

- [TODO](TODO.md)：进度。
- [设计](reflection-design.md)：读什么、为什么不做线索、session 笔记、产出、在哪跑。
- [第一轮全扫](reflection-measure-20261123.md)：11/23，范围、做法、结果、正则检验。
- [第二轮全扫](reflection-measure-20261218.md)：12/18，宿主遗留会话补读，两个模型分 16 批读完。
