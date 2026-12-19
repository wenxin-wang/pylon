# reflection 进度

状态：进行中：第 4 步已定每盒各自运行、Paseo 定时触发和本盒已读时间点；宿主上 11/24 00:32 之后的遗留记录已于 12/18 手动补读（[第二轮全扫](reflection-measure-20261218.md)）；等 `reflection` skill 合并同步后在真实盒子做定时验收。

当前结果：[近期（整理提议）](README.md#近期整理提议)，验收标准待人确认。

当前：第 4 步。

1. ~~定设计~~ 已完成：读什么、线索、session 笔记、产出、在哪跑，见[设计](reflection-design.md)。
   不做汇总项目状态的脚本，改在 workshop skill 里加一句
   （agent-policy PR #11）。
2. ~~手动全扫一轮~~ 已完成：过滤会话记录的脚本（`exp/reflection_20261123/`）；agent 读
   个人仓库的全部记录，提出第一批 PR，看产出值不值；拿全扫找到的纠正检验抓纠正的正则；
   定全局记忆。
   容器里 Codex 的记录退出后还在，已查清，见[设计](reflection-design.md#读什么)。
   - 11/23 跑完第一轮（[记录](reflection-measure-20261123.md)）：提了策略仓库 #12（偏好）、
     #13（workshop skill 一句）。正则召回 13%，不做线索；全局记忆不单设，写成偏好。
   - 11/23 外部知识 42 条：15 条当时已写进文档（多在 uraj）或 llm-wiki；15 条补进 llm-wiki
     （paseo、contained-agent-v1、guix-pitfalls、claude-code-auto-mode、feishu-coding-agent、
     r8152-mac-reset），对上游核对后大多要修正或收窄；其余 12 条是 uraj 自己的事、一次性的、
     没法核实的，或不该公开。合入后另一个 agent 对上游再审，又修了 9 处错误（#21）。
3. ~~session 笔记~~ 已完成：策略仓库里的全局 skill `session-notes`（策略仓库 #15），skills
   模块把它声明的 hook 写进 `~/.claude/settings.json` 和它的变体（#26）。11/26 在
   contained-agent v1 的 session 里看到 hook 打出笔记路径；v1 没挂笔记目录，笔记活到容器
   退出为止。
4. 自动化：进行中。
   - **已定：** 每盒各自反思本盒全部持久会话，不做跨盒汇总；由盒内 Paseo schedule 触发，
     默认每月 1 日和 15 日 09:00（北京时间）；已读时间点每盒一个，放本盒
     `~/.local/state/reflection/read.json`；过滤脚本放进 agent-policy 全局 skill
     `reflection`，支持 Claude Code、Codex、OpenCode 和 Google Antigravity CLI。
   - pylon 已接入[宿主配置](../../boxes.md#定时反思)。单测用模拟的 Paseo CLI 验证了
     任务创建、更新和重复核对，也覆盖了启动失败清理和运行中盒子的 `autostart`。
   - 在 agent-policy 加入 skill、过滤脚本和单测，覆盖时间窗边界、失败不推进时间点、
     损坏或缺失状态和下一轮续读。
   - skill 合并并同步到各盒后，仍须在宿主配置 `[reflection]`，通过启动或 `autostart`
     应用到盒子。在选定的 v2 盒验证一次真实定时触发的反思、失败重试和下一轮续读，
     记录验收证据。
   - 会话记录只留 30 天：宿主上 11/24 00:32 之后尚未读取的遗留记录已于 12/18 手动补读
     （[第二轮全扫](reflection-measure-20261218.md)）；之后盒内自动反思只覆盖本盒记录，
     若自动反思在记录到期前仍未运行，按同样的起读时间手动补读新记录；即使 skill 已就绪，
     若下一次定时触发前已接近保留期限，也要先手动补读。
   - 12/18 手动补读：两个模型读完 16 批；pylon 的 llm-wiki、过滤脚本和记录随本轮 PR；
     策略仓库的提议（偏好 #58、skills #59）经核对历史和人确认后均关闭，本轮不改策略仓库；
     工作项目专属教训只向人汇报。
5. 工作机：单独一个策略仓库（比如 `agent-policy-work`），装在同一个
   `~/.local/share/agent-policies/` 下；工作相关的记忆、skill、反思产出都进那里。
6. 以后：日 recap 和周 recap。agent 每天、每周把人做过的工作总结给人看，和反思读同一批
   会话记录，产出是给人读的总结，不是 PR。要回答的问题见 [README 待定](README.md#待定)。
7. 定期复查过期的 skill 和受上游限制的遗留问题。即使近期会话没有再提，也要回看。
   - 对照实际安装的工具版本，检查 skill 的命令、权限说明和引用文件是否仍可用。
     对复制或随包安装的 skill（如 `lark-*`），再与上游新版比较，区分当前已失效的
     用法和升级后才需要的改动，列出差异供人审阅。
   - 上游新增关键能力（如 Google Antigravity CLI 支持 ACP）时，提醒人复查现有用法。
     对遗留问题，核对上游发布记录和相关 issue，记下版本、依据和复测结果。没有复测的
     保留为待验证。
   - 先查 Google Antigravity CLI（`agy`）在 Paseo 下无法交互审批权限的问题。
     核对两端是否已有修复，用无副作用的操作复测审批请求能否送达、允许后能否继续、
     拒绝后该操作是否被阻止。
