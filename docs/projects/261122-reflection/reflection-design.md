# reflection 设计

读什么、为什么不做线索、session 笔记、产出、在哪跑。

## 读什么

主要读 Claude Code、Codex、OpenCode 和 Google Antigravity CLI 的本地会话记录，PR 和
`TODO.md` 的变化作补充。只看 PR
看不到过程，而人在会话里纠正 agent 的地方最有价值。

会话记录很大，不能整篇交给模型。11/23 量过：过去 7 天 `~/.claude/projects/` 下有 308 个
session，共 362MB，中位数每个 675KB。拆开最大的一个：工具输出（文件内容、命令结果）约
200 万字符，工具调用约 22 万，人说的话加系统注入的文本约 6 万，agent 的回复不到 1 万。
有价值的部分只占 3% 左右。所以：

1. 先用脚本过滤：去掉工具输出，只留人说的话和 agent 的回复。这一步不用模型。
2. 过滤后的记录全部读一遍（全扫），分批交给几个 agent 并行读。

读记录、找教训这类量大的活用便宜的模型（比如 Sonnet），只有写提议时才考虑换更强的。
第一轮全扫一个月的个人记录：过滤后 1.8MB，6 个 Sonnet 并行，十几分钟（见
[记录](reflection-measure-20261123.md)）。

Claude Code 默认只留 30 天的会话记录（设置项 `cleanupPeriodDays`），新 session 启动后
在后台删掉更旧的；11/23 这台机器上最早的一份是 10/24，正好 30 天。所以反思至少 30 天
跑一次，否则有些记录还没读就没了。

读过的不再读：每个盒子记一个时间点，按消息的时间算，不按 session 算：一个 session
可能隔几天又接着用，接着用的那部分下一轮照样读。时间点放在本盒私有 HOME 的
`~/.local/state/reflection/read.json`，格式为 `{"read_until": "<UTC ISO8601>"}`，例如
`2026-12-18T02:00:00Z`，不进 git。盒子重建和恢复会保留它，删除盒子时随盒子进入回收站；
它不放在所有盒子共用的 session 笔记目录，避免各盒互相覆盖。

每轮开始前先记下当前 UTC 时间作为本轮请求上界 `until`。如果 OpenCode 在 `until` 之前
还有正在写的 assistant 回复（它所在 session 仍忙碌，且回复创建于 `until` 前 24 小时内），
过滤会先把本轮有效上界 `effective_until` 收窄到最早一条未完成回复的创建时间之前，只读取
`since < timestamp <= effective_until` 的消息；这条回复和它之后的消息留到下一轮完成后再读。
这样反思自己用 OpenCode 运行时，不会因为当前正在执行的回复还没写完而卡住。旧版 OpenCode
没有忙碌状态，未完成回复只按创建时间是否超过 24 小时判断是否活跃；创建时间不晚于 `since`
的未完成回复不再限制窗口，告警后跳过。已空闲或超过 24 小时的未完成回复视为遗留数据，过滤
会告警并按已有文本处理，不阻塞水位推进。没有
`since` 时读取 `timestamp <= effective_until` 的当前全部可用记录。一轮全部读完、PR 都
提了，才把 `read_until` 推进到 `effective_until`；中途失败，下一轮就重读。同一盒的定时
运行和手动运行共用一把锁，在锁内串行完成读取当前值、比较和原子替换：只在
`effective_until` 晚于当前 `read_until` 时推进，不能回退；写入通过同目录临时文件完成后
原子改名替换，避免写到一半留下损坏文件，也避免两轮重叠时较旧的一轮覆盖较新值。文件不存在、
为空或解析失败按没有有效记录处理，重读当前还能拿到的全部记录，不把损坏内容当成时间点。
Claude Code 通常只保留 30 天，Codex 归档可能更久，OpenCode 和 Google Antigravity CLI 的
保留期限以各自工具为准，所以第一次或状态丢失时可能多花一轮全扫的钱（第一轮约 120 万
token）。没选的两种：按 session 记读到哪一条，要存的东西多，
只有一轮读到一半失败时才省事；什么都不记、每轮读最近 N 天，漏跑一次就漏掉一段。第一轮
读到 11/24 00:32（北京时间）。

读哪些会话：每个盒子只读本盒的持久会话记录，不做跨盒汇总。盒内的记录都算本盒的范围，
不再另设认领配置。归属按每条记录的工作目录判断对应的仓库和 workshop，记录没有工作目录
时回退到 session 的 cwd；跨仓库 session 的每条证据分别归到对应仓库；不属于任何仓库的
会话只在适合所有 workshop 时归到策略仓库，否则跳过。Claude Code、Codex、OpenCode 和
Google Antigravity CLI 的会话记录都留在本盒 HOME，重建盒子后继续存在；第一轮手工全扫
时只读了宿主的 Claude Code 记录和选定的个人仓库会话，记录在
[第一轮全扫](reflection-measure-20261123.md)。OpenCode 跳过子会话和合成文本（例如自动
插入的文件内容）；Antigravity 优先读 `transcript_full.jsonl`，缺失时才读
`transcript.jsonl`，并跳过 `conversation_summaries` 记录为子对话的会话。
摘要库缺失或被符号链接跳过，或没有对应记录时，无法确认会话来源，过滤会告警并跳过；
摘要库损坏或读取出错按读取失败中止本轮。回退到截断版 `transcript.jsonl` 时，标为正文
截断的记录无法确认来源，也会告警并跳过。
被委派或子代理的会话不计作人的发言。

## 为什么不做线索

原来的设计：session 进行时就留下线索，标出“这里人纠正了 agent”“这件事值得写进
llm-wiki”，反思先读线索、再全扫兜底。线索不靠 agent 自觉记（Claude Code 的自动记忆靠
agent 自己判断，pylon 下几天里只记了 4 条），而是靠 hook：人发消息时用正则认出纠正，压缩前
提醒摘要保留还没记下的事；再加上已有的自动记忆。

第一轮全扫检验了它（见[记录](reflection-measure-20261123.md)）：

- 正则只抓到 13% 的纠正，抓到的里一半不是纠正；142 条教训里只有三成能被它指到。
- pylon 下的 4 条自动记忆，全扫也都找到了，没有多出东西。
- 全扫一个月的个人记录只要十几分钟，便宜到不需要线索来决定先看哪里。

所以 11/23 定了不做线索，每次全扫。

## session 笔记

每个 session 一份 session 笔记，只放待办（`todo.md`）：这个 session 里冒出来的事，觉得
“快做完了”时回来看一遍。hook 管三件事：开工时清掉旧笔记，压缩后把待办打出来，压缩前提醒
摘要保留还没写进去的待办。

为什么不放 worktree 的 `tmp/`：压缩后要靠 agent 自己记得去读，worktree 删掉就没了。

放在哪：每个 session 一个目录 `~/.local/state/agents/sessions/<id>/`，在宿主上、所有
workshop 之外，所有盒子都挂载同一份，盒内路径相同。一个 session 常常跨好几个仓库，笔记
不属于哪个 workshop。反思的已读时间点不放这里，放在本盒私有 HOME，见上文。
contained-agent v1 没挂这个目录，笔记写在容器的临时 home 里，退出就没了；11/26 定了不在
v1 上补。contained-agent-v2 已把宿主该目录可读写挂入各盒，见
[家目录初始化](../261126-contained-agent-v2/home-init-design.md#首次提供什么)；跨重建保留
仍待 v2 验证。12/18 另有 contained-agent-v2 决定将 session 笔记改为每盒独立持久目录
（尚未实现，见[特权盒子设计](../261126-contained-agent-v2/privileged-box-design.md)与
[contained-agent-v2 TODO](../261126-contained-agent-v2/TODO.md) 第 2 项）；实现前仍按上述
共享挂载。

不进 git：笔记是零碎的草稿，session 结束就没人再读，进 git 只会多出提交和冲突。

清理不用人做：开工的 hook 顺手删掉 30 天没动过的笔记目录。会话记录也只留 30 天（见
[读什么](#读什么)），30 天内恢复的 session 还找得到自己的待办。

hook 要拿到 session id 才能找到笔记，Claude Code 的 hook 输入里有。Codex 等
contained-agent-v2 再接，和 llm-wiki 的 hook 一样。

代码放在策略仓库里，做成全局 skill `session-notes`：`SKILL.md` 写 agent 怎么用笔记，hook
脚本放在它的 `scripts/` 下，和 llm-wiki 的索引脚本一样。skills 模块会把它装好，路径固定、
只跟 `main`。skill 在 `hooks.json` 里写明它要的 hook，skills 模块把它写进
`~/.claude/settings.json`：用户级的 hook 只能放在这个文件里，人又有好几个配置变体，手贴
容易漏。代价是 skills 模块从只建链接变成改人的配置，见 [skills](../../skills.md#影响范围)。

以后笔记也可能被当成 agent 之间传话的地方。那很像之前作废的信箱设计，到时要防止又做复杂。

## 产出

每条提议直接提 PR 到它所属的地方，在那个 PR 里和人商量；攒一批一起提。

- 外部知识：进对应 workshop 的 `llm-wiki/`，格式照 workshop skill。补上会话里查过、没写
  进去的；顺带把 `checked` 太旧的重新核对，索引里的 `!` 行修掉，重复的合并。
  - 从会话里抽出来的说法要逐条对上游（源码、文档）核对，不能照抄。第一轮补进的 15 条大多
    要修正或收窄，有的原说法是错的，比如“在对话里说授权，Claude Code 的分类器不认”：
    文档写明，点名具体操作和目标的授权可以放行。
  - 补 llm-wiki 的 PR 交给人之前，先由另一个 agent 审一轮：逐条对上游核对，审阅意见按
    workshop skill 的规矩贴在 PR 里，作者改完再交给人。写的 agent 自己核对过一遍还会留错：
    第一轮的 #18 合入后再审，又查出 9 处会让 agent 做错的说法（#21）。代价是每轮多一次核对，
    那次 7 个 Sonnet 子 agent 分页核对，约 $12；错的说法留在 llm-wiki 里，以后每个读到它的
    agent 都会照着做错，花得更多。
  - 已经写在所属仓库文档里的，只链接，不在 llm-wiki 重复。第一轮 42 条里有 15 条是这样，
    多半在 uraj 的文档里。
- 做事方式：看它该放哪：只关于一个 workshop 的，进那个 workshop（`AGENTS.md` 或项目
  skill）；所有 workshop 都适用的，向策略仓库提偏好或全局 skill 的改动。

反思提的 PR 都打 `reflection` label，仓库里还没有就先建。每轮开始前，先看以前这些 PR
和审阅意见：已经提过的、被人否掉的教训不再提。读过的会话不再读（见[读什么](#读什么)），
但同一条教训还会从新的会话里冒出来，被否掉的也会。代价是 PR 多了，每轮要读的审阅意见
也多。没选的两种：单独一个文件记被否掉的教训，多一个文件，人还要审它；不管，再提出来人
再否一次，花的是人的时间。

每条都写明证据：哪个 session、人当时怎么说的。提炼出来的教训也可能是错的，出现次数多
不等于对；有出处，人审的时候才查得了，教训以后不适用了也知道当初为什么有它。引用人的
原话，不只写 session id：会话记录 30 天后就删了，原话还在。

对人的观察不单设文件（全局记忆），改写成要求，向策略仓库提偏好的改动。原来的设想是像
Hermes 那样，单独一个常驻文件记 agent 对人的了解，设硬上限。两种写法都进常驻上下文、都要
人批准；改写成要求（“PR 描述写短”而不是“人常在手机上看 PR”），agent 照着做就行，少一个
文件，人也只在一处审。策略仓库全局只有一个，工作机上也装，所以只写人怎么做事，不写任何
一方的隐私（见 [agent-policy 的决定](../261120-agent-policy/README.md#决定)）。第一轮里对
人的几条观察都能这样写（策略仓库 #12）。

## 在哪跑

在 contained-agent-v2 的盒子里，由盒内的 Paseo schedule 定时启动一个新 session。每盒
各自运行，只反思本盒的会话记录，不做跨盒汇总。定时任务保存在本盒的 `~/.paseo/schedules`，
盒子重启和重建后仍然存在；不用的任务要显式删除，否则会继续消耗模型额度或执行盒内已获
授权操作。当前默认每月两次：每月 1 日和 15 日 09:00（北京时间）。正常相邻两次间隔
14–17 天，给 30 天保留期留出余量，但漏跑一次可能让距上次成功阅读超过 30 天；失败或
漏跑后须在未读记录过期前及时手动重跑。若希望自动容忍一次失败，要另定更短周期或自动
重试（见[读什么](#读什么)）。过滤脚本和操作说明将作为策略仓库的全局 skill `reflection`
提供，从共用的策略快照读取；脚本需要支持 Claude Code、Codex、OpenCode 和 Google
Antigravity CLI 的盒内记录。

人在宿主的 `host.toml` 配置一次 `[reflection]`，pylon 在每盒启动时通过本盒 Paseo
socket 核对名为 `reflection` 的任务，缺少时创建，配置变化时更新。接入放在共用的启动
路径里，手动启动、重建和恢复后启动也能覆盖。对已经运行的盒子，`pylon box autostart <name>`
在 socket 就绪时做同样的核对，无须中断会话。配置、停用和故障处理见
[定时反思](../../boxes.md#定时反思)。

## 参考

- [agent-memory](../../../llm-wiki/agent-memory.md)：各家怎么记，claude-reflect、Claude Code
  自动记忆、Codex memories 的做法，以及记忆出错的教训。
