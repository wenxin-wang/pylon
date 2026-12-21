# 偏好和 workshop 入口的加载顺序

两端都保留原生加载的全局偏好和仓库规则，用 hook 提供 `workshop` 入口。
这样仓库只写一次开工要求，两端都有机会省去单独读取入口的往返。跨会话缓存收益分开验证。

## 两端共用的入口规则

建议继续试用 OpenCode 的 `context` 和 Codex 的 `SessionStart`。两者都能在模型
第一次处理任务前交付全文。OpenCode 可以选择位置，Codex 在环境之后追加即可。
仓库只维护一份 `AGENTS.md`，不要求客户端提供同名事件或相同的缓存效果。

隔离试验在根 `AGENTS.md` 第一行放 `<!-- workshop:v1 -->`，只给明确采用新约定
的仓库加载入口。旧仓库仍按原文读文件。建议下一次模型试验用以下开工要求：

> Before any work, read the global `workshop` skill's `SKILL.md` in full.
> Use the complete, current copy supplied by the hook for this repository.
> If it is missing, truncated, superseded, or uncertain, open the file yourself.
> If it is unavailable, stop and ask the human. Follow linked rules when
> the entry calls for them. This AGENTS.md takes precedence over the skill.

两端只从获准的全局来源取正文。试验用 `BEGIN_WORKSHOP`、空格、正文的 SHA-256
十六进制值和换行开头，在保留末尾换行的正文后加 `END_WORKSHOP`。版本随内容变化，
不带会话 ID。试验逐字比较实际请求，不能让模型靠首尾标记或自行计算摘要判断完整性。
处理器应在输出前限制大小，过长就明确要求读文件。索引、预览和压缩摘要都不能代替全文。

## 隔离试验

2026-12-21 用临时 HOME、本机模拟端点和同一份仓库规则检查实际请求。使用全局偏好、
7,836 字节的真实入口和 23 页 wiki 的索引，保留原有待办和索引 hook。首请求中两端
各有一份偏好、项目规则、完整入口、待办路径和索引。普通仓库只提到 workshop，仍有
偏好，没有入口。以下结果能验证客户端交付，模型是否重读、遵守规则和服务端命中仍待测。

### OpenCode 的插入位置

OpenCode 2.5.1 的插件用 `api.session.hook("context", ...)` 修改当次请求的
`ctx.system`。用 `opencode serve` 和 `deepseek/deepseek-flash`，每种方式按 A、A、B
开三个新会话，工具定义相同。下表按发往 Chat Completions 的 system 文本逐字符比较。
同工作树最早的差异都在待办路径的会话 ID，跨工作树都在项目路径。

| 入口位置 | A 与 B 的共同字符数 | 对原有顺序的影响 |
|---|---:|---|
| 不加入口 | 9,572 | 对照 |
| 在末尾追加 | 9,572 | 排在待办之后 |
| 插到整个说明块前 | 17,487 | 越过 Code Mode 工具说明和全局偏好 |
| 插在块内的全局偏好之后 | 17,488 | 保留工具说明和偏好的位置，入口在项目路径前 |

建议试最后一种。多出的 7,916 个字符包括版本和分隔符。这里的收益是保留原有顺序，
不能从字符数推算 DeepSeek 命中量。根规则前可能还有子目录规则，从带自己
`AGENTS.md` 的子目录启动时，紧跟偏好仍能排在两条项目路径之前。

- 定位时，从 `metadata.experimental.instructions` 找到 `core/instructions`。
  这一项同时含全局和项目规则。按全局偏好文件的真实路径、原文和分隔符确定边界，
  在对应的 `part.text` 内插入。软链接的标题使用解析后的路径。元数据只是副本，
  也可能随版本变化。来源不唯一、正文不匹配或其他插件已改写目标片段时放弃注入。
- 同一会话中，全局 `SKILL.md` 换版后下一次请求只见新版，删除后没有入口。
  撤掉仓库 `AGENTS.md` 的声明时，
  原会话的原生说明仍带旧声明，单看元数据会继续注入。再核对磁盘上的根 `AGENTS.md` 后，
  原会话连续两次和新会话都未注入。原生旧规则仍可能存在，改声明后应新开会话。
- `compaction` 单独控制摘要请求。手动压缩时提供新版入口，摘要请求只含新版。
  另一次只让待办和索引参加摘要，压缩后首个普通请求仍收到全文。建议入口只用
  `context`，省去摘要里的这一份，保留[现有插件](../../skills.md#盒内-opencode-插件)的行为。

### Codex 的对应事件

Codex 0.177.3 app-server 用受信任的临时命令处理器测试。与 OpenCode 每次重建
不同，`SessionStart` 的输出进入 developer 消息并留在历史中。仓库规则仍在 user
消息中。是否能遵守仓库优先的约定，需要用相互冲突的规则做模型试验。

| 操作 | 下一次请求看到的入口 |
|---|---|
| 启动后把入口从 A 换成 B，再普通追问 | 只有 A，追问不触发 `SessionStart` |
| 重启客户端并恢复原会话，再恢复一次 | 先是 A、B，再是 A、B、B。待办和索引也随恢复累加 |
| 换成 C 后手动压缩，用不含入口的固定回复作摘要 | 摘要请求仍含旧副本，压缩后的普通请求只有 C |
| 删除入口再恢复，处理器静默跳过 | 历史中仍有 C。新开会话没有入口 |

建议在 `startup` 和 `compact` 提供全文，`resume` 和 `fork` 提醒忽略旧副本并重新读文件。
连续恢复两次只多了两条提醒。另测一次分叉，子会话继承了最初的入口，收到一条提醒。
运行中换版需新开会话或主动重读。另有两个不能靠提醒消除的风险：

- 让模拟摘要原样保留 A，压缩后同一请求的 user 消息中有 A，developer 消息中有 C。
  这验证了两版可以并存。真实摘要是否会保留旧规则、模型如何处理和自动压缩均未测。
- 只有处理器仍在时，才能主动报告入口缺失。按[受管命令](../../../src/python/pylon/box/rootfs.py)
  的文件检查方式同时移走测试脚本和入口，恢复时没有提醒，旧全文仍在。撤销整个
  skill 时应新开会话，不能依赖已删除的脚本使历史副本失效。

`UserPromptSubmit` 在第二次用户输入时就出现 A、B 两份，不能替换历史；
`PreModelRequest` 只供诊断。两者都不适合每次重发全文。

[盒内 Codex](../../skills.md#盒内-codex-的系统级-hook) 为每个提供指定脚本的 skill 注册一个处理器。
单独发入口（含包装 7,928 字节）完整。把 2,643 字节索引和入口拼进一个处理器，
默认约 2,500 token 的限制就触发了预览，**两个标记都在，中间正文已丢失**。
只把测试处理器的 `additionalContextLimit` 调到 5,000 后同一样本完整。推广前
需要分开输出或为该处理器设置有限额度，同时检查超限时能否退回读文件。

## 离线核对

2026-12-21 用临时 HOME、同一 Git 仓库的两个工作树和本机模拟端点检查首个请求。
每种客户端分别用原有规则和提前加载两种方式，在工作树 A 新开两次会话，再在 B
新开一次。两边使用相同的偏好、Pylon 的 `AGENTS.md`、用户消息和同版入口正文。
下面只比较按顺序拼接的消息文本，另查各组工具定义相同。未把请求 ID、路由字段
或 JSON 的排列当作模型输入。服务端如何分词、路由和命中需要另测。

| 客户端 | 原有顺序（省略相同内容） | 同工作树首次差异 | 跨工作树首次差异 |
|---|---|---|---|
| Codex 0.177.3 app-server | AGENTS.md 标题中的路径 → 全局偏好 → 项目规则 → 环境 → SessionStart | 待办路径中的会话 ID | 标题中的工作树路径 |
| OpenCode 2.5.1，deepseek/deepseek-flash | 全局偏好 → 项目文件路径 → 项目规则 → 环境 → 插件追加内容 | 插件追加的会话 ID | 项目 AGENTS.md 的路径 |

表中首次差异只适用于以上条件。切换模型、工具、项目 skill 或日期都可能改变顺序
或共同前缀。两种客户端的试验组首个请求里，入口、偏好和项目规则正文各出现一次。
没有让真实模型执行任务，不能据此断定它不会再次读取入口。

### OpenCode

用 `opencode --standalone run`，把 DeepSeek 的 `baseURL` 指到本机模拟端点。
项目的 `.opencode/plugins/` 中放一个测试插件，在 `context` 中用
`ctx.system.push` 追加会话 ID，模拟[现有插件](../../skills.md#盒内-opencode-插件)
追加待办的位置。试验组还在含项目 `AGENTS.md` 路径的第一个文本块之前用
`splice` 插入入口。两个工作树间的共同文本增加 7,822 个字符，含正文和分隔符。

这个块也含工具说明和全局偏好，入口会排在它们前面，可能减少和非 workshop
会话的复用。保留测试插件，把项目规则换成没有 workshop 声明的普通文本，
请求仍包含入口。因此路径只能用来确定插入位置，不能用来判断是否应该注入。
不能依赖固定块号。若路径匹配不到，应保留原生读取。后续[隔离试验](#隔离试验)改用块内插入。

### Codex

用 `thread/start`、`turn/start` 请求本机 Responses 端点。保留 SessionStart
输出的待办路径，在临时用户配置的 `developer_instructions` 放 15 字符的标记。
试验组在受信项目的 `.codex/config.toml` 用同一字段设置入口。入口出现在路径前面，
标记消失，共同文本净增 7,806 个字符。三次新会话的 `prompt_cache_key` 各不相同。
OpenAI API 文档说明 GPT-5.6 起自动路由，隐式模式可以复用开头连续 developer
消息结束处的前缀。仅凭这些字段无法定位托管 Codex 的命中边界。

项目字段覆盖同名设置，还把入口放进 developer 消息，仓库规则仍在 user 消息中。
这会影响仓库规则优先的约定。不要直接把入口复制到项目配置。用 SessionStart
追加完整入口可以另测是否省掉一次往返，但无法把入口移到工作树路径之前。
单个处理器默认超过约 2,500 token 时可能只传预览，不能把预览当成完整入口。
`PreModelRequest` 只供诊断，不能改写请求。

## 托管 Codex 的首请求命中

2026-12-21 用 Codex 0.177.3 和 GPT-6.3 Astra 串行新开五个临时会话，只要求
回复 `OK`。前两次作对照，后三次在 `developer_instructions` 加入同一段约
2,000 token 的固定文本。五次首请求都命中 9,856 个 token。

| 首请求 | 输入 | 命中 | 未命中 |
|---|---:|---:|---:|
| 原样 1 | 12,375 | 9,856 | 2,519 |
| 原样 2 | 12,782 | 9,856 | 2,926 |
| 加指令 1 | 14,778 | 9,856 | 4,922 |
| 加指令 2 | 14,784 | 9,856 | 4,928 |
| 加指令 3 | 14,781 | 9,856 | 4,925 |

两次对照的输入相差 407，不能把组间全部差值归给新增指令。重复发送这段固定文本
没有带来额外命中，因此暂不为跨会话缓存把规则搬进 `developer_instructions`。
这组请求没有测 SessionStart 提供真实入口后能否少一次工具调用。

另查 126 个历史会话，第二次请求的命中量都等于首次输入量减 3。其中两个会话
在同一工作树相隔约 7 秒启动，可见输入直到用户任务才不同。首次分别输入 14,390
和 14,388，都只命中 9,856，第二次分别命中 14,387 和 14,385。
由此可见，路径变化解释不了这对会话的首请求表现。

用 `o200k_base` 估算并扣除基础指令之后的可见文本，125 个会话剩下 9,941 或
9,949 个 token。由此推测跨会话复用可能止于工具和基础指令附近。估算包含消息格式
开销，服务端的分词、缓存位置和会话隔离方式都未确认，不能把 9,856 当作固定上限。

## 怎样验证收益

- 固定客户端版本、模型、工具、规则版本和任务，比较原有加载与试验组。各自区分
  同工作树新会话（A、A、A）与跨工作树（A、B、C，三个不同路径）。交替运行
  多组，每组用新路径，留出缓存写入时间并记录间隔。DeepSeek 可能在第二次才识别并保存共同前缀，
  至少观察第三次。离线的 A、A、B 只用于比较文本。
- 首请求单列。再累加到模型首次收到完整入口的请求为止，包含该次请求。继续检查
  重读、规则优先级和后续会话的待办。入口可用却没收到时记为失败。入口缺失时
  应停止并询问人。非 workshop 应保留偏好、不加载入口，另计开销。
- Codex 会话日志中，用 `token_count` 的 `info.last_token_usage` 内的
  `input_tokens - cached_input_tokens` 算单次未命中量。按会话排除
  `info.total_token_usage.total_tokens` 未增长的重复通知。
- DeepSeek 直接看 `prompt_cache_miss_tokens` 和
  `prompt_cache_hit_tokens`。离线返回 5,555 输入、2,048 命中时，OpenCode
  保存的 `tokens.input` 已是 3,507，`tokens.cache.read` 为 2,048，不能再减一次。
- 比较每组累计未命中量、请求次数和完成同一任务的耗时。命中率按命中总量除以
  输入总量，避免把加长输入产生的高命中率误当收益。无法确认请求用量时单独标明。

## 参考

- [Codex hooks](https://learn.chatgpt.com/docs/hooks)、[配置示例](https://learn.chatgpt.com/docs/config-file/config-sample)、[OpenAI 提示缓存](https://developers.openai.com/api/docs/guides/prompt-caching/)
- [OpenCode 指令](https://opencode.ai/docs/instructions/)、[插件的请求 hook](https://opencode.ai/docs/build/plugins/server/#hooks)、[DeepSeek 上下文缓存](https://api-docs.deepseek.com/guides/kv_cache/)
