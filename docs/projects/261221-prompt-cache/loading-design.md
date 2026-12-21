# 偏好和 workshop 入口的加载顺序

建议先验证 OpenCode 项目插件，只移动 `workshop` 入口。它原本就把全局偏好放在
项目路径之前。Codex 的 SessionStart 无法把偏好移到路径之前，暂时保留原生加载。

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
不能依赖固定块号。若路径匹配不到，应保留原生读取。正式方案还要检查其他插件、
压缩后重建和规则更新，避免把旧版入口继续传给模型。

### Codex

用 `thread/start`、`turn/start` 请求本机 Responses 端点。保留 SessionStart
输出的待办路径，在临时用户配置的 `developer_instructions` 放 15 字符的标记。
试验组在受信项目的 `.codex/config.toml` 用同一字段设置入口。入口出现在路径前面，
标记消失，共同文本净增 7,806 个字符。三次新会话的 `prompt_cache_key` 各不相同。
OpenAI API 文档说明 GPT-5.6 起自动路由，隐式模式可以复用开头连续 developer
消息结束处的前缀。仅凭这些字段无法定位托管 Codex 的命中边界。

项目字段覆盖同名设置，还把入口放进 developer 消息，仓库规则仍在 user 消息中。
这会影响仓库规则优先的约定。不要直接把入口复制到项目配置。用 SessionStart
追加完整入口可以另测是否省掉一次往返，但不解决跨工作树的前缀问题。
单个处理器默认超过约 2,500 token 时可能只传预览，不能把预览当成完整入口。
`PreModelRequest` 只供诊断，不能改写请求。

## 怎样验证收益

- 固定客户端版本、模型、工具、规则版本和任务，比较原有加载与试验组。各自区分
  同工作树新会话（A、A、A）与跨工作树（A、B、C，三个不同路径）。交替运行
  多组，留出缓存写入时间并记录间隔。DeepSeek 可能在第二次才识别并保存共同前缀，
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
- [OpenCode 指令](https://opencode.ai/docs/instructions/)、[插件](https://opencode.ai/docs/plugins/)、[DeepSeek 上下文缓存](https://api-docs.deepseek.com/guides/kv_cache/)
