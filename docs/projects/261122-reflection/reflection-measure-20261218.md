# 第二轮全扫（12/18）

宿主上 11/24 00:32 之后、尚未被盒内自动反思覆盖的遗留会话，在记录保留期前手动补读一轮。
第一轮见[第一轮全扫](reflection-measure-20261123.md)。

## 范围

- 宿主上 Claude Code、Codex、OpenCode 和 Antigravity 的会话，消息时间从 11/24 00:32 到
  12/18（北京时间）；个人和工作项目都读。
- 过滤后 1,041 个 session、3,368 条人发的消息，过滤后约 7.0 MB（人的话约 0.43 MB，
  agent 回复约 6.59 MB）。个人仓库共 303 个 session，工作项目共 738 个 session
  （个人/工作标签由未跟踪的 `--project-map` 配置传入，公开脚本不硬编码本机私有路径）。
- 跳过了 Paseo 委派的子 agent session（它们的 user 消息是主 agent 的任务单）、Codex
  内部的 guardian/subagent 线程，以及 5 个 `/tmp` 测试会话。当前这一轮反思自身最后也落在
  最后一批记录里，其内容不作为证据。
- 读取模型：GPT-6 Luna（`codex/gpt-6-luna`，medium）和 DeepSeek Flash
  （`opencode/deepseek/deepseek-flash`，high），两个模型各自独立读完 16 批。

## 做法

1. 过滤（`exp/261218-reflection/filter_transcripts.py`）：只留人说的话和 agent 的回复，
   去掉工具调用、工具输出、思考、Paseo 注入的对话摘要和 Codex 自动审批消息；人的消息最多
   3,000 字符、agent 回复最多 4,000 字符。按消息时间和 cwd 归属仓库；本机私有项目名只在
   运行脚本时用未跟踪的 `--project-map` 配置传入。
2. 按时间把 session 拼成 16 批（默认每批约 24.5 万字符，脚本
   `exp/261218-reflection/make_batches.py`）。第一次用 Codex 直接读整批时，工具输出被
   截断到约 1 万 token，Luna 只读到开头；之后把每批切成约 1 万字符的分片
   （`exp/261218-reflection/split_chunks.py`），让 Luna 按分片读完；一个卡在重复思考的 Luna 批次取消后重跑。
3. 两个模型对每批分别输出：人纠正 agent 的地方、值得留下的教训、外部知识候补。
   合计报出 1,193 条纠正、390 条教训候选和 331 条外部知识候补（含跨模型重复）。
4. 主 agent 合并去重，对要保留的证据逐条对照过滤后的会话文件核对原话，并对照已有的
   `preferences.md`、workshop skill 和以前的 reflection PR（agent-policy #12/#13、
   pylon #18/#21/#22）避免重复；还要看之后直接改动 preferences/skill 的非 reflection PR
   （例如 #31 把偏好从 116 行精简到 8 行），不能只看带 reflection label 的 PR。工作项目
   专属的规则没有写进公共仓库，留给工作策略仓库第 5 步；这轮只把工作项目的通用做事方式
   和可公开核实的外部知识纳入提议。

## 结果

- 策略仓库（`agent-policy`）：本轮最终没有改动。偏好 PR #58 对照 #31 后确认重提了
  此前精简删掉的规则，已关闭；skills PR #59 的两条澄清经人确认：一条基于已不再使用的
  Claude Code 使用习惯，另两条 skill 已按人的需求改过几轮，也已关闭。以后核对历史时
  还要看直接改偏好/skill 的非 reflection PR。
- pylon：`llm-wiki/` 补 Paseo、OpenCode 和 Podman/Guix 的新观察，并新增本轮记录和过滤脚本。
- 工作项目：专属教训（数据口径、验收、生产变更、交付边界等）没有进入 pylon 的公开
  文档，只向人汇报，等 `agent-policy-work` 建立后再归档。
