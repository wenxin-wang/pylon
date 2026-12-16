# agent-collaboration 进度

状态：已完成并归档（2026-12-16）。

当前结果：[近期结果](README.md#近期结果)已达成；沉淀为 `agent-policy` 全局 skill `agent-collaboration`，项目工作区同步归档至 [exp/archive/261130-agent-collaboration/](../../../../exp/archive/261130-agent-collaboration/)。

1. **已完成（#110）：定流程。** 形成[协作设计](collaboration-design.md)，明确执行者
   （`executor`）与审阅者（`reviewer`）两角色、`$XDG_CONFIG_HOME/agent-collaboration/models.toml`
   的 `[aliases]` 与按主机可配置模型映射（`gpt-6.3-astra`/`gpt-6.2-sol` 默认 `xhigh`，
   `gemini-4-neon`/`claude-opus-5-5`/`claude-sonnet-5-5` 默认 `high`）、委派交接单、
   最多两级委派与 Paseo 编排接口。
2. **已完成（#111、#112）：第 2 步真实任务试用（方案 B）。**
   - 在归档工作区 [exp/archive/261130-agent-collaboration/](../../../../exp/archive/261130-agent-collaboration/)
     完成试用 skill（`SKILL.md`）、薄 Python 封装（`delegate.py`）与单元测试。
   - 以 `contained-agent-v2` 中 `#105 Round 5` 留下的 `publish.py` 2 条非阻塞修复为真实任务，
     走通「主 agent 写交接单 → `executor` 独立 worktree 实现 → 跨 worktree `reviewer R1`
     独立审阅（核对 `--workspace`、`Cwd` 与软只读前后快照）→ 主 agent 独立跑全量测试并交付
     [PR #111](https://github.com/wenxin-wang/pylon/pull/111)」。
   - 4 项事前判据全部达成，详细数据见[协作设计实测结果](collaboration-design.md#第-2-步试用实测结果)。
3. **已完成（2026-12-16）：收尾沉淀、MCP 复核与归档。**
   - 将协作约定与支持每机 `[defaults]` 回退列表的 `delegate.py` 沉淀为 `agent-policy` 中的
     独立全局 skill `agent-collaboration`（并在宿主通过 `bin/pylon skills update` 安装生效）。
   - 在 Paseo v0.21.3 上完成 MCP 方案端到端实测：`create_workspace(background=true)` 隐藏
     临时 worktree 不污染侧边栏、`create_agent(background=true, notifyOnFinish=true)` 与
     `send_agent_prompt` 实现非阻塞异步完成回调、全量 44 工具下 Codex 首轮总输入 16,102
     tokens（98.3% 缓存命中，占 258k 窗口约 6.2%；全量 schema 约 7k tokens / 2.7%），并确认
     v0.21.3 `loopback-agent-endpoint.ts` 已为 unix-socket daemon 自动提供盒内内部回环
     `/mcp/agents` 与每 agent 256-bit Bearer token；同步提交全局 skill 升级为 MCP 优先
     （`delegate.py` 负责 `resolve`、`snapshot` 与 CLI 兜底），同步更新 Paseo 外部知识记录与
     [v2 盒子设计](../../../projects/261126-contained-agent-v2/box-design.md#agent-的状态和工具)，
     并将本项目与工作区归档关闭。
