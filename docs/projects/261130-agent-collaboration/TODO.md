# agent-collaboration 进度

状态：等人：[决定第 3 步收尾——沉淀范围、封装脚本去向与沙箱默认写模式](README.md#待定)。

当前结果：[近期结果](README.md#近期结果)（12/16 已确认）。

当前：第 2 步已完成，待人审阅试用结果并拍板第 3 步收尾。

1. **已完成（#110）：定流程。** 形成[协作设计](collaboration-design.md)，明确执行者
   （`executor`）与审阅者（`reviewer`）两角色、`$XDG_CONFIG_HOME/agent-collaboration/models.toml`
   的 `[aliases]` 与按主机可配置模型映射（`gpt-6.3-astra`/`gpt-6.2-sol` 默认 `xhigh`，
   `gemini-4-neon`/`claude-opus-5-5`/`claude-sonnet-5-5` 默认 `high`）、委派交接单、
   最多两级委派与 `paseo` CLI 接口。
2. **已完成：第 2 步真实任务试用（方案 B）。**
   - 在项目工作区 [exp/261130-agent-collaboration/](../../../exp/261130-agent-collaboration/)
     落地试用 skill（`SKILL.md`）、薄 Python 封装（`delegate.py`）与 9 项单元测试。
   - 以 `contained-agent-v2` 中 `#105 Round 5` 留下的 `publish.py` 2 条非阻塞修复为真实任务，
     走通「主 agent 写交接单 → `executor` 独立 worktree 实现 → 跨 worktree `reviewer R1`
     独立审阅（核对 `--workspace`、`Cwd` 与软只读前后快照）→ 主 agent 独立跑全量测试并开
     [PR #111](https://github.com/wenxin-wang/pylon/pull/111)」。
   - 4 项事前判据全部达成，同时暴露出 Codex `auto` 内层沙箱阻断 `AF_INET` 单测、`paseo run`
     遇 `permission` 提前退出无自动唤醒、以及无 mode provider（如 `pi`）须省略 `--mode` 等真实
     摩擦点；详细数据见[协作设计实测结果](collaboration-design.md#第-2-步试用实测结果)。
3. 收尾：与人按[待定项](README.md#待定)决定沉淀进全局 skill 的范围及 `delegate.py` 去向；
   完成后清理或归档项目工作区并关闭项目。
