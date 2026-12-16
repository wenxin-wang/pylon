# agent-collaboration

## 目标

定下 agent 之间怎样委派任务、交接和审查，再用一次真实任务检验。交给人审阅时，主 agent
能解释最终效果、关键设计和仍未解决的问题。

## 预期结果

### 近期结果

- 结果：人和主 agent 能依据一次真实任务，判断委派、交接和审查的约定是否有助于
  交付可理解的结果，并决定哪些约定值得继续采用。
- 验收：形成委派边界、交接内容、层级和审查流程的设计；选定真实任务并按事前标准试用
  一次，记录审查发现、交接遗漏、耗时和成本，并检查主 agent 能否解释最终效果、关键设计
  和未决问题。根据证据与人决定保留或调整哪些约定。
- 范围：先定流程、再试用，最后决定是否写入 workshop skill；两角色与模型维度、最多两级
  委派及审查轮次规则见[协作设计](collaboration-design.md)和[决定](#决定)。
- 依赖：涉及共享构建缓存的部分与
  [v2 的接入讨论](../261126-contained-agent-v2/README.md#待定)对照验证。

## 背景

sketchpad 的旧 ideas 提出：agent 先审查，再把结果和设计理由交给人；通过任务
委派减少主 agent 的上下文和压缩，候选层级为主 agent 加一层被委派的 agent，最多两级。
层级太深可能让主 agent 掌握的细节不足，难以判断和解释结果。

这些想法在[迁移项目](../261130-sketchpad-migration/README.md)中逐项讨论后保留，尚未
成为 workshop 流程。本项目讨论 agent 之间的协作，人的审阅是交付环节。陪读和飞书消息
转发仍各自保留为待讨论方向；[reflection](../261122-reflection/README.md)继续处理
定期回顾工作、向人提交改进的循环。

人反馈，v1 按 agent 隔离环境时，agent 之间无法复用构建缓存，重复构建增加了审查成本。
每轮新起审阅者后，同盒内不同 session 的缓存复用问题由 v2 的
[待定项](../261126-contained-agent-v2/README.md#待定)承接，具体方式和效果尚待验证。

本项目探索协作流程，尚无独立领域；通用约定经试用和人确认后，再提交 workshop skill
的改动。

## 待定

- **第 3 步收尾：哪些约定沉淀进全局 skill，以及薄 Python 封装的去向。** 第 2 步真实任务
  实测已完成（详见[协作设计实测结果](collaboration-design.md#第-2-步试用实测结果)与
  [PR #111](https://github.com/wenxin-wang/pylon/pull/111)），待人决定：
  1. 是否将两角色（`executor` / `reviewer`）、可配置模型/别名映射、委派交接单与审阅停止
     规则写入全局 skill（提交 `agent-policy` PR），以及是合并进 `workshop` skill 还是单设
     独立全局 skill（如 `agent-collaboration`）；
  2. 试用期表现良好的薄 Python 封装（`exp/261130-agent-collaboration/delegate.py`）是提升
     为正式工具（随 skill 或 `src/python/pylon/` 维护）还是仅保留纯 skill 规范。建议：单设
     独立全局 skill 并附带精简后的封装脚本（负责配置/别名解析、跨 worktree `Cwd` 核对、
     结构化回复提取与软只读快照比对）。
- **沙箱/盒内执行者的权限模式与 CLI 审批后等待体验。** 实测暴露出两个摩擦点：
  1. `codex` 默认 `--mode auto` 启用内层沙箱并禁用 `AF_INET` socket，导致网络单元测试卡在
     `CodexBash` 权限弹窗；人认为沙箱/盒内执行者可使用 `full-access`，但对少数高危操作的
     定点确认机制留待后续单独讨论。需确认封装默认值是否保持保守 `auto`（由本机
     `models.toml` 覆盖）或对非宿主沙箱 `codex` 默认设为 `full-access`。
  2. `paseo run` CLI 遇到 `permission` 状态时会立即退出且不具备 MCP `notifyOnFinish` 回调，
     人批准后不会自动唤醒主 agent。靠盒内 `full-access` 可基本规避，是否还需为等待体验补
     机制待人定夺。

## 决定

- 12/16（第 2 步确认）：确认[近期结果](#近期结果)与 4 项事前试用判据；确认 Claude 系列
  （`claude-opus-5-5`、`claude-sonnet-5-5`）默认 `effort` 为 `high`；确认第 2 步采用
  方案 B（skill + 薄 Python 封装），以 `contained-agent-v2` 中 `#105 Round 5` 留下的
  `publish.py` 2 条非阻塞修复作为真实试用任务。
- 12/16（第 1 步设计）：采用 `paseo` CLI 编排与正交的两角色（执行者 `executor` / 审阅者
  `reviewer`）× 可配置别名/模型/harness 映射设计，详见[协作设计](collaboration-design.md)。
- 11/30：开本项目承接审查与任务委派，先讨论流程、再试用，之后决定是否写进 workshop
  skill；每轮审查都新起一个审阅者（包括之后再次触发的审查），每轮具体目标由审阅者根据
  当前改动自行决定；每次触发最多两轮，任一轮无意见或提出需人确认即立即停止，满两轮后
  停下来等人看。

## 文档

- [协作设计](collaboration-design.md)：角色、别名与可配置模型映射、委派交接单、Paseo CLI 接口与第 2 步实测结果。
- [项目工作区](../../../exp/261130-agent-collaboration/)：第 2 步方案 B 的试用 skill（`SKILL.md`）、薄 Python 封装（`delegate.py`）及单元测试（`test_delegate.py`）。
- [TODO](TODO.md)：进度。
