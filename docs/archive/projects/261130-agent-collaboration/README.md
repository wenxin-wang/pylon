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
  [v2 的接入讨论](../../../projects/261126-contained-agent-v2/README.md#待定)对照验证。

## 背景

sketchpad 的旧 ideas 提出：agent 先审查，再把结果和设计理由交给人；通过任务
委派减少主 agent 的上下文和压缩，候选层级为主 agent 加一层被委派的 agent，最多两级。
层级太深可能让主 agent 掌握的细节不足，难以判断和解释结果。

这些想法在[迁移项目](../../../projects/261130-sketchpad-migration/README.md)中逐项讨论后保留，尚未
成为 workshop 流程。本项目讨论 agent 之间的协作，人的审阅是交付环节。陪读和飞书消息
转发仍各自保留为待讨论方向；[reflection](../../../projects/261122-reflection/README.md)继续处理
定期回顾工作、向人提交改进的循环。

人反馈，v1 按 agent 隔离环境时，agent 之间无法复用构建缓存，重复构建增加了审查成本。
每轮新起审阅者后，同盒内不同 session 的缓存复用问题由 v2 的
[待定项](../../../projects/261126-contained-agent-v2/README.md#待定)承接，具体方式和效果尚待验证。

本项目探索协作流程，尚无独立领域；通用约定经试用和人确认后，再提交 workshop skill
的改动。

## 待定

无（近期结果已达成，约定已沉淀为 `agent-policy` 全局 skill `agent-collaboration`；少数高危命令的定点确认机制留待后续另议，同盒构建缓存复用由 v2 承接）。

## 决定

- 12/16（第 3 步收尾与 MCP 复核）：确认将两角色（`executor` / `reviewer`）、可配置
  `[aliases]` / `[defaults]` / 模型映射、委派交接单与两轮审阅停止规则沉淀为
  `agent-policy` 中的独立全局 skill `agent-collaboration`（附 `scripts/delegate.py`，
  非宿主沙箱 `codex` 默认 `write_mode = "full-access"`）；经 Paseo v0.21.3 端到端 MCP
  实测确认后台 worktree/子 agent、非阻塞 `notifyOnFinish` 回调、低上下文开销与 unix
  socket 内部回环端点（`loopback-agent-endpoint.ts`）均满足需求后，确定全局 skill 升级为
  **Paseo MCP 优先 + `delegate.py` 辅助解析/只读快照及 CLI 兜底**，并归档关闭本项目。
- 12/16（第 2 步确认）：确认[近期结果](#近期结果)与 4 项事前试用判据；确认 Claude 系列
  （`claude-opus-5-5`、`claude-sonnet-5-5`）默认 `effort` 为 `high`；确认第 2 步采用
  方案 B（skill + 薄 Python 封装），以 `contained-agent-v2` 中 `#105 Round 5` 留下的
  `publish.py` 2 条非阻塞修复作为真实试用任务。
- 12/16（第 1 步设计）：采用 `paseo` 编排与正交的两角色（执行者 `executor` / 审阅者
  `reviewer`）× 可配置别名/模型/harness 映射设计，详见[协作设计](collaboration-design.md)。
- 11/30：开本项目承接审查与任务委派，先讨论流程、再试用，之后决定是否写进 workshop
  skill；每轮审查都新起一个审阅者（包括之后再次触发的审查），每轮具体目标由审阅者根据
  当前改动自行决定；每次触发最多两轮，任一轮无意见或提出需人确认即立即停止，满两轮后
  停下来等人看。

## 文档

- [协作设计](collaboration-design.md)：角色、别名与可配置模型映射、委派交接单、Paseo 编排与第 2 步实测结果。
- [归档工作区](../../../../exp/archive/261130-agent-collaboration/)：第 2 步方案 B 的试用 skill（`SKILL.md`）、薄 Python 封装（`delegate.py`）及单元测试（`test_delegate.py`）。
- [TODO](TODO.md)：完成状态与验收证据。
