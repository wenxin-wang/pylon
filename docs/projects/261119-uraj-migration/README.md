# uraj-migration

## 目标

按实际维护责任梳理 uraj 的迁移边界，让人能理解每一部分负责什么、维持什么标准。
迁入 pylon 的代码按长期维护责任登记在领域表上，达到相应级别的理解要求；
其余模块的去向和 uraj 的最终退役条件继续讨论，不预设整仓定义都搬进 pylon。

## 预期结果

### 近期

迁移工作先取得两个具体能力：[contained-agent-v2](../261126-contained-agent-v2/README.md)
提供日常盒子；[profile 环境组合](../../archive/projects/261203-guix-profile-composition/README.md)
先用一个新用户的裸运行 Codex/Paseo 环境，验证软件与宿主配置分开更新的组织方式。
各自的验收标准与证据留在对应项目，本项目维护迁移边界，不重复维护它们的进度。

## 背景

uraj 从 2026-10 起由 agent 开发，一个半月 250 多个提交、约 1.8 万行，用了 C、
Guile、Guix、Python 四种语言，人已经看不懂了。原因不是缺了哪一步流程，而是产出
远快于人能读的速度，审 PR 时只看到 diff，看不到整体。

所以迁移不是整体搬家，而是按模块重新梳理：先确定它归属的领域、维护标准和级别，
登记在领域表上，能简化的顺手简化，用不上的留在 uraj 跟着退役。投入按级别分：

- 能讲：和人一起逐个重新梳理设计。
- 能管：agent 迁移，附一份影响范围说明，人只看这一份。
- 能用：agent 批量迁移，人只确认没有更高级别的领域依赖这些实现。

过渡期现有宿主配置仍由 uraj 维护；新增环境按更新范围用独立 Home 或独立 profile 部署。
宿主通过运行时路径接入服务的方案在环境组合项目验证，不要求宿主配置 import pylon，
也不以 pylon 先成为正式 Guix channel 为前提。
首例需要的 Codex、Paseo 包定义和构建 helper 从 uraj 的 LLM 模块迁入 pylon 维护，
由 [guix-packages](../../guix-packages.md) 领域按 operate 级别维护。该领域负责包的
获取、构建、更新与重建旧版本；来源与验收仍记在环境组合项目的 TODO，其他包与
服务按实际使用另定迁移范围。

## 待定

- **各模块的去向、领域范围和级别。** pylon 是否进一步聚焦 agent 环境、其余定义
  由哪里维护，仍需明确；通用程度本身不足以决定迁入。以下保留按原有模块提出的级别
  猜测，只供实际选中模块时讨论，不是迁入清单，也未确定它们是否分别成为领域：
  - 能讲：contained-agent、restricted-network、secrets。它们是“人能不能信任
    agent”的边界。
  - 能管：paseo、guix（主机和部署）、openclaw、new-api。
  - 能用：maa、desktop、dotfiles、playbooks、coding-style、config。
  - 级别顺着依赖传：例如 `container/seccomp.py` 被 contained-agent 用，就是能讲，
    即使 openclaw 也用它。
  [emacs](../../emacs.md) 已由人确定为能讲领域，先解决键位和中文输入、分词；
  现有 uraj 配置的具体迁入范围仍待确定。
- **pylon 是否需要成为 Guix channel。** 可以先用固定提交和本地模块安装 profile，
  宿主仅调用启动路径；正式 channel 可方便分发，但需要维护接口和版本。先从首例
  验证实际需要，不预设仓库之间的配置依赖。

## 决定

- 12/03：迁移先明确实际边界，不以 uraj 全部定义迁入 pylon 为前提；首要目标仍是人看得懂。
- 11/19：理解分三级（能用、能管、能讲），级别顺着依赖往下传；共用代码不复制。
- 11/19：主力语言 C/C++、Python；Guile 只用在 Guix 必须的地方，保持能看懂；
  新语言要人点头。
- 11/26：uraj 当作归档，除非必要不再往里加东西；contained-agent-v2 的设计在 pylon 里做。
- 11/24：迁一个模块的 PR 在本项目的 TODO 里写明它来自 uraj 的哪个 commit。pylon 的
  git 里没有 uraj 的历史，这一行和模块落在同一个提交里，追溯来源靠它。
- 11/26：第一个迁 contained-agent-v2，作为单独的项目，见 [contained-agent-v2](../261126-contained-agent-v2/README.md)。
- 12/03：可复用的 profile 环境组合另开[项目](../../archive/projects/261203-guix-profile-composition/README.md)，
  先跑新用户的 Codex/Paseo 首例，不等待 v2 或其余模块迁完。
- 12/04：从 profile 首例开始在 pylon 维护 Guix 包定义，不继续 import uraj 的 LLM
  包模块；首批维护 Codex、Paseo 及必要 helper，归属
  [guix-packages](../../guix-packages.md)（operate）。

## 文档

- [TODO](TODO.md)：进度。
