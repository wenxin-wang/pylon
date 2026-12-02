# uraj-migration

## 目标

uraj 的模块一个一个迁到 pylon，迁完 uraj 退役。迁来的代码按长期维护责任登记在 pylon
的领域表上。迁完之后，人能讲出每一行负责什么、维持什么标准，并理解到相应级别要求的程度。

## 背景

uraj 从 2026-10 起由 agent 开发，一个半月 250 多个提交、约 1.8 万行，用了 C、
Guile、Guix、Python 四种语言，人已经看不懂了。原因不是缺了哪一步流程，而是产出
远快于人能读的速度，审 PR 时只看到 diff，看不到整体。

所以迁移不是整体搬家，而是按模块重新梳理：先确定它归属的领域、维护标准和级别，
登记在领域表上，能简化的顺手简化，用不上的留在 uraj 跟着退役。投入按级别分：

- 能讲：和人一起逐个重新梳理设计。
- 能管：agent 迁移，附一份影响范围说明，人只看这一份。
- 能用：agent 批量迁移，人只确认没有更高级别的领域依赖这些实现。

过渡期 pylon 和 uraj 是两个 Guix channel，部署仍然走 uraj，直到对应部分迁完。

## 待定

- **各模块对应领域的范围和级别。** 以下按现有模块列出 agent 的级别猜测，尚未确定
  它们是否分别成为领域，请改：
  - 能讲：contained-agent、restricted-network、secrets。它们是“人能不能信任
    agent”的边界。
  - 能管：paseo、guix（主机和部署）、openclaw、new-api。
  - 能用：maa、desktop、dotfiles、playbooks、coding-style、config。
  - emacs：天天用，可能是能管。
  - 级别顺着依赖传：例如 `container/seccomp.py` 被 contained-agent 用，就是能讲，
    即使 openclaw 也用它。
- **pylon 什么时候成为 Guix channel、怎么和 uraj 互相依赖。** 等第一个模块迁进来再定。

## 决定

- 11/19：pylon 接替 uraj；首要目标是人看得懂。
- 11/19：理解分三级（能用、能管、能讲），级别顺着依赖往下传；共用代码不复制。
- 11/19：主力语言 C/C++、Python；Guile 只用在 Guix 必须的地方，保持能看懂；
  新语言要人点头。
- 11/26：uraj 当作归档，除非必要不再往里加东西；contained-agent-v2 的设计在 pylon 里做。
- 11/24：迁一个模块的 PR 在本项目的 TODO 里写明它来自 uraj 的哪个 commit。pylon 的
  git 里没有 uraj 的历史，这一行和模块落在同一个提交里，追溯来源靠它。
- 11/26：第一个迁 contained-agent-v2，作为单独的项目，见 [contained-agent-v2](../261126-contained-agent-v2/README.md)。

## 文档

- [TODO](TODO.md)：进度。
