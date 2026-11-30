# 第 1 步交接：来源与审阅方法

先读 [TODO](TODO.md)、[项目入口](README.md)和[内容盘点](content-review-20261130.md)。
进度只记在 TODO，后续人的决定记入项目入口；盘点记录保留首次建议。

## 定位来源

来源仓库是 `wenxin-wang/sketchpad`。本次独立 clone 在 session worktree 的
`tmp/sketchpad`，不进 git，当前检出 `khalis-deprecated`。若它已随 worktree 清理，
重新 clone 并 checkout 这个分支。原有本地 clone 未修改。

旧主线和四个 PR 的提交 SHA 见盘点的来源表。PR 的分支仍在，可用
`gh pr view <编号> --repo wenxin-wang/sketchpad` 看说明和讨论，用
`git show <来源提交>:<文件路径>` 读原稿。

新 `main` 与旧主线无共同祖先，不能把旧 PR 改回以新 `main` 为目标。
阅读 PR 的改动时，使用 `khalis-deprecated...<PR 分支>`；#4 则用其原 base
`outbox-v2-workspace-box...design-lab-structure`。

## 继续审阅

每次给人一项：原稿解决什么问题、哪些已有归宿、还缺哪些、建议怎么保存。
外部调研迁入时核对原文，项目需求补到已有项目；旧稿的建议不能直接写成“决定”。
人的笔记和本地未跟踪文件继续只读，迁移通过 pylon 的分支和 PR 做。
