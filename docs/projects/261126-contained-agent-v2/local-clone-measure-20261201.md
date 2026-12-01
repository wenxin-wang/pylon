# 本地 clone 与 linked worktree 实测（2026-12-01）

## 范围

在 `/tmp` 的专用临时仓库测试当前 Linux Git 2.55.0，核对本地 clone 能否简化外置 Git
数据的处理。没有对人的仓库执行 Git，没有创建盒子或改主机服务，也没有比较性能。

## 结果

| 检查 | 结果 |
|---|---|
| 默认本地 clone | 源和副本的一个 Git 对象文件 inode 相同，使用硬链接 |
| 硬链接的独立性 | 对象最初只读；拥有者 chmod 后在副本原位改写，源对象内容也变化。只读模式不能代替隔离 |
| 从 linked worktree clone | 使用 `--no-hardlinks --dissociate` 成功；目标 `.git` 是目录，没有 `commondir` 或 alternates 文件，对象 inode 与源不同 |
| 未 push 提交 | 目标 HEAD 与源当前提交一致；测试仓库没有任何远端，因此这个提交未 push |
| 未提交与未跟踪文件 | 均未带入；目标工作文件是已提交版本 |
| 移除来源后使用 | 删除测试源仓库和 linked worktree 后，目标 `git fsck --full` 通过 |

测试中只修改了专用对象文件，并先恢复内容才移除来源。完整命令输出和第一次遇只读文件
权限错误的输出保留在本次会话的临时实验目录。

核心命令示意：

```sh
git clone --no-hardlinks --dissociate /path/to/linked-worktree /path/to/destination
```

与[前一项复制实测](repository-source-measure-20261201.md)相比，Git 自己能解析 linked
worktree 的外置 Git 数据并建立新的仓库，但语义是导入已提交历史，不能完整复制工作现场。
这仍不代表来源的 submodule、alternates、私有凭据或真实盒子挂载已经验收。

## 源码核对

Git 的 [clone 文档][git-clone]说明默认本地优化使用对象硬链接，`--no-hardlinks` 改成复制。
核对 v2.55.0 的 [clone.c][clone-source] 与 [copy.c][copy-source]：复制回退调用读写循环，
没有原生 reflink 路径或 `--reflink` 选项。这个结论限定于所查版本和 Linux 路径。

若采用本地 clone，仍须让受限执行环境只读访问来源所需的 Git 数据，并在需要向平台推送时
配置正确的 forge 远端。此次未实现这些接入步骤，也没有改变已定的本地来源复制方案。

[git-clone]: https://git-scm.com/docs/git-clone
[clone-source]: https://github.com/git/git/blob/v2.55.0/builtin/clone.c
[copy-source]: https://github.com/git/git/blob/v2.55.0/copy.c
