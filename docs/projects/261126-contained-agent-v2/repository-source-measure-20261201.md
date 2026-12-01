# 仓库来源分流与复制实测（2026-12-01）

## 范围

验证“Git 远端 URL 就 clone，本地目录就优先 reflink”的底层行为，以及一次性 Python
原型的目录发布和失败清理。正式的 `box-manager` 尚未实现，这不是 v2 盒子的端到端验收。

在当前会话用 GNU coreutils 9.1 测试：工作区底层是 btrfs，`/tmp` 是 tmpfs。源目录均是
临时生成的测试仓库，含一个未推送提交、未提交改动、未跟踪和被忽略的文件、可执行文件、
符号链接及 1 MiB 内容文件。没有读写人的业务仓库，也没有起停盒子或主机服务。

## 结果

9 项检查全部通过；预期失败的命令保留了完整 stdout、stderr 和退出码。

| 检查 | 实际结果 |
|---|---|
| 来源分流 | 原型把 HTTPS、SSH URL 和 scp 式远端分到 clone，绝对本地路径分到复制；6 种歧义或未支持的输入被拒绝。未联网验证 SSH 凭据 |
| btrfs reflink | `cp --reflink=always` 成功；源和目标 inode 不同，改目标内容后源内容不变 |
| 普通仓库复制 | `cp -a --reflink=auto` 保留 Git 数据、脏文件、未跟踪和被忽略的文件、执行位及符号链接；修改目标工作文件和 `.git/config` 后源目录逐文件校验仍一致 |
| tmpfs 回退 | `--reflink=always` 返回 1，错误为 `Operation not supported`；同一来源使用 `--reflink=auto` 复制成功，改副本不影响源 |
| 已有目标 | 原型拒绝覆盖，已有文件不变 |
| 发布时目标被创建 | 原型用 `renameat2(RENAME_NOREPLACE)` 返回 EEXIST，连新建的空目标目录也不替换；临时副本清理完成 |
| 复制中失败 | 源仓库中一个文件设为不可读；真实 `cp` 返回 1，报 `Permission denied`。原型删除半成品，不发布目标目录 |
| linked worktree | 原样复制后 `.git` 文件仍指向源仓库的外置元数据。原型识别并拒绝把它当成独立仓库；没有实现转换 |
| 公开 URL clone | 在当前会话通过 HTTPS clone 公开的 pylon 成功，取得提交 `3ae2e6eb7c50a1649374e7041d03ceed205c1a8c`；该步骤未使用 Git 凭据 helper |

“通过”指上述观察符合预期，不代表正式代码已经支持这些场景。复制测试没有测耗时或
空间占用，不能用于推断大仓库性能。工作区的临时源与副本已清理。

## 可复现的关键行为

以下只在专用临时目录运行。`<btrfs-temp>` 与 `<tmpfs-temp>` 分别替换为这两种文件系统上
的临时目录；普通测试仓库的目录名为 `source`，文件名为 `payload.bin`。

```sh
# 在 btrfs 上验证真正的 reflink，不能只用 auto 成功来判断是否走了 reflink。
cp --reflink=always -- <btrfs-temp>/source/payload.bin <btrfs-temp>/cow.bin

# 先在 tmpfs 生成一个普通文件，再对同一个文件分别执行这两条。
cp --reflink=always -- <tmpfs-temp>/payload.bin <tmpfs-temp>/strict.bin
cp --reflink=auto -- <tmpfs-temp>/payload.bin <tmpfs-temp>/fallback.bin

# 复制普通仓库，包括 .git 和未提交文件；之后比较内容、模式和符号链接。
cp -a --reflink=auto -- <btrfs-temp>/source <btrfs-temp>/copy
```

linked worktree 的复现：在专用测试仓库用 `git worktree add` 建一个 worktree，复制该
目录，直接读取副本的 `.git` 文件即可看到它仍引用源仓库。探针不在副本上执行 Git 来
掩盖或修复这个引用。

## 对实现的影响

- reflink 和普通复制的选择交给 `cp --reflink=auto`，复制层不必自己探测文件系统再重试。
- 源目录先复制到本盒数据目录下的临时位置，完整成功后才发布；目标不得覆盖。原型已验证
  这个流程，正式实现还要与盒子的挂载和权限边界结合。
- 本地目录不能仅看“有 `.git`”就认为可直接复制；linked worktree 的外置 Git 数据需要
  转换或明确拒绝。submodule、alternates 等其他外置数据未测，支持范围仍需定。

仍未验收：真实盒子内 clone、主机复制后挂进运行中盒子、私有仓库和 SSH 凭据、Paseo
登记、目录遍历和符号链接竞态，以及源目录同时被写入时的复制一致性。这次不承诺整目录
是一致快照。
