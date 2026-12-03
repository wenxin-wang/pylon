# Podman 退出阶段的临时目录清理

12/03，人在主机重跑 #63，保留日志在 `out/home-ssh-box-podman-retry/`。
本次 0 项检查表示停在前置的旧目录恢复阶段；此前主机上 21 项通过的结论没有改变。

## 观察与原因

日志中移除旧容器、`podman unshare` 内的绝对路径 `rm -rf` 均返回 0，但调用者仍看到
目录存在。当前这轮自己的临时目录也出现同样行为，因此整体与清理状态都为失败。

核对 Podman 6.1.4 源码：`Unshare` 等待子命令返回，Podman 主程序随后关闭 engine；
存储的 `Shutdown` 还会取得 graph/layer 锁，锁文件父目录不存在时会重建目录。这条源码
路径解释了删除成功但命令结束后目录再出现的现象。agent 看不到主机的 `/tmp`，本次没有
直接核验主机残留目录的内容，不能把具体残留文件名当作实测结论。

上一版在 `unshare rm` 返回后立即要求目录不存在，提前拦住了外层的最终清理。
修正为先在映射内删除 rootfs 等文件，等待 Podman 完整退出，记录残留目录的路径、
UID/GID 与权限，再用外层普通用户移除最后的控制文件。权限错误仍报失败，不忽略。
旧目录恢复也允许只有 `storage`/`runroot` 的私有实验目录，避免因 rootfs 已删除而拒绝
继续恢复；可重复 `--cleanup-previous` 清理人明确指定的多个旧目录。

## 验证与限制

`selftest.py --output out/home-ssh-box-recovery-fixed` 的 3 项回归通过，包含 PATH 包装
脚本、最终清理失败报告，以及模拟 engine 的真实外部进程：执行实际删除命令后，再创建
存储锁文件。新版能够恢复这个只剩存储的目录，保留残留清单，最终确认目录不存在。
其中完整的 namespace 原型仍通过 21 项检查。

这是本地回归与源码核对；主机上的修正后清理仍需要重跑确认。原失败日志保留，既有
两份实测与排错记录不改。最新运行方式在[主机入口](box-boundary-design.md#在主机终端重跑原型)。

## 参考

- [Podman 6.1.4 的 Unshare](https://github.com/containers/podman/blob/v6.1.4/pkg/domain/infra/abi/system.go)：等待子命令。
- [Podman 的退出清理](https://github.com/containers/podman/blob/v6.1.4/cmd/podman/root.go)：命令返回后关闭 engine。
- [存储 Shutdown](https://github.com/containers/podman/blob/v6.1.4/vendor/go.podman.io/storage/store.go)及
  [锁目录重建](https://github.com/containers/podman/blob/v6.1.4/vendor/go.podman.io/storage/pkg/lockfile/lockfile.go)。
