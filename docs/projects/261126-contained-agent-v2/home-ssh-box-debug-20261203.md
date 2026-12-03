# HOME 与 SSH 接入排错

12/03，人在普通主机终端运行 #63 的两个后端，暴露了 SSH 工具选择和清理错误。
以下已核对共享工作区中保留的完整日志；原来的
[namespace 实测记录](home-ssh-box-measure-20261203.md)保留不改。
最新重跑入口在[边界设计](box-boundary-design.md#在主机终端重跑原型)，不再要求人重跑
agent 已完成的 `bwrap` 局部实验。

## 故障与修正

| 观察 | 原因与修正 |
|---|---|
| `bwrap` 通过前 5 项后，盒内启动 SSH 报 `FileNotFoundError`；版本输出也夹着 `dirname: command not found` | `which ssh` 选中了宿主的个人包装脚本，该脚本依赖宿主解释器和工具。改为从 `ssh-keygen` 所属包选择整套 OpenSSH Linux 二进制，支持 `--openssh PACKAGE`，不调用个人 SSH 包装脚本 |
| 主机 Podman 跑完 21 项后，Python 清理 `rootfs-a-1/var/tmp` 报权限错误 | 清理只覆盖了 storage，漏掉由 Podman 创建文件的 rootfs；并且 `podman unshare rm` 实际退出 127，因为最小 PATH 中没有 `rm`。改用预先解析的绝对 `rm` 路径，在同一 Podman 用户映射中清理整个私有实验目录 |
| 终端报清理失败，`report.json` 却显示 `passed` | 原脚本在清理前写通过结果，`TemporaryDirectory` 的最终删除发生在异常处理之外。现在显式管理临时目录，把清理纳入报告和退出码；保留完整错误、实验检查状态和遗留路径 |

主机 Podman 日志在 `out/home-ssh-box-podman-host/`：21 项检查的 `passed` 均为 true，
自己的容器移除命令退出 0，随后 `unshare rm` 退出 127。说明原型的 HOME、SSH、信任
更新与 socket 重建已经在真实 rootless Podman 中跑过；原来的 `passed` 不能代表清理成功。
`bwrap` 失败日志在 `out/home-ssh-box-namespace-repeat/`。两处原日志都保留。

## 修正后的验证

运行：

```sh
python3 exp/home-ssh-box_20261203/selftest.py \
  --output out/home-ssh-box-regression-fixed
```

两个回归检查通过：

- 故意把解释器不存在的 `ssh` 包装脚本放在 PATH 最前，仍能选择 OpenSSH 包，全部
  21 项 namespace 实验通过；自动清理也通过。
- 注入最终目录删除的 `PermissionError`，即使实验本身成功，终端仍正常输出 JSON 并
  返回 1；报告保留 `checks_status: passed` 和 `cleanup.status: failed`，完整 traceback
  留在 `cleanup-failure.log`。回归检查随后移除了自己的空测试目录。

本次 agent 会话仍不能运行 rootless Podman，因此**修正后的映射内清理尚待主机重跑**。
新增 `--cleanup-previous` 可在重跑前清理人明确指定的旧原型目录，避免用 sudo 修权限。
它只接受临时目录下、当前用户所有、权限私有且含 `rootfs-*` 的 `pylon-box-*` 目录，
不主动搜索其他目录。没有修改主机配置或服务。

## 参考

[Podman unshare 官方手册](https://docs.podman.io/en/latest/markdown/podman-unshare.1.html)
说明该命令在含 subordinate ID 的用户映射内运行，适用于清理容器相关数据；退出 127
表示找不到待执行程序。
