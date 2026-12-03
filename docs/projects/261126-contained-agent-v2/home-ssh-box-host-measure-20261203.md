# HOME 与 SSH 的最终主机实测

12/03，人从普通 Guix 主机终端运行 #63 的 `222cfc9`，rootless Podman 的 **21 项检查与
最终清理全部通过**。agent 随后读取共享工作区的完整报告、命令退出码和残留清单核对。

## 结果

环境为 Podman 6.1.4、OpenSSH 10.5p1。输出保留在
`out/home-ssh-box-podman-retry2/`，不入 git。

| 证据 | 核对结果 |
|---|---|
| `report.json` | `status`、`checks_status`、`cleanup.status` 均为 `passed`，21 项检查全部为 true |
| HOME 与身份 | 两盒独立 HOME，普通 UID/GID 与原有 HOME 路径正确；列出的宿主私钥、标记和另一盒源路径不可见 |
| SSH | 每盒专用 socket 完成真实公钥认证；对照盒无法使用另一身份；错误主机信任被拒，原子恢复信任后登录成功 |
| 增量与重建 | 宿主 A 换 B 后新 A 认证失败，B 和自加 X 成功；新 rootfs 保留配置与 SQLite 数据，清空临时目录；ssh-agent 重建后已有盒子看到新 socket，X 重加后恢复 |
| 两次旧目录恢复 | `recovered_previous` 列出两个明确指定的旧实验目录，恢复过程成功 |
| `commands.jsonl` | 三个实验目录各自的容器移除和映射内删除，共 6 条清理命令均退出 0 |
| `cleanup-residuals.jsonl` | 三个目录均记录到调用人 UID/GID 所有的 `storage`、`runroot` 及存储锁文件；最终由外层清理成功 |
| 失败日志 | 本次没有 `failure.log` 或 `cleanup-failure.log` |

这次直接观察到的锁文件与此前源码推导一致：映射内删除返回成功后，Podman 关闭存储时
仍重建自己的控制目录。等待 Podman 退出后再删这些普通用户文件，完成本轮清理。

## 边界与下一步

这份结果证明最小 HOME/SSH 原型在主机 rootless Podman 中可运行、可重建和可清理。
脚本只使用生成的测试 key 和临时回环 sshd，没有修改主机配置或服务。
网络仍是测试用共享回环，不是 v2 的出站限制；合成配置与数据库也不是实际 Codex 验收。

下一项交付是接入真实 Codex 新 session，验证配置、项目信任和 hooks 跨重建保留。
加密 key 解锁、正式配置与凭据初始化、嵌套 Podman、网络、Guix daemon 和 Paseo
接入仍按项目 TODO 推进。

## 参考

- [主机重跑入口与初始化清单](box-boundary-design.md#在主机终端重跑原型)。
- [初次 namespace 实测](home-ssh-box-measure-20261203.md)。
- [SSH 包装脚本与清理权限排错](home-ssh-box-debug-20261203.md)。
- [Podman 退出阶段排错](podman-shutdown-debug-20261203.md)。以上旧记录保留不改。
