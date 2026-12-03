# HOME 与 SSH 挂载实测

12/03，用最小 rootfs 接入每盒持久 HOME、专用 ssh-agent 和信任目录。
本次取得的是 **bubblewrap 独立 namespace 下的 21 项通过结果**；既定 rootless Podman
后端在启动检查阶段失败，没有创建 Podman 盒子。

## 实测范围

代码是 [`run.py`](../../../exp/home-ssh-box_20261203/run.py) 与
[`inside.py`](../../../exp/home-ssh-box_20261203/inside.py)，增量更新直接复用
[#62](https://github.com/wenxin-wang/pylon/pull/62) 的
[`sync_keys.py`](../../../exp/ssh-agent_20261203/sync_keys.py)。

环境：OpenSSH 10.5p1、bubblewrap 0.13.0、Podman 6.1.4。当前会话处于只映射 UID 1000、
GID 998 的 user namespace，无 `/etc/subuid`、`/etc/subgid`，也看不到 cgroup controllers。
Podman `info --format=json` 实际退出 1，错误为 `Error determining cgroups mode`。
这是本次直接观察到的启动阻塞；尚未进入 subordinate ID 或容器启动阶段。

namespace 实测用两个长期运行的 worker，分别提供独立 mount/PID namespace、HOME 和
ssh-agent 目录挂载。两者共享测试回环网络，只连本次以普通用户启动的临时 sshd。
不读取真实私钥、宿主 `~/.ssh` 或 coding agent 认证，不连接实际管理目标。
测试 sshd 只接受生成的临时 key，禁用转发和用户 rc，强制返回固定内容。

## 通过结果

| 检查 | 结果 |
|---|---|
| 用户与路径 | worker 使用当前普通 UID/GID，HOME 沿用用户原有绝对路径；mount/PID namespace 与外层不同 |
| 测试路径隔离 | 宿主测试标记、宿主测试 key、其他盒的源目录和 socket 路径不可见；两盒同一 HOME 路径的内容独立。只检查列出的路径，不是完整隔离审计 |
| 只读挂载 | 不能在 agent 目录创建文件，也不能改写信任文件；仍能经 socket 添加自有 key |
| 真实认证 | A 通过专用 socket 用受目标约束的 key 登录临时 sshd；B 使用自己的 key 登录，拿 A 的公钥不能登录。失败须是公钥认证拒绝，连接错误不算通过 |
| 信任资料更新 | 盒外原子替换目录中的 `known_hosts` 后，正在运行的 worker 立即读到新内容；错误主机公钥触发 host key verification 拒绝，恢复后登录成功 |
| 增量更新 | 盒内添加 X 后，宿主通过 #62 更新器将 A 换成 B；A 的新认证失败，B 和 X 的新认证成功 |
| HOME 重建 | 退出 A 的 worker，换新 rootfs 和 namespace，沿用原 HOME；合成信任配置逐字保留，SQLite 数据可查询，旧 `/tmp` 文件消失 |
| socket 重建 | 只读挂 socket 所在专用目录，重启 ssh-agent 后已有 worker 能连接新 socket；宿主测试 key 重加后可认证，X 需由客户端重加，另一盒不受影响 |

最初一次跑到第 15 项后，临时 sshd 的来源地址惩罚把预期认证失败累计为回环连接封禁。
为避免把连接失败误算成授权拒绝，只对这个临时 sshd 关闭 `PerSourcePenalties`，并要求
负例出现明确的 `Permission denied (publickey)`。修正后的 21 项检查全部通过。
未修改系统 sshd 的配置或服务。

## 重跑与主机接入

从仓库根目录，在当前同类 namespace 环境重跑：

```sh
python3 exp/home-ssh-box_20261203/run.py \
  --backend bwrap --output out/home-ssh-box-namespace-repeat
```

在普通 Guix 主机终端运行既定 Podman 后端，无需 sudo：

```sh
guix shell podman openssh python -- \
  python3 exp/home-ssh-box_20261203/run.py \
    --backend podman --output out/home-ssh-box-podman-host
```

前提是主机用户已有可用的 rootless Podman、subordinate ID 和 UID/GID 映射 helper。
脚本不安装或修改这些主机规则；缺少前提会报告失败。
可用 `--podman /absolute/path/to/podman` 指定已有程序。
两个后端均不下载容器镜像；程序来自本次 shell 的 store 路径。
输出目录必须不存在。结果和完整日志留在 `report.json`、`commands.jsonl`、编号的
`.stdout`/`.stderr` 和进程 `.log`；失败另有 `failure.log`。

本次通过结果留在 `out/home-ssh-box-final/`；Podman 启动失败结果留在
`out/home-ssh-box-podman-preflight/`；最初失败保留在 `out/home-ssh-box-first/`。
`out/` 不入 git。退出时停止临时进程，删除临时 HOME、rootfs 和生成的所有私钥；
Podman 使用独立 storage/runroot，不操作已有容器。没有部署或重启主机服务。

## 尚未证明的部分

- Podman 后端还没有走过容器创建和清理流程，需要在主机实际运行并修正。
- 合成信任配置与数据库验证的是文件保留，不证明 Codex 认可该项目或会加载 hooks；
  必须另开真实 Codex session 验证，不能据此完成项目的那条验收。
- 原型没有嵌套 Podman、Paseo、网络出站规则、设备、Guix daemon、GitHub 凭据、全局
  skills 或 session 笔记共享。实验共享回环网络不代表真实盒子可以访问宿主回环。
- socket 的只读目录挂载不限制 ssh-agent 管理协议；身份所有权仍是 #62 的控制端约定。
  实际加密 key 解锁、首次凭据投放、进程恢复后的完整控制端重建仍未接入。
- 撤 key 只验证新连接；不声称已经终止旧 SSH 会话或收回 sudo。

## 参考

- [Podman run 手册](https://docs.podman.io/en/latest/markdown/podman-run.1.html)：
  `--rootfs`、`--userns=keep-id`、挂载与只读运行选项；本次 Podman 启动参数尚未实测。
- [OpenSSH sshd 手册](https://man.openbsd.org/sshd.8)：独立配置、前台日志和配置检查。
- [OpenSSH ssh-add 手册](https://man.openbsd.org/ssh-add.1)：目标约束需要主机公钥；
  本次主机公钥直接来自生成的测试 host key。
