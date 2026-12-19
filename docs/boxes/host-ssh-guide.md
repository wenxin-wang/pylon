# 特权盒子登录宿主

领域：[boxes](../boxes.md)。

**创建并启动特权盒子。** 首次使用前先[配置 System Shepherd](#接入-system-shepherd) 并[同步登录授权](#创建和授权)。
在宿主终端执行以下命令，盒名固定为 `privileged`。

```sh
pylon box create --privileged --start
```

在获准的 `privileged` 里执行 `ssh pylon-host id`，命令以启动盒子的普通用户身份在宿主运行。
登录走专用 Unix socket，即使盒子用了 `--no-network` 也能登录。无需开放 TCP 端口、
启用宿主全局 SSH 服务、修改个人 `authorized_keys` 或解锁桌面钥匙串。

**授权范围很大。** 登录后能读写这个账号的文件、使用它能访问的凭据、修改其他盒子，
也能从宿主联网。敏感操作仍须单独确认，管理员操作由人在宿主执行。
见[共用账号的风险](../projects/261126-contained-agent-v2/privileged-box-design.md#共用账号有什么危险)。

## 接入 System Shepherd

仅需登录宿主的机器才部署这个服务。安装 `box-host` profile 提供 pylon、OpenSSH 服务端和密钥工具，
`box-guest` 提供 SSH 客户端和 Python。由人在盒外批准系统变更。将仓库的 `src/guix` 放到 Guile
模块搜索路径，在宿主 Guix System 配置中引用[服务定义](../../src/guix/pylon/services/host-ssh.scm)。
以下示例的账号、UID、主组和家目录须与运行盒子的普通用户一致，将 `host-ssh` 加进系统的 `services`。

```scheme
(use-modules (gnu services) (gnu services shepherd) (pylon services host-ssh))

(define host-ssh
  (simple-service 'pylon-host-ssh shepherd-root-service-type
    (list (pylon-host-ssh-shepherd-service "alice" 1000 "users" "/home/alice"))))
```

服务名为 `pylon-host-ssh`，每台宿主配置一个目标账号。使用该账号的
`~/.local/state/pylon/profiles/box-host` 和[宿主运行目录](../boxes.md#运行目录与-generation)
`/run/pylon/<uid>`。手动运行时也要用同一目录。OpenSSH 会检查授权文件上级目录的属主和写权限，
`/tmp` 回退目录不适用。若开机启动特权盒子，在宿主的 `pylon-boxes-autostart` 服务依赖中加入
`pylon-host-ssh`，确保开盒前 socket 已就绪。更新 profile 前先正常停盒。

系统服务在 `/run/pylon-host-ssh-<uid>/host.sock` 等待连接，socket 归目标用户，权限为 `0600`。
每次连接时，Shepherd 以该普通用户运行一次 `pylon box ssh-session`，登记会话后由同一个进程执行
[`sshd -i`](https://man.openbsd.org/sshd#i)。未启用登录时直接断开。此入口不依赖桌面会话，
无需另起 Python 监听进程。管理员可以用 `herd status pylon-host-ssh` 核对服务，
再检查 socket 权限和实际登录。只看到服务在运行不能证明已经授权。

## 创建和授权

1. 逐台核对共用策略的宿主。同名特权盒子会获得各自宿主的登录权。先更新这些机器的 pylon、
   常驻更新进程和受影响的 GitHub 凭据服务，确保都能读取新字段。
2. 首次启用、重建或恢复前，人工核对共享路径、自动同意、定时任务和 heartbeat。
   全局反思跳过该盒子，已有任务仍须人工检查。
3. 由人在盒外批准 `agent-policy` 的 `boxes/privileged.toml`。只有这个文件可声明 `ssh.host`，
   省略时默认关闭。登录无需 `network.allow_egress`。

```toml
version = 1

[ssh]
host = true
```

在宿主运行 `pylon skills update`，核对策略已接受。用页首命令创建并启动特权盒子，创建时不能导入仓库。
宿主记录 `--privileged` 创建标记。恢复同名旧普通盒子时，如果策略授予宿主登录权，启动会失败。
已有特权盒子用 `pylon box start privileged` 启动。已在运行的盒子须停下再启动或重建。
用 `pylon box status privileged` 核对
`host_ssh` 是否启用和 `host_ssh_agent` 是否在运行，再从盒内验证实际登录。
盒内已有个人 SSH 配置时，用 `ssh -F /run/box-ssh/config pylon-host id` 指定本次配置。
这条通道支持执行命令，禁用终端分配和转发。宿主命令可能要用绝对路径。

## 盒子能拿到什么

每次启动生成两对临时密钥。登录私钥载入专用 agent 后删除文件，签名限定到本次服务器公钥和账号。
服务端只接受本次登录公钥。服务器私钥保留在宿主私有运行目录。盒内只读挂载三个目录。

- `/run/box-agent` 只有 agent socket。原生 agent 接口也允许盒内增删密钥或锁定 agent。
- `/run/box-sshd` 提供 Shepherd 管理的登录 socket。
- `/run/box-ssh` 提供连接脚本、客户端配置、登录公钥和固定服务器公钥的
  `known_hosts`。配套客户端只请求指定身份，拒绝不匹配的服务器公钥。

## 撤权和清理

在宿主运行 `pylon box revoke-ssh privileged` 可立即撤销本次登录权。命令移除授权文件和临时服务器私钥，
按本次登记的进程组关闭已登录和认证中的连接，再从 agent 移除宿主身份。Shepherd 继续监听，
新连接无法登录。正常撤权保留盒内自加的密钥。若 agent 锁定或无法确认删除，pylon 会尝试停止
整个专用 agent 并报错，停掉后自加密钥也会丢失。复查状态并验证新连接被拒绝。

**只撤本次，下次启动会按策略重新授权。** 持续撤权还须从策略删除 `ssh.host` 或改成 `false`，
批准并在每台宿主同步确认。仅同步策略或执行 `apply-network` 都不会断开已有会话。
重新授权后须再次启动盒子才能登录。

- 正常停盒会断开会话，停止 agent 并清理临时材料。删除和重建也会先停盒。
- 容器意外退出后，agent 和本次密钥可能保留到下次停盒或启动。普通盒子看不到两个 socket。
  此时宿主上同一账号的程序若能访问两者，仍可能登录。要立即清理，执行 `pylon box stop privileged`。
- 撤权时运行目录不匹配会报错，原授权可能仍在，核对 `PYLON_RUNTIME_DIR` 后重试。
  会话记录损坏或无法确认清理时，在宿主核对残留进程。必要时由管理员停止 `pylon-host-ssh`
  和依赖它的连接服务，查明原因再恢复。单独重启服务不会轮换身份或撤回策略。

断开 SSH 不会撤销已执行的操作。另行核对留在宿主的任务、其他登录入口和有效授权。
