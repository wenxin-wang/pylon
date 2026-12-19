# 特权盒子登录宿主

领域：[boxes](../boxes.md)。

在获准的 `privileged` 里执行 `ssh pylon-host id`，命令以启动盒子的普通用户身份在宿主运行。
登录走专用 Unix socket，即使盒子用了 `--no-network` 也能登录。无需开放 TCP 端口、
启用宿主全局 SSH 服务、修改个人 `authorized_keys` 或解锁桌面钥匙串。

**授权范围很大。** 登录后能读写这个账号的文件、使用它能访问的凭据、修改其他盒子，
也能从宿主联网。敏感操作仍须单独确认，管理员操作由人在宿主执行。
见[共用账号的风险](../projects/261126-contained-agent-v2/privileged-box-design.md#共用账号有什么危险)。

## 创建和授权

1. 逐台核对共用策略的宿主。同名特权盒子会获得各自宿主的登录权。先更新这些机器的 pylon、
   常驻更新进程和受影响的 GitHub 凭据服务，确保都能读取新字段。
   `box-host` profile 提供 OpenSSH 服务端和密钥工具，`box-guest` 提供 SSH 客户端和 Python。
   使用[宿主运行目录](../boxes.md#运行目录与-generation) `/run/pylon/<uid>`。
   OpenSSH 要求授权文件的上级目录归 root 或该用户所有、组和其他用户不可写。
   回退到 `/tmp` 时会拒绝启动带宿主登录权的盒子。
2. 在宿主执行 `pylon box create privileged --privileged`，不能在创建时导入仓库。
   宿主记录创建标记。恢复同名旧普通盒子时，如果策略授予宿主登录权，启动会失败。
   首次启用、重建或恢复前，人工核对共享路径、自动同意、定时任务和 heartbeat。
   全局反思跳过该盒子，已有任务仍须人工检查。
3. 由人在盒外批准 `agent-policy` 的 `boxes/privileged.toml`。只有这个文件可声明 `ssh.host`，
   省略时默认关闭。登录无需 `network.allow_egress`。

```toml
version = 1

[ssh]
host = true
```

在宿主运行 `pylon skills update`，核对策略已接受，再执行 `pylon box start privileged`。
已在运行的盒子须停下再启动或重建。用 `pylon box status privileged` 核对
`host_ssh` 和 `host_ssh_agent`，再从盒内验证实际登录。两项状态只表示辅助进程是否存活。
盒内已有个人 SSH 配置时，用 `ssh -F /run/box-ssh/config pylon-host id` 指定本次配置。
这条通道支持执行命令，禁用终端分配和转发。宿主命令可能要用绝对路径。

## 谁启动 SSH

配置了开机启动时，System Shepherd 通过现有的 `pylon-boxes-autostart` 启动盒子。
手动启动和开机启动都由 pylon 以盒子所属用户的身份启动专用 `ssh-agent` 和监听进程。
监听进程每接到一条连接才启动一个 [`sshd -i`](https://man.openbsd.org/sshd#i)。
无需新增 Shepherd 服务或等待用户登录桌面。

每次启动生成两对临时密钥。登录私钥载入专用 agent 后删除文件，签名限定到本次服务器公钥和账号。
服务端只接受本次登录公钥。服务器私钥保留在宿主私有运行目录。盒内只读挂载两个目录。

- `/run/box-agent` 只有 agent socket。原生 agent 接口也允许盒内增删密钥或锁定 agent。
- `/run/box-ssh` 提供登录 socket、连接脚本、客户端配置、登录公钥和固定服务器公钥的
  `known_hosts`。配套客户端只请求指定身份，拒绝不匹配的服务器公钥。

## 撤权和清理

立即关闭本次登录入口，在宿主运行 `pylon box revoke-ssh privileged`。它停止监听、断开这条通道上的
SSH 连接，移除临时服务器私钥和授权文件，再从专用 agent 移除宿主提供的身份，保留盒内自加密钥。
若 agent 锁定或无法确认删除，pylon 会尝试停止整个专用 agent 并报错，停掉后自加密钥也会丢失。
复查状态，并验证新连接已被拒绝。

撤权时须使用启动时的运行目录。目录不匹配时命令报错，原入口可能仍可用，请核对
`PYLON_RUNTIME_DIR` 后重试。监听进程被强杀、进程记录损坏等情况可能使 pylon 无法确认
会话已断开或 agent 已停止。遇到这类错误，应停盒并在宿主核实遗留进程和会话。

**只撤本次，下次启动会按策略重新授权。** 要持续撤权，还要从策略删除 `ssh.host` 或改成
`false`，批准并在每台宿主同步确认。仅同步策略或执行 `apply-network` 都不会关闭正在运行的登录入口。
重新授权后须再次启动盒子才能登录。

正常停盒会关闭监听进程和 agent，清理临时材料。监听进程在运行时会监视容器，
容器意外退出后停止 agent 并删除服务器私钥。若已先撤权，监听进程已退出，容器崩溃后
保留自加密钥的 agent 可能仍在，须执行 `pylon box stop privileged` 清理。
断开 SSH 不会撤销已经执行的操作。另行核对留在宿主的后台任务、其他登录入口和有效授权。
