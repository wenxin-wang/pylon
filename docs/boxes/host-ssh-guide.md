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

服务名为 `pylon-host-ssh`，每台宿主配置一个目标账号。服务启动时核对 UID 和主组，从宿主组数据库
读取该账号所属的补充组。修改组成员后，须重启专用服务才能刷新权限。用盒内的 `ssh pylon-host id`
对照宿主的 `id alice`（换成实际用户名），确认包含所需的组，例如 `log-readers`。

服务使用该账号的
`~/.local/state/pylon/profiles/box-host` 和[宿主运行目录](../boxes.md#运行目录与-generation)
`/run/pylon/<uid>`。手动运行时也要用同一目录。OpenSSH 会检查授权文件上级目录的属主和写权限，
`/tmp` 回退目录不适用。若开机启动特权盒子，在宿主的 `pylon-boxes-autostart` 服务依赖中加入
`pylon-host-ssh`，确保开盒前 socket 已就绪。

系统服务在 `/run/pylon-host-ssh-<uid>/host.sock` 等待连接，socket 归目标用户，权限为 `0600`。
每次连接时，Shepherd 以该普通用户运行一次 `pylon box ssh-session`，登记会话后由同一个进程执行
[`sshd -i`](https://man.openbsd.org/sshd#i)。未启用登录时直接断开。此入口不依赖桌面会话，
无需另起 Python 监听进程。管理员可以用 `herd status pylon-host-ssh` 核对服务，
再检查 socket 权限和实际登录。只看到服务在运行不能证明已经授权。

更新宿主 `box-host` 时，按[运行状态的兼容性](../boxes.md#运行目录与-generation)判断是否停盒。

- 兼容时无需先停 `privileged`。每次新连接都从当前 `box-host` 启动。切换后在宿主用
  `readlink ~/.local/state/pylon/profiles/box-host` 核对选中的 generation，再从 `privileged`
  盒内执行 `ssh -F /run/box-ssh/config pylon-host id` 验证新连接。如果通过 SSH 操作，
  请保留原连接，直到确认新连接能登录且宿主账号正确。
- 若需停 `privileged`，请提前安排在宿主上完成后续操作。[停盒](#停盒和清理)会断开当前连接。
  仅需在现有宿主配置下重启或重建 `privileged` 时，见[从盒内重启或重建特权盒子](#从盒内重启或重建特权盒子)。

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
若 agent 进程记录缺失或损坏，且无法确认 socket 已失效，状态为 `unknown`。此时即使
`host_ssh` 已显示 `disabled`，也要[核对残留进程](#停盒和清理)。
盒内已有个人 SSH 配置时，用 `ssh -F /run/box-ssh/config pylon-host id` 指定本次配置。
这条通道支持执行命令，禁用终端分配和转发。宿主命令可能要用绝对路径。

## 盒子能拿到什么

每次启动生成两对临时密钥。登录私钥载入专用 agent 后删除文件，签名限定到本次服务器公钥和账号。
服务端只接受本次登录公钥。服务器私钥保留在宿主私有运行目录。盒内只读挂载三个目录。

- `/run/box-agent` 只有 agent socket。原生 agent 接口也允许盒内增删密钥或锁定 agent。
- `/run/box-sshd` 提供 Shepherd 管理的登录 socket。
- `/run/box-ssh` 提供连接脚本、客户端配置、登录公钥和固定服务器公钥的
  `known_hosts`。配套客户端只请求指定身份，拒绝不匹配的服务器公钥。

## 停盒和清理

在宿主执行 `pylon box stop privileged`。停盒会关闭本次登录入口，断开已登录和认证中的 SSH 连接，
停止整个专用 agent 并清理临时密钥。盒内自行加到 agent 的密钥也会从内存中消失。
System Shepherd 继续监听。重建和确认删除后都会执行停盒清理。

停盒先核对运行目录，再清理 SSH，最后查询并移除容器。若 Podman 查询失败，SSH 已关闭，
盒子可能还在运行。修复 Podman 后重试停盒。若在删除前的检查阶段就查询失败，尚未开始停盒，
SSH 可能仍可用。需要立即断开时，单独执行 `pylon box stop privileged`。

**下次启动仍按策略授权。** 要持续关闭登录，从 `boxes/privileged.toml` 删除 `ssh.host` 或改成 `false`，
批准后在每台宿主同步并核对。仅同步策略或执行 `apply-network` 都不会断开已有连接。

- 容器意外退出后，agent 和本次密钥可能保留到下次停盒或启动。同一宿主账号的程序若能访问
  两个 socket，仍可能登录。即使容器已经退出，也可以执行停盒命令清理。
- 如果报运行目录不匹配，原授权可能仍在。核对 `PYLON_RUNTIME_DIR`，从原运行目录停盒。
  会话或 agent 记录损坏时，在宿主核对残留进程。必要时由管理员停止 `pylon-host-ssh`
  和依赖它的连接服务，查明原因再恢复。单独重启服务不会轮换身份或撤回策略。

断开 SSH 不会撤销已执行的操作。即使是 SSH 前台命令，也可能在断开后继续运行。
另行核对留在宿主的任务、其他登录入口和有效授权。

### 从盒内重启或重建特权盒子

不要直接在 SSH 前台执行 `pylon box stop privileged && pylon box start privileged` 或
`pylon box rebuild privileged`。`stop` 与 `rebuild` 都会先清理宿主 SSH（向已登记的 `sshd`
会话进程组发送 `SIGTERM`，超时后 `SIGKILL`），随后移除并停止 `privileged` 容器。连接和盒内
会话会随即断开，既无法可靠取得执行结果，宿主侧命令也可能继续在后台运行或因输出管道关闭而失败，
容易误判状态或重复执行。

经人明确确认从 `privileged` 盒内重启或重建本盒时，先核对当前需要保留的启动选项（如
`--no-network`、`--no-guix-daemon`、`--no-fhs`、`--no-github-credentials`、
`--no-paseo`、`--no-nested-podman`、`--no-gpu`），因为 `pylon box start` 和
`pylon box rebuild` 都[不会沿用上次的启动选项](../boxes.md#用法与接入)。
然后通过 `ssh -F /run/box-ssh/config pylon-host` 在宿主启动一个后台 `tmux` 会话
（`tmux new-session -d`）。`tmux` 服务端在独立会话中运行，不随 SSH 断开或 `privileged` 停盒而
退出，可以把停盒、启动（或重建）和结果日志完整落盘。先确认宿主已安装 `tmux`，并给 `pylon`
（以及不在默认 `PATH` 中的 `tmux`）使用显式路径；在停盒前预留几秒延迟，让本次 SSH 调用先正常返回、
盒内会话在断连前把日志路径报给人。

```sh
ssh -F /run/box-ssh/config pylon-host '
set -eu
TMUX_BIN=$(command -v tmux || true)
[ -n "$TMUX_BIN" ] || { echo "tmux not found on host" >&2; exit 1; }
PYLON_BIN="$HOME/.local/state/pylon/profiles/box-host/bin/pylon"
LOG=$(mktemp "${TMPDIR:-/tmp}/restart-privileged.XXXXXX.log")
"$TMUX_BIN" new-session -d -s restart-privileged sh -c '\''
  exec >"$1" 2>&1
  sleep 5
  "$2" box stop privileged &&
  "$2" box start privileged &&
  "$2" box status privileged
  rc=$?
  echo "done rc=$rc"
  exit "$rc"
'\'' _ "$LOG" "$PYLON_BIN"
echo "started tmux session restart-privileged; log=$LOG"
'
```

- 原盒子启用了 `--no-network` 等限制选项时，必须把对应参数显式加到 `box start privileged` 或
  `box rebuild privileged` 后，否则会恢复默认权限。
- 如需重建而非普通重启，将 `box stop privileged && box start privileged` 替换为
  `"$2" box rebuild privileged`（按需附带 `--box-profile` 及原有启动选项）。
- 若宿主已存在同名会话（`duplicate session`），先查看原会话是否在执行重启，不要盲目覆盖。
- 重启期间 `privileged` 内的会话会短暂断开。恢复连接后，读取输出的日志路径并用
  `pylon box status privileged` 确认启动结果。
- 如果停盒、启动或重建失败，或断连后无法再通过 SSH 连回宿主，不能假设容器已停止（例如停盒关闭 SSH
  后 Podman 查询失败，或启动失败后的清理未完成），须由人在宿主终端查看日志并用
  `pylon box status privileged` 核对实际状态后再恢复。如果宿主未安装 `tmux`，把重启或重建留给人在
  宿主终端执行。
