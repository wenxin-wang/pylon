# 目标用户部署与验收

领域：[guix-packages](../guix-packages.md)。本指南说明用包和 Home 示例部署新用户环境，
账号、凭据、Home 激活与服务管理由部署侧负责。组合边界见
[Guix 环境组合](../resources/guix-environment-composition.md)。
先完成[原型检查](home-check-guide.md)，再由部署侧选定主机、普通账号、专属 HOME、
监听地址和客户端接入方式。账号由宿主准备；以下命令都以目标用户执行。
Home 激活和服务起停需要人明确授权，构建与临时 HOME 检查不构成部署授权。
首例的历史验收见[归档 TODO](../archive/projects/261203-guix-profile-composition/TODO.md)。
新的部署把结果记在使用方项目或部署记录，不继续改写首例证据。

宿主创建账号及配置其 SSH 访问由部署侧完成，需要相应的管理员权限。直接以目标
账号 SSH 登录后，Home 部署和应用运行不需要 sudo；若从已有账号切换，则需要
`sudo -iu TARGET_USER` 等授权，并核对切换后的 UID、HOME 和工作目录。先用
`ssh TARGET_USER@HOST id` 确认入口可用；本机原型检查不能代替目标账号的接入检查。

## 固定输入并部署 Home

目标是没有个人配置的新 HOME。确认当前 UID、HOME 与部署侧准备的账号一致，
该账号能访问 Guix daemon，且没有已有的 `.guix-home`、`.paseo`、`.codex` 或同名
启动入口。若已有状态，先核对归属和保留方式，不把首次部署直接用在现有用户上。

在目标用户的 shell 中设置公开 pylon 检出的绝对路径；该检出使用已审阅提交，
`git status --short` 应为空。记录目录留在仓库外，各步骤成功后再继续：

```sh
umask 077
pylon_checkout=/ABSOLUTE/PATH/TO/PYLON
cd "$pylon_checkout"
git status --short
git rev-parse HEAD
id
printf '%s\n' "$HOME"
record=$(mktemp -d "$HOME/pylon-acceptance.XXXXXX")
git rev-parse HEAD > "$record/pylon-commit.txt"
guix time-machine -C env/guix/channels-lock.scm -- \
  describe --format=channels > "$record/channels.scm"
guix time-machine -C env/guix/channels-lock.scm -- \
  home build -L src/guix env/guix/home/paseo.scm \
  > "$record/build.log" 2>&1
```

下面一步会激活该用户的 Home 并安装入口；只在部署已获授权后执行。
它使用本仓库的 Home，不加载其他用户的 Home 或登录配置：

```sh
guix time-machine -C env/guix/channels-lock.scm -- \
  home reconfigure -L src/guix env/guix/home/paseo.scm \
  > "$record/reconfigure.log" 2>&1
guix time-machine -C env/guix/channels-lock.scm -- \
  home list-generations > "$record/generations-before.txt"
"$HOME/.local/bin/paseo-home" check > "$record/environment-before.json"
"$HOME/.local/bin/paseo-home" codex --version
"$HOME/.local/bin/paseo-home" paseo --version
```

核对 `check` 中的 Home store 路径、Codex/Paseo 路径、PATH 和证书都来自本次代际，
应用状态路径位于目标 HOME。把 Home 代际编号和 CLI 版本记入验收结果。
入口不生成 Paseo 配置；relay、语音等用应用默认值或目标用户自己的设置，
不安装原型检查的测试配置。正式启动前先确定本次需要的应用设置与接入方式。

## 单独登录并手动启动

以下用于尚未托管的首次验收。已接入系统服务时，由管理员按
[系统启动接入](system-start-guide.md#接管与维护)管理起停，避免重复启动。

以目标用户交互完成 Codex 登录，不复制其他用户的凭据。无浏览器的主机可用设备码
登录；这需要账号或 workspace 允许设备码认证：

```sh
"$HOME/.local/bin/paseo-home" codex login --device-auth
"$HOME/.local/bin/paseo-home" codex login status
```

设备码不可用时，按 [OpenAI 认证文档](https://learn.chatgpt.com/docs/auth#login-on-headless-devices)
选择浏览器回调转发；本例仍要求目标用户单独登录。登录输出和认证缓存留在部署侧。
入口会清理调用者的应用状态与凭据环境变量，不能用外层 shell 的登录变量代替本次登录。

先保留即将运行的 Home 代际，避免运行中更新后旧产物失去引用。`register-root.scm` 与
原型检查用的是同一个 Guix GC root 登记入口；`record` 目录在服务停止前保留：

```sh
running_home=$(readlink -f "$HOME/.guix-home")
guix time-machine -C env/guix/channels-lock.scm -- \
  repl src/guix/pylon/register-root.scm \
  "$running_home" "$record/running-home"
```

在一个保持打开的终端前台启动。将 `PORT` 替换为部署侧已选定的空闲端口；下面的
loopback 地址需要客户端已有到主机的转发路径。若使用其他接入方式，先确定对应的
监听和认证设置，不为验收临时改动其他服务：

```sh
"$HOME/.local/bin/paseo-home" --listen 127.0.0.1:PORT \
  paseo daemon run > "$record/daemon-before.log" 2>&1
```

在同一用户的另一个终端运行：

```sh
"$HOME/.local/bin/paseo-home" paseo daemon status --json
"$HOME/.local/bin/paseo-home" paseo provider diagnostic codex --json
"$HOME/.local/bin/paseo-home" paseo pair
```

诊断必须指向本次 Home profile 的 Codex。配对输出只供目标用户的客户端使用，
不放入公开记录。连接客户端并创建 Codex session；能看到 provider 还不能算真实
session 验收通过。

## 文件编辑、命令执行与重启

先在目标 HOME 中准备专用空仓库，供客户端选为工作目录：

```sh
"$HOME/.local/bin/paseo-home" shell --noprofile --norc -ec \
  'mkdir "$HOME/pylon-acceptance-workspace"; git -C "$HOME/pylon-acceptance-workspace" init --quiet'
```

在客户端的 Codex session 中要求创建 `acceptance.txt`，内容为 `hello-pylon` 加换行，
并实际执行 `cat acceptance.txt`、`git status --short` 和 `codex --version`。
按 Codex 提示处理权限请求，保留实际命令结果；不能仅凭文字回复判定执行成功。
记录 session 标识，确认文件确实位于该用户的验收仓库。

等待 turn 完成后，从第二个终端停止这次手动启动的 daemon：

```sh
"$HOME/.local/bin/paseo-home" paseo daemon stop
```

确认前台命令退出，再用相同的入口、监听参数和 HOME 重启，另存日志。
客户端应能重新连接并找到原 session，无需重新登录 Codex。在该 session 中要求
追加 `continued` 一行并运行 `cat acceptance.txt`，核对原内容仍在。记录连接、
登录、会话和文件各自的结果；其中任一失败，都保留完整错误并在部署记录中列为未满足。

## 更新、回滚与宿主接入

真实 session 路径通过后，再验证宿主接入与独立维护。
以下是后续验收顺序，不把同一产物重复 reconfigure 记为软件更新证据：

1. 选择另一份已审阅且生成不同软件产物的包/Home 提交，先完成原型检查。
   保留运行中 Home 的 GC root、代际编号、入口环境和日志；待 turn 空闲后暂停新任务。
2. 仍以目标用户执行上面的锁定 `home reconfigure`。记录新 Home 代际和软件路径，
   以及仍在运行的旧进程路径；Home 切换本身不算服务已切到新版。
3. 显式停止、重新启动并确认新进程使用新 Home 的程序，复查客户端连接、原 session
   与文件。若已接入 System Shepherd，起停改由该唯一管理者执行。
4. 用锁定 Guix 的 `home list-generations` 确认旧代际仍在，再执行
   `guix time-machine -C env/guix/channels-lock.scm -- home switch-generation NUMBER`
   切回已记录的旧编号；仅相邻代际明确时才用 `home roll-back`。再次显式切换服务，
   核对程序回到旧路径，应用状态和追加的文件内容仍保留。
5. 确认旧进程和子进程均已退出、代际无需保留后，才移除对应的额外 GC root。
   Home 回滚只切软件与声明文件，不还原 `.paseo`、`.codex` 或工作仓库。

每次操作分别记录范围、耗时、Home/进程代际、真实 session 结果、仍需验证的项，
并核对现有用户的服务未被切换。宿主自动启动另需验证无登录启动、停止及 Home 缺失
时的错误；本指南的手动路径不提供这些证据，也不直接安装宿主服务。

公开记录只保留可复用结论、软件版本和必要的产物路径；部署侧保留账号映射、
端口、配对材料、应用状态及完整日志。
