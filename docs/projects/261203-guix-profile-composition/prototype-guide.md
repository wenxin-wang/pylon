# 精简 Home 原型用法

原型在 [exp/261203-guix-profile-composition](../../../exp/261203-guix-profile-composition/)，
用于构建和临时 HOME 检查。[首例设计](codex-paseo-design.md)说明部署边界，
[TODO](TODO.md)记录进度与验收。

## 构建并检查

需要 x86_64-linux、可访问的 Guix daemon、Git 和 Python 3。包定义来自公开 uraj
提交 `1e434fd433fb872225f2d20cca9df174ff278d77`；准备一个包含该提交的 clone，
下文以 `/path/to/uraj` 表示。脚本只用 `git show` 导出三个固定的包模块，
不依赖 clone 的当前分支、工作区修改或用户配置，不修改这个 clone。

在 pylon 根目录运行：

```sh
python3 exp/261203-guix-profile-composition/run.py \
  --uraj-source /path/to/uraj \
  --output /tmp/pylon-home-check
```

`--output` 必须是新目录，路径保持较短，供私有 Unix socket 使用。脚本先检查当前
Guix 的 channel 名称与提交是否完全匹配实验中的 `channels-lock.scm`；不匹配就停止。
需要获取锁定环境时，加 `--time-machine`，由 Guix 下载并验证固定 channel。
锁文件沿用固定 uraj 提交的八个 channel，尚未裁剪为最小 channel 集合。

脚本依次导出模块、执行 `guix home build`、把构建结果登记成输出目录下的
`generation` GC root，再以临时 HOME 运行检查。不执行 `guix home reconfigure`，
也不启动 Home 的激活脚本。临时 `.guix-home` 只是指向构建结果的测试链接；
测试直接调用构建结果里的入口，不代表 Home 已部署。

检查包含：

- 在调用者 PATH、应用状态路径均不可用时，检查 Home 代际、程序、证书路径和两个 CLI 版本。
- 检查 Codex 的 Code Mode helper、临时仓库创建，以及缺少 Home 时明确失败。
- 以独立 HOME、私有 Unix socket 和关闭 relay 的配置启动临时 Paseo，等待 Codex
  provider 可用、terminal worker 启动，并通过 provider diagnostic 核对 Codex 路径。
- 发送 SIGTERM 并确认正常退出；不配对、不登录，也不发起 agent turn。

## 查看结果与清理

```sh
cat /tmp/pylon-home-check/report.json
tail -n 30 /tmp/pylon-home-check/build.log
tail -n 30 /tmp/pylon-home-check/daemon.log
```

结果与每个命令的完整输出留在输出目录，即使检查失败也不丢弃。构建可能下载包，
需后台运行时可用 `nohup` 启动上述命令，把输出重定向到独立日志，再用相同命令查看进度。
`report.json` 的 `result` 为 `passed` 才表示全部检查通过；重跑用另一个新输出目录。

测试退出时停止自己创建的 daemon。输出目录的 `home/` 含应用新生成的身份和状态，
只留在 git 外，不把整个目录作为公开证据。检查完成且没有进程再使用该代际时，删除
输出目录即可移除临时 GC root；脚本不执行全局 GC，也不改现有 Home 代际。

## 目标用户的入口

实际部署该 Home 后，入口为 `~/.local/bin/paseo-home`：

```sh
~/.local/bin/paseo-home check
~/.local/bin/paseo-home codex --version
~/.local/bin/paseo-home --listen 127.0.0.1:PORT paseo daemon run
```

`PORT` 由部署侧选择，避免占用现有服务的端口；认证、配对和网络接入也由部署侧
配置。入口从当前 HOME 的 `.guix-home` 解析代际，以该 HOME 为工作目录；启动前
明确 PATH、shell、证书、XDG 目录、Paseo 与 Codex 状态路径，不继承调用者的
应用状态路径或凭据变量。`shell` 子命令用同一环境执行 Bash。

首次调用 Paseo 会将 Home 内的非秘密模板复制为可写的 `.paseo/config.json`，
后续不覆盖已有配置。模板默认关闭 relay、听写和语音模式；要启用时修改运行时配置。
Home 本身不声明 Paseo 的 Shepherd 服务；自动启动接入仍由项目后续步骤验证。

临时检查不覆盖目标账号的 Home 激活、真实 Codex 编辑、客户端配对、无登录启动，
也不覆盖更新与回滚后新旧进程的行为。这些仍按 TODO 在部署侧验收。
