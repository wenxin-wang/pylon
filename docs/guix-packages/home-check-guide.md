# 精简 Home 构建检查

领域：[guix-packages](../guix-packages.md)。本指南检查包在独立 Home 中的运行情况，
不激活用户环境。Home 示例位于 [env/guix/home/paseo.scm](../../env/guix/home/paseo.scm)，
部署由使用方按[目标用户指南](paseo-home-guide.md)安排；组合边界见
[Guix 环境组合](../resources/guix-environment-composition.md)。

## 构建并检查

需要 x86_64-linux、可访问的 Guix daemon 和 Python 3。包定义位于
[`src/guix/pylon/packages/llm.scm`](../../src/guix/pylon/packages/llm.scm)，
依赖锁文件位于 [`env/guix/channels-lock.scm`](../../env/guix/channels-lock.scm)。
只需当前 pylon 检出，无需 uraj clone 或模块路径。

只查看这份 Home 的包构建计划时，先运行：

```sh
guix time-machine -C env/guix/channels-lock.scm -- \
  home build --dry-run -L src/guix env/guix/home/paseo.scm
```

检查哪些派生仍需本地构建；命令成功不代表全部软件已有 substitutes。channel
选择工具未收录的本地包，也必须以这份 Home 的实际构建为准。

在 pylon 根目录运行：

```sh
python3 test/python/pylon/agent/check_paseo_home.py \
  --time-machine \
  --output /tmp/pylon-home-check
```

`--output` 必须是新目录，路径保持较短，供私有 Unix socket 使用。脚本先检查当前
Guix 的 channel 名称与提交是否完全匹配锁文件；不匹配就停止。上面的
`--time-machine` 由 Guix 获取并验证固定 channel；当前 Guix 已完全匹配时可省略。
锁文件只声明 Guix、Nonguix；不加载 PantherX、Shikanox 等其他包集合。

脚本记录 pylon 包模块、Home 声明及锁文件的 SHA-256，再执行 `guix home build`，
把构建结果登记成输出目录下的
`generation` GC root，再以临时 HOME 运行检查。不执行 `guix home reconfigure`，
也不启动 Home 的激活脚本。临时 `.guix-home` 只是指向构建结果的测试链接；
测试直接调用构建结果里的入口，不代表 Home 已部署。

检查包含：

- 在调用者 PATH、应用状态路径均不可用时，检查 Home 代际、程序、证书路径和两个 CLI 版本。
- 在 Home 入口设置的 PATH 中解析并运行 `ps`、`unshare`、`findmnt`，确认传播依赖可用。
- 检查 Codex 的 Code Mode helper、临时仓库创建，以及缺少 Home 时明确失败。
- 检查入口不创建 Paseo 目录或配置、Home 不安装 Paseo 模板，入口不改动已有配置内容。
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

从原型进入实机验证时，按[目标用户部署与验收](paseo-home-guide.md)固定输入、部署并
取得真实 session 与重启证据；目标主机和账号由部署侧选择，Home 激活需单独授权。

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

入口不创建 Paseo 目录，也不生成或改写 `.paseo/config.json`；Home 不提供 Paseo 配置模板。
启动 Codex 或 Paseo 前只准备空的 `CODEX_HOME` 目录，因为新版 Codex 要求显式指定的
目录已存在。实际运行采用应用默认值或用户已有配置，不再由模板默认关闭听写；
配置管理留待重新设计。
只有 `check_paseo_home.py` 在临时 HOME 中写入测试配置，关闭 relay、听写和语音模式，并放入
用于检查保留行为的设置；这份配置不会安装到用户环境。
Home 本身不声明 Paseo 的 Shepherd 服务；独立服务账号可按
[系统启动接入](system-start-guide.md)由宿主提供服务管理。

临时检查不覆盖目标账号的 Home 激活、真实 Codex 编辑、客户端配对、无登录启动，
也不覆盖更新与回滚后新旧进程的行为。这些须在部署侧另行验收。
