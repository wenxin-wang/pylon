# 可选浏览器 Home

领域：[guix-packages](../../guix-packages.md)。Home 部署和应用运行在
[guix-profile-composition](README.md) 项目验证，证据只记在 [TODO](TODO.md)。

`browser-home.scm` 在精简 Home 上增加 agent-browser 0.45.0、`browser-profile`
和 `~/.agents/skills/agent-browser/SKILL.md`；原 `home.scm` 仍可独立使用。
软件来自固定 channel、上游哈希和本仓库声明，不下载 Chrome for Testing，
不导入其他用户的浏览器身份。

## 构建和切换

先构建，在临时 HOME 中检查实际页面、截图、WebGL 和 dashboard 画面流：

```sh
guix time-machine -C env/guix/channels-lock.scm -- home build -L src/guix \
  exp/261203-guix-profile-composition/browser-home.scm
python3 exp/261203-guix-profile-composition/browser-check.py \
  --generation /gnu/store/RETURNED-HOME \
  --output /tmp/pylon-browser-check
python3 -m unittest discover -s test/python/pylon -p test_browser_profile.py
```

输出目录必须不存在；检查只访问 `https://example.com`，不使用登录快照。
`report.json` 记录渲染器、真实帧大小、dashboard 命令是否保留页面状态和清理结果，
失败输出留在编号日志及 `dashboard-exec.json`。
运行浏览器需要联网及用户 namespace；命令 sandbox 可能隐藏 GPU 或阻止联网，
不能据其失败判断宿主情况。检查应在获准运行浏览器的环境中执行。

目标用户部署获授权后，以该用户执行：

```sh
guix time-machine -C env/guix/channels-lock.scm -- home reconfigure -L src/guix \
  exp/261203-guix-profile-composition/browser-home.scm
```

按[目标用户指南](target-user-guide.md#更新回滚与宿主接入)保留运行代际的 GC root，
等 session 空闲后显式停止、通过新入口启动 Paseo。Home 激活不会切换运行进程；
新建 Codex session 才能可靠发现新 skill 和工具。回滚到精简 Home 时同样需要显式
切换服务；浏览器任务应先完成或停止。Home 回滚不删除浏览器身份、快照或任务数据。

## 日常维护的文件

源码统一放在 `~/src/pylon`，固定到部署所用提交；仓库内不放日志、身份或配对材料。
Home 声明是该检出中的 `exp/261203-guix-profile-composition/browser-home.scm`，
`~/.local/bin/paseo-home` 是 Home 安装的运行入口。

部署侧的记录放在 `~/.local/state/pylon/`：

- `deployments/`：每次部署的源码提交、channel、Home 代际、构建与检查日志。
- `current`：指向当前部署记录；实际运行代际还需与 Home 和 worker 环境核对。
- `gc-roots/`：显式登记的代际保留；不能只移动 symlink 而不更新 Guix 的登记路径。
- `paseo-launch.log`：部署侧启动脚本的输出；Paseo 自身日志仍在 `~/.paseo/`。
- `archive/`：迁出家目录顶层、仍需保留的旧配置。
- `README.md`：部署侧填写的实际启动、停止、状态、回滚命令与当前选用的部署记录。

监听设置和启动脚本留在部署侧。Home 激活不会重启 Paseo；完整停止后，从新 Home
启动才能切换运行环境，`daemon restart` 会保留 supervisor 的原启动环境。
独立服务账号接入 System Shepherd 后，维护停机与启动由管理员通过 Shepherd 操作；
步骤见[系统启动接入](system-start-guide.md)。

`pylon-acceptance-workspace/` 只用于验收；`pylon-acceptance.*/` 保存当时的记录，
都不是日常工作目录。已有部署迁出这些目录时，先把新的运行日志和 GC root 放到
正式位置，核对旧进程及其子进程退出。若人要求先测试再清理，保留原验收目录和
GC root，等人确认后再处理；其中可能含配对材料，不能提交到公开仓库。

## 浏览和登录

Paseo 启动的 agent 已使用所选 profile 的 PATH。人在 SSH 终端中可先进入同一环境：

```sh
~/.local/bin/paseo-home shell --noprofile --norc
```

在这个 shell 里，公开网站无需预先登录：

```sh
browser-profile create
# 使用返回的 TASK_ID：
browser-profile run TASK_ID open https://example.com
browser-profile run TASK_ID snapshot -i
browser-profile run TASK_ID screenshot /tmp/page.png
browser-profile finish TASK_ID
```

每个任务使用独立副本，任务变更不会回写登录快照。状态位于
`~/.local/state/agent-browser`：`identity/` 保存人的持久登录，`published/`
保存已发布快照，`tasks/` 保存任务副本。普通用户直接运行，没有进程间的 profile
隔离；以该用户运行的程序能读这些数据。只发布允许该用户的 agents 使用的账号，
不把 profile、cookies、登录 URL 或私密截图放入公开仓库、聊天或工具输出。
任务在磁盘保留到 `finish`；浏览器空闲 30 分钟退出后可用相同任务 ID 重新启动。

默认 Codex workspace sandbox 会把上述状态目录设为只读，因此 `create`、`run` 和
`finish` 需要针对具体命令审批后在该 sandbox 外执行；不因此把整个 session 改成
Full Access。状态目录、网络和 GPU 都在获准命令的访问范围内。

需要持久登录时由人操作：

```sh
browser-profile login https://SITE
browser-profile dashboard start --port PORT
# 在 dashboard 登录，完成后：
browser-profile publish
```

发布会关闭身份浏览器并生成新快照。之后新建的任务使用新快照，已有任务保持原副本。
agent 不代人登录或发布。没有发布快照时，任务从空 profile 开始。

## 查看或接管浏览器

Chromium 在私有 Cage/Wayland 显示上以 headed 模式运行，不要求用户桌面登录。
可用 render node 时采用硬件 Vulkan；没有 render node 时允许 SwiftShader。
GPU 是否实际使用，以页面的 WebGL renderer 为证据。Noto、CJK、emoji 和
Liberation 字体随包提供。

dashboard 使用空闲 loopback 端口，展示现有的 `task-TASK_ID` 或 `role-identity`。
本机打开 `http://127.0.0.1:PORT`；远端先在人的电脑建立转发：

```sh
ssh -N -L 4848:127.0.0.1:PORT TARGET_USER@HOST
```

再打开 `http://127.0.0.1:4848`。dashboard 没有额外登录保护，不能公开监听或代理。
交接前由 agent 验证 session、同步 viewport，并收到实际画面帧；只有启动提示
不能作为就绪证据。人操作时暂停自动化，直到人明确让 agent 继续。
`browser-profile dashboard stop` 只停止 dashboard，不关闭浏览器。

本例不提供随系统启动的浏览器服务；浏览器和 dashboard 都按需启动。结束任务用
`finish`，清理旧快照前确认没有正在复制它的任务；不对运行中的 profile 做复制或删除。
