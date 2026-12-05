# 新用户的 Codex/Paseo 环境设计

本例采用独立于 System 部署的精简 Guix Home，向新的普通用户提供 Codex CLI 和
Paseo。通用组合边界见 [profile-design](../../../resources/guix-environment-composition.md)，验收与进度见
[README](README.md#近期新用户的裸运行-agent-环境)和 [TODO](TODO.md)。
公开文档以通用参数描述主机和账号；原型的构建与检查入口见
[原型用法](../../../guix-packages/home-check-guide.md)。

## 软件与配置

软件装进 Home 管理的 `~/.guix-home/profile`，首例不额外创建另一份应用 profile。
Home 声明负责所选包和运行入口；本轮暂不管理 Paseo 配置。它不加载现有用户的 Home，
不继承原有的 contained-agent、Guix 应用容器或 Paseo broker 启动链。
Codex 自身的权限检查不因去掉额外容器封装而关闭。

首例显式声明以下软件和工具；各项验证的范围与证据见 TODO：

| 内容 | 用途与取舍 |
|---|---|
| Codex CLI、Paseo | 本例明确要求的软件；固定包与 channel 版本 |
| `bash`、`coreutils` | shell、基本文件操作，以及 Paseo CLI 启动脚本调用的 `env`、`dirname`、`readlink` |
| `git` | 仓库、worktree 和 diff 操作 |
| `nss-certs` | CA 证书集合；入口明确提供 Node、Git 和其他程序使用的证书路径 |
| `openssh` | 需要 SSH 访问仓库或其他主机时再加入，首例不默认引入 |

共享库、包内解释器和 helper 由对应包定义携带，不逐项抄进 Home 的包列表。
首例使用 pylon 的 `(pylon packages llm)`，Codex 和 Paseo 的版本、来源和构建方式
都在本仓库维护，不 import uraj 的模块，也不继承 PantherX 或 Shikanox 的包。
Codex 带有匹配版本的 Code Mode helper，并传播 workspace sandbox 运行时需要的
`bubblewrap`；Paseo CLI 使用包内的 Electron，不另装 Node。
Paseo 的 terminal worker 需要 `ps`，桌面 sandbox probe 需要 `unshare`、`findmnt`，
由包定义的 `procps`、`util-linux` 传播依赖通过所选 profile 的 PATH 提供；Home
直接选择该包，不再另写继承包修补这个运行依赖。
其他开发工具按真实任务增加；旧环境的 broker、凭据代理和进程工具不自动成为本例
的依赖。

可选 `browser-home.scm` 复用这个 Home，增加 agent-browser、管理任务和登录快照的
`browser-profile`、私有显示及运行 skill；原精简 Home 不带入浏览器闭包。版本固定、
使用与数据边界见[浏览器用法](../../../guix-packages/browser-guide.md)。这项扩展不为普通用户增加容器隔离。

Home 从没有个人配置的 HOME 开始部署，运行后会产生应用自己的状态。Paseo 身份、
可变配置和会话，以及 Codex 登录，由该用户单独持有；Home 不把这些材料导入 store。
应用会写的配置文件保持可写，不用只读 store 链接替代整个可变配置文件。
本轮不提供 Paseo 配置模板，也不在启动入口中创建或改写 `.paseo/config.json`；
配置管理留待重新设计。应用自行创建其运行状态，已有配置由应用和用户管理。
临时检查所需的语音关闭配置由测试脚本在临时 HOME 中准备，不安装进 Home。

## 手动启动与宿主接入

先构建并以目标用户部署该 Home，显式准备它的运行环境，前台执行
`paseo daemon run`。Paseo 的 Codex provider 必须解析到本 Home profile 中的 Codex，
不调用旧沙箱 launcher。固定版本默认从 PATH 发现 Codex；原型的
`~/.local/bin/paseo-home` 入口先解析 Home 代际，只把它的 `profile/bin` 放入 PATH，
准备 HOME、shell、证书和应用状态路径，再前台执行指定程序。手动运行用
`paseo-home paseo daemon run`；`check` 子命令列出所选代际和路径。

手动和开机启动明确同一组输入：用户、HOME、工作目录、Home profile 路径、必要的
环境变量，以及由部署侧确定的监听端口、认证和连接方式。入口在启动时选定本次
Home 代际；程序缺失时报错，不借用已有用户或系统环境里的 Paseo。

本例的独立服务账号由 uraj 的 System Shepherd 以该普通用户运行同一入口。宿主只记录
账号、运行时路径和起停规则，不把该 Home 的声明或软件派生嵌进 System。
Home 在本例负责软件和运行入口，不再同时用 Home Shepherd
管理 Paseo。Guix Home 默认的登录启动机制不能单独保证无登录的开机运行。

创建账号和添加宿主服务仍需一次 System 配置变更。Home 须先由独立部署入口装好，
System 不负责自动补装。服务管理和部署检查见[系统启动接入](../../../guix-packages/system-start-guide.md)。
交互主机的统一服务归属与桌面会话取舍仍待人决定，本例不推广到这些主机。

## 更新与验收

更新用 `guix home reconfigure`，回滚用 `guix home roll-back`，只处理这个用户的
Home；无需 system reconfigure 或其他用户的 Home reconfigure。由宿主管理的 Paseo
在选定时间显式停止、重新启动并验证连接，软件更新不自动打断其 session。
回滚不还原应用数据；服务停止前保留它正在使用的 Home 代际及 GC root。

构建与临时 HOME 检查通过后，在目标账号上取得客户端连接、真实 Codex session、
重启后状态保留、更新和回滚的证据。自动启动方便就接，不方便不阻塞手动用法。
先记录各项操作实际涉及的范围和耗时，不以拆出额外 profile 作为验收条件。

本例之后，若部分软件需要独立于该用户其余软件升级，再从 Home 拆出独立 profile。
contained-agent-v2 继续按它自己的部署与隔离需求选用组合方式。
