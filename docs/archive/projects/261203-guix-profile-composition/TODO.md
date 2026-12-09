# guix-profile-composition 进度

状态：已完成（12/05），已归档。

验收结果：[新用户的裸运行 agent 环境](README.md#近期新用户的裸运行-agent-环境)。
组合约定已交给 [v2 部署设计](../../../projects/261126-contained-agent-v2/box-design.md#从首例复用的约定)，
下一步回到 [v2 第 2 步](../../../projects/261126-contained-agent-v2/TODO.md)，按其当前交接继续；
v2 的独立 profile、用户服务、隔离和 v1 并存仍须自己的实测。

## 首例验收汇总

以下汇总已有实机证据；详细过程见后面的第 4—6 步，未用本轮文档整理替代实机验收。

| README 验收标准 | 结论与证据 |
|---|---|
| 固定输入、独立部署、版本与代际可查 | 通过。第 4 步从新用户 HOME 部署；最终浏览器 Home 第 4 代，Codex 0.174.0、Paseo 0.19.1、agent-browser 0.45.0，channel 与包来自固定输入。见 [#70](https://github.com/wenxin-wang/pylon/pull/70)、[#71](https://github.com/wenxin-wang/pylon/pull/71) |
| 真实编辑与命令、重启保留身份和会话 | 通过。第 4 步实际写入与续写文件、执行命令并核对结果；Paseo 重启后原 session、登录和配置保留。缺少 bwrap 的首次失败已补齐依赖并在默认 sandbox 重验。见 [#70](https://github.com/wenxin-wang/pylon/pull/70) |
| 独立 Home 更新回滚、显式切换、其他服务保持 | 通过。第 6 步以浏览器闭包进行更新、回滚和再次部署，在原 session 验证文件与命令；只 reconfigure 目标 Home，核对运行代际、状态保留及其他用户进程。耗时使用已有缓存，不构成性能比较。见 [#71](https://github.com/wenxin-wang/pylon/pull/71) |
| 宿主按账号和路径接入，验证无登录启动 | 通过。第 5 步只按运行路径接入 System Shepherd；无登录停止、启动、SSH 断开后运行及默认启动配置检查通过。正式宿主声明见 [uraj #113](https://github.com/wenxin-wang/uraj/pull/113)，说明和复核见 [#76](https://github.com/wenxin-wang/pylon/pull/76) |

整机冷启动未验证，留待部署侧下次正常重启时按[系统启动指南](../../../guix-packages/system-start-guide.md#验收)
记录；它不是本次 README 的必需验收项。图形客户端使用由人报告，未自动操作图形客户端。
无登录启停后没有再次发起模型 turn 或重做 Home 回滚；对应证据分别来自第 4、6 步。
语音、桌面 GUI、跨交互主机服务归属与 v2 容器安全边界不在首例已通过的结论内。

## 步骤与证据

1. ~~定义首例与部署边界。~~ 文档完成，通用设计见 [profile-design](../../../resources/guix-environment-composition.md)，
   首例见 [codex-paseo-design](codex-paseo-design.md)；
   初版 PR [#54](https://github.com/wenxin-wang/pylon/pull/54)。已核对 Guix/Shepherd 文档和
   uraj `1e434fd433fb872225f2d20cca9df174ff278d77` 的包与服务实现：Codex、Paseo 有包
   定义，原 Paseo 服务绑定 Home、broker 和容器，不能直接复用为本例。System Shepherd
   可指定用户、工作目录和环境变量；只引用启动路径能否满足实机运行尚未验证。
   12/03 人确认首例采用独立于 System 的精简 Home，分开通用与首例设计，并列出
   待验证的辅助工具候选；不再把“无需该用户自己的 Home reconfigure”作为验收条件，
   修订见 PR [#65](https://github.com/wenxin-wang/pylon/pull/65)。
2. ~~制作最小 Home。~~ PR [#67](https://github.com/wenxin-wang/pylon/pull/67)，原型放在
   [项目工作目录](../../../../env/guix/home/)，用固定 uraj 提交的
   三个包模块和八个 channel 构建；六个用户包之外，给 Paseo 继承包补上提供 `ps` 的
   `procps` 传播依赖。临时 HOME 中验证了 CLI 版本、Code Mode helper、环境与证书
   路径、Git 初始化、缺失 Home 失败、Codex provider 可用且解析到所选代际、terminal
   worker 启动、可写配置保留及 SIGTERM 正常退出。未复制登录或个人配置；关闭语音
   模型下载。复现见[原型用法](../../../guix-packages/home-check-guide.md)，证据与限制见
   [构建检查记录](home-prototype-measure-20261203.md)。channel 集合尚未裁剪，也未
   从空缓存重建全部依赖。12/04 人要求正式维护首例所需包，现行用法改为下一步的
   pylon 自有模块，初版记录保留为当时证据。
3. ~~迁入并登记 Guix 包维护。~~ PR [#67](https://github.com/wenxin-wang/pylon/pull/67)。
   Codex、Paseo 和 Chromium wrapper helper 来自公开 uraj
   `1e434fd433fb872225f2d20cca9df174ff278d77`，迁入 `src/guix/pylon/packages/`；
   迁移与验证见 [包模块检查记录](pylon-packages-measure-20261204.md)。Codex 在 pylon
   直接固定发行包与 Code Mode helper，Paseo 自身声明 `procps` 传播依赖；只需
   `env/guix/channels-lock.scm` 的 Guix、Nonguix 两个 channel。
   Home 直接 import `(pylon packages llm)`，验证脚本不再接收 uraj checkout 或导出
   uraj 模块。构建与原有临时 HOME 检查通过。12/04 人确认
   [guix-packages / operate](../../../guix-packages.md)，影响范围限于包的获取、构建、更新
   与重建旧版本；主机部署和服务接入继续在本项目验证。
   同日按人要求更新 channel 锁文件与 Paseo：采用 guix-pull-ready 返回并与 Nonguix CI
   核对的 Guix `75f5915`、Nonguix `c34986e`，Paseo 更新到 0.19.1；Toys 暂未搜到
   Paseo，继续维护本地包。独立包构建、Home 构建及原有运行检查全部通过，见
   [更新检查记录](paseo-update-measure-20261204.md)。这仍是部署前的构建与运行验证，
   不代表已完成第 6 步的实机更新与回滚。
   同日继续按人要求将 Codex 与匹配 helper 更新到 0.174.0，并移除 Paseo 配置模板和
   入口的首次复制逻辑；测试脚本自己准备临时配置。入口只保留新版 Codex 必需的空
   `CODEX_HOME` 目录准备，不创建 Paseo 配置。构建、无配置写入检查和原有运行检查
   通过，见 [Codex 更新检查记录](codex-update-measure-20261204.md)。
   同日按人确认，将 `util-linux` 与 `procps` 一起声明为传播依赖，删除
   `patch-sandbox-probe`，不再逐处改写上游命令调用；运行时启用所选 profile 的 PATH。
   包独立构建与临时 HOME 检查通过，新增检查确认 `ps`、`unshare`、`findmnt` 均从
   本代际 profile 解析并成功执行；构建产物保留上游 `unshare`、`findmnt` 调用。
   Codex provider、terminal worker、配置保留及 SIGTERM 退出检查继续通过；GUI
   sandbox 的实际行为仍未验证。复现见[原型用法](../../../guix-packages/home-check-guide.md)。
4. ~~跑通目标用户。~~ 在部署侧准备普通账号和专属 HOME，独立部署该 Home，手动启动 Paseo，
   单独完成配对和 Codex 登录，取得真实 session 与重启后状态保留的证据。公开记录
   只写可复用结论，不带入主机配置或身份材料。
   部署前步骤已整理为[目标用户部署与验收](../../../guix-packages/paseo-home-guide.md)。12/04 复核 #67
   合入提交 `635c218` 已包含 Codex 与 helper 0.174.0，无需重复升级；官方发行说明
   还列出了 sandbox 路径检查、恢复会话权限和 `codex exec` 审批策略修复，见
   [官方 changelog](https://learn.chatgpt.com/docs/changelog)。
   在未修改包与 Home 输入的情况下重跑锁定原型检查，报告为 `passed`，Home 为
   `/gnu/store/5cbsqm4vznchvyn6nsl68w6qvnc44s74-home`；确认 CLI 为 Codex 0.174.0、
   Paseo 0.19.1，provider、运行依赖、配置保留和 SIGTERM 退出检查继续通过。
   指南命令已对照锁定 Guix Home 及已构建软件的 `--help`，见 PR
   [#70](https://github.com/wenxin-wang/pylon/pull/70)。
   同日目标账号和 SSH 就绪后，以普通用户从 `635c218` 和同一锁文件完成独立
   `home build`、`home reconfigure`；Home 为第 1 代，与上述本机产物路径一致，
   两个 CLI 版本也一致。首次 channel 获取的 Git 索引耗时较长，复用本机已有的
   公开源码 Git 缓存后继续执行；Guix、Nonguix 的提交签名校验正常通过，未关闭认证。
   channel 环境准备好后，Home 构建（含已配置 substitutes 的查询与下载）109 秒，
   激活 6 秒；计时使用已有缓存和 substitutes，首次 channel 环境准备另计。
   手动启动前登记运行代际的额外 GC root；daemon 使用独立 loopback 监听，Codex
   provider 解析到所选 Home 的程序，`ps`、`unshare`、`findmnt` 均从该 profile
   解析并成功执行。部署侧单独准备可变应用配置，启动前后配置字节一致；状态目录
   权限为 0700、配置为 0600。一个使用独立客户端状态的 CLI 通过指定的 TLS relay
   读到了该 daemon。既有用户的 Paseo PID、启动时间与监听仍在；目标主机的操作
   只涉及该用户的 Home。端点、身份、配对材料和完整日志只留在部署侧。
   同日人完成目标用户独立登录并报告客户端可用。通过 Paseo CLI 在专用空 Git 仓库
   创建真实 Codex session，写入 `hello-pylon` 加换行，实际执行 `cat`、
   `git status --short` 和 `codex --version`；核对文件字节和工具退出码。Paseo 重启后
   在原 session 追加 `continued`，文件、登录和会话保留。
   首次命令因缺少 `bubblewrap` 经单次审批在 sandbox 外执行，不能据此断言默认
   sandbox 可用。已把 `bubblewrap` 声明为 Codex 的传播依赖，锁定 Home 构建及
   原型运行检查通过，新增 `bwrap` 路径和版本检查；产物为
   `/gnu/store/gsw6im9cf5hw2gfg5p0kxi0fhjbqvr5m-home`。以目标用户激活后，先给独立
   验收 turn 显式选择新 profile PATH，成功在默认 workspace sandbox 写入并读取
   `sandbox.txt`、执行 `bwrap --version`，没有审批或提权。等其他 session 空闲后
   完整停止并通过新入口启动 Paseo；provider 指向新代际，身份、配置和登录文件的
   SHA-256 一致，原会话再次在默认 sandbox 读取验收文件并执行 `bwrap --version`。
   完整工具记录和身份材料仅留部署侧，见 PR [#70](https://github.com/wenxin-wang/pylon/pull/70)。
5. ~~验证宿主接入。~~ 12/04 人授权独立服务账号使用 System Shepherd，宿主变更见
   [uraj #113](https://github.com/wenxin-wang/uraj/pull/113)，使用见
   [系统启动接入](../../../guix-packages/system-start-guide.md)。宿主只引用目标用户已部署的运行脚本，
   不引用其 Home 或软件派生；显式设置普通用户、组、HOME、工作目录和基础 PATH，
   前台运行并自动重启。启动脚本登记当前 Home 的运行 GC root，不获取 channel，
   不构建软件，也不依赖源码检出。空环境启动检查、临时 root 登记及缺失 Home 的
   失败检查通过，临时 root 随后移除，原运行 root 保留。
   宿主基线与修改后 System 均构建成功；既有 Paseo 服务测试 25 项通过，生成的
   服务在隔离 Shepherd 加载通过。原系统与新系统的软件 profile、etc 及 Home
   产物一致；服务与启动配置改变。宿主求值仍包含既有 Home 声明；首次目标机
   reconfigure 因部分旧输入已回收而进入补建，在激活前取消，未把目标 Home 纳入
   System。libssh 的 agent 认证失败后，改经标准 SSH、现有部署账号权限执行 Guix
   生成的系统切换、bootloader 安装及 Shepherd 升级程序，未修改 SSH 认证政策。
   最终系统第 100 代为 `/gnu/store/6y4q87yd8k0g5r3vwnp6r486fc5np8zz-system`，
   已核对默认 GRUB 项、启动服务定义和自动启动列表。System 激活执行了既有用户
   的 Home 激活，激活记录变化，Home 路径不变；不能声称没有激活其他用户 Home。
   接管初次尝试误把 `closed` 当作忙碌状态，外层未在检查失败时停止，提前拉起的
   服务因原手动进程仍在而触发重启限制；随即停用新服务，原进程保持可用。修正
   检查与失败退出后，等 session 处于 idle/closed 且无后台工作，停止手动进程再
   启动系统服务。最终单独停止、启动以及断开 SSH 后继续运行均通过；启动时目标
   用户无登录会话，主进程父 PID 为 1，UID/GID 为目标普通用户，未依赖用户 Shepherd。
   配对身份、配置与 Codex 登录文件哈希、会话 ID、Home 第 4 代保持一致，Codex
   登录有效且 provider 可用；其他用户的 9 个 Paseo 进程 PID 与启动时间未变。
   首次读取状态早于 daemon 就绪，保留失败记录，等待就绪后的完整复核通过。
   部署包装脚本曾把私有日志用的 `umask 077` 继承给 root 激活，导致系统 SSH
   公钥和 hosts 等文件仅 root 可读，管理公钥认证中断；目标用户自己的 SSH 和
   Paseo 仍可用。人恢复公钥文件读取权限后，已用 `022` 重新激活，修复 hosts、
   公钥和启动配置权限，普通用户读取与管理 SSH 复核通过；包装脚本和部署说明已
   修正。应用服务自己的 `077` 保留。完整失败日志、修复及验收证据留在部署侧。
   正式说明更新为系统服务管理，维护须先由管理员停止服务，再更新目标用户 Home。
   本轮没有重启整机、重做 Home 回滚或发起模型 turn，未验证冷启动与语音功能。
   12/05 人报告 uraj #113 已合入并部署，合入提交为 `0b2f487`。只读复核确认宿主
   已到 System 第 101 代，仍解析到上述同一系统产物；Paseo 主进程、supervisor
   和 worker PID 均保持，服务启用自动重启，连接与 Codex provider 正常，目标 Home
   不变。管理公钥 SSH 和相关系统文件读取正常。Shepherd 已登记重配后的服务替换，
   留待下次正常起停；本次复核没有重启服务或宿主，冷启动验收仍未完成。
6. ~~验证独立维护并收尾。~~ 目标用户的 Home 更新、回滚与显式服务切换通过，
   运行代际的 GC root、应用状态和现有服务保留；维护只涉及该用户的 Home。
   操作范围与耗时见下，可复用约定已交给 v2；其他服务的推广另定阶段。
   12/04 按人要求加入可选浏览器 Home，作为不同软件闭包的实机更新用例，见 PR
   [#71](https://github.com/wenxin-wang/pylon/pull/71)。
   agent-browser 0.38.2 的包、`browser-profile` Python 工具、私有显示与字体配置及
   生命周期测试，迁自公开 uraj `1e434fd433fb872225f2d20cca9df174ff278d77`；
   改为 pylon 路径，允许未发布快照时创建空任务，保留 dashboard 清理启动默认值的
   修复。运行 skill 改述普通用户的持久状态与人操作的登录发布，未引入任何既有身份。
   包独立构建、浏览器 Home 构建、10 项生命周期测试和 skill 格式检查通过。
   最终 Home 为 `/gnu/store/mg3dj8q44ks0v1mq0p7p267cnr65xrb5-home`。
   [browser-check.py](../../../../test/python/pylon/skill/check_browser_home.py)
   在本机和目标主机的独立临时 HOME 均通过公开页面、交互快照、PNG 截图、WebGL、
   dashboard session 与实际画面帧检查，清理均通过。目标主机渲染器为 Intel Vulkan，
   实际帧 48696 字节；本机为 AMD Vulkan。没有测试网站登录或发布真实快照。
   目标用户从精简版第 2 代更新到浏览器版，登记运行 GC root，等 session 空闲后
   显式切换服务；通过 worker 环境确认运行代际。再切回第 2 代并重新启动，浏览器
   命令和 skill 撤下，Codex 的 `bwrap` 仍可用；在原 session 中实际读取未改变的
   `acceptance.txt` 并执行 `bwrap --version`，退出码为 0。随后重新部署并显式切换到
   最终浏览器 Home。以上只执行目标用户的 Home 操作，没有 System reconfigure。
   最终一次构建 8 秒、激活 7 秒，回滚激活 2 秒（UTC 时钟计时，分辨率 1 秒，使用
   已有缓存与 substitutes）；这些数值不包含服务停启、模型 turn 或第一次冷构建。
   身份、配置和登录文件 SHA-256 在浏览器切换前后一致；完整日志仅留部署侧。
   新建真实 Codex session 后，自动发现安装的浏览器 skill，完成空任务创建、
   `https://example.com` 导航、交互快照、PNG 截图及 `finish`。默认 workspace sandbox
   对浏览器状态目录只读，逐条具体命令审批后执行，未切到 Full Access。复核 PNG
   文件头、任务目录已删除、未创建持久身份或快照；最终 Codex 登录仍有效，Paseo
   worker 使用最终 Home，relay 已重新连接。
   同日 #70 合入后，按人要求将 #71 改基于 `main`，agent-browser 从 0.38.2 更新至
   [最新稳定版 0.45.0](https://github.com/vercel-labs/agent-browser/releases/tag/v0.45.0)。
   源码标签为 `f0a98351ec920bd826b22c98dacf8414f04b9832`，同步更新源码 NAR
   与静态发行包哈希；下载后二进制 SHA-256 为
   `2f546d64dcf5faca94b8b98effa78233ffe25de1d7b78c8392ac444e6e9858b3`，
   与官方 release asset digest 一致。`--version` 为 0.45.0，`skills get core`
   与该标签的 `skill-data/core/SKILL.md` 字节一致。独立包、浏览器 Home 构建通过，
   新 Home 为 `/gnu/store/rvqza5rnb9qxv6yhsxhg8cklgnrgmghr-home`。
   10 项生命周期测试通过；本机独立临时 HOME 的公开页面、快照、PNG、AMD Vulkan、
   dashboard 48702 字节实际帧和清理检查通过。检查脚本新增 `/api/exec` 读取任务的
   临时 sessionStorage 标记，结果保留，CLI 报告复用浏览器、未重新启动；继续保留
   dashboard 清理启动默认值的修复。没有使用真实身份或发布登录快照。
   同时核对浏览器栈：现有 Guix `75f5915` 已提供 Chromium 156.0.8078.47、Cage
   0.3.1、Mesa 26.2.6；Guix 当前 master 的 Chromium 包版本也为 156.0.8078.47，
   guix-pull-ready 对浏览器栈的查询仍返回现有 Guix/Nonguix 提交，故本轮不改锁文件。
   [上游 Chromium](https://github.com/ungoogled-software/ungoogled-chromium/releases/tag/158.0.8127.107-1)
   已有 158.0.8127.107，但不等于 Guix 已提供相应构建。
   上述版本更新检查发生在部署前；先前实机更新、回滚和真实 Codex session 证据
   对应 0.38.2，后续部署记录见下。
   随后按人授权，将目标用户已有的干净检出迁至 `~/src/pylon`，固定到 `c62489d`。
   正式部署记录、手动启动输出和 GC root 放在 `~/.local/state/pylon/`；旧的顶层
   Home 配置移入其归档目录，字节与部署前备份一致。目标机从该检出构建同一
   `/gnu/store/rvqza5rnb9qxv6yhsxhg8cklgnrgmghr-home`，独立临时 HOME 的页面、
   快照、PNG、Intel Vulkan、dashboard 48696 字节实际帧、API 页面状态保留和
   清理检查通过。等 session 空闲后激活第 4 代，完整停止原 Paseo，再通过部署侧
   手动入口启动；worker 环境确认使用新 Home，CLI 为 agent-browser 0.45.0。
   原 4 个 session 保留，Codex provider 可用、登录有效；配对身份、Codex 登录与
   应用配置文件哈希不变。Paseo 每次启动会重新生成本地 `local-credential`，它不属于
   上述长期身份保留检查；已核对安装包的 `writeLocalCredential` 实现与启动调用。
   其他用户的 4 个 Paseo 进程 PID 和启动时间未变。原验收目录中 4 个 GC root
   当时保持原路径和目标，新增部署保留也未清理，按人要求先等客户端测试完成。
   部署侧 README 保存实际启动、停止、日志和回滚到第 3 代的命令。没有新增系统
   服务、修改应用配置、复制其他用户凭据或执行 System reconfigure；本轮未再次
   回滚或发起真实模型 turn，客户端和模型使用留给人测试。
   随后人报告已经使用且可用。核对目标账号没有使用旧 Home 的进程，没有验收目录
   的 cwd 或输出日志引用，当前 session 也不再引用验收工作目录后，删除原验收目录
   的 4 个额外 GC root 和正式目录的 2 个重复保留，只留下当前运行 Home 的 root。
   两个旧验收目录及旧指针文件迁入部署侧 `archive/`，保留私有材料和清理明细。
   Paseo PID、worker PID、当前 session、登录及配置不变；Guix Home 的代际链接
   未删除，仍可回滚到第 3 代，没有执行全局 GC。

   12/05 人报告 #76 已合入。对照上面的四项验收汇总，首例结果达到；通用组合边界
   移至 [Resources](../../../resources/guix-environment-composition.md)，操作指南和 Home
   示例保留在活跃位置，当前路径见 [README](README.md#使用入口)。实验目录的全部
   文件均仍有用途，分别迁入 `env/`、`src/`、`test/`，没有留下需要单独归档的工作材料。
   v2 的[复用约定](../../../projects/261126-contained-agent-v2/box-design.md#从首例复用的约定)
   明确了输入固定、唯一管理者、显式切换与 GC 保留；用户服务、主机 daemon 容器边界和
   v1 并存继续沿用 v2 自己的设计与验收。整机冷启动和跨主机服务归属的后续入口已保留，
   不为等待这两项而扩大首例或延后回到 v2。本轮不部署、不重启任何宿主或用户服务。

   路径整理后的锁定构建与原有临时 HOME 检查通过：精简 Home 为
   `/gnu/store/65f1dsz06w7bh12w0ibwva1vr1hbqrql-home`，浏览器 Home 为
   `/gnu/store/g1snsyjj0f9zdxczy5dz7b41qkm33ssd-home`。两个 Home 的软件 profile
   和启动程序均与迁移前解析到同一 store 对象；浏览器 skill 也相同。运行入口、GC
   root 脚本、浏览器检查和 skill 源文件与迁移前逐字节一致。精简 Home 的 CLI、
   运行依赖、provider、terminal worker、配置保留及 SIGTERM 检查通过；浏览器的
   页面、快照、PNG、GPU、dashboard 实际帧、页面状态保留与清理通过，另有 10 项
   生命周期测试通过。全仓文档相对链接及目标标题检查通过。临时检查没有配对、登录
   或发起模型 turn；这些结果只证明迁移后示例可用，不增加实机部署验收结论。
