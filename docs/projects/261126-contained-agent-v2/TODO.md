# contained-agent-v2 进度

状态：等人：批准 [system-dev 首次 Bot review 接入方案](bot-review-design.md#来源更新与临时运行)的宿主执行范围；真实模型请求与 Bot review 尚未执行。

当前预期结果：[近期结果](README.md#近期结果)；验收标准与阶段范围仍有
[待定项](README.md#待定)，迁设计按已有约定继续。

当前：围绕[本轮 Bot review](README.md#近期结果)准备宿主接入与真实凭据验收，
先接入人确定的系统开发盒子 `system-dev`，开发与审查可在该盒内分别启动 session。
完成本轮后再验新 Workspace 的仓库操作与补授权；共用分发、服务访问和部署审批保留各自
接入与验收，第 1 步的其余范围和请求细节仍未定。

12/10 继续准备 [system-dev 首次 Bot review 接入方案](bot-review-design.md)：
本轮只推进已审阅的来源授权并运行单盒前台凭据进程，复用既有 HOME、认证和临时入口；
宿主缺少的全局入口与 hook 不随本次来源推进安装。原先选定的进度更新 PR 已合入，
改以本接入方案 PR 为候选，启动前固定真实编号与完整 head，发布前再次核对仍打开且提交未变。
机器专属命令在执行环境准备，不进入公开仓库。宿主来源更新与临时进程仍须按具体方案取得批准；
真实模型请求、首次信任、App 签发与 Bot review 尚未执行。
验证：Python 全套 127 项通过、无跳过；3 份 Markdown 的 187 个本地链接（含 89 个锚点）、
代码围栏与 `git diff --check` 通过。执行环境中的来源只读预检、已有快照文件一致性、
私钥与认证的文件归属和权限、入口脚本语法及所用 store 路径检查通过；这些检查未推进
宿主受管来源、启动凭据进程或签发 token。

12/07 正式凭据入口 [#89](https://github.com/wenxin-wang/pylon/pull/89) 已合入，合入树与
复审通过的 `8e7e689` 一致。人同意由 Bot 审查 agent 自己提交的 PR，本轮选用当前
仍打开且 head 已固定的 PR 作为目标，提交评论式 review。宿主运行和 GitHub 写入按以下顺序验收：

1. 在已定仓库范围内准备 `system-dev` 的授权，经人审阅合入；实际启动前核对宿主当前受管来源、
   待更新文件与来源批准记录。更新全局偏好、skill 链接和 hook 的影响范围，以及临时
   凭据进程的运行方案，须由人批准后执行。
2. 来源更新并通过盒子策略格式检查后，启动只服务 `system-dev` 的前台凭据进程，使用独立 socket
   目录；宿主私钥不挂入盒内。使用隔离的临时 HOME，把已批准的全局偏好和 skills 提供给盒内。
   本盒 Codex 已按人的选择复制宿主认证；由人完成项目和 hook 首次信任，再在盒内启动
   实际 coding agent session 并验证真实模型请求；这些输入尚未接好时，不开始 Bot review。
3. 由该盒内 session 读取凭据 skill，读取目标 PR、核对完整被审提交并审查变更；缺少凭据时
   按已定流程用 `acquire` 领取，再直接用原生 gh 提交评论式 review。保留该 session 的任务
   和命令记录，领取和写入失败时停止，不改用人的身份。
4. 从 GitHub 返回结果核对 review URL、Bot 身份、`commit_id` 与 `COMMENTED` 状态，
   保留盒内调用证据；独立 gh 命令复用已领登录。验收结束后停止临时进程并检查 socket 清理，
   已发 token 仍按原期限失效。

12/07 人选择 `system-dev` 从宿主复制 Codex 认证；12/08 要求接入配置和初始化流程，并确定
`copy-host` 为默认值，省略配置、空配置或省略字段时均采用。共用实现为 `pylon.agent.codex_auth`，
初始化配置 `codex.auth` 支持 `copy-host` 与显式选择的 `login`；
临时入口的 `init --box-config FILE` 自动处理，已有 HOME 可用 `configure-codex-auth`
显式应用，所选值保存到状态元数据。配置采用
[`system-dev.toml`](../../../exp/261126-contained-agent-v2/system-dev.toml)，现有 `system-dev`
已应用配置并返回 `retained`，保留本盒认证。普通进入和 rootfs 重建不读宿主凭据；
来源缺失或损坏、非文件存储、危险路径或运行中配置变更会报错，不自动切换登录方式。

12/08 人确认读取宿主 `config.toml` 可以跟随符号链接。此前 `system-dev` 的 `retained`
结果只验证已有认证保留，跳过了宿主读取；首次复制遇到符号链接配置会报 `ELOOP`，原测试
没有覆盖。现已跟随宿主配置链接并检查实际打开的目标是普通文件；断链、循环链接或无效配置
报错，`auth.json` 与凭据目录的链接处理保持原规则。

验证：Python 全套 127 项通过、无跳过，包含 14 项认证配置与复制测试。新增回归覆盖
相对配置链接、指向其他目录的绝对配置链接、链接目标的存储设置、无效配置与特殊文件，
以及断链和循环链接；修改前已复现正常配置链接被拒绝。
106 项首次使用离线检查通过，覆盖符号链接宿主配置、实际 CLI 默认复制、显式 `login`、已有 HOME 配置、错误回滚、
入口锁、真实 Codex 在两代 rootfs 中识别复制的合成登录，以及原有 GitHub 凭据集成。
固定清单快照的 58 项回归此前通过。需要无登录状态的测试显式选择 `login`，测试中的宿主认证
均为隔离的合成文件。
现有 `system-dev` 此前已复制真实 ChatGPT 文件认证，权限 `0600`；两次 bwrap rootfs
中的断网 `login status` 均识别成功、退出 0、清理通过。应用配置后再次断网检查仍识别
ChatGPT 登录，宿主和盒内认证文件均未改变，清理通过。没有复制宿主配置、会话或信任，
凭据内容未输出或加入 git；真实请求、token 刷新、项目与 hook 信任和 Bot review 仍待验收。
符号链接修复后，使用宿主当前配置和真实认证，在全新临时 HOME 中通过实际 CLI 初始化；
认证副本独立、权限 `0600`，断网原生 Codex 识别 ChatGPT 登录，已有认证保留时不读宿主。
宿主配置链接、配置内容和认证均未变，临时 HOME 与 rootfs 清理通过；检查仅输出布尔结果。
配置、命令与复制保留规则见[复用宿主 Codex 登录](home-init-design.md#复用宿主-codex-登录)。

当前仅完成接入准备与复制认证的离线识别检查；没有以 PR 合入、离线测试或人的审阅评论替代真实 Bot review。
只在临时盒子中运行 gh 发布预先写好的 review，只能验证凭据与发布身份，不能代替
盒内 agent 实际审查和使用 skill 的验收。正式 v2 入口仍未接成；临时入口首例通过后，
正式入口还须验证同一流程。真实等待超过一小时的续签和授权缩小后的平台行为仍待实测。
本轮通过后只完成 Bot review 首例，其余近期结果继续按各自的验收要求推进。

12/07 人确认签名采用 OpenSSL，并选择平常直接使用原生 gh/Git，缺少或失效凭据时
主动领取，缺少授权时再申请。宿主服务和客户端位于 `src/python/pylon/agent/`，统一入口为
`pylon github-credentials serve/acquire`：每次领取读取已接受来源的固定提交并核对本盒
授权，签发只覆盖目标仓库和明确权限；签发期间撤销、范围过宽、重定向和上游故障均拒绝。
删除逐命令 `run`、自写 Git helper、宿主 token 缓存与缓存失效协议。`acquire` 只向盒子
入口指定的临时 `GH_CONFIG_DIR` 写入短期登录，后续独立原生 gh 命令可复用；Git 使用
`gh auth setup-git`。领取失败清理上次登录，清理被沙箱拒绝时明确报错；拒绝环境覆盖、
不安全路径和覆盖其他登录。同一运行期间只有一份生效登录，切换目标须重新领取。
Review 第 1 轮修正取消领取误报成功并保留旧登录的问题：收到 SIGINT 后清理已确认受管的
旧登录，报告 `acquisition_cancelled`、返回 130；清理失败则报告 `login_cleanup_failed`、
返回 1。新增真实客户端子进程等待 socket 响应时收到 SIGINT 的两个回归用例，修改前均失败、
修改后均通过；独立原生 gh 验证旧登录不能再用，另验目录拒绝删除时明确报错。
Python 全套 113 项通过、无跳过（临时 RSA 签名、本地 HTTP、原生 gh/Git、不同安装与用途、
主动重新领取、撤销、并发签发、独立 namespace、两代临时运行、SIGINT 领取清理和 SIGTERM 服务清理）。
同时修复首次提供清单被段落拆开的表格及冲突说明，GFM 渲染后确认 13 行数据均在三列表格中。
首次使用入口另通过 84 项离线检查：新增凭据可跨独立命令复用，重建后不保留短期登录；
已有 HOME 的 Git 配置和 Codex 权限不由入口修改。Codex 0.174.0 的只读、网络关闭命令
沙箱拒绝领取；外层仍离线、内层领取命令临时获准写入和网络后可领取，之后的只读命令
可读取登录。没有放宽真实 session 权限，实际 GitHub 请求仍走网络审批。
测试只使用临时密钥和测试 token，没有真实 App 签发、GitHub 写入或部署宿主服务；
真实等待超过一小时的续签未覆盖。用法与恢复见
[GitHub 凭据入口](../../boxes/github-credentials-guide.md)，实现见
[#89](https://github.com/wenxin-wang/pylon/pull/89)。人已确认本轮 App 仅安装 pylon，
私钥按人的决定暂时保留。下一项准备来源授权，经批准更新宿主并确认临时运行方案与
review 目标，再取得真实 Bot review 的身份、提交与盒内调用证据。

12/07 人确认本轮先取得真实 Bot review。首版盒子策略格式检查已实现为 `pylon.agent.box_policy`，
`pylon skills update` 在批准后从同一固定提交的 Git 对象检查，合法首版策略可更新；
独立 `pylon box-policy check` 检查待审工作目录，并拒绝观察到的文件变化。非法字段、
类型、仓库名、链接、子目录、编码与 TOML 均拒绝，跨来源盒子重名不合并授权。
命令统一由 `bin/pylon` 进入，skills 更新与状态、移除使用 `pylon skills`，格式检查使用
`pylon box-policy check`；原有独立入口已移除。
命令串行更新多个来源，每个候选与其他来源的已安装版本比较；冲突来源保留上一版，
较早通过的来源不回滚，链接与 hook 安装须等所有来源通过。Python 全套 83 项测试通过，
覆盖首次克隆、更新拒绝后保留、固定提交、读取失败、文件变化、跨来源冲突及独立命令。
统一入口的帮助、错误参数与隔离 HOME 下的状态查询也通过；帮助和参数错误不写 HOME。
没有更新宿主真实来源或签发真实 App token；本次只完成 Bot review 的格式检查前置，
下一项接真实签发与盒内调用。人已提供真实 App，私钥投放与宿主运行仍待具体方案批准。

12/06 人要求继续此前暂停的 [#83](https://github.com/wenxin-wang/pylon/pull/83)，格式按已确认
的共用分发设计修订。首版仅定义 `version = 1` 和 `github.repositories`，缺省或空清单
不签发用于开发仓库的 installation access token（下文简称 App token）；盒子仍可创建
授权申请 issue。字段与后续实现验收见
[盒子策略首版格式](box-policy-design.md)。本 PR 只改文档，当前命令仍拒绝含 `boxes`
的候选提交，盒子策略格式检查、共用分发和真实凭据服务尚未接入。
人随后确认统一 App token 的英文名称与简称，相关活文档同步更新；用“盒子策略格式检查”
说明功能，分别写清领取 token、创建授权申请 issue、检查失败保留旧版和缩小清单后的行为。
来源更新说明明确：格式检查接入前，`boxes` 会阻止整次来源更新，与 v2 是否上线无关。
11 份 Markdown 文档的 316 个本地链接（含 144 个章节链接）、代码围栏与 3 个 TOML
代码块检查通过；14 个原有代码块逐字未变，`git diff --check` 通过。这些检查只验证文档，
不作为盒子策略格式检查或运行授权已经实现的证据。

12/05 人曾要求暂停 #83，边核对术语边重新审阅设计，相关修改已单独合入。
所有盒子共用相同全局偏好和 skills，盒子策略只区分资源授权，不再推进按盒选择、
默认清单继承与每盒覆盖。
本轮落实的名称与决定见 [README](README.md#决定)，分发设计和原型的区别见
[家目录初始化](home-init-design.md#agent-策略怎样提供)。运行命令和实验接口未变；
完整版本的发布、物理目录布局及旧版本清理仍待接入确认。
本轮 10 份 Markdown 文档的 280 个本地链接（含 116 个锚点）、代码围栏及 1 个 TOML
示例检查通过，`git diff --check` 通过。固定清单原型和已写定的实测记录保持原样，
这些检查不作为共用分发或运行中应用权限已经实现的证据。

12/06 人确认第二批用词：从已批准提交准备供盒子读取的策略文件，按具体动作说明文件更新，
用“初始设置”和“谁负责更新配置”，明确管理程序只更新自己创建的偏好和 skill 链接。
SSH 增量更新只增删宿主提供的 key，保留盒内自加 key；快照先准备完整，再替换 `current`
链接，运行中分次读取与旧 session 已加载内容仍按原有限制处理。
Guix 既有术语可直接用 profile、generation、GC root；分别核对当前选择和服务进程实际
使用的 profile/Home generation，应用数据另行保留。设计与领域文档同步采用这些用词，
具体规则见[家目录初始化](home-init-design.md#谁负责更新配置)与
[环境组合约定](../../resources/guix-environment-composition.md#更新回滚与回收)。
本轮只改文档，第 2 步实现继续暂缓。
9 份 Markdown 文档的 275 个本地链接（含 119 个锚点）、代码围栏及 1 个 TOML 示例检查
通过；14 个原有命令和配置代码块逐字比对未变，`git diff --check` 通过。固定清单原型与
实测记录未改；这些检查只验证文档，不作为正式分发或服务切换的运行证据。

12/06 人确认第三批用词：写清按配置执行哪些授权、何时再次校验格式或检查当前授权，
以及锁如何避免同时更新。文件内容用 SHA-256 值核对；凭据测试使用没有真实 GitHub
权限的测试凭据，接口与地址按用途命名，直接说明 Git 和 gh 怎样取得并使用测试凭据。
取凭据失败就报告并停止本次请求，不自动换用其他身份，不自动重试可能已经成功的写操作；未清理的
文件、仍有效的 token、仍打开的文件与尚未结束的会话分别说明。领域与设计文档已同步，
代码、命令示例与已写定的实测记录未改，第 2 步实现继续暂缓。
9 份 Markdown 文档的 279 个本地链接（其中 121 个指向章节）及 TOML 示例检查通过；
14 个原有命令和配置代码块逐字比对未变，`git diff --check` 通过。这些检查只验证文档。

12/06 人确认第四批用词，并要求先解释对象的用途和工作方式，再说明限制。凭据选择按
代码托管平台的域名、仓库和用途说明，用 `github.com` 及仓库名转换的例子解释输入；
调用者明确指定仓库和用途，实验分别写清验证范围与单次 gh 命令运行期间的 token 更新限制。
SSH 先说明专用 agent 与 `known_hosts` 怎样帮助登录和核对服务器，再解释宿主管理记录
怎样决定 key 的保留、添加、撤销和失败重试；各盒可用 key、目标及限制仍在接入时明确。
网络直接说明盒子能主动连接哪些地址，并解释宿主和盒内各自的回环地址。
具体说明见[家目录初始化](home-init-design.md#凭据的取得续期与撤销)、
[SSH 凭据](box-boundary-design.md#ssh-凭据)与[网络](box-design.md#网络)。
本轮只改文档，第 2 步实现继续暂缓。
8 份 Markdown 文档的 276 个本地链接（含 123 个章节链接）及 TOML 示例检查通过；
12 个原有命令和配置代码块逐字比对未变，`git diff --check` 通过。重命名章节保留旧锚点，
两份既有凭据实测记录的链接仍可用；实验代码与已写定的实测记录保持原样。

12/01 已定[包和用户服务的部署](box-design.md#包和用户服务的部署)：v2 用独立
Guix profile 和用户 Shepherd 服务运行，不等 uraj 的 system/Home 或其他模块迁移。
12/05 接收环境组合首例的[验收与交接](../../archive/projects/261203-guix-profile-composition/TODO.md#首例验收汇总)。
可复用边界在 [Resources](../../resources/guix-environment-composition.md)，v2 的接入约定见
[部署设计](box-design.md#从首例复用的约定)。后续按本页第 2 步的当前交接推进。
v2 的正式入口、版本切换、v1 并存与隔离仍待第 3 步验证；首例没有完成这些检查。

12/01 范围取舍：先接受现有 GitHub 方案的残余风险，保留已定保护；集中代码发布、分支
部署和平台迁移[以后再讨论](README.md#以后再讨论)，不作为当前实现和验收的前置条件。
盒子可放多个仓库，统一从远端 URL 或本地路径 clone；本地用
`--no-hardlinks --dissociate`。只导入已提交内容，需要带入的改动先提交，不要求先 push。
本地来源可省略 `target`，默认落到盒内同一绝对路径；路径允许 `~`，按盒子所属人的
HOME 展开后校验，确认摘要仍列实际来源和目标。
缺权限时向 agent-policy 提 issue，不在盒内另行 clone 策略仓库。实现与验收覆盖
[远端及本地 clone](box-design.md#生命周期验收)和
[权限申请通道](box-design.md#还没实测)。

12/01 服务访问范围已定为宿主电脑和同一局域网的手机；agent 返回可达链接，人不用
逐次配转发。原有只转到宿主 `127.0.0.1` 的设计不足，已补
[服务访问设计与验收](box-design.md#访问盒子里的服务)。Paseo v0.18.1 的桌面浏览器代理
不支持 routed host 和手机，不能代替路线 C 的发布入口；本轮只核对文档和源码，
局域网转发、页面和 WebSocket 尚未实测。

12/01 [仓库来源实测](repository-source-measure-20261201.md)：一次性原型的 9 项检查通过，
包括 btrfs 真正的 reflink、tmpfs 回退、源副本独立、失败清理、目标不覆盖和公开 HTTPS
clone。直接复制 linked worktree 会保留外置 `.git` 引用；目录复制按新决定不实现，保留
这份对比记录。正式 `box-manager`、真实盒子挂载和凭据链路尚未实现或验收。

12/01 [本地 clone 实测](local-clone-measure-20261201.md)：Git 2.55.0 的本地 clone 用硬链接
或普通复制，没有原生 reflink；`--no-hardlinks --dissociate` 能从 linked worktree 得到
独立仓库并保留当前未 push 提交，但不带未提交和未跟踪文件。人已接受这个边界，采用
统一 clone 的方案；真实盒子接入仍待第 3 步验证。

12/01 [审批通道和 sudo](box-design.md#审批通道和-sudo)已按人的新决定收窄：宿主和远端
统一走 SSH＋sudo，静态账号与规则由各主机配置管理分发，临时操作授权由共用审批后端
管理，范围内重复执行。临时命令不以 PR、store 打包或源码与 binary 对应认证为前置，
当前不另做通用特权代理。保留 passkey、静态页与 ntfy 的审批方向；记录用于追溯，不
证明行为安全。下一步在实现时先用一台测试机验证身份映射、规则部署、PAM 接入与 sudo
缓存、手机审批和连续调用；本轮只更新设计，没有修改主机规则、实测 SSH 提权或部署。

Guix store 打包保留为独立实验，见 [#53](https://github.com/wenxin-wang/pylon/pull/53)和
[12/01 核对记录](store-artifact-review-20261201.md)。
12/02 人关闭命令沙箱后，[真实构建实测](store-artifact-measure-20261202.md)的 7 项检查
通过，覆盖 daemon 核实的 GC roots、21 项依赖闭包、删除源码导出后的空环境执行与
调用者环境干扰；3 项本地检查和未登记链接的反例也通过。修正了旧脚本从客户端文件系统
枚举 root 而漏报的问题。真实盒子与宿主分别执行、独立重构建和来源认证仍未验证。
不作为 v2 当前实现或验收的前置；本次补齐证据后不继续扩展实验。
虚拟机方案已按人的要求暂缓，当前继续按容器原型推进，不作为本轮讨论或验收的前置。

uraj 的 11/15 原型已验证 Guix profile rootfs、嵌套 Podman、网络、reflink，以及不用 root
动态调整挂载和设备授权；KVM 仍要求主机用户在 `kvm` 组。路线 C 已用桌面 app 验证盒内
workspace、终端、文件和 diff，创建 agent 尚未验证；正式实现尚未开始。记录入口见
[README 的文档一节](README.md#文档)，设计结论在 [box-design](box-design.md)。

1. 迁设计并讨论：把 uraj 的 [v2 README][uraj-v2] 按节迁进 [box-design](box-design.md)，
   一节一个 PR，迁到哪节就讨论哪节。进行中。已迁：盒子怎么起、网络、文件怎么进盒子、
   访问盒子里的服务、盒子策略、运行中改授权、设备、Paseo 接盒子（路线 C）、agent 的
   GitHub 身份（自己的仓库用 App，公开贡献用机器账号；暂不给 CI 编辑权限）、
   [建盒子和删盒子](box-design.md#建盒子和删盒子)、
   [不用 Paseo 时怎么进盒子](box-design.md#不用-paseo-时怎么进盒子)、
   [审批通道和 sudo](box-design.md#审批通道和-sudo)。
   生命周期的请求与确认摘要仍待定，见 [README 待定](README.md#待定)。
   app 仍保存的已删除盒子连接已定第一版手动清理，桌面和手机交互留到第 3 步实测。
   第 1 步接着讨论 [README 待定](README.md#待定)：近期验收范围、生命周期确认摘要和
   请求管理细节；SSH＋sudo 接入和审计存储结合原型细化。正式维护分工已确定，标准与
   影响范围见 [boxes](../../boxes.md)与 [skills](../../skills.md)，均为 operate。
   第 2 步继续细化接入，虚拟机暂缓。
   已知的坑见 [step-1-handoff](step-1-handoff.md)。
2. 盒子边界清单：进行中。[逐项清单](box-boundary-design.md)已核对 uraj `1e434fd` 的
   公共挂载、盒内家目录、四种 agent 的持久化、凭据、环境、设备与 socket；本次为源码
   核对，未重跑 v1 或启动 v2 盒子。v1 的 `~/.llm-memory` 实际可写，各 agent 的部分认证
   和记录写回宿主，不能直接把公共挂载清单当 v2 默认值。
   12/03 人认可 [#61](https://github.com/wenxin-wang/pylon/pull/61) 中的推荐方向，见
   [已定处理方式](box-boundary-design.md#已定的处理方式)：每盒持久 HOME、只提供获准
   agent 策略、先验证专用 SSH agent；PAT 仅给需要上游贡献且获准的盒子，浏览器登录按
   实际任务确定。正式初始化内容和真实管理目标的 SSH 接入仍需细化；没有新增实际部署授权。
   仍需列明可取公开贡献 PAT 的盒子；它不能沿用 App token 的每盒仓库范围和一小时有效期。
   12/03 [专用 SSH agent 实测](ssh-agent-measure-20261203.md)的 13 项检查通过：临时
   密钥验证不同 socket 的身份选择、客户端增删身份、同进程清空重载、部分加载失败后
   停止、密钥到期和进程重建；多次加载不是原子操作。其中全量重载的推论已被下述增量
   处理替代，原记录不改。
   12/03 人确认先在 [#62](https://github.com/wenxin-wang/pylon/pull/62) 实现增量更新。
   [增量实测](ssh-agent-incremental-measure-20261203.md)的 21 项检查通过，覆盖
   “宿主 A＋agent X → 宿主 B＋agent X”、约束替换、缺文件、加载与撤销失败、中断重试、
   同一专用 agent 一次只有一个宿主更新程序执行及进程重建；原有 13 项行为检查也通过。宿主只管理自己投放的 key，新增失败
   保留其他有效 key，撤销或管理状态无法核实时停止专用 agent。代码仍在 `exp/`，没有正式
   `box-manager` 或部署。
   12/03 [HOME 与 SSH 挂载实测](home-ssh-box-measure-20261203.md)：最小原型在 bubblewrap
   的独立 mount/PID namespace 中通过 21 项检查，包含独立 HOME、配置和 SQLite 数据跨
   rootfs 重建、受约束 key 的真实 SSH 认证、增量更新保留自加 key、信任文件原子替换与
   socket 重建。初始化清单见[边界设计](box-boundary-design.md#最小原型的初始化清单)。
   [#63](https://github.com/wenxin-wang/pylon/pull/63) 的[最终主机实测](home-ssh-box-host-measure-20261203.md)
   已由人在普通主机终端跑通：rootless Podman 的 21 项检查与最终清理全部通过，两次失败
   遗留目录也已清掉。未清理的目录和文件清单确认 Podman 退出时会重建调用人所有的存储锁目录，采用
   “映射内删除、Podman 退出后再删控制文件”的处理有效。SSH 工具选择、清理失败报告和
   退出时重建目录的 3 项本地回归也通过；先前故障与记录由最终实测链接保留。
   12/03 [Codex 跨重建实测](codex-home-measure-20261203.md)：真实 Codex 0.163.0 app-server
   在 bubblewrap 中通过 52 项断言及清理，验证项目与精确 hook 的信任、配置、真实 SQLite
   数据和 session 跨重建保留。新 session、手动压缩后与恢复旧 session 都向本地测试模型服务
   发送了新生成的 wiki 索引；未信任项目、未信任 hook、改动后 hook 与独立 HOME 的反例
   也通过。模型回复是固定的，不涉及远端模型或登录凭据。原 HOME/SSH 的 3 项回归及
   21 项 namespace 检查仍通过。
   [#66](https://github.com/wenxin-wang/pylon/pull/66) 的
   [Codex 主机实测](codex-home-host-measure-20261203.md)已由人在普通主机终端跑通：
   rootless Podman 的同一组 52 项断言、第一代 rootfs 删除和最终清理全部通过，9 次本地
   模型请求及 4 次 hook 成功执行的日志均已核对。这项跨重建原型验证已完成。
   12/04 [家目录初始化设计](home-init-design.md)列出首次配置、获准 agent 策略和凭据接入清单；
   项目工作目录提供显式初始化和前台进入入口，沿用既有挂载与清理实现，不改宿主的
   skills 安装。[离线实测](home-init-measure-20261204.md)的 41 项检查通过：只复制选定的
   agent 策略、内部链接完整、外部链接拒绝、只读挂载、宿主 key/代理变量不继承、共享笔记、
   合成文件认证和配置跨重建保留；真实 Codex 能发现选定 skills，未自动信任项目或 hook。
   原有 HOME/SSH 的 3 项回归与 21 项 namespace 检查、Codex 的 52 项检查仍通过。
   当前原生 Codex 默认 TUI 缺完整后台包布局；入口加 `--no-daemon` 后已在 namespace
   的终端到达登录选择界面并退出清理，未登录或写信任。文件认证可被同用户脚本读取，
   agent 自用 key 与脚本额度 key 的隔离要求仍未完成。
   [#68](https://github.com/wenxin-wang/pylon/pull/68) 的
   [初始化主机实测](home-init-host-measure-20261204.md)已由人在普通主机终端跑通：
   rootless Podman 的同一组 41 项检查全部通过；两阶段各 14、15 项盒内断言与总报告一致，
   stderr 均为空，两代运行环境的清理检查通过，最终合成测试状态已删除。
   上述单仓库版本的离线主机验证完成。
   12/04 人将例子改为同盒开发 sketchpad 系统配置、同时修改 pylon；入口改为重复传入
   本地仓库，clone 到盒内相同绝对路径，支持选择启动目录。
   [多仓库实测](home-layout-measure-20261204.md)的 59 项离线 namespace 检查通过：
   两仓库独立、只带已提交内容、修改跨重建保留且不改宿主来源、远端 `origin` 不指回本地
   来源、冲突拒绝及第二个 clone 失败清理。Codex 旧原型的 52 项回归和清理仍通过。
   新版的[多仓库主机实测](home-layout-host-measure-20261204.md)也由人在普通主机终端
   跑通：rootless Podman 的 59 项检查全部通过，两阶段各 18、19 项盒内断言与总报告
   一致，stderr 均为空，两代运行环境和最终合成状态的清理通过。
   新版多仓库入口的离线主机验证完成。12/04 人选择本轮先用 ChatGPT 设备码登录，
   沿用[初始化设计](home-init-design.md#真实首次使用的下一轮)接人的首次信任与恢复。
   已准备 sketchpad 与 pylon 的同盒独立 clone 和 workshop skill，未导入宿主认证或写入
   项目与 hook 信任。
   [设备码登录主机实测](device-login-host-measure-20261204.md)：人已报告完成 ChatGPT
   登录，对应 rootless Podman entry 退出 0、pasta 运行清理通过，定点核对临时目录已删除。
   agent 用同一 HOME 的新建离线 bwrap rootfs 执行 `login status`，仍报告 ChatGPT
   已登录，退出 0 且清理通过；未验证 token 刷新或真实模型调用。
   [登录前网络检查](network-check-measure-20261204.md)已补临时入口，15 项本地证书与
   参数检查、2 项超时检查和原有 59 项 namespace 回归通过；独立入口的主机 pasta
   报告由下述后续实测补齐，此前 agent 容器的 cgroup 预检失败保留在旧记录。
   [首次 TUI 实测](first-tui-host-measure-20261204.md)：人已在 sketchpad 完成只读模型
   turn，Podman entry 退出 0、清理通过；新建离线 rootfs 仍可读取 ChatGPT 登录、
   项目信任和 session，两个 clone 均无工作区改动。会话发现入口未暴露 `bwrap`、`rg`
   和 `find`，已补已安装原生工具的 PATH；新增两代真实 Codex 命令沙箱正反例后，
   63 项离线 namespace 检查通过，当轮尚无新版主机 Podman 证据。
   [pylon TUI 主机实测](pylon-tui-host-measure-20261204.md)：人完成项目与 hook 首次
   信任，新会话实际收到索引并完成只读模型 turn；下一代 rootfs 的 TUI 恢复同一
   thread 和历史，三次主机运行退出 0、清理通过。另一次离线 rootfs 确认登录、两仓库
   信任、hook 信任与 session 均保留，两个 clone 无工作区改动。不过工具调用仍因
   `/proc` 挂载失败而需要额外审批；本地六次对照确认外层 `/proc` 子挂载能触发相同
   错误。该轮没有放宽外层容器边界，工具经审批完成不计为命令沙箱通过。
   [命令沙箱兼容性实测](proc-sandbox-measure-20261204.md)：临时入口改用仓库已有的
   Codex 0.174.0，原有 63 项离线回归通过；新增 39 项检查覆盖三种 `/proc` 布局和
   两种沙箱策略，均通过，PID 隔离、写入限制、网络拒绝与屏蔽挂载仍有效。0.163.0
   在同组检查中再次复现 proc 挂载失败。两版本合成运行目录均清理完成；没有修改
   已登录 HOME、增加权限或关闭命令沙箱。
   [命令沙箱主机回归](proc-sandbox-host-measure-20261204.md)：人用 0.174.0 跑完
   rootless Podman 的 63 项，均通过，两代 stderr 为空，合成状态已删除。人再恢复
   pylon 同一会话，新 turn 在工具前实际收到 19 页索引，沙箱内读取两个文件直接
   退出 0，没有额外审批；entry 退出 0、清理通过，临时目录已删除，两个 clone 无
   工作区改动。主机命令沙箱兼容性及 pylon 恢复后新 turn 的索引验证完成。
   本轮首次使用工作见 [#69](https://github.com/wenxin-wang/pylon/pull/69)。
   [首次使用后续主机实测](first-use-followup-host-measure-20261204.md)：人完成四次
   rootless Podman 运行，均退出 0、清理通过，临时目录已删除。独立检查的认证与模型
   服务地址的 DNS/TCP/TLS 均通过；sketchpad 恢复原会话并直接完成沙箱只读任务。pylon
   仅本次 CLI 临时设 24000 token 阈值，日志确认 `PreTurn` 自动压缩，随后实际注入
   19 页索引，沙箱读取直接成功。两个 clone 无工作区改动，持久用户配置文件的 SHA-256 值未变。
   Codex 的持久信任、启动/恢复与真实自动压缩后索引已完成原型验收；正式入口仍待接入。
   本轮证据与收尾见 [#72](https://github.com/wenxin-wang/pylon/pull/72)。
   12/04 人确认先做设计，补齐[正式接入提议](home-init-design.md#正式接入提议)：配置
   明确首次写入的初始设置、盒内状态和盒外 agent 策略分别由谁更新；Git helper 与 gh 逐次按仓库取凭据，
   SSH 和 Codex 沿用专用 agent 与本盒登录的方向；列出失败、续期、撤销和并发验证。
   缓存建议首例为 pylon 锁定的精简 Home 构建，对比两 session、两 worktree 的派生、
   实际复用与耗时，另核对重建和 GC root。设计见
   [#74](https://github.com/wenxin-wang/pylon/pull/74)；新流程是提议，尚未实现或取得新运行证据。
   设计补清新建与同盒重建的信任边界；保留本盒可写 skills 目录，宿主逐 skill 链接，
   binary 依赖与未收录软件可在本盒临时安装。凭据按远端仓库和用途映射，App 到期由
   宿主重新签发，PAT 替换和外部私有项目身份另定；对应失败与重建场景已加入验证计划。
   [agent 策略快照实测](agent-policy-snapshots-measure-20261204.md)：离线 bwrap 下新路径
   的快照检查 58 项、普通初始化 64 项通过；旧格式 3、2 的相同两组检查也分别通过，
   共 244 项。覆盖运行中发布、显式刷新发现、本盒新增 skill 和 PATH 中的 ELF、重建
   保留、坏链接和本地冲突拒绝、失败重试及停入口清理；旧布局的登录和用户配置保留。
   新布局显式启用，不迁移已有 HOME；增删偏好或 skill、来源批准和工具自动刷新仍未覆盖，
   没有据此完成正式 agent 策略分发或真实 skill 调用验收。原型见已合入的
   [#75](https://github.com/wenxin-wang/pylon/pull/75)。
   术语、模块、命令、目录、挂载、锁和暂存前缀统一使用 agent policy；旧路径仅在格式
   兼容映射及其测试夹具中保留。新建普通状态为格式 4，快照状态为格式 5，旧状态可继续
   进入；旧快照也可更新和清理，不改写已有 HOME 链接。实测记录和引用采用新名称。
   208 个本地链接与锚点及 `git diff --check` 通过。
   12/05 的[快照主机实测](agent-policy-snapshots-host-measure-20261205.md)：人在普通主机
   终端完成新快照布局的 58 项 rootless Podman 检查。三阶段盒内检查与总报告一致，
   三次运行均退出 0、清理通过，stderr 为空，最终合成状态已删除。
   固定清单快照原型的主机验证完成；旧格式和普通初始化未在本轮全部主机复跑。
   12/05 人选择由调用者指定仓库和用途、自动领取与续期后启动原生 gh，不实现 gh 命令解析。
   [凭据实测](github-credentials-measure-20261205.md)用测试策略与本地 HTTP 测试签发接口验证
   授权、缓存、到期重取、撤销、并发、失败时停止且不改用旧 token 或其他身份，77 项断言通过；原生 gh 和 Git
   在独立 namespace 中使用本盒 socket，HOME 跨 rootfs 重建保留，三次运行退出 0，
   清理通过。原型见 [#79](https://github.com/wenxin-wang/pylon/pull/79)，限制见记录。
   随后的[凭据主机实测](github-credentials-host-measure-20261205.md)由人在普通主机终端
   跑通同一组 77 项 rootless Podman 检查。三阶段盒内 6、7、6 项与总报告一致，
   原生 gh 2.102.0 和 Git 使用本盒凭据，三次容器运行退出 0，stderr 为空，临时目录与
   socket 清理通过。测试凭据原型的主机验证完成；真实签名、GitHub 操作仍未验证。
   12/05 人确认[维护分工](box-maintenance-design.md)：登记 [boxes](../../boxes.md)，
   扩展 [skills](../../skills.md)的来源批准、格式检查与 agent 策略分发责任，两者均为 operate；
   领域表、标准、影响范围和共享实现边界已更新，代码与运行行为未改。
   登记见 [#81](https://github.com/wenxin-wang/pylon/pull/81)。
   12/05 来源批准正式接入 `pylon skills update`：固定 fetch 的提交，读取未按操作者或类型
   过滤的分页 activity，逐次核对主人 `User` 身份和完整 `before`/`after` 链；未获批准、
   历史不全、接口失败、非快进与 origin 不符均拒绝。首次克隆不检出文件，批准链须覆盖到
   全零提交，通过后再发布；失败清理临时克隆，现有已安装文件、链接和 hook 保留。
   盒子策略的完整字段仍未接入格式检查，因此候选提交存在任何 `boxes` 路径均拒绝。
   Python 全套 60 项测试通过（其中来源检查新增 26 项），覆盖 Bot、其他账号、断档、
   分页、首次克隆、拒绝后保留、非快进和检查后跟踪引用变化；公开 pylon 的 #80 → #81
   及建仓 → #81 两条真实 activity 链只读检查通过。没有运行宿主实际来源的 `update`，
   未改工具配置或部署服务；真实 App 身份、私有来源和管理服务的端到端验收仍未完成。
   实现见 [#82](https://github.com/wenxin-wang/pylon/pull/82)，用法、限制与由人重新接受
   起始版本的恢复步骤见 [skills](../../skills.md#来源批准与恢复)。
   12/06 恢复 [#83](https://github.com/wenxin-wang/pylon/pull/83)，首版资源字段与盒子策略格式检查
   接入规则见[盒子策略首版格式](box-policy-design.md)，不再包含按盒选择偏好和 skills、
   默认清单继承或覆盖。下一项接同一份盒子策略格式检查代码，再接共用全局 agent 策略的盒内分发；
   真实 App 签名与 GitHub 操作在选定安装和仓库范围后接入。
   可部署的凭据服务尚未实现，合成原型的通过不作为真实授权证据。
   真实安装、SSH 目标、署名与公开贡献盒子清单由人选择。token 刷新另验，
   不用读取登录文件替代；默认阈值和 turn 中途自动压缩未由本轮覆盖。
   正式配置与凭据投放、加密 key 解锁、嵌套 Podman 和网络限制仍未验证；不把本地
   固定模型的结果记为这些项目的完成证据。
   一并讨论[同盒内不同 session 怎样复用构建缓存](README.md#待定)，用真实构建验证效果。
3. agent 进盒子：按路线 C 在盒子里起 agent。必验项见
   [box-design 的“实测和第 3 步的验收”](box-design.md#实测和第-3-步的验收)，包括直接监听
   unix socket、CLI 操作、Paseo 直接启动的 agent 状态和完成通知、手机经互联网实际走 relay。
   先验[独立 profile 与用户服务部署](box-design.md#包和用户服务的部署)：不靠整套
   system/Home reconfigure 安装和起停，固定辅助程序路径及 GC root，验证与 v1 并存。
   同时实测 [GitHub 身份](box-design.md#还没实测)的 App token 续签、范围和撤销，以及 App 操作的
   批准检查；这节目前只核对了 GitHub 文档，没有创建 App 或签发 App token。
   验证个人账号和多个组织之间选择正确的 App token；用公开贡献账号跑 fork、push、issue 和
   PR，核对身份与 PAT 到期、撤销。接入实际仓库时检查已有 CI 的 secrets 边界。
   没有 agent-policy clone 和用于开发仓库的 App token 时仍可提权限申请 issue；验证 issue 用途的 App token
   不能 clone、push 或提策略 PR，只有人批准后的策略才生效。
   验证公开贡献账号提 PR、App 批准并尝试合并的完整路径；普通“一次批准”不能算作人工
   边界。必须验证人工代码所有者必审：缺少人的批准或批准后新增改动时合并被拒绝，
   CODEOWNERS 本身也受保护。
   生命周期另验[创建、删除、回收站恢复](box-design.md#生命周期验收)和独立进入入口；
   生命周期服务和独立入口尚未实现或实测；本地 clone 和目录复制对比的结论见上面的记录。
   按[服务访问验收](box-design.md#服务访问验收)，从宿主电脑和同一局域网手机实际点击
   agent 返回的链接；验证盒内只监听 `127.0.0.1` 的服务、页面资源与 WebSocket、两盒
   端口冲突和停止后清理，并确认盒子主动连接内网的限制仍有效。
   盘点实现过程中实际需要的宿主或远端部署操作，列目标、身份和权限，沿用 SSH＋sudo
   路径接入；先在一台测试机验证[审批与 sudo 验收](box-design.md#待定与验收提议)，覆盖
   盒内 SSH 回宿主、SSH 到远端、人的本机 sudo、手机批准后的连续调用、到期与撤销检查、
   断线处理及记录关联。实际部署前仍须人明确要求；Guix store 实验不作为这一环节前置。
4. 近期结果验收：按人确认的范围，把盒子能力、Bot 身份和权限流程用于真实工作；
   逐项链接验收证据，写明仍未满足的标准，再判断是否达到日常可用。候选标准见
   [近期验收提议](README.md#近期验收提议)。

[uraj-v2]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/README.md
