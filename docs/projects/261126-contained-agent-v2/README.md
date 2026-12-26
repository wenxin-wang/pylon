# contained-agent-v2

## 目标

agent 在盒子里工作。盒子是一个长期存在的容器，coding agent 和它用的 Podman 都在
里面，每个盒子对应一件事。权限只描述盒子的边界（挂载、网络、设备、凭据 socket）；
agent 看到的是一台普通开发机，不需要知道 Podman 运行时在哪、端口怎么转。

例如，agent 在盒子里修改代码并启动网页预览，人拿到地址后就能在电脑和同一局域网的手机查看。
登录、配置和会话保存在盒内家目录，重建容器后继续使用。所有盒子共用相同的全局
偏好和 skills；哪些仓库、目录或机器可以访问，则由各盒的盒子策略规定。

v2 做好之前，uraj 里的 contained-agent（v1）照常用，不为 v2 改动。

本项目由 [boxes](../../boxes.md)承接盒子运行、授权执行、凭据入口与恢复，
[skills](../../skills.md)承接来源批准、盒子策略格式检查与共用的全局 agent 策略分发，
两者均为 operate。软件包与运行依赖沿用 [guix-packages](../../guix-packages.md)的责任。
相关共享实现沿用一份，按依赖它的领域中的最高级别维护；标准和影响范围见各领域入口，
正式接入边界见[维护责任](box-maintenance-design.md)。

做 v2 时还要做到（来自其他项目，做完一条就在这里和来源项目里都划掉）：

- ~~Codex 的项目信任跨盒子重建保留，新 session 启动和压缩后都收到 pylon 的
  llm-wiki 索引。~~ 临时入口已完成原型验收，正式接入的进度见 [TODO](TODO.md)。
- 能由定时器启动盒子里的 session，每个盒子独立跑反思（[reflection](../261122-reflection/README.md)
  第 4 步）。
- ~~每盒单独保存 [session 笔记](../261122-reflection/README.md)，重建后仍能接着用。~~ 见 [TODO](TODO.md) 第 2 项。
- 调研怎样让 agent 的环境只拿到它该用的秘密。把某一个秘密单独移出环境，一次能做到；
  但秘密不都天然分出级别，要找通用的办法。
- 让 agent 写的脚本默认用一个有额度的 API key（也可以在 v2 做完之后）：Claude Code
  自己的 key 改由 `apiKeyHelper` 读，不放进环境变量，Bash 里只看得到有额度的那个；
  额度用完由人去加。先验证两个 key 同时在时 Claude Code 用哪个，再定变量名；Codex 若走
  同一个网关，一起处理。agent-policy 同时加一句：额度用完就报告花费并停下，不找别的 key
  绕过去。起因：11/24 的重放脚本从环境变量拿到了 Claude Code 自己那个不限额的 key。
- ~~权限策略放进 agent-policy，agent 用 GitHub App 的身份，同步时校验批准。~~
  见[策略接入与验收](../../archive/projects/261120-agent-policy/TODO.md)。
- 让盒内新会话能找到飞书消息检索和事件订阅的配套说明，重建后仍可用。见
  [盒内飞书 skills](TODO.md#盒内飞书-skills)。账号共享、收件和选择会话由
  [agent-connect 的飞书设想](https://github.com/wenxin-wang/pylon/blob/0b04afbcd17a346bc9e53245fff7c52158da373b/docs/projects/261216-agent-connect/README.md#飞书设想)
  跟踪。

## 预期结果

### 近期结果

人把 v2 定为当前首要项目，希望取得日常可用、能够解除后续工作阻塞的盒子。
需要解决的使用场景已明确：

- **Bot 身份审查 PR。** agent 的审查在 GitHub 上使用 Bot 身份，能与人的审阅区分。
- **新 Workspace 的 GitHub 权限。** v1 中新建 sketchpad Workspace 时，漏配权限导致
  不能 push。v2 应让已批准范围内的仓库操作顺畅可用，减少逐个 Workspace 排查配置的成本。
- **网页地址直接可用。** agent 在盒子里启动网页后，给人的地址要能在宿主电脑和同一局域网的手机上
  打开，不用人逐次配置转发；第一版不要求手机在外网或移动网络下访问。见
  [服务访问设计与验收](box-design.md#访问盒子里的服务)。
- **必要的宿主部署操作可申请。** v2 需要部署支持；实现时从实际所需的系统操作确定
  目标和权限，再确认接口。范围内支持重复执行并保留审计，减少人在日常操作中的重复审批。

正式入口及使用边界见 [boxes](../../boxes.md#用法与接入)。初版盒子、首次真实 Bot review、
新 Workspace 的仓库操作与补授权等验收证据和后续工作统一见 [TODO](TODO.md)。

### 近期验收提议

以下是 agent 根据使用场景提出的验收标准，供人确认后续阶段范围时对照。

| 场景 | 建议保留的证据 |
|---|---|
| Bot 审查 | 一个真实 PR 上由 Bot 身份发出的 review；与人的审阅可区分。作者与 reviewer 的身份划分在 GitHub 身份设计中确认 |
| 新 Workspace | 以 sketchpad 为例，在已批准的仓库范围内完成 clone、push 和提 PR；新 session 能沿用所属盒子的授权，无需逐 session 补配置 |
| 补授权 | 缺权限时向 agent-policy 提 issue，说明所需授权；人在盒外改策略并批准后，验证所需操作可用，无须在盒子里 clone 策略仓库 |
| 日常开发 | 一项真实任务的修改、测试和结果查看记录；覆盖原有 Paseo 状态、完成通知及相关必验项，并核对该任务所需的持久化和服务访问 |

实际任务、近期必须覆盖的其余要求，以及达到何种使用程度可以结束本阶段，见
[待定](#待定)。

## 背景

v1 里，agent 容器和 [Podman 运行时][podman-guide]是主机上并列的两个容器，靠一个
API socket 相连：

- 网络不通：运行时里 `-p` 发布的端口和 `podman inspect` 给的 IP 都在运行时的网络
  namespace 里，agent 访问 `127.0.0.1:PORT` 不通。
- `/tmp`、bind 源路径要两边对齐，挂载策略写两份。
- 拆开的原因是 Paseo broker 的 user namespace 只映射用户自己的 ID，agent 容器里起不了
  嵌套 Podman，见 podman-guide 的 Host Podman service 一节。

另外，v1 的 agent 和 Paseo daemon 共享网络；daemon 没设密码时 HTTP API 不鉴权，能建
agent、开终端、回答任意 agent 的权限请求。v2 通过独立网络和每盒 Unix socket 隔离
不同盒子及宿主的 daemon。同盒同用户进程仍可通过 CLI 或 API 取得本盒 owner 权限，
见[权限边界](box-design.md#权限边界)。

v2 的设计 11/15 到 11/17 在 uraj 里讨论过，做了原型和实测（见“文档”一节）；11/26 起
在这里接着做，设计按节迁进 [box-design](box-design.md)。原始讨论和原型上下文见 uraj 的
[v2 README][uraj-v2]；迁移和讨论的进度见 [TODO](TODO.md)。

## 待定

- **后续交付范围与验收标准。** 初版验收以外的要求哪些必须
  在日常切换前具备、怎样验收，尚未完整确定。A：围绕一个人选定的真实任务，先覆盖日常使用、
  Bot 审查和权限流程，其他要求分阶段补齐；较早得到可用结果，但要明确以后补什么。
  B：现有要求全部覆盖后再切换日常工作；第一版能力完整，但取得可用结果更晚。建议 A，
  先确认真实任务、必须消除的 v1 不便及[近期验收提议](#近期验收提议)，再定阶段边界。
- **workshop skill 什么时候补盒子边界。** 当前 skill 允许 agent 在已授权任务范围内跨
  workshop 和关联仓库工作，协作设计仍开放。v2 用盒子授权约束实际可访问的仓库和机器，
  盒间通信另有约定。A：现在把盒子规则写进全局 skill，会先于可用实现影响所有 session；
  B：等 v2 可用后按实测边界补充。建议 B，现阶段由本项目保存设计，不改变现有工作方式。
- **盒子环境的接入细节。** 每盒持久 HOME、[共用只读策略快照](home-init-design.md#agent-策略怎样提供)
  和[本盒可写的 skill 目录](home-init-design.md#盒内添加-skill-与临时软件)已由正式入口提供。
  专用 SSH agent 目前在盒子策略中仅接入了特权盒子登录宿主（`ssh.host`），面向远端主机的按目标
  白名单 SSH agent 及其身份和信任刷新、第三方服务 API 密钥等环境秘密的受控提供方式（具体机制
  尚未定）、公开贡献 PAT 的启用清单与浏览器登录仍按实际任务确定，见
  [盒子边界](box-boundary-design.md#已定的处理方式)和
  [正式接入提议](home-init-design.md#正式接入提议)。
- **未安装宿主所用 GitHub App 的外部组织仓库凭据。** 当前 GitHub App 凭据入口要求目标仓库所属
  账号或组织已安装宿主配置的 GitHub App，并在盒子策略中获得授权（见
  [agent 的 GitHub 身份](box-design.md#agent-的-github-身份)）。迁入无权安装该 App 的外部组织
  仓库时，盒内尚无受控凭据路径（同类场景见[家目录初始化](home-init-design.md#凭据的取得续期与撤销)中“对方指定
  身份的私有项目”）。A：优先由人在盒外可信仓库推送（若盒子采用整目录共享 `.git`，宿主不应直接
  在该共享工作树上运行 Git）；若确需盒内单独登录，须另由人确认身份、权限范围、独立于
  `/tmp/pylon-gh` 的持久 `GH_CONFIG_DIR`（默认路径随容器停止清空，且非受管 `hosts.yml` 会阻断
  后续受管凭据领取）与撤销方式。B：后续扩展凭据服务支持外部组织仓库的细粒度凭据，代价是增加
  凭据配置与撤销复杂度。建议先按具体仓库需求选 A（优先盒外推送），等实际使用频率明确后再决定
  是否统一接入。
- **通过 `--repo` 或 `add-repo` 导入的仓库下的忽略子目录挂载。** 当前 `[[shared_paths]]` 禁止与
  导入的仓库目标路径重叠或包含，也尚不支持盒内外不同路径，导致无法在同路径导入的同时单独挂载
  被 `.gitignore` 忽略的子目录；现有替代方案（改用不重叠路径加盒内软链，或显式设
  `allow_git = true` 整目录共享及其隔离取舍）与待定扩展见
  [共享路径设计](shared-mounts-design.md#还要支持哪些路径)。
- **NFS / autofs 挂载传播与符号链接限制。** 挂载前逐级打开目录时的 `O_NOFOLLOW` 拒绝根级符号
  链接别名，`bind-nonrecursive=true` 不带入已有子挂载，且未配置挂载传播（默认 `rprivate`）使
  autofs 卸载后重挂的变化无法自动传进运行中的盒子；实测计划与候选方案见
  [网络硬盘访问](shared-mounts-design.md#以后怎样访问网络硬盘)。
- **盒内是否需要列出本盒的全部授权？** 目前 agent 能按目标仓库
  [领取 GitHub 凭据](../../boxes/github-credentials-guide.md#盒内调用)，被拒后可申请补授权。
  逐个确认无需额外接口，但每次领取都会影响同盒任务共用的登录。成功会替换登录，
  被拒或上游失败会清除上次受管登录。
  只读清单能帮助排查，但要区分策略允许的范围和运行中实际生效的权限。建议先沿用
  按目标确认的方式，遇到需要核对整份授权的任务时再定范围。
- **已有 CI 使用 secrets 时怎样隔离。** 已定暂不支持 CI 编辑，App 不给 Workflows 权限，
  公开贡献的 PAT 不给 `workflow` scope。不过已有 CI 若拿着 secrets 执行 agent 可改的脚本，
  仍可能泄漏。接入实际仓库时检查这一点；没有 secrets 的仓库不受影响。需要秘密的仓库，
  可用受保护的 environment；免费私有仓库不支持 environment secrets，若遇到这个情况，
  再选择把 secrets 移到盒子不能写的部署仓库或宿主，或升级后限制部署分支。建议先检查实际
  仓库，不为尚未出现的 CI 需求扩大权限。见
  [box-design](box-design.md#main-和-actions-secrets)。
- **怎样接入手机审批？** 先在一台测试机上[试用 sudo 审批](privileged-box-design.md#试点还要决定什么)，
  验证能否分清人和盒子的请求，再确定账号与盒子的对应关系和[首次部署流程](box-design.md#跨机器配置与临时授权)。
- **请求处理与授权期限。** 有效授权内可重复 sudo，临时命令不要求先登记能力、提 PR
  或做 store 打包。请求的等待、取消、恢复、限额和优先级，以及默认期限仍待原型细化。
  授权按目标机器、可核实身份和实际权限范围检查；通用 root 的用途说明是工作约定，
  固定能力若要限制资源与参数则需实际规则支持。见
  [共用审批与重复执行](box-design.md#共用审批与重复执行)。
- **审计怎样保存。** 记录用于追溯和排错，不证明命令安全或完整可重现。建议关联审批
  后端的授权、目标机 sudo 调用和 agent 任务结果；存储、保留与关联格式待定。授予目标机
  root 后不能保证该机日志不受 agent 影响，后端批准记录与目标端报告分别标明来源。
  见[审计与部署](box-design.md#审计与部署)。
- **同盒内不同 session 怎样复用构建缓存。** 人反馈 v1 按 agent 隔离环境时，构建缓存
  无法互用；[agent 协作](../../archive/projects/261130-agent-collaboration/README.md)已定每轮新起 reviewer，
  重复构建的成本需要考虑。已定同盒 session 共用持久 HOME，但 session 各有 worktree，
  具体工具的共享缓存路径、有效性和并发支持尚未验证。建议先用 pylon 已有的精简 Home
  构建，对比不同 worktree、不同 session 的派生与实际复用；方案、替代选择和限制见
  [共享缓存首例](home-init-design.md#验证顺序与共享缓存首例)，再定缓存路径和保留方式。
- **创建和删除的确认摘要。** 新建盒子在盒外确认、先用主机终端，以及
  删除保留一个月、agent 只能请求删自己所在盒子，均已定。请求和摘要的具体字段、失败
  后的重试清理仍是建议：实现最小请求队列可让 agent 代加；也可先只做人的主机命令，
  代码更少，但每次要人操作。建议前者，见[生命周期设计](box-design.md#建盒子和删盒子)。
- **长期盒子的维护。** profile 和 Paseo 升级、worktree 与 Podman 数据的
  空间回收还没定流程。建议先明确手动创建、删除和恢复，再单独讨论；重建要保住状态和
  `server-id`，不能等同删除。见[生命周期的待定项](box-design.md#生命周期的待定项)。
- **部署接口的实际操作与权限。** 12/01 人已明确需要支持；具体行为尚不知道，等实现
  v2 时盘点需要系统做什么，再提出目标、输入和权限供人确认。沿用目标机器的 SSH＋sudo
  路径完成获准工作。完整部署清单不作为第 1 步结束的前置条件；
  与已延后讨论的集中代码发布、分支部署分开。

## 以后再讨论

12/01 人决定先接受现有 GitHub 方案的风险，集中代码发布、分支部署和平台迁移留到以后
讨论。仍沿用每盒取得远端凭据的 GitHub 路径，保留已定的人工必审和禁写 CI。
同日，虚拟机方案也明确暂不讨论。以下各项均不作为当前实现和验收的前置条件。

- **虚拟机方案。** 12/01 人决定这次先不管虚拟机，当前继续按已有容器原型推进。
  容器与 microVM 的最终取舍留待以后：容器沿用 rootless Podman 原型，GPU 透传和
  Guix store 共享已有路径；microVM 隔离更强，但文件共享、GPU 和 store 接入要重做。
- **Guix store 任务打包。** 保留为独立实验，不作为 v2 当前实现和验收的前置条件。
  软件闭包不自动认证 PR 来源，也不包含运行时文件系统。当前不把它推广为普通临时
  sudo 的必经路径，实验见 [#53](https://github.com/wenxin-wang/pylon/pull/53)。
- **集中代码发布和分支部署。** 可让盒子只向本地接收仓库推分支，由代码发布服务持有
  远端写凭据，只执行发布工作分支、创建 PR 等固定操作；代价是维护接收和发布服务及其
  平台适配。通过本地仓库部署各自分支的范围、目标和权限也留待以后讨论。候选保留在
  [box-design](box-design.md#候选集中代码发布)，尚未采用。
- **私有仓库换平台。** [forge-selection](../261220-forge-selection/README.md#近期) 单独比较
  托管服务、权限和接入成本。v2 沿用现有平台，不做迁移。

## 决定

- 12/19：出网放行统一写入[盒子策略](box-policy-design.md)，共享目录由人批准策略时[把关](privileged-box-design.md#防止普通盒子给特权会话写指令)。
- 12/18：用[特权盒子](privileged-box-design.md)登录宿主，接受与人共用账号的风险。
- 12/18：每盒单独保存[session 笔记](privileged-box-design.md#防止普通盒子给特权会话写指令)。
- 12/18：宿主日志与凭据分开存放，供 [system-dev 只读查看](shared-mounts-design.md)。
- 12/11：先做最小可用的正式 `box-manager` 初版（直接写进 `src/`），再用初版盒子跑通首次
  真实 Bot review；冻结 `exp/261126-contained-agent-v2/`，不再在临时入口上叠代新功能或
  为了单次验收开专门的文档 PR。
- 12/08：Codex 认证初始化默认从宿主复制一次，需要盒内登录时显式选择 `login`；
  `system-dev` 使用复制方式，后续启动保留盒内认证。配置、复制和已有 HOME 的处理见
  [家目录初始化](home-init-design.md#复用宿主-codex-登录)，
  项目和 hook 首次信任仍由人操作。
- 12/18：宿主定时更新先用最小方式：每 5 分钟更新独立受管检出
  `~/.local/share/pylon/main` 并运行 `pylon skills update`，不改人自己的 `~/src/pylon`
  工作副本，不重建或切换 Guix profile，也不重启服务；受管 pylon 检出作为以后 CI 更新
  profile 的代码来源。各宿主保留 System Shepherd，更新策略时每轮用现有 GitHub App
  申请短期只读凭据，个人登录留在 keyring。见 [skills 的定时更新](../../skills.md#定时更新)。
- 12/07：新增系统开发盒子 `system-dev`，本轮 Bot review 也在该盒内验收；开发和
  审查可由同盒不同 session 完成。
- 12/07：真实 GitHub App 签名使用 OpenSSL 命令，作为凭据入口的运行依赖，不新增
  Python 签名库；接口与宿主边界见 [GitHub 凭据入口](../../boxes/github-credentials-guide.md)。
- 12/07：本轮先完成盒内 agent 用真实 App 身份发出一次 Bot review，再接新 Workspace
  的仓库操作与补授权；验收条件见[近期结果](#近期结果)。
- 12/06：GitHub 的 installation access token（下文简称 App token）在相关活文档中统一
  使用英文名与简称；开发和权限申请 issue 分别说明用途，PAT 与测试凭据另行称呼。
  用“盒子策略格式检查”说明功能，更新入口和盒子管理服务共用同一份检查代码，见
  [盒子策略首版格式](box-policy-design.md)。
- 12/06：恢复盒子策略格式工作；首版只定义每盒 GitHub 开发仓库授权，全局偏好和
  skills 沿用所有盒子共用的设计。版本、字段、拒绝条件及盒子策略格式检查接入规则见
  [盒子策略首版格式](box-policy-design.md)。
- 12/06：权限执行、检查时机和更新锁的作用按具体动作说明；文件核对用 SHA-256 值，
  凭据测试写明测试凭据没有真实 GitHub 权限，服务按用途称接口或地址。取凭据失败就报告并停止本次请求，
  不自动换用其他身份，不自动重试可能已经成功的写操作；撤销与清理分别列明仍有效的
  token、仍打开的文件、尚未结束的会话和未删除的文件，见[维护标准](../../boxes.md)与
  [凭据验证范围](box-maintenance-design.md#已定的凭据实现范围)。
- 12/06：文件准备、读取和更新按具体动作说明，配置明确谁负责更新；Guix 既有术语可直接
  使用 profile、generation、GC root。用词见[术语表](../../glossary.md)，配置与文件更新见
  [家目录初始化](home-init-design.md#谁负责更新配置)，服务使用的 generation 见
  [环境组合约定](../../resources/guix-environment-composition.md#更新回滚与回收)。
- 12/05：所有盒子共用相同的已批准全局偏好和 skills，盒子策略只区分资源权限；
  不设每盒文件选择清单、默认清单继承或每盒覆盖。共用内容与原型边界见
  [agent 策略怎样提供](home-init-design.md#agent-策略怎样提供)，权限执行采用
  [声明式配置](box-design.md#盒子策略)。
- 12/05：整体目录布局称盒内文件树，HOME 称盒内家目录；来源仓库的检查明确写出宿主
  和具体版本，以已接受的版本为信任的基础。名称见[术语表](../../glossary.md)，更新检查
  见 [skills](../../skills.md#来源批准与恢复)。网页地址直接按用途说明。
- 12/05：维护责任按 [boxes](../../boxes.md)与 [skills](../../skills.md)分工，均为 operate；
  标准与影响范围在领域入口维护，接入边界见[维护责任](box-maintenance-design.md)。
- 12/07：GitHub 凭据的领取与申请采用[当前客户端约定](home-init-design.md#凭据的取得续期与撤销)，
  平常直接使用原生 gh/Git，缺少凭据或凭据失效时主动领取，缺少授权时再申请；
  删除逐命令包装入口和重复缓存。
- 12/04：采用 agent 策略（agent policy）与 agent 策略快照（agent policy snapshot）的命名，
  具体文件版本与兼容边界见[家目录初始化](home-init-design.md#agent-策略怎样提供)。
- 12/03：认可[盒子环境的推荐方向](box-boundary-design.md#已定的处理方式)：每盒独立
  持久 HOME、只提供获准 agent 策略、先验证每盒专用 SSH agent；公开贡献 PAT 只给明确
  需要且获准的盒子，浏览器登录按近期真实任务决定是否接入。SSH 按宿主管理的公钥
  增量更新，保留 agent 自加的其他 key，见[SSH 凭据](box-boundary-design.md#ssh-凭据)。
- 12/01：宿主和远端共用[审批通道](box-design.md#审批通道和-sudo)。Guix 任务打包保留为独立实验。
- 12/01：支持范围内重复执行，整体设计避免人成为审查瓶颈；临时命令可直接申请，已知
  能力的保留、是否允许长期授权和参数批准分别处理，见[重复执行设计](box-design.md#共用审批与重复执行)。
  记录用于追溯和排错，不保证命令安全；部署行为与权限在实现 v2 时按实际需要盘点，见
  [审计与部署](box-design.md#审计与部署)。
- 12/01：这次先不讨论虚拟机方案，当前沿用容器原型推进，见[以后再讨论](#以后再讨论)。
- 12/16：v2 用独立 Guix profile，System Shepherd 以目标用户运行宿主 Paseo 和盒子自动启动
  入口，运行目录独立于桌面登录。宿主配置提供所需权限，v1 保持运行。见
  [包和用户服务的部署](box-design.md#包和用户服务的部署)。
- 12/03：可供其他服务复用的环境组合另由
  [guix-profile-composition](../../archive/projects/261203-guix-profile-composition/README.md)项目先验证；
  裸运行首例不改变本项目已定的主机 daemon 和盒子边界。
- 12/01：删除盒子后，第一版在 Paseo app 手动清理已删除盒子的连接记录，验证可行后再考虑自动化。
  桌面和手机的清理入口尚未实测，见[删除后的 app 记录](box-design.md#删除后的-app-记录)。
- 12/01：先接受现有 GitHub 方案的残余权限风险，沿用 App 和公开贡献机器账号，保留已定
  的人工必审及禁写 CI；集中代码发布、分支部署和平台迁移以后再讨论。接受风险不改变
  agent 不得直推 `main`、合并 PR 的规则。见[以后再讨论](#以后再讨论)。
- 11/30：收紧代码发布权限时，普通盒子仍须只读访问获准的其他 GitLab 仓库，并自主开
  issue；私有仓库仍须授权。这项能力要求保留，集中发布已[延后讨论](#以后再讨论)。
- 11/15–11/17 在 uraj 定的设计，凡没被下面推翻的都还有效：已迁的见
  [box-design](box-design.md)，没迁的暂见 uraj 的 [v2 README][uraj-v2]。
- 11/26：每个盒子对应一件事，不与 PARA 的项目或领域固定对应；策略独立管理，见
  [盒子策略](box-design.md#盒子策略)和[文件怎么进盒子](box-design.md#文件怎么进盒子)。
- 11/30：自己的个人和组织仓库用 GitHub App，私钥在宿主，盒子拿一小时有效的 App token；
  公开上游贡献用无本仓写权限的专用机器账号和 `public_repo` 范围的 classic PAT，自动
  fork、开 issue、提 PR。暂不支持 CI 编辑：App 不给 Workflows，PAT 不给 `workflow`。见
  [box-design 的“agent 的 GitHub 身份”](box-design.md#agent-的-github-身份)。
- 11/30：支持 ruleset 的仓库强制人工代码所有者必审，覆盖所有文件和 CODEOWNERS 自身；
  只指定人或纯人工团队，新提交改变 diff 时取消旧批准，逐仓库配置并验收。见
  [box-design 的“main 和 Actions secrets”](box-design.md#main-和-actions-secrets)。
- 11/30：App token 按盒列仓库，新增私有仓库或写权限走盒子策略 PR，公开仓库只读 clone
  不用申请；撤销只停止签发和续签，接受已发 App token 最多继续有效一小时。公开贡献 PAT 的范围和
  有效期另算，见
  [box-design](box-design.md#agent-的-github-身份)。
- 11/28：盒子策略放在 agent-policy，一个盒子一个 TOML 文件；新提交在主机上生效前由
  `pylon skills update` 查批准和格式，由每台主机上的定时器定期触发（12/18 定为每 5
  分钟）；agent-policy 的 CI 跑同一份校验。见
  [box-design](box-design.md) 的“盒子策略”。
- 12/01：盒内 agent 缺权限就向 agent-policy 提 issue，不在盒子里另行 clone 策略仓库。
  人在盒外改策略，经 PR 批准后仍由主机校验、生效，再由 `box-manager` 对运行中的盒子
  应用新策略；撤销收不回的文件描述符只报告，重不重建盒子由人定。宿主的来源副本和已有偏好、
  skill 分发保留。见
  [box-design](box-design.md) 的“运行中改授权”。
- 11/29：GPU 的 render node 每个盒子默认有；其余设备按盒子写进策略；KVM 等 Guix system
  那部分迁进 pylon 后再开；资源上限每个盒子同一组默认值，策略里暂不加键。见
  [box-design](box-design.md) 的“设备”。
- 12/01：一个盒子可以放多个仓库，不限一个 workshop；统一从远端 URL 或本地路径 clone，
  运行中也能按需加入。本地用 `--no-hardlinks --dissociate`，接受只导入已提交内容，需要
  带入的改动先提交，不要求先 push；暂不做目录复制或 reflink 导入。本地来源省略目标时
  沿用同一绝对路径，路径允许 `~` 代替 HOME。worktree 继续用盒子里的 Paseo 建，见
  [文件怎么进盒子](box-design.md#文件怎么进盒子)。
- 11/26（12/18 补充）：盒子间一般通信仍用 GitHub issue，agent 起草，人审阅后发送。
  要让另一个盒子接手任务，走[跨盒转交](privileged-box-design.md#怎样把任务交给另一个盒子)。
- 11/26：单位盒子的策略（例如能 SSH 到哪些工作主机）也放进 agent-policy。
- 11/26：设计按节迁，一节一个 PR；uraj 里的记录和 `exp/` 脚本留在 uraj，用固定 commit
  的链接引用。
- uraj 11/15–11/16：授权声明式，盒子生命周期命令式；新建在盒外确认，审批通道做好前
  用主机终端。删除先停机、注销登记，专属数据留在盒子回收站一个月，可恢复；agent 只能
  请求删自己所在盒子。独立进入入口用 `podman exec`，可开 shell 或直接起 coding agent。
  见[生命周期和进入入口](box-design.md#建盒子和删盒子)。
- uraj 11/15–11/17：生命周期和主机特权操作共用盒外审批通道，手机用 passkey 签名
  绑定请求；静态页与 ntfy.sh 负责展示和中转，拒绝不签名。`box-manager` 不执行主机
  root 操作，见[审批边界](box-design.md#审批通道和-sudo)。
- 11/27：每个盒子默认有 Podman，agent 测试方便，也只有一种盒子要测。代价：每个盒子都有
  一段 subordinate ID、放宽的 seccomp（允许 `mount`、`unshare`、`setns` 等）和
  `/dev/fuse`，agent 能在盒子里建 user namespace，碰到的内核接口更多。
- 11/27：盒子由盒子管理服务自己调 rootless `podman` 起，服务叫 `box-manager`，不再要
  单独的 Podman 服务（uraj 原型借用的是 v1 的 `contained-podman`：一个跑
  `podman system service` 的用户级 Shepherd 服务，v1 要它是因为 Paseo broker 的
  user namespace 里用不了 subordinate ID）。少一个服务和一个 socket。没测过的一处见
  [box-design](box-design.md) 的“运行中改授权”。
- 11/27：盒子 daemon 直接起 agent，主机 daemon 不跑 agent，单独放在容器里，经
  connected hosts 连各盒子；v2 稳定后 v1 和 broker 一起退役。见
  [box-design 的“Paseo 接盒子（路线 C）”](box-design.md#paseo-接盒子路线-c)。
- 12/16（更新 11/30 决定）：仍只需要 Paseo 直接启动的 agent 并保持不启用终端 agent
  hooks；盒子 daemon 继续监听 `/run/box/paseo.sock`，但因 Paseo v0.21.3 已自动为 unix
  socket 监听提供盒内 `127.0.0.1:0` 内部回环端点，盒内编排改为优先使用 Paseo MCP，并保留
  `paseo` CLI 兜底。见 [box-design 的“agent 的状态和工具”](box-design.md#agent-的状态和工具)。
- 12/01：盒子里的服务按需发布，agent 返回宿主电脑和同一局域网手机可直接打开的链接，
  不用人逐次配转发；保留仅供宿主本机访问的入口，局域网以外访问以后再讨论。
  沿用 pesto／socat 路径，见[服务访问设计与验收](box-design.md#访问盒子里的服务)。

## 文档

- [TODO](TODO.md)：进度。
- [仓库来源对比实测](repository-source-measure-20261201.md)：reflink、回退与失败处理，
  以及原样复制 linked worktree 的外置 Git 数据问题；目录复制未采用。
- [本地 clone 实测](local-clone-measure-20261201.md)：硬链接、独立副本和 linked worktree，
  以及本地 clone 不带工作现场的边界。
- [step-1-handoff](step-1-handoff.md)：第 1 步交接：迁设计并讨论，已知的坑。
- [box-design](box-design.md)：盒子的设计和理由。
- [特权盒子](privileged-box-design.md)能在主机上做什么？删掉它以后还会留下什么？
- [共享路径](shared-mounts-design.md)怎样让盒子读到日志，又看不到旁边的凭据？
- [盒子策略首版格式](box-policy-design.md)：GitHub 开发仓库的 TOML 字段、省略行为、拒绝条件与
  盒子策略格式检查接入验收。
- [盒子边界清单](box-boundary-design.md)：v1 挂载、HOME、凭据与设备如何对应到 v2，
  已定边界、待定方案及接入验证。
- [正式接入的维护责任](box-maintenance-design.md)：领域入口、共享实现的接入边界，
  以及调用者指定仓库和用途、自动领取与续期、调用原生 gh 的已定凭据范围。
- [GitHub 凭据实测](github-credentials-measure-20261205.md)：本地测试签发接口、每盒 socket、
  指定仓库和用途的入口与 Git helper，以及独立 namespace 中的原生客户端和重建检查。
- [GitHub 凭据主机实测](github-credentials-host-measure-20261205.md)：测试凭据原型的
  Podman 检查、原生 gh/Git 取用测试凭据、跨重建保留及清理核对；真实 GitHub 接入另验。
- [家目录初始化](home-init-design.md)：首次配置、agent 策略与凭据清单，临时初始化/进入入口，
  以及真实登录与人的首次信任流程；工作目录在
  [`exp/261126-contained-agent-v2/`](../../../exp/261126-contained-agent-v2/)。
- [agent 策略快照主机实测](agent-policy-snapshots-host-measure-20261205.md)：固定清单发布、
  本盒安装与重建保留的 Podman 检查，以及退出和清理核对；链接此前离线实测。
- [登录前网络检查](network-check-measure-20261204.md)：无凭据的 DNS/TCP/TLS 检查入口，
  本地证书正反例、超时清理和离线回归；主机 pasta 与真实登录另验。
- [设备码登录主机实测](device-login-host-measure-20261204.md)：人在盒内完成 ChatGPT
  登录后的退出与清理核对，以及新建离线 rootfs 的登录状态读取；TUI 信任与模型调用另验。
- [首次 TUI 与命令沙箱工具实测](first-tui-host-measure-20261204.md)：真实模型会话、
  项目信任保留，以及补齐命令沙箱和查找工具后的离线回归；pylon hook 与 resume 另验。
- [pylon TUI 主机实测](pylon-tui-host-measure-20261204.md)：项目与 hook 首次信任、
  真实索引注入、会话恢复和清理；另记录 Podman 内命令沙箱的 `/proc` 故障与本地对照。
- [命令沙箱兼容性实测](proc-sandbox-measure-20261204.md)：切换至仓库已有的 Codex
  0.174.0 后，`/proc` 子挂载下的沙箱与拒绝检查，以及主机复跑命令。
- [命令沙箱主机回归](proc-sandbox-host-measure-20261204.md)：63 项 Podman 检查、
  pylon 同会话恢复后的新索引和真实沙箱工具调用，以及退出清理。
- [首次使用后续主机实测](first-use-followup-host-measure-20261204.md)：独立网络检查、
  sketchpad 原会话恢复，以及临时阈值下真实自动压缩后的 pylon 索引与工具调用。
- [同盒多仓库主机实测](home-layout-host-measure-20261204.md)：sketchpad 与 pylon 两仓库
  沿用宿主路径、修改跨重建和宿主来源独立等 59 项离线检查及清理；链接 namespace 记录。
- [家目录初始化主机实测](home-init-host-measure-20261204.md)：此前单仓库版本在
  rootless Podman 下的检查覆盖盒子使用的 agent 策略文件准备、真实 Codex 发现与合成认证
  跨重建保留；链接先前 namespace 与 TUI 登录界面记录。
- [专用 SSH agent 实测](ssh-agent-measure-20261203.md)：临时密钥下的身份选择、刷新
  失败、到期和 socket 重建；真实盒子与目标机接入另验。
- [SSH 密钥增量更新实测](ssh-agent-incremental-measure-20261203.md)：只增删宿主提供的
  key，保留自加 key，以及失败和中断重试的处理。
- [Codex 跨重建主机实测](codex-home-host-measure-20261203.md)：rootless Podman 下真实
  客户端的配置、信任、session 与索引上下文；链接先前 namespace 实测，模型端使用本地
  固定回复。
- [HOME 与 SSH 主机实测](home-ssh-box-host-measure-20261203.md)：真实 rootless Podman 的
  21 项检查、旧目录恢复和最终清理通过；链接此前 namespace 实测与两次排错记录。
  重跑方式见[主机运行入口](box-boundary-design.md#在主机终端重跑原型)。
- uraj 里的记录（11/15，写完不改）：
  - [box-prototype-design-20261115][box-prototype]：Guix rootfs 的盒子原型方案和实测。
  - [paseo-route-design-20261115][route-design]：Paseo 接盒子的路线 A、B、C 调研和建议。
  - [box-network-measure-20261115][network-measure]：盒子的网络可达性和 reflink 代价。
  - [grants-measure-20261115][grants-measure]：不用 root 在运行中的盒子里改 nftables、
    增减挂载，agent 绕不过去。
  - [devices-measure-20261115][devices-measure]：运行中给盒子加、撤 GPU render node 和
    `/dev/kvm`。
  - [pasta-zombie-debug-20261115][zombie-debug]：运行时留下 zombie pasta 的原因。
  - [route-c-measure-20261115][route-c-measure]：路线 C 原型实测。
  - Paseo 0.15.4 源码调研，路线调研的依据：[protocol][protocol-review]（app 和 daemon
    之间的消息）、[relay][relay-review]（身份、配对、加密、推送）、
    [host-exec][host-exec-review]（daemon 在主机上执行什么）、
    [connected-hosts][connected-hosts-review]（发现、权限、隔离和缺口）。

## 参考

- [私有仓库权限比较](../../../llm-wiki/forge-permissions.md)：GitLab、Forgejo 的角色、分支
  保护、令牌与审批差异；只核对了文档和 schema，未实测。

[uraj-v2]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/README.md
[podman-guide]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/podman-guide.md
[box-prototype]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/box-prototype-design-20261115.md
[route-design]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-route-design-20261115.md
[network-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/box-network-measure-20261115.md
[grants-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/grants-measure-20261115.md
[devices-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/devices-measure-20261115.md
[zombie-debug]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/pasta-zombie-debug-20261115.md
[route-c-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/route-c-measure-20261115.md
[protocol-review]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-protocol-review-20261115.md
[relay-review]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-relay-review-20261115.md
[host-exec-review]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-host-exec-review-20261115.md
[connected-hosts-review]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-connected-hosts-review-20261115.md
