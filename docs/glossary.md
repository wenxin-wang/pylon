# 术语表

范围：整个 workshop。

一个东西只有一个名字，一个名字只指一个东西。新词先在这里登记再用；
编号前必须带语义名。中文文档用中文名，英文文档用英文名，二者都登记。
Guix 的既有术语可直接用英文原名，如 profile、generation、GC root。代码标识符跟着术语走。
GitHub 的 installation access token 首次写英文全名，后文简称 App token。盒内开发、
权限申请和宿主只读更新策略是它的不同用途，PAT 与测试凭据分别称呼。

## 工作方式

| 术语 | 含义 |
|---|---|
| 人（the human） | 本仓库的主人，审阅并合并 PR。文档里不用“我”指人，也不用“我”指 agent |
| agent | 写代码和文档的 AI，不论哪个工具、哪个 session |
| agent-connect | 让盒内的 Paseo 会话按需发送微信或飞书通知，并把绑定者的引用或话题追问送回原会话的程序 |
| schedule-guard | 盒内登记和巡检 Paseo 定时运行的程序与服务，在任务未标记完成就被自动归档时重新取消归档 |
| agent 协作（agent collaboration） | agent 之间分工、交接和审查彼此工作的过程 |
| 主 agent（main agent） | 当前与人直接交互、负责拆解任务、核实委派结果并向人解释最终效果与关键设计的 agent |
| 委派 agent（delegated agent） | 受主 agent 经独立编排通道（如 Paseo）委派完成指定任务的协作 agent：改代码任务在独立隐藏 worktree 中进行，代码检索与独立审阅不改动目标工作区（审阅允许跑单测及在 `/tmp` 做验证实验，每轮新起实例，最多两轮）；保持最多两级的树状主从关系、不再向下委派，区别于单个 harness 内置调度的 subagent |
| 委派交接单（delegation brief） | 主 agent 发起单次委派时提供给委派 agent 的任务说明，包含目标、边界、基线与验收或审查范围；区别于跨 session 的项目交接（`step-<n>-handoff.md`） |
| harness | 运行模型、提供工具调用与会话循环的 agent 客户端程序（如 Codex、Claude Code、Google Antigravity CLI、OpenCode、Qoder CLI）；中英文文档均沿用英文原名，在 Paseo 中对应配置的 provider |
| 提示缓存（prompt cache） | 模型服务复用先前处理过的输入前缀。命中量按服务报告的输入 token 数计。 |
| workshop | 由 agent 推进、人审阅的仓库，按 workshop skill（一个全局 skill）的约定运作，自己的 `AGENTS.md` 写必须时刻成立的规则。有没有代码都算。pylon 是一个 workshop |
| PARA | 按当前用途组织工作和资料的四类概念：项目、领域、资源、归档 |
| 领域（area） | 需要持续关注和维护的一项责任，有范围和需要维持的标准；登记在领域表上，入口为 `docs/<area>.md`；PR 标题以前缀标明主要领域 |
| PR 标题前缀（PR title prefix） | `<area>: <short description>` 中的 `<area>`，取领域表中的主要领域；没有所属领域的仓库公共改动使用 `AGENTS.md` 声明的备用前缀；关联项目和其他领域在 PR 正文中链接 |
| 资源（resources） | 围绕持续兴趣或学习主题积累的参考资料，可以支持项目或领域，也可以暂时没有关联工作；人读的放 `docs/resources/`，agent 查阅的外部知识放 `llm-wiki/` |
| 归档（archives） | 项目、领域、资源中不再活跃但仍值得保留的材料，放在 `docs/archive/`，供查考 |
| skill | 给 agent 的一份说明，一个目录，里面有 `SKILL.md` |
| 全局 skill（global skill） | 所有 session 都能用的 skill，来自各 Git 来源的 `skills/<name>/`，由 skills 模块装给各工具。 |
| 盒内配套 skill（bundled box skill） | 随软件包（当前为 `lark-cli`）交付的 skill，由 boxes 从热更新 profile 或旧版 `box-guest` 链接到盒内工具目录，不写入宿主 Home |
| 项目 skill（project skill） | 只在某个仓库里用的 skill，内容放在 `.claude/skills/<name>/`，`.agents/skills` 是指向 `.claude/skills` 的符号链接；工具从当前检出的分支读取，不用全局安装 |
| agent 策略（agent policy） | 指导 agent 工作的全局偏好和 skills，包含 skill 所需的脚本、hook 定义和资源；所有盒子共用相同内容，资源访问权限由盒子策略另行规定 |
| 声明式配置（declarative configuration） | 写明希望达到的状态，由程序计算和执行所需调整；状态已经符合配置时，无须重复修改 |
| llm-wiki | workshop 下供 agent 查阅的外部知识资源集合，放在 `llm-wiki/`；文档只在文末参考一节引用，所依赖的结论写在文档正文中；`src/`、`env/` 不引用它 |
| 反思（reflection） | agent 定期回顾一段时间里的工作，把值得留下的东西整理成 PR 交给人审，由定时器触发 |
| 自动更新（auto-update） | 宿主上的常驻入口每隔固定时间更新独立的受管 pylon 检出并运行 `pylon skills update`；不改人的 `~/src/pylon` 工作副本，第一版只更新检出和 agent 策略分发，不重建、切换或重启软件 profile 与服务 |
| recap | agent 每天（日 recap）或每周（周 recap）把人做过的工作总结给人读；不是 PR，和反思读同一批会话记录。还没做，见 reflection 项目第 6 步 |
| session 笔记（session notes） | 一次会话的待办，独立于各 workshop。宿主和每个盒子分别保存在自己的家目录中 |
| 策略仓库（policy repo） | 配置为 `role = "policy"` 的 Git 来源，可以提供全局偏好、skills 和盒子策略。每台宿主最多配置一个，未配置 `[policy]` 时沿用 `agent-policy`。 |
| 领域表（area table） | `README.md` 里的领域表：有哪些领域、维护标准、级别、实现依赖、入口。上限一页。改它要人点头 |
| 模块（module） | 实现一块代码功能的单元，边界按实现划分，可以服务多个领域 |
| 级别（level） | 人需要懂一个领域到什么程度：能用、能管、能讲。顺着实际实现依赖往下传，普通资料引用不触发升级 |
| 能用（use） | 知道它存在、干什么、怎么用 |
| 能管（operate） | 还知道它碰什么、坏了会怎样、怎么关掉 |
| 能讲（explain） | 懂设计本身和关键决定 |
| 影响范围（blast radius） | 一个领域碰到的权限、秘密、数据、网络和主机，坏了会怎样，怎么停下或恢复。写在 `docs/<area>.md` |
| 项目（project） | 为取得具体结果而推进、有可观察完成条件的一件事，放在 `docs/projects/<yymmdd>-<project>/`；可以涉及多个领域 |
| 项目索引（project index） | `docs/projects/README.md`，未归档项目清单的唯一来源，链接各项目的结果定义和 `TODO.md`；状态与进度仍只在各 `TODO.md` |
| 预期结果（expected outcome） | 一个阶段结束后，谁能做什么、什么问题得到解决，或获得什么可用于决定的结论；定义在项目 `README.md` |
| 验收标准（acceptance criteria） | 判断预期结果是否达到的可观察条件；定义在项目 `README.md`，已取得的证据和进度记在 `TODO.md` |
| 优先顺序（priority order） | workshop 内跨项目、当前要推进的预期结果的先后及取舍；唯一来源是 `docs/priorities.md` |
| 状态（status） | 项目 `TODO.md` 标题下的第一行；未归档时三选一：进行中、等人（要定什么）、挂起（原因）；完成或取消后归档时写已完成或已取消，保留验收证据或原因，暂时搁置而归档的保留挂起及原因 |
| 步（step） | 项目 `TODO.md` 里的一条，带编号和语义名 |
| 交接（handoff） | `step-<n>-handoff.md`，第 n 步交给下一个 session 的文档 |
| 活文档（living doc） | 描述现状、随时改的文档；领域入口和 guide 开头标明所属领域并链接入口，跨领域可列多个；全局文档标注整个 workshop，独立主题资源不强制关联领域 |
| 用法手册（guide） | `docs/<area>/<topic>-guide.md`，不带日期，描述 `main` 上的现状 |
| 设计文档（design doc） | 项目里的 `<topic>-design.md`，项目进行中可以改，随项目归档 |
| 记录（record） | 项目里的 `<topic>-<kind>-<yyyymmdd>.md`，一次发生过的事，写完不改 |

## 仓库

| 术语 | 含义 |
|---|---|
| pylon | 本仓库，公开的 workshop |
| uraj | `wenxin-wang/uraj`，pylon 的前身；模块的迁移边界与退役安排由 uraj-migration 项目梳理 |
| garden | `wenxin-wang/garden`，人的公开笔记和主页（原名 pylon） |
| sketchpad | `wenxin-wang/sketchpad`，重新开始的个人作品仓库；原名 khalis，旧内容保留在 `khalis-deprecated` 分支 |

## 知识检索

| 术语 | 含义 |
|---|---|
| 分类（category） | llm-wiki 索引按页面可复用的知识主题分组时使用的名字，每页一个；优先沿用已有且合适的分类，不按某次工作的用途分类 |
| 文件系统（filesystems） | llm-wiki 的知识主题分类，收录文件系统及文件操作的行为与限制，包括链接、reflink、副本独立性和 Git 本地 clone 的文件共享行为 |
| 标签（tag） | 附在资料上的标记，供检索或组合浏览；一份资料可以有多个标签 |
| 受控词表（controlled vocabulary） | 在一个检索范围内维护的一组标签及其定义，统一同义词、语言和词形 |

## 盒子（boxes）

| 术语 | 含义 |
|---|---|
| 盒子（box） | agent 工作的地方：一个长期存在的容器，coding agent 和它用的 Podman 都在里面，每个盒子对应一件事 |
| 特权盒子（privileged box） | 允许通过 SSH 登录人的宿主普通账号、专门用来管理宿主的[盒子](projects/261126-contained-agent-v2/privileged-box-design.md) |
| 跨盒转交（cross-box transfer） | 把任务交给另一个盒子，获批后由宿主在目标盒子的 Paseo 新建一个可见的主 agent |
| boxes | 负责长期盒子的运行、授权执行、凭据入口和恢复的领域，入口为 [boxes](boxes.md) |
| 盒子回收站（box trash） | 宿主存放已删除盒子专属数据的目录（保留一个月，不包含从主机挂入的共享路径），每次删除生成独立的回收站 ID，恢复时可据此选中一份数据 |
| 盒内文件树（box file tree） | 盒子里可见的全部目录和文件，包括系统目录、临时目录、盒内家目录和获准挂载 |
| 文件系统层次标准（Filesystem Hierarchy Standard，FHS） | 约定 Linux 系统中常用文件和目录的位置。盒子只提供部分兼容路径，供预编译程序找到动态加载器和共享库 |
| 盒内家目录（box home directory） | 盒子独立保存的用户主目录；沿用宿主的路径，内容由本盒数据和获准挂载组成，配置、登录和会话跨重建保留 |
| 路线 C（route C） | 每个盒子跑自己的 Paseo daemon，主机 daemon 用 Paseo 自带的 connected hosts 连各盒子，app 只和主机 daemon 配对 |
| 盒子管理服务（box manager） | 主机上用户级的服务，起停盒子，在运行中给盒子加、撤授权（挂载、网络规则、设备、凭据） |
| 回环地址（loopback address） | 用于连接自身网络环境内服务的本机地址，如 `127.0.0.1`；本项目中宿主和盒子有各自的网络环境，盒内的 `127.0.0.1` 指盒子自身 |
| 服务器公钥记录（known_hosts） | SSH 客户端保存的目标服务器公钥记录，用于核对所连接的服务器身份；正式目标的公钥或指纹先由人核对，再提供给盒子 |
| 审批通道（approval channel） | 人在盒外查看请求并批准或拒绝的通道；普通盒子的跨盒转交走宿主 Paseo 插件与宿主审批服务，`sudo` 提权走 Arbiter 通行密钥验签（批准和拒绝都要验签） |
| store 产物（store artifact） | Guix 构建或导入到 `/gnu/store` 的对象，以固定路径标识；任务产物可提供执行入口并引用所需软件依赖 |
| 派生（derivation） | Guix 的构建描述，以 `.drv` store 文件记录构建器、输入和输出等信息；派生身份相同不等于已经检查产物逐字节可复现 |
| 依赖闭包（dependency closure） | 一个 store 产物及它直接、间接引用的全部 store 对象 |
| GC root | Guix 垃圾回收时保留的根；它及其引用闭包不会作为无用对象回收，普通符号链接须登记后才起这个作用 |
| 能力（capability） | 可供人查看和请求的已知操作定义，说明用途、实现、参数和允许的审批方式；有定义不等于某个盒子已获授权 |
| 操作授权（operation grant） | 人批准可核实的身份在指定机器、权限范围和有效期内执行操作的许可；可覆盖多次 sudo，固定能力的授权也可按资源和参数限定 |
| 仓库来源（repository source） | clone 到盒子里的仓库从哪里取得：代码托管平台的 Git 远端 URL，或主机上的本地仓库路径 |
| 盒子策略（box policy） | 以声明式配置写明一个盒子有哪些资源授权（挂载、共享路径、网络、设备、凭据），逐盒部分放在策略仓库或宿主配置目录的 `boxes/<盒子名>.toml`，所有盒子共用的部分可放在 `boxes/_default.toml`；不选择本盒的全局偏好和 skills |
| 默认策略（default policy） | 放在策略仓库或宿主配置目录的可选 `boxes/_default.toml`，格式与逐盒盒子策略相同，对每个盒子生效并追加到逐盒授权；不能逐盒排除，与逐盒文件重复或重叠的授权报冲突 |
| agent 策略快照（agent policy snapshot） | 从已批准的 agent 策略准备的一版完整偏好和全局 skills 文件，向所有盒子提供相同内容；不包含盒子策略、登录凭据或本盒自行安装的 skills |
| 生效前检查（pre-apply check） | 来源仓库的新提交在宿主上生效前的两道检查：来源更新由获准账号操作，盒子策略格式有效；实际操作者检查不等同于核验 PR 审阅 |
| 共享路径（shared path） | 不进盒子的仓库副本、直接从主机挂进盒子同一路径的目录，是盒子策略里的一类授权 |
| 构建缓存（build cache） | 构建工具保存的中间或最终产物，供后续构建复用，减少重复计算 |
| SHA-256 | 根据内容计算固定长度值的哈希算法；文档记录文件内容的 SHA-256 值，用于核对内容是否相同 |
| 测试凭据（test credential） | 测试程序生成、仅由本地测试服务认可的凭据，没有真实 GitHub 权限 |
| installation access token（简称 App token） | GitHub 为 App 的某次安装签发的短期凭据，操作记在 App 身上；仓库和权限不能超出该次安装的授权。文档首次写全名，后文统一用简称 |
| 个人访问令牌（personal access token，PAT） | 与 GitHub 用户账号绑定的凭据，操作记在该用户身上；classic 按 scope 限权，fine-grained 按仓库和具体权限限权 |
| 机器账号（machine account） | 专供自动化使用的普通 GitHub 用户账号；与 GitHub App 的 Bot 身份不同 |
| 代码所有者（code owner） | GitHub 的 CODEOWNERS 文件为路径指定的审阅用户或团队；开启必审规则后，匹配路径的改动须获其中一个所有者批准 |
| 规则集（ruleset） | GitHub 对指定分支、标签或推送强制执行的一组限制。多个规则集可以同时生效，各自指定哪些身份能绕过本组限制 |
| 代码托管平台（forge） | 托管 Git 仓库，并提供 issue、PR、账号权限等协作功能的平台，如 GitHub、GitLab、Forgejo；选择凭据时，平台的域名（如 `github.com`）标识要访问的代码托管服务 |
| 本地接收仓库（local receiving repository） | 接收盒子所推分支的本地 Git 仓库，由独立服务管理；盒子不能直接改它的配置、hooks 或其他盒子的引用 |
| 代码发布服务（code publishing service） | 持有远端代码写凭据，按策略把本地指定提交推到远端工作分支并创建或更新 PR 的受限程序 |

## Guix

| 术语 | 含义 |
|---|---|
| Google Antigravity CLI | Google 的终端 coding agent，Guix 包名为 `antigravity-cli`，命令为 `agy`，Paseo provider ID 为 `antigravity` |
| Guix profile（profile） | 一组 Guix 软件包组成的环境，有独立的 generation 和回滚入口；提供软件和搜索路径，本身不启动服务，也不提供进程或权限隔离 |
| 热更新 profile（hot profile） | 宿主通过 `/run/box-profiles` 只读提供给盒子的 Guix profile。宿主切换 generation 后，盒内新调用的命令和重新读取的配套 skill 随之切换 |
| generation（代际） | Guix 为 profile 或 Guix Home 保存的一次版本；当前选中的 generation 与运行进程实际使用的 generation 可以不同，切换时须分别核对；应用数据另行保留 |
| Guix Home | 声明和部署一个用户的软件 profile、环境变量、配置文件和用户服务的 Guix 工具；可以独立部署，也可以嵌入 Guix System |
| 环境组合（environment composition） | 用 Guix profile、程序启动入口和宿主配置组合出可运行的环境；profile 可以由 Guix Home 管理或单独安装，按实际更新范围划分部署单位 |
| 独立 Home（standalone Home） | 不通过 `guix-home-service-type` 嵌入操作系统、直接由 `guix home reconfigure` 独立部署和回滚的 Guix Home，在 Guix System 与 foreign distro 上采用同一部署方式 |
| 同源基线双层 channel lock（dual-layer shared-baseline channel lock） | 核心 `channels-lock.scm`（仅 `guix` + `nonguix`）供盒子与通用包使用，宿主扩展 `channels-hosts-lock.scm` 复用相同的 `guix` + `nonguix` 提交并仅追加宿主/桌面所需的外部 channel，常态共享 `/gnu/store`、异常时隔离第三方小 channel 波动 |

## 宿主、秘密与隐私

| 术语 | 含义 |
|---|---|
| 宿主配置（host configuration） | 面向具体机器的 Guix System 声明（内核、硬件、存储、网络、系统服务）及共享的独立桌面 Home，归属 [hosts](hosts.md) 领域 |
| 宿主秘密（host secret） | 真正的凭据（密码、API token、私钥、具备投递/访问能力的私有 capability URL），泄露会直接导致未授权访问；仅此类资产由 SOPS 加密管理，运行时解密到 `/run/secrets/`，永不进入 `/gnu/store`，归属 [secrets](secrets.md) 领域 |
| 宿主隐私（host privacy） | 非凭据、但不想放进公开仓库的个人或主机私有信息（内网 IP、私有域名、主机清单、公钥、VPN 服务器地址与端口、硬件序列号、显示器排布、账号/群号映射等）；不进 SOPS、不加密，以明文存放在私有配置仓库中 |
| 私有配置仓库（private config repository） | 独立于公开仓库 `pylon` 的私有 Git 仓库，明文保存宿主隐私与公钥元数据，并在 `secrets/` 下保存 SOPS 加密后的宿主秘密；宿主求值时通过环境变量 `PYLON_PRIVATE_DIR` 显式传入 |
| 合成测试夹具（synthetic test fixture） | 公开仓库 `pylon` 内置的无隐私占位配置（全部使用 RFC 5737/2606 保留地址与哑公钥/哑密文），仅在显式设置 `PYLON_ALLOW_EXAMPLE_PRIVATE=1` 时用于公开求值与 dry-run 验证，禁止用于真实宿主部署 |

## 浏览器

| 术语 | 含义 |
|---|---|
| agent-browser | 通过 Chromium DevTools 协议操作网页、提供页面快照和交互 dashboard 的上游 CLI |
| browser-profile | 管理浏览器登录身份、登录快照和独立任务副本的 Python 工具；本例的 Guix 包还提供 Chromium 私有显示入口 |
| 浏览器登录快照（browser login snapshot） | 人将浏览器身份发布后得到的副本；新任务从它复制 profile，任务里的变更不回写快照 |
