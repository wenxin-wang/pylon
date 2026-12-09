# 盒子家目录初始化

盒内文件树是盒子里能看到的全部目录和文件；这里讨论其中的盒内家目录（HOME）。
它由每盒独立保存，沿用宿主（Host）家目录的绝对路径，配置、登录和会话跨重建保留。
它与另一项目使用的 **Guix Home** 分工不同：后者管理用户的软件、配置和服务环境；
这里明确盒子第一次启动时提供哪些数据、以后由谁更新。总体边界沿用
[盒子边界清单](box-boundary-design.md)，进度和证据见 [TODO](TODO.md)。

已有产物是[项目工作目录](../../../exp/261126-contained-agent-v2/)中的临时入口，
用于真实登录与人的首次信任。下表描述它的接入清单；[正式接入提议](#正式接入提议)
接着说明谁负责更新配置、凭据流程和验证顺序。人本轮确认先做设计；其中的新处理方式仍是
建议，正式宿主路径与策略字段尚待确定；实现责任按
[boxes 与 skills 的分工](box-maintenance-design.md)承接。

## 首次提供什么

| 对象 | 首次提供与后续更新 | 临时入口的覆盖 |
|---|---|---|
| 盒内家目录 | 每盒新建，0700；同盒配置和数据持续保留。重建 rootfs 不重置 HOME | `STATE/home` 挂到人的家目录路径；每次进入创建新 rootfs |
| Codex 用户配置 | 首次导入明确选择的非秘密初始设置；以后由 Codex 和人在盒内修改，重建时不覆盖 | 默认启用 hooks、使用文件认证存储；可选导入模型和 provider 配置，字段限制见下文 |
| 全局偏好 | 所有盒子使用相同的已批准偏好，宿主更新；两个工具保持原有入口路径 | 显式 `--preferences FILE`，链接到 `.codex/AGENTS.md` 和 `.claude/CLAUDE.md` |
| 全局 skills | 所有盒子都能发现和按需加载同一套已批准的全局 skills，含配套脚本、hook 定义和资源；不带无关检出和 Git 历史 | 原型仍需显式 `--skill NAME=DIRECTORY`，复制选定目录，只读挂载；默认整目录链接，快照原型逐 skill 链接 |
| 项目 | 按已有仓库来源设计 clone，只带已提交内容，沿用宿主目录布局；一盒可放多个仓库 | 重复传入本地 `--repository PATH`，以 `--no-hardlinks --dissociate` clone 到盒内相同绝对路径；本例同盒放 sketchpad 与 pylon |
| 项目信任、hook 信任 | 全新 HOME 中由人首次分别确认；同盒重启、重建和恢复会话保留 | 初始化不写任何信任，也不传 bypass；人通过 TUI 和 `/hooks` 审阅 |
| Codex 登录 | 首次按人的选择在盒内登录，或从宿主复制一次；认证状态随 HOME 保留 | `--box-config FILE` 的 `codex.auth` 选择 `login` 或 `copy-host`；复制由初始化代码执行。文件存储用于这个临时实验，不据此决定全部 provider 的秘密提供方式 |
| Git 配置 | 明确盒内身份和所需 helper；不继承人的全局凭据配置 | clone 时不加载宿主全局 Git 配置；保留来源的远端 `origin`，没有远端时移除临时本地 `origin`；身份和凭据 helper 尚未初始化 |
| SSH | 专用 agent、获准身份、经人核对的服务器公钥记录（`known_hosts`）与 SSH 客户端配置；宿主只增删自己提供的 key，保留盒内自行添加的 key | 每次进入只有空的专用 agent，无真实 key 和目标。真实管理目标仍待接入 |
| session 笔记 | 按已定要求可读写挂入宿主的 `~/.local/state/agents/`，是共享数据 | 可显式 `--notes DIRECTORY`；离线检查只使用生成的共享目录 |
| Paseo、Guix、Podman 与缓存 | 保留各盒状态；软件及启动环境接环境组合项目，缓存与 GC root 另验 | 当前入口提供 Codex、Python、Git、shell 和 OpenSSH 等实验工具；显式暴露调用环境中已安装的原生 `bwrap`、`rg` 与 `find`。不启动 Paseo、不接 Guix daemon 或嵌套 Podman |
| GitHub 凭据 | 通过本盒 socket 显式领取短期登录，私钥留在宿主；公开贡献 PAT 仍须列获准盒子 | `enter` 可显式接入本盒 socket、客户端和原生 gh；领取后独立 gh/Git 复用临时登录，重建后重新领取；PAT 尚未接入 |
| 浏览器登录、其他秘密 | 依既定授权逐项提供 | 此入口尚未提供，也不继承宿主 provider key、代理和其他环境变量 |

GitHub 凭据可在 `enter` 时显式添加 `--github-credentials DIRECTORY --gh NATIVE_GH`：
只读挂入本盒 socket 和受维护的客户端，把原生 gh 放入 PATH，不复制宿主登录、私钥或
身份包装脚本，不改持久 Git 配置。服务启动、原生 gh 调用与 Git helper 用法统一见
[GitHub 凭据入口](../../boxes/github-credentials-guide.md)，其真实接入证据仍以 [TODO](TODO.md)为准。

初始 Codex 配置只接受字符串形式的 `model`、`model_provider`、
`model_reasoning_effort`、`web_search`、`personality`，以及 `features.hooks`。
`model_providers` 的每项只接受 `name`、`base_url`、`wire_api`、
`requires_openai_auth`；URL 不接受用户名、密码、查询或 fragment。
`cli_auth_credentials_store` 固定为 `file`。项目和 hook 信任、MCP、权限设置、环境 key
及内联 bearer token 等不能从初始设置文件导入。该限制控制导入字段，不证明人选的文件没有秘密。
已有 HOME 再执行初始化会报错；配置升级不能通过再次导入初始设置完成。

## agent 策略怎样提供

全局偏好和 skills 统称 **agent 策略（agent policy）**，包含 skill 所需的脚本、hook
定义和资源。正式接入时，Host 从已批准的固定提交整理并复制偏好、全部全局 skills 和
配套文件，供所有盒子读取相同内容；不带来源 Git 历史、盒子策略或登录凭据。
不设按盒筛选全局偏好和 skills 的配置。盒子策略只规定资源访问权限；能加载 skill
不代表取得它所需的目录、网络或凭据。
为更新准备的一版完整文件称为 **agent 策略快照（agent policy snapshot）**，见
[术语表](../../glossary.md)。它不包含盒子策略或登录凭据。

下面的路径与显式文件选择是临时原型的接口，用来验证初始化和更新，不是正式接入的
每盒选择规则。正式接入要把原型的手选输入改为共用来源，怎样供各盒读取仍待确认。

`STATE/agent-policy` 只包含显式选定的偏好和 skills，整体只读挂到
`/run/box-agent-policy`，HOME 中的标准入口链接到这里。不挂来源仓库、源检出的父目录
或整个宿主 `.agents`。选定 skill 内的相对/绝对内部链接转换后仍可解析，指向所选目录外
的链接、断链和特殊文件会拒绝，失败初始化移除自己的半成品；`.git` 与 `__pycache__`
不复制。正文里引用的外部文件仍须逐 skill 盘点，不能只靠链接检查声称依赖已经齐全。

新建状态的锁文件为 `agent-policy.lock`，暂存前缀为 `.agent-policy-building-`。
旧状态通过格式号选取兼容路径，旧名称只保留在路径解析和对应测试夹具中；
进入、更新和清理沿用该状态原有路径，不迁移或改写已有 HOME 的入口链接。

默认临时布局把整个 `~/.agents/skills` 和 `~/.claude/skills` 链接到只读快照。
新建时显式选择的[固定清单快照原型](#固定清单快照原型)改为可写目录内逐个链接，
供验证[盒内添加 skill 与临时软件](#盒内添加-skill-与临时软件)；已有 HOME 保留原布局。

临时入口不验证来源仓库的批准状态，也不运行 `pylon skills update`；调用者要先选定
获准输入。正式接入继续复用 [skills](../../skills.md) 的来源与更新流程，提供所有盒子
共用的全局偏好和 skills；不另设每盒文件选择清单。本原型不改宿主链接、hook 或来源检出。
默认布局由盒外直接修改文件；固定清单原型先准备完整版本，再切换 `current` 链接。
自动向各盒提供文件、增删偏好或 skill 及工具自动刷新仍待接入；实测范围见 [TODO](TODO.md)。

只读挂载保护提供的文件，同盒程序仍能改自己的 HOME 或替换入口链接。它不强制 agent
遵守偏好，也不在同盒进程间隔离秘密。Codex 的 hook 信任针对 hook 定义，不能当成
脚本文件及其依赖的完整性校验；来源更新仍须经过盒外批准。

## 正式接入提议

先沿用已定的每盒持久 HOME、Host 向盒子提供获准 agent 策略、GitHub App 和专用 SSH agent，
把临时入口中仍由调用人手工准备的内容接到 `box-manager`。下面是设计提议，
用于审阅接入边界；正式盒子入口与凭据服务仍未提供，来源批准的当前能力见
[skills](../../skills.md#来源批准与恢复)。

### 谁负责更新配置

建议按对象明确写入者，避免宿主更新、应用保存和盒内修改相互覆盖：

| 对象 | 负责更新的人或程序 | 更新与冲突处理 |
|---|---|---|
| 模型、provider 等非秘密初始设置 | 建盒时由人明确选择，初始化程序按允许字段导入 | 只在首次创建写入；以后由人在盒内或工具自己的设置入口修改，不因重建、软件升级或模板更新而重置 |
| 项目信任、hook 信任、登录、session 数据 | 人确认后由工具保存到本盒 HOME | 管理程序保留文件，不合并或代写信任；hook 定义改变后由人重新审阅 |
| 全局偏好与 skills | 宿主从通过生效前检查的来源准备相同内容，向所有盒子提供 | 盒内入口指向只读文件；采用快照时，更新失败保留上一份完整快照并报告 |
| 本盒自行添加的 skills 与软件 | 人或 agent 在本盒 HOME 内安装和更新 | 保留可写安装位置，重建保留；宿主更新全局文件时不覆盖，也不自动提升为全局来源 |
| 仓库内配置与项目 skills | 各仓库自己的提交与 PR | 与仓库代码一起更新；不混入宿主全局配置模板 |
| Git 的 `user.name`、`user.email` | 人选择盒内默认署名，初始化程序写入 | 仓库可设自己的署名；建议启用 [`user.useConfigOnly`](https://git-scm.com/docs/git-config#Documentation/git-config.txt-useruseConfigOnly)，缺失就报错，不猜宿主身份 |
| Git helper、凭据 socket 路径、`known_hosts` 与 SSH 客户端配置 | 管理程序按当前盒子授权提供 | 与可修改的用户设置分开保存；入口被替换或占用时报告冲突，不覆盖用户文件 |
| PATH、CA 与 XDG 状态路径 | 所选软件入口和盒子运行环境 | 每次启动从明确的 profile 与本盒 HOME 构造，不导入宿主整套环境 |
| Paseo 可变配置、身份和 worktree 状态 | 本盒 Paseo 与人 | 独立保留；具体首次配置随路线 C 验证，切换 profile generation 不重置身份 |

Codex 的项目配置可覆盖用户默认值，CLI 也可作本次覆盖；因此表里的模型初始设置只提供
默认设置，盒子权限仍由外层挂载、网络与凭据服务执行。OpenAI Docs 的
[配置说明](https://learn.chatgpt.com/docs/config-file/config-basic)确认了这些层次及
项目需要先受信任；正式入口要用所选 CLI 版本核对实际解析结果。

“首次”按 HOME 区分：全新盒子从未确认信任，需要人审阅；同盒重启、重建 rootfs 和
恢复会话沿用 HOME，不重复初始化。换到新项目路径是否提示，以所选版本行为为准；
hook 定义改变须重新审阅，见 OpenAI Docs 的 [Hooks](https://learn.chatgpt.com/docs/hooks)。
初始化不从宿主或另一盒复制信任、登录和整份工具配置，MCP、权限和凭据 helper 等
也不由初始设置文件自动继承。

agent 策略建议仍走既有来源同步流程：按
[生效前检查](box-design.md#生效前检查)验证来源提交，再从该提交准备共用的全局偏好
和全部全局 skills。记录来源提交、文件清单和文件内容的 SHA-256 值，用于核对内容是否
相同，不带来源 Git 历史；重用现有的文件复制与链接检查，补查 skill 正文引用的外部依赖。
当前 `pylon skills` 已接来源批准、盒子策略格式检查与宿主安装；向盒子提供和更新全局策略
文件的流程仍未接入。`update` 成功表示已安装的来源通过检查，盒子授权的执行和盒内文件
更新仍须另行接入。

为避免盒子读到只更新一半的文件，建议先在宿主准备完整快照，通过检查后再切换到新版本。
只读挂载使用稳定父目录，内部以 `current` 链接选择完整快照，HOME 的工具入口指向
该链接下的文件；更新替换内部链接，不替换被 bind mount 固定的父目录。
供盒子读取的目录只装共用的全局偏好和 skills，所有盒子取得相同内容。共用同一份只读目录，
还是为各盒保存相同副本，在接入时确定；这不需要每盒选择规则。失败时保留上一份，
修复后重试；正常版本更新暂留旧快照，避免立即删除仍被引用的文件。旧版本何时可以
安全清理、怎样确认已不再使用，仍待接入确定。来源删除偏好或 skill 时同步处理旧版本
和程序创建的对应偏好、skill 链接；清理失败、已打开文件或仍被进程使用的内容须报告，
不能只换链接就宣称完成。这一机制保证切换前快照完整，不保证执行中的脚本或分次读文件的
进程始终看到同一版。
旧 session 已加载的偏好和 skill 内容也不会自动消失；新 session、恢复和压缩后的加载分别留证据，
需要重新读取配置的进程按工具实际行为处理，不为更新自动打断所有 session。

用户可写设置的显式迁移建议单独执行：先停下会写同一文件的进程，备份、检查差异，
再以临时文件和改名替换写入。遇到未知字段或本地改动不猜合并结果；失败恢复原文件。
这与只读 agent 策略的快照更新分开，登录文件和数据库不进入通用配置迁移。

### 盒内添加 skill 与临时软件

建议 `~/.agents/skills/` 与 `~/.claude/skills/` 都保留为本盒可写目录。宿主为每个获准
skill 建单独的链接，目标是 `/run/box-agent-policy/current/skills/<name>`；盒内自行
添加的 skill 则放在目录内，随 HOME 保留。管理程序记录自己创建的 skill 链接，只更新
这些链接；路径被本地目录或其他链接占用时报告冲突，不覆盖。本地安装也须避开已有路径
和 skill 名称，不依赖同名 skill 的加载顺序。项目 skill 继续按 workshop 约定随仓库
放在 `.claude/skills/`，由 `.agents/skills` 链接供 Codex 读取。
本盒新增的用户级 skill 如需两个工具共用，由本盒在另一工具入口加链接，不由宿主安装。

OpenAI Docs 的 [Build skills](https://learn.chatgpt.com/docs/build-skills)确认了 Codex 的
用户、仓库目录和逐 skill 链接支持，并说明会自动发现变动，未显示时重启 Codex。
选用的 0.174.0 和 Claude Code 仍须各自验证发现、调用与运行中刷新；“目录可写”
不能替代工具实际加载的证据。由现有整目录链接迁移时，先核对入口和备份，再改为逐项
链接，不递归删除入口内的内容。

skill 所需的 binary、解释器和库要另行提供，并让实际执行进程的 PATH 或显式程序
路径能找到它们。优先沿用已定的盒内 Guix profile；Guix 尚未收录的软件，允许先把
兼容的 binary 或其他用户级安装放在本盒 HOME 中试用，不要求先完成正式打包。
安装说明应给出依赖、入口与卸载方式；实际能否运行须验证解释器、动态库及所需设备。
运行中进程不会因修改启动配置就取得新的 PATH，必要时使用显式路径或重启相应进程。
这些操作仍在已有挂载、网络、设备和凭据授权内，不授予宿主安装或服务管理权限。
当前临时入口没有接 Guix daemon 或嵌套 Podman，这两条安装路径仍需接入实测。

### 凭据的取得、续期与撤销

先把 Git 署名与远端操作身份分开：commit 的 author/committer 是可修改的元数据；
GitHub 上是谁 push、提 PR、review，取决于请求使用的凭据。署名的具体名字和邮箱由人
选择，不能通过复制宿主 `.gitconfig` 或凭据来推断。

GitHub App 提供的短期凭据称为 installation access token（下文简称 App token）；
开发和权限申请 issue 使用各自范围的 App token。

| 凭据用途 | 提供与续期 | 撤销或失效后的行为 |
|---|---|---|
| 自有开发仓库的 App token | 宿主保留私钥；每盒 socket 按目标仓库选安装，按当前策略签发 App token | 停止签发与续签；已发 App token 最多继续有效一小时，沿用已定取舍 |
| 权限申请 issue | 同一宿主服务单独提供仅限策略仓库、Issues 写权限的 App token | 开发仓库清单为空仍可申请；不能取得代码或策略 PR 权限，issue 关闭不代表获准 |
| 公开上游贡献 PAT | 宿主保管，只向明确获准的盒子提供机器账号凭据 | 禁用取用不会收回已交出的 PAT；到期或在 GitHub 撤销另行管理，不套用 App 的一小时边界 |
| SSH 登录 | 宿主解锁获准 key，加载到每盒专用 agent；盒内通过专用 socket 请求签名，并取得 `known_hosts` 与 SSH 客户端配置 | 宿主只增删自己提供的 key；停止新签名不关闭既有 SSH 会话，也不撤销已取得的 sudo 权限 |
| Codex 的 ChatGPT 登录 | 本盒文件存储，首次可单独登录或按人的选择从宿主复制一次，由 Codex 负责刷新 | 刷新失败报告并要求重新登录；不自动从宿主重拷或换其他 key |
| provider 自用 key 与脚本额度 key | 仍需选择真正的隔离机制，再验证两个 key 同时存在时的选择 | 去掉环境变量或换成 helper，不足以证明同用户脚本无法读取；额度耗尽按既有要求报告并停止 |

宿主按代码托管平台的域名（如 `github.com`）、远端仓库和操作用途选择凭据。域名标识
要访问的代码托管服务。例如，访问 `github.com` 上的个人仓库和组织仓库，分别选用
各自获准的 App 安装。
建议宿主保存这些对应关系，记录每个目标及用途应使用哪个 App 安装、PAT 等凭据来源；
盒子策略另列本盒可取用的范围。对应关系只引用来源标识，token 或私钥另由宿主保管。
宿主上的 GitHub 凭据服务根据挂入盒子的 socket 识别调用方，再检查本盒授权；请求里的盒子名、
项目目录名或自行指定的凭据来源都不能代替这道检查。以 GitHub 为首例：

| 目标 | 凭据来源与边界 |
|---|---|
| 自有个人仓库 | 已定的 App 在个人账号下的安装，操作仍使用 Bot 身份 |
| 组织私有仓库 | 该组织下获准的安装；同一个 App 可以对应不同安装 |
| 对方指定身份的私有项目 | 预留单独接入获准 App、PAT 或 SSH 身份；须明确来源与授权，不自动复用公开贡献 PAT |

前两项沿用已有 App 方向；第三项是扩展提议，具体凭据来源、选择规则和私有项目身份要求
在接入该任务时确定，未据此新增凭据授权。多个 App 时来源须同时标识 App 和安装；
PAT 由宿主保管与替换；SSH 走专用 agent，不作为 HTTPS helper 的 token 返回。
同一仓库、同一用途对应多个凭据来源时先报告歧义，避免靠逐个尝试凭据选择身份。

每次领取开发用途的凭据（App token 或获准 PAT）先检查平台域名与仓库名。当前原型
只接受 `github.com`；仓库名转为小写，去掉 `.git` 后缀，例如 `OWNER/Repo.git` 转为
`owner/repo`，再按这个名称核对当前生效
授权、选择凭据来源。空开发清单和未知目标均拒绝。
App 来源每次只签发目标仓库及所需权限，显式填写仓库与权限两个参数；交给盒子的
PAT 仍保留它原本的仓库和权限范围，按目标选择凭据不会缩小 PAT 自身的权限。
[GitHub 签发文档](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-an-installation-access-token-for-a-github-app)
确认省略限制会继承安装的相应范围，App token 一小时到期。

App token 到期后，agent 主动向宿主重新领取；宿主仍保留 App 私钥并检查当前授权，
已获准范围不需要人每小时登录或重新批准。宿主不可达、App 安装失效时报告失败；
新增仓库或操作权限另走授权申请，人的策略批准和来源更新后再领取。PAT 到期由持有者
在盒外替换，不能套用 App 的重新签发流程。

12/07 人选择平常直接使用原生 gh/Git，凭据缺失、失效或权限不足时由 agent 按操作说明
主动领取或申请。盒内通过 `pylon github-credentials acquire` 指定目标仓库和用途，
将短期登录写入盒子入口指定的专用临时 `GH_CONFIG_DIR`；后续独立命令可复用。
Git 使用 `gh auth setup-git` 配置的标准 helper；删除逐命令启动入口、自写 Git helper 和
宿主重复 token 缓存。用法、临时文件权限、目标切换与清理失败见
[GitHub 凭据入口](../../boxes/github-credentials-guide.md)。

每次领取只签发一个目标仓库和用途，当前运行期间只有一份生效登录；切换仓库或用途后
原任务须重新领取，不自动解析 gh 子命令或为并发任务选择身份。容器重建后重新领取，
不把短期登录带入持久 HOME；已运行命令不透明换 token。
[gh 环境说明](https://cli.github.com/manual/gh_help_environment)确认环境 token 会覆盖配置登录，
因此发现覆盖变量时报冲突，不静默使用另一身份。申请失败或上游错误须停止；写操作的
实际结果不确定时先核对结果，不自动重试。例如创建 issue 超时可能已经成功。

宿主每次领取都检查当前盒子授权，客户端配置只方便使用。App token 及临时文件可被
同盒程序读取；日志只记录用途、范围、到期时间和结果，不记录凭据或完整环境。

SSH 沿用[只增删宿主提供的 key 的规则](box-boundary-design.md#ssh-凭据)，接入实验先用临时加密 key 和
测试 SSH 服务验证解锁、目标约束与 socket 重建，再选真实目标。主机密钥指纹须经人
核对后提供；未知或变化时报告，不自动接受扫描到的 key。SSH 登录与 sudo 授权分别验收。

OpenAI Docs 的[认证说明](https://learn.chatgpt.com/docs/auth)列出文件存储和正常使用时
自动刷新。建议首例继续保留本盒 `auth.json`，但它仍可被同用户脚本读取；真实刷新需
记录所选版本的刷新成功事件及随后模型请求成功，`login status` 或文件存在不能替代。
该刷新要求尚无新的运行证据；没有选用新的凭据存储、部署 provider 服务或证明脚本 key 隔离。

<a id="显式目标取凭据原型"></a>

### 指定仓库和用途取凭据的原型

原型保留供复现实验；当前受维护的前台服务与客户端见
[GitHub 凭据入口](../../boxes/github-credentials-guide.md)。临时 HOME 可显式接入该客户端，
真实宿主与 GitHub 验收分别记录，不用原型的合成结果替代。

这是项目工作目录中的实验，使用 Python 标准库，验证调用者指定仓库和用途后，宿主按
当前授权选取、缓存和重新签发测试凭据，以及 Git 和 gh 怎样通过本盒接口使用它们。
正式维护归 [boxes](../../boxes.md)，策略来源与生效前检查归 [skills](../../skills.md)。
宿主侧 [`github_credentials.py`](../../../exp/261126-contained-agent-v2/github_credentials.py)
接受调用者提供的已生效策略加载函数和 token 签发函数，不读取真实宿主凭据，也不实现
来源批准检查、JWT 签名或 App 安装发现。实验使用测试策略与本地 HTTP 测试签发接口；
接口返回的测试凭据没有真实 GitHub 权限。
它不意味着真实 GitHub 凭据服务已经可部署。

每盒独立 socket 由宿主指定身份，只将本盒 socket 的父目录只读挂到
`/run/box-credentials`。请求包含主机、仓库、用途和操作，不接受盒子名或凭据来源。
当前只接受 `github.com` 与 `OWNER/REPO`，仓库名规范为小写并移除 `.git` 后缀；
其他主机、URL、空路径、未知用途和多余字段均拒绝。

每次领取先检查当前授权，再按目标与用途找到唯一的 App 安装来源；开发清单为空
拒绝返回开发用途的测试凭据，但仍可按独立范围取得用于创建权限申请 issue 的测试凭据。
签发显式限定单个仓库与权限，申请 issue 只允许 Issues 写权限。当前实验不提供公开贡献
PAT 或 SSH 凭据。

宿主缓存只在进程内保存，以盒子、仓库、用途、来源和权限作为身份；每次命中前仍查
授权。离到期不足五分钟时重新签发，同一时间只处理一个请求，避免并发重复签发。签发返回后
再核对授权是否已变；失败就报告并停止，不改用旧 token 或其他凭据来源。重启宿主服务会丢掉缓存，
后续请求重新签发；签发函数返回的非法 token 或过短期限会拒绝。
缓存失效不主动吊销旧 token，沿用已发 App token 最多继续有效一小时的取舍。

盒内入口 [`github_credential_client.py`](../../../exp/261126-contained-agent-v2/github_credential_client.py)
用法如下。`SOCKET` 须是上述实验服务已提供的本盒接口，示例不是生产服务启动命令：

```sh
python3 exp/261126-contained-agent-v2/github_credential_client.py \
  --socket "$SOCKET" run --repository owner/repo -- \
  gh pr view 78
```

入口替换继承的 GitHub token 环境变量，设置 `GH_TOKEN`、`GH_HOST=github.com`、
`GH_REPO=github.com/owner/repo`，然后直接 `exec` 原生程序；标准输入、
退出状态与信号照常传递，不经 shell 拼接，命令失败后不自动重试。`GH_REPO` 提供默认目标，
原生 gh 显式参数仍可能选择另一个仓库；入口不检查或改写这些参数，也不阻止子进程
直接使用 token。真正的访问范围由 token 决定。跨安装不能用一枚 token 完成全部操作，
需分别选择目标并执行；公开贡献的跨仓库操作仍另验。

向策略仓库提权限申请时，加 `--purpose permission-issue`，仓库也须明确指定。
Git HTTPS helper 则由 Git 提供目标路径，不需要解析整条 Git 命令；实验用以下临时配置
验证它，不改宿主全局 Git 配置：

```sh
git -c credential.helper= -c credential.useHttpPath=true \
  -c 'credential.helper=!python3 /credential-probe/github_credential_client.py git' \
  fetch origin
```

上面使用实测盒内的脚本挂载路径和默认 socket；实际入口需安装后再配置。
helper 只处理 Git 传入的 HTTPS `github.com` 和完整仓库路径。`get` 返回短期凭据及
到期时间；`store` 不保存 token；`erase` 只清掉该盒该目标的宿主缓存。缺路径或被拒时
返回 `quit=true`，停止继续取其他凭据；已有其他 helper 要先清空。它不为失败的 Git
操作自动换身份或重新执行写操作。

这条流程沿用已有持续有效到撤销的仓库授权，不增加“两天到期”的盒子策略字段。
单枚 App token 的一小时由 GitHub 规定，自动领取处理其续期，不要求人逐小时批准。
配置、安装和授权故障可报告给人，由人决定是否交给有特权的 agent 修复；修复不能
顺带增加盒子权限。原型不记录 token 或子进程完整环境，凭据仍可被同盒程序读取。
入口在每次启动 gh 前自动领取仍有效的 token；单次 gh 命令运行期间，尚不能自动更新
它使用的 token。运行超过 token 有效期后的失败处理见上文。

复跑命令、实际覆盖与未覆盖项见[离线实测](github-credentials-measure-20261205.md)及
[主机 Podman 实测](github-credentials-host-measure-20261205.md)；结果与下一项记在
[TODO](TODO.md)。

### 验证顺序与共享缓存首例

建议分两段取证：先用没有真实 GitHub 权限的测试凭据、本地测试签发接口与独立测试
HOME 验证失败行为，再选真实 GitHub 安装、SSH 目标与登录会话验证。原始报告留在 git 外，
公开记录只保留可复用结论。
以下保留完整验证范围，已有证据与未覆盖部分以 [TODO](TODO.md) 为准；
它不替代项目近期验收范围的确认。

| 场景 | 要保留的证据 |
|---|---|
| 首次初始化与重建 | 只导入允许的初始设置；盒内修改配置后重建保留；全新 HOME 由人确认信任，同盒重建与恢复保留；新项目路径与变更 hook 另验；未选宿主配置不可见 |
| agent 策略更新与失败恢复 | 两个文件一起变更的快照发布、半成品不发布、坏链接拒绝、清理失败报告；下一次加载确实收到新内容，已有 HOME 和用户文件没有被覆盖 |
| 本盒安装 skill 与软件 | 盒内新增 skill 并调用依赖程序，记录安装后刷新或重启要求；宿主更新不覆盖本地目录，同名冲突报告；重建后保留，另一盒不可见；临时 binary 的执行与卸载另验 |
| Git 与 gh 选凭据 | 两个账号/安装及不同来源按仓库取正确身份，helper 与 gh 一致；区分上游 fetch 与 fork push；未知仓库、来源歧义、自报其他盒子、空授权均拒绝；写操作不因重试重复发生 |
| 权限申请用途 | 没有开发仓库授权仍能提 issue，代码读取、push 和策略 PR 被拒；人的策略批准通过检查后才启用新增范围 |
| 到期、撤销与断网 | 本地模拟到期和重试，真实 App token 到期后重新取用；撤销后的新请求拒绝，仍有效的旧 App token 另记；取凭据失败就报告并停止，不自动换用其他身份 |
| SSH 与 Codex | 临时加密 key 的解锁失败、按授权增删宿主 key 并保留盒内自加 key、socket 重建；真实目标认证另验；Codex 用真实刷新事件加成功模型请求证明续期 |
| 持久状态与范围 | 两 session 共用本盒 HOME，worktree 分开；重建保留配置、数据库和 profile，停止与清理不改宿主来源或其他盒子状态 |

**缓存建议首例：构建 pylon 现有精简 Home。** 使用同一 pylon 提交、
`env/guix/channels-lock.scm`、包模块及
[`paseo.scm`](../../../env/guix/home/paseo.scm)，沿用
[Home 构建检查](../../guix-packages/home-check-guide.md#构建并检查)中的
`guix time-machine … home build`，只构建、不激活 Home。它已有真实构建记录，输入
可固定；不以 sketchpad 当前只含入口文档的快照当作已有可构建配置。

同盒两个 session 各用自己的 worktree 和输出目录，共用本盒 HOME、Guix 客户端缓存
和已定允许的宿主 daemon。当前临时 `enter` 全程持锁，一次只进一个进程，不能直接
用于并发验收；实验需在同一持续运行的测试盒子里分别进入两个 session，记录 session
与 worktree 的对应关系。两个普通进程的局部检查不能单独算作多 session 验收。
先接通这项原型尚未提供的 daemon，再做以下比较：

1. 固定 channel、软件版本及构建参数，在 A 构建并记录实际派生、产物、构建/下载日志
   和耗时；记录运行前已有产物，不把已有宿主缓存称为空缓存首次构建。
2. B 从同一提交的不同绝对路径构建，核对派生是否相同、哪些产物直接复用、是否仍有
   本地构建或下载。若不同，先查路径进入派生的原因，不以耗时更短推断命中。
3. 两个 session 并发请求同一输入，再中断一个客户端并重试；核对 daemon 的实际任务
   与另一个客户端的结果，不只看 wrapper 退出码。临时修改一项影响构建的输入作为
   反例，确认得到新派生，原 worktree 不受影响。
4. 重建盒子后重复 B，验证本盒客户端缓存、profile 与产物保留；GC root 的盒内路径和
   宿主持久路径必须对应，并由 daemon 核实 root/target，而非只检查符号链接存在。

Guix 客户端缓存先使用本盒持久 HOME 中的路径，不共享宿主整个 `.cache`、profiles 或
其他盒子的可写 HOME。daemon 的 store 复用可能跨盒存在，应与同盒客户端缓存分别
记录，不能把 store 命中归因于共享 HOME。GC root 的正式路径与回收方式待生命周期
接入确定，实验只清理自己的客户端、输出和登记 root，不运行全局 GC。
这个首例只回答 Guix 构建的复用；C/C++ 编译缓存或其他工具的目录、有效性与并发
支持，要等实际任务选定后另验。

### 实现前需确定的选择

下面只保留尚未确认的接入选择；已定的 gh 方向见上文，具体部署值在部署侧选择：

- **agent 策略发布方式。** A：先构造完整快照，再切换稳定挂载内的链接；B：在已挂载目录里
  逐文件替换。建议 A，可避免把半成品作为新版本发布，代价是要管理旧快照的回收。
  B 的实现较少，但多文件更新中断时可能留下混合版本。已有 HOME 和信任保留的决定
  继续沿用；运行中加载与旧快照清理按上面的验证计划核对。
- **缓存首例。** A：先用 pylon 的锁定 Home 构建；B：先选另一个实际工程和工具链。
  建议 A，已有固定输入与构建记录；它的证据只覆盖 Guix。实际工程若有更迫切的缓存
  问题，应以该任务替换首例，并明确需要共享的具体缓存。
- **真实凭据范围。** provider key 隔离与真实认证目标按任务确定，App 安装、仓库范围、
  commit 署名、公开贡献 PAT 的获准盒子与 SSH 目标由人选择。已定的
  [维护分工](box-maintenance-design.md)不授予新的部署或凭据权限。

## 固定清单快照原型

这是 `exp/` 中的接入实验，验证初始化时选定的同一份偏好和 skills 清单内的内容更新。新建时加
`--agent-policy-snapshots` 得到格式 5；不加为格式 4，两者均使用 agent policy 路径。
`enter` 也能读取旧格式 2、3；更新和清理仅接受快照格式 3、5，保留各自原有路径。
普通布局不自动转换成快照布局。以下使用全新的测试目录和明确选定的来源：

```sh
python3 exp/261126-contained-agent-v2/home_init.py \
  --state out/box-snapshots init --agent-policy-snapshots \
  --repository "$HOME/src/pylon" \
  --preferences out/selected-preferences.md \
  --skill workshop="$HOME/.agents/skills/workshop" \
  --source-revision selected-input-revision

python3 exp/261126-contained-agent-v2/home_init.py \
  --state out/box-snapshots update-agent-policy \
  --preferences out/selected-preferences.md \
  --skill workshop="$HOME/.agents/skills/workshop" \
  --source-revision next-selected-input-revision
```

两个来源路径都须事先存在，示例的 revision 是调用者提供的标识，不是批准检查。
每次更新须给出全部相同名称的 skills，偏好文件的有无也不变。增删偏好或 skill 会报错，
不能用此入口宣称已经撤权。版本位于 `STATE/agent-policy/versions/<快照版本>`，
`manifest.json` 保存 revision、文件内容的 SHA-256 值、权限和链接目标；检查复制后的内部链接可达，
暂存目录在挂载父目录之外，文件准备完整后先移入版本目录，再通过一次改名替换 `current` 链接。
替换链接这一步是原子的，不保证进程分次读取的文件来自同一版本，也不更新旧 session 已加载的内容。
清单不证明正文引用的外部文件、binary 已齐全，
也不证明可变来源在复制期间没有改变。实际接入仍须从获准的固定提交准备文件。

`~/.agents/skills/` 与 `~/.claude/skills/` 是可写目录，宿主只建初始化时选定的链接。
盒内可添加其他 skill；需要两个工具共用时由盒内加链接。已有管理链接或父目录被替换，
更新会报告冲突，保留旧版本和本地内容。新布局的 PATH 包含本盒 `~/.local/bin`，
可将兼容程序装到这里；原型只验证过复制已有 Guix ELF，未证明任意外部 binary 可用。

更新锁避免两个发布者相互覆盖；碰到运行中的发布者会报忙，调用者稍后重试。旧版本
留到没有入口运行时显式清理：

```sh
python3 exp/261126-contained-agent-v2/home_init.py \
  --state out/box-snapshots prune-agent-policy
```

清理保留当前版本，移除旧版本、遗留 staging 和临时选择链接；入口运行中会拒绝。
锁只识别本实验的 `enter`，调用者仍须确保没有脱离入口的后台读取者。目录发布不提供
进程固定版本、断电持久性或权限撤销保证。Codex 的运行中检查显式调用
`skills/list(forceReload=true)`，未验证 TUI/Paseo 自动刷新、模型实际调用 skill 或
Claude Code 加载。这份原型尚未调用正式来源批准检查或管理服务，维护责任见
[boxes](../../boxes.md)与 [skills](../../skills.md)。
测量与复跑命令见[离线实测](agent-policy-snapshots-measure-20261204.md)及
[主机 Podman 实测](agent-policy-snapshots-host-measure-20261205.md)。

## 临时入口

本例是一项跨仓库任务：开发 sketchpad 中的系统配置，同时修改 pylon 中的共用实现。
假设宿主的两份仓库分别位于 `~/src/sketchpad` 和 `~/src/pylon`，盒内沿用这两个路径：

```text
~/                         # 每盒独立、持久的盒内家目录
├── src/
│   ├── sketchpad/          # 独立 clone
│   └── pylon/              # 独立 clone
├── .codex/                # 本盒配置、登录与 session
├── .claude/
└── .agents/skills/         # 获准 skills 的入口
```

在 pylon 仓库根目录执行，按实际宿主路径替换下面的两个来源；不要求宿主仓库搬到
`~/src/`。`STATE` 必须是新目录；其中以后可能有真实认证信息，不加入 git。
这里只选择已安装的 workshop skill，其他偏好和 skills 由人按实际任务明确添加。

```sh
python3 exp/261126-contained-agent-v2/home_init.py \
  --state out/box-first-use init \
  --repository "$HOME/src/sketchpad" \
  --repository "$HOME/src/pylon" \
  --skill workshop="$HOME/.agents/skills/workshop"
```

`--repository` 可重复，来源可用绝对路径、`~/...` 或相对当前目录的路径，目标固定为
盒内同一绝对路径。这个临时入口只处理人的 HOME 下的本地仓库；远端 URL、自选目标和
运行中添加仓库仍由后续正式入口接入。重复、嵌套或与工具配置重叠的目标会被拒绝；任一
clone 失败会移除本次初始化的半成品。来源中的未提交、未跟踪文件不带入。

若要提供初始模型配置，加 `--codex-config FILE`；提供全局偏好则加
`--preferences FILE`。认证来源另由 `--box-config FILE` 选择，见
[复用宿主 Codex 登录](#复用宿主-codex-登录)；省略时默认从宿主复制认证一次。
初始化不导入宿主 Codex 配置。入口需要 Guix store 中的原生
Codex ELF，不接受人的宿主包装脚本。以下路径是本次验证的 0.174.0；在其他机器上用
已安装原生程序的路径。此前 0.163.0 缺少共享 daemon 所需的完整本地包布局，TUI 首次
启动曾报错；临时入口保留 `--no-daemon`，使用前台运行路径，适用于新开、resume 和
login。0.174.0 的真实 TUI 恢复与新 turn 已通过，daemon 路径仍另验。
原生 Codex 自己的 Linux 命令沙箱还需要 `bwrap`；下面的 Guix shell 同时提供它及仓库
查找工具。入口只从调用环境选择这些原生程序的 store 目录，不继承宿主整个 PATH；
所选路径记在 entry 报告的 `entry_tools` 中。缺少 `bwrap` 时，登录和 TUI 仍可能启动，
但模型执行沙箱命令会失败，不能只凭 TUI 能启动判定可用。

旧的 0.163.0 在主机 Podman 内出现 `Can't mount proc on /proc`，只读任务需要额外
审批；外层 `/proc` 子挂载可在本地触发同一故障。改用仓库已有的 0.174.0 后，三种
挂载布局、两种命令沙箱策略的 39 项本地检查通过，PID 隔离、写入拒绝和网络拒绝仍
有效，见[命令沙箱兼容性实测](proc-sandbox-measure-20261204.md)。随后
[主机回归](proc-sandbox-host-measure-20261204.md)通过 63 项 Podman 检查，pylon
恢复后的真实沙箱工具调用直接成功。这里切换传给临时入口的程序路径，沿用已登录 HOME。

```sh
box_test_codex=/gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex

guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use enter --backend podman \
    --directory "$HOME/src/sketchpad" \
    --codex "$box_test_codex" -- --version
```

`enter` 默认从第一个仓库（这里是 sketchpad）启动；把 `--directory` 换成
`"$HOME/src/pylon"` 就从同盒的 pylon 启动，也可以选已加入仓库的子目录。两个仓库的
修改分别提交、提 PR。临时入口直接使用这些 clone；正式 session 的 worktree 仍按
[既有设计](box-design.md#文件怎么进盒子)交给盒内 Paseo，本轮不启动 Paseo。

每次进入新建并清理自己的 rootfs 和 Podman storage/runroot，HOME 与 agent 策略快照留存。
一次只允许一个入口进程；这不是同盒多 session 并发的验收。退出状态原样返回；
`STATE/runs/entry-*/report.json` 记录运行和清理结果，清理失败同时写出临时目录。
恢复这类 `/tmp/pylon-box-*` 遗留可使用原 HOME/SSH 实验的
[定点清理参数](box-boundary-design.md#在主机终端重跑原型)，不扫描其他目录。
前台登录/TUI 的输入输出不复制进入口日志；Codex 自己的文件仍留在 HOME。

默认网络关闭。离线初始化检查只需：

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/selftest.py \
    --backend podman --codex "$box_test_codex" \
    --output out/home-init-sketchpad-pylon-host
```

复跑时使用新的 `--output` 目录。此前多仓库入口的
[59 项离线 namespace 检查](home-layout-measure-20261204.md)及同组
[主机 Podman 检查](home-layout-host-measure-20261204.md)均已通过；增加真实命令沙箱
后的 63 项在 0.174.0 下通过离线 bwrap 和[主机 Podman 回归](proc-sandbox-host-measure-20261204.md)。
各轮均包含两代运行环境的清理。进度与下一项见 [TODO](TODO.md)。

`bwrap` 仅供 agent 做离线局部检查。显式 `--network` 才在 Podman 中用 pasta 提供网络，
并只读挂系统 CA bundle，默认 `/etc/ssl/certs/ca-certificates.crt`；该路径不存在或需要
专用 CA 时显式加 `--ca-bundle FILE`。这条临时路径还没有 v2 的目的地址限制，不是完整盒子边界。
真实登录和 TUI 的主机 Podman 证据见 [TODO](TODO.md)。独立网络检查入口已通过
认证与模型服务地址的[主机 pasta 实测](first-use-followup-host-measure-20261204.md#主机运行与清理)。

## 登录前的网络检查

`check-network` 复用同一份 HOME、pasta 和只读 CA 挂载，用隔离的 Python 检查名称解析、
TCP 连接、证书链与主机名。它不读取认证文件，不发送 HTTP 请求或模型请求。URL 只用于
选择主机和端口，路径不请求；只接受没有用户信息、query 和 fragment 的 HTTPS URL。

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use check-network \
    --codex "$box_test_codex" \
    --url https://auth.openai.com
```

设备码登录先检查 `https://auth.openai.com`，ChatGPT 模型连接另查 `https://chatgpt.com`；
使用 OpenAI API key 时另查 `https://api.openai.com`。检查网关时换成所选 provider 的
HTTPS URL。需要专用 CA 则和 `enter` 一样传
`--ca-bundle FILE`。成功输出的 `dns`、`tcp`、`tls` 均为 `true`，退出 0；失败只报告完成
到哪层及异常类，不输出服务响应或凭据。工作进程最多运行 40 秒，超时后停止并清理。

结果另存于这次 `STATE/runs/entry-*/report.json` 的 `network_check`，超时则记为
`timed_out`；清理结果仍在 `cleanup`。交互登录和 TUI 的输出不写入这些报告。
DNS/TLS 成功只说明该主机的连接与证书检查通过；认证和真实模型 turn 分别验收。

[本地检查记录](network-check-measure-20261204.md)覆盖临时证书的正反例、入口超时清理
及原有离线回归；[主机实测](first-use-followup-host-measure-20261204.md)另覆盖真实
认证与模型服务地址，两次均退出 0、清理通过。

## 复用宿主 Codex 登录

Codex 支持在盒内单独登录，也支持复制已有的文件认证缓存，见
[OpenAI Docs](https://learn.chatgpt.com/docs/auth#fallback-authenticate-locally-and-copy-your-auth-cache)。
认证来源由盒子初始化配置选择，和 Codex 自己的 `config.toml`、agent-policy 中的资源
授权文件分开。当前配置只接受 `codex.auth`；其他字段、类型或取值报错。
`system-dev` 的配置保存在
[`system-dev.toml`](../../../exp/261126-contained-agent-v2/system-dev.toml)：

```toml
[codex]
auth = "copy-host"
```

| `codex.auth` | 初始化行为 |
|---|---|
| `copy-host`（省略配置或字段时的默认值） | 初始化时复制宿主文件凭据；已有盒内认证时保留原文件，不读取宿主凭据 |
| `login`（需显式选择） | 不读取宿主认证，不发起登录；人通过盒内原生 `codex login` 选择 ChatGPT 或 stdin API key 等方式 |

创建新盒子时默认复制宿主认证，也可以通过下面的参数显式传入配置：

```sh
python3 exp/261126-contained-agent-v2/home_init.py \
  --state out/system-dev init \
  --repository "$HOME/src/pylon" \
  --box-config exp/261126-contained-agent-v2/system-dev.toml
```

省略 `--box-config`、提供空配置或只写空的 `[codex]` 表时，都采用 `copy-host`；
宿主没有可复制凭据时初始化报错，需要盒内登录则显式设置 `auth = "login"`。
仓库、偏好和 skills 继续使用[临时入口](#临时入口)中的显式参数，示例只展示认证配置。
初始化成功后，所选值写入 `STATE/fixture.json` 的 `codex_auth`；后续改输入文件本身
不改变已有盒子。给已准备的 HOME 显式应用配置，使用：

```sh
python3 exp/261126-contained-agent-v2/home_init.py \
  --state out/system-dev configure-codex-auth \
  --box-config exp/261126-contained-agent-v2/system-dev.toml
```

这个入口持有本盒 `entry.lock`，入口运行时拒绝配置变更。`copy-host` 的结果为 `copied`
或 `retained`；选择 `login` 不删除已有认证，也不改变本盒 Codex 配置。普通 `enter`
不执行复制，因此盒内 logout 后不会因下次进入而自动恢复宿主登录。

复制逻辑由 [`pylon.agent.codex_auth`](../../../src/python/pylon/agent/codex_auth.py) 共用实现，
当前调用者为 `home_init.py` 的初始化和显式配置入口；正式盒子管理服务仍待接入。
来源为调用环境中 `$CODEX_HOME/auth.json`；未指定时使用宿主用户的 `~/.codex/auth.json`。
读取宿主 `config.toml` 时跟随符号链接，支持相对路径与指向其他目录的绝对路径；实际打开的
目标须为普通文件。配置文件不存在时采用默认的文件存储，断链、循环链接、不可读、无效配置
或特殊文件均报错。要求宿主采用文件存储；显式配置为 `keyring`、`auto` 或 `ephemeral`
时拒绝，避免读取另一存储方式留下的旧缓存。来源缺失、不安全、损坏或无可复制凭据时报错，
初始化失败清理本次 HOME，不自动换登录方式。宿主与盒内的 `auth.json` 须为本用户私有的
普通文件；认证文件及直接打开的凭据目录继续拒绝符号链接，认证文件拒绝特殊文件。
写入完整副本后再发布到 `auth.json`，权限为 `0600`，已有目标不覆盖。
只复制认证文件，不复制配置、会话或项目与 hook 信任，错误和输出不包含凭据内容。

这次复制只用于首次提供认证。以后进入或重建 rootfs 均保留本盒文件，不从宿主重新
覆盖，也不回写宿主。盒内使用相同的模型账号和额度；后续认证更新由本盒 Codex 保存。
认证文件不决定模型服务地址；非默认 provider 仍须明确提供匹配的模型配置。
原生 `login status` 能检查登录缓存是否被识别，真实请求和刷新仍须分别验证。
项目与 hook 首次信任继续由人操作；证据和下一项见 [TODO](TODO.md)。

## 真实首次使用的下一轮

以下是 12/04 首次使用验证采用的设备码流程；`system-dev` 使用
[复制宿主认证](#复用宿主-codex-登录)，跳过设备码步骤，继续验证信任和真实请求。

1. 12/04 人选择先用 ChatGPT 设备码登录。使用默认 provider，不导入宿主认证或
   网关配置。先按上节检查认证与模型服务地址的网络；选择其他 provider 时另选非秘密配置，
   使用 OpenAI 认证的 provider 设 `requires_openai_auth = true`。
2. 人在测试目录对应的盒内登录：在上面的 `enter` 命令中加 `--network`，末尾换成
   `-- login --device-auth`，在浏览器完成设备码确认。按 OpenAI Docs，需要先在 ChatGPT
   安全设置或 Workspace 权限中启用设备码登录。本轮不使用 API key；其他 API key 实验
   可走 `login --with-api-key` 的 stdin 路径，key 不作为命令参数或测试日志内容。
3. 同样加 `--network`、不传 Codex 子命令进入 TUI。先从 sketchpad 开始，再用
   `--directory "$HOME/src/pylon"` 进入 pylon；人分别确认实际项目路径的信任。
   在 pylon 的 `/hooks` 审阅并信任索引 hook，然后新开 session 检查 hook 生效。
4. 做一项小任务，退出后再进入：先 `-- login status`，再新开 session 和
   `-- resume --last`，核对登录、信任和记录保留。每次进入已经替换了 rootfs。
   自动压缩另留真实上下文触发的证据，不用手动压缩代替。

上述临时入口已完成两仓库恢复及 pylon 自动压缩后索引的
[主机验证](first-use-followup-host-measure-20261204.md#pylon-自动压缩与索引)。自动压缩
仅本次 CLI 设 `-c model_auto_compact_token_limit=24000`，真实原会话在新 turn 开始时
触发 `PreTurn` 压缩，随后索引重新注入、工具调用成功；持久配置未改。复跑按实际上下文
选择临时阈值，不把这个结果推广成默认阈值或 turn 中途压缩的验收。

这轮的小任务先做只读检查：在 sketchpad 读项目入口并找出系统配置所在目录；在 pylon
读 `README.md` 与 `.codex/config.toml`，核对领域和实际收到的 llm-wiki 索引。各完成一个
真实模型 turn，记录 session 标识；恢复时沿用同一标识核对上下文。两个仓库的信任提示、
pylon 的 hook 审阅和浏览器登录由人操作，不通过配置接口代写信任。

文件认证会使同用户脚本读到本盒 `auth.json`。去掉环境变量仍不满足 agent 自用 key 与
脚本额度 key 的隔离要求；其通用机制继续待定。这一轮先取得首次使用的具体证据，
再把配置、凭据和 agent 策略分发接入正式入口。

## 参考

以下为 2026-12-04 核对的官方文档；行为结论来自文档，接入流程是设计推论。
本机行为与限制以 [TODO](TODO.md) 的实测链接为准，不把在线文档的新能力直接归给
当前选用的 Codex 0.174.0、Git 或 gh 版本。

- [Authentication](https://learn.chatgpt.com/docs/auth)：文件存储、device code、stdin API key
  和自定义 provider 的认证方式。
- [Config basics](https://learn.chatgpt.com/docs/config-file/config-basic)：用户配置和 trusted
  项目配置的层次。
- [Hooks](https://learn.chatgpt.com/docs/hooks)：项目与精确 hook 定义分别信任，CLI `/hooks`。
- [Build skills](https://learn.chatgpt.com/docs/build-skills)：用户和仓库目录、链接与变动发现。
- [Connect to a gateway](https://learn.chatgpt.com/docs/enterprise/connect-to-a-gateway)：
  ChatGPT 凭据的上游模型服务地址为 `https://chatgpt.com/backend-api/codex`；该地址的 TLS
  检查不代替真实模型请求。
- [Git credentials](https://git-scm.com/docs/gitcredentials)：仓库路径匹配与 helper 链。
- [Git identity configuration](https://git-scm.com/docs/git-config#Documentation/git-config.txt-useruseConfigOnly)：
  署名字段与禁止猜测默认身份。
- [GitHub CLI environment](https://cli.github.com/manual/gh_help_environment)：每次调用的
  `GH_TOKEN`、目标仓库与主机设置。
- [GitHub App token generation](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-an-installation-access-token-for-a-github-app)：
  显式仓库、权限限制与有效期。
