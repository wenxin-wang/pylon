# boxes

领域：boxes（[领域表](../README.md#areas)）。

负责长期盒子的运行与授权执行，让 agent 在获准边界内工作，本盒的数据和身份跨重建保留。
每盒对应一件事；范围包括生命周期、挂载、网络、设备、凭据入口、Paseo 接入和服务发布。
对交给盒子开发的个人公开仓库，也提供由人运行的 GitHub 默认分支保护工具。

级别：能管（operate）。人需要知道盒子能访问什么、秘密由谁保管、失败会影响什么，
以及如何停止访问、保留数据和恢复。

## 维护标准

| 对象 | 标准 |
|---|---|
| 生命周期与持久数据 | 创建、起停、重建、删除和恢复有明确入口；重建保留本盒 HOME、仓库、Paseo 身份和 Podman 数据；删除后专属数据在回收站保留一个月，共享路径原件不随盒子删除 |
| 授权执行 | 挂载、网络、设备与凭据以生效策略为准；给运行中的盒子应用策略时，逐盒报告执行结果、失败原因和撤销后仍可使用的 token、已打开的文件等，不把部分成功记为完成 |
| 凭据入口 | GitHub 领取通过每盒 socket 识别调用方，每次领取都核对当前授权；SSH 用本盒专用 agent，宿主在同一次运行期间只增删自己提供的获准密钥，停盒时整个 agent 退出，盒内自加的密钥也从内存中清除；取凭据失败就报告并停止本次请求，不自动换用其他身份；续期、撤销和撤销后仍可使用的 token、尚未结束的会话均有验证证据 |
| Paseo 与服务访问 | 沿用路线 C，保留本盒身份、状态和完成通知；发布的服务返回宿主电脑与同一局域网手机可用的链接，停止时清理本盒发布 |
| 软件与运行环境 | 选择固定的软件和输入，维护独立 profile 和 GC root，明确服务何时切换到新软件环境并核对进程实际使用的 generation，保留应用数据；更新和回滚验证与 v1 并存及隔离 |

## 与其他领域的分工

- [skills](skills.md)负责策略来源同步、生效前批准与格式检查、向所有盒子分发相同的
  全局偏好和 skills；boxes 读取已接受的策略仓库和本机盒子策略，再校验格式，收到通知后
  按配置执行挂载、网络、设备与凭据授权；每次领取凭据时重新检查当前授权。
  加载同一 skill 不改变各盒资源权限。
  来源检查与策略文件准备不执行目标机 root 操作。
- 盒子策略的格式校验共用一份实现，skills 在生效前调用，boxes 读取策略时再次校验，
  并负责根据配置执行上述授权及取凭据时的检查；同步入口须能独立校验，不要求先启动
  管理服务。共享实现至少按 operate 维护；若接入时 skills 实际依赖 boxes 的模块或命令，
  领域表同步登记该依赖。
- [guix-packages](guix-packages.md)负责包定义和软件本身的运行依赖；boxes 负责选择包、
  组合 profile、管理服务与持久数据，复用[环境组合约定](resources/guix-environment-composition.md)。
- 正式实现放在 `src/`，命令入口放在 `bin/`，运行配置放在 `env/`，不能依赖实验目录。
  [特权盒子登录宿主](boxes/host-ssh-guide.md)已提供 SSH 入口，跨盒转交和管理员操作见[特权盒子设计](projects/261126-contained-agent-v2/privileged-box-design.md)。

## 用法与接入

人自行决定哪些[个人公开仓库需要人工必审](boxes/github-protection-guide.md)。
对选中的仓库，在可信宿主上用 `pylon github protect OWNER/REPO` 设置保护，
确认生效后再给盒子写权限。其他仓库无需操作。

[微信与飞书通知和追问](boxes/agent-connect-guide.md)由 `pylon agent-connect` 提供。
默认关闭。人按盒子授权（`[agent_connect].weixin` 或 `[agent_connect].feishu`）并在宿主配置中选定通道后，
盒内会话可主动发通知，绑定者可以在微信引用或飞书原话题下接着聊。
[设计与验证](projects/261216-agent-connect/weixin-design.md)说明定时任务的恢复限制。

[跨盒转交审批](boxes/approvals-guide.md)由 `pylon approvals` 与宿主 Paseo 插件
`pylon-approvals` 提供。盒子启动时会只读挂载本盒专用的 `/run/box-approvals`，
经 `pylon approvals request` 向宿主提交转交请求；人在宿主 `paseo-host-v2` 的
**Approvals** 页面或宿主终端确认后，宿主才在目标盒子的 Paseo 中创建可见主 agent。
宿主与远端的 `sudo` 提权仍由 Arbiter 通行密钥独立验签，不在 Paseo 内直接批准。

[未完成定时任务自动取消归档](boxes/schedule-guard-guide.md)由 `pylon schedule-guard` 提供。
启用 Paseo 且盒内 `box-guest` profile 的 `pylon` 支持 `schedule-guard` 时，盒子启动会一并拉起
盒内常驻进程 `pylon schedule-guard serve`；旧版 profile 缺少该子命令时记录告警并降级跳过，
不阻塞 Paseo 启动或回滚。定时任务可在开头登记本次运行，确认目标达成后再标记完成；
未标记完成而被自动归档的运行会在结束后自动取消归档并尝试加上状态前缀。

`pylon box` 的实现位于 `src/python/pylon/box/`，各 profile 的清单位于
`env/guix/manifests/`。盒子管理命令包括
`create`、`start`、`autostart`、`enter`、`rebuild`、`stop`、`delete`、`trash`、`restore`、`list`、`status`、`add-repo`、`sync-auth`、
`sync-models`、`sync-policy`、`refresh-paseo`、`apply-network`、`publish`、`unpublish`、`ports`。
盒子名和策略文件名共用同一规则：1-63 个小写字母或数字，连字符只能出现在字母数字之间
且不能连续。旧版盒子名还允许末尾或连续连字符，旧版策略文件名也未限制 63 字符；升级前
须先处理带有这些名称的已有盒子、回收站记录、`[boxes].autostart` 条目和盒子策略文件。

盒子策略可以放在[策略仓库](skills.md#配置来源)里，也可以只在宿主配置。
本地文件放在 `host.toml` 旁的 `boxes/` 下，默认路径为 `~/.config/pylon/boxes/<name>.toml`。
两个位置共用[同一格式](projects/261126-contained-agent-v2/box-policy-design.md)。
同名逐盒文件和 `_default.toml` 在两处合计各限一份。可以在仓库里写默认策略、
在本机写逐盒授权。发生重名时会报错，不能用本机文件覆盖仓库中的授权。

宿主直接信任本地文件。请限制配置目录的写权限，不要在路径中使用符号链接。
`pylon skills update` 会检查所有本地盒子策略，即使没有 Git 来源也会检查。
创建、启动、追加仓库、应用网络规则、微信接入和领取 GitHub 凭据时，程序只读取默认策略和
目标盒子的文件。本机修改从下次读取时生效，无需提交或等待同步。盒子不会挂载本地策略目录。

如果配置了 `role = "policy"` 的策略仓库，但宿主尚未克隆它，程序就无法检查跨来源冲突。
此时只要本机有目标盒子的文件或 `_default.toml`，读取该盒策略就会报错。
请先运行 `pylon skills update` 补齐检出。

启动时默认挂载每盒持久 HOME 与 Podman 存储、共享只读 `agent-policy` 快照、`/dev/fuse` 与
`/dev/net/tun`（嵌套 Podman）及 `/dev/dri/renderD*`（GPU render nodes），并按
本盒 `boxes/<name>.toml` 及可选的共用 `boxes/_default.toml` 的 `[[shared_paths]]`
条目（`path`、`mode = "ro" | "rw"`，可选 `allow_git = true`，默认在挂载前检查并拒绝 `.git`）
将获准宿主目录挂到盒内同路径。默认策略对每个盒子生效，逐盒文件在其基础上追加。
共享路径不能覆盖整个宿主 `~/.cache`、敏感目录、系统与盒内保留路径，也不能经过符号链接或相互重叠。
每盒保留独立的 `/tmp`，本盒 Paseo daemon 和 agent 都能读写。需要跨盒传文件时，可以逐盒授权
宿主上已有的专用子目录，如 `/tmp/pylon-shared`。不能共享 `/tmp` 本身、`/tmp/pylon-gh` 或运行时保留目录。

共享路径变更在下次启动或重建时生效。仅更新策略不会撤销正在运行的挂载。
`pylon box status` 列出当前生效的共享路径。启动时若 Git 来源版本在读取授权、生成快照或启动容器前变化，启动会中止，请在更新完成后重试。

每盒的 session 笔记保存在本盒 HOME 的 `~/.local/state/agents/sessions/`，重建和从回收站恢复后仍在。
升级时已停止的盒子下次启动就会切换。仍在运行的旧盒子继续共用宿主的
`$XDG_STATE_HOME/agents`（默认 `~/.local/state/agents`），须停下再启动或重建才会切换。
`pylon box start` 和 `pylon box rebuild` 都不会沿用上次的启动选项。
如果原先用 `--no-network` 禁止联网，这次也要显式加上，否则会恢复默认联网。
旧笔记可能被其他盒子改过，程序不会迁移或删除它们。切换后恢复旧会话时，钩子读不到原来的待办。

启动后在盒内拉起监听
`unix:///run/box/paseo.sock` 的 Paseo daemon。Paseo v0.23.0 使用这个 Unix socket 作主监听时，
还会在本盒回环地址 `127.0.0.1:0` 自动分配一个端口，供 `/_internal/mcp/agents` 和
`/api/terminal-activity` 使用。另有独立的 `OpenCodeBridge` 回环服务。
盒子沿用上游工具组默认值，开启 `orchestration`、`schedules` 和 `changeRequests`，关闭 `browser`。

宿主用 `box-host` 管理盒子。盒内的 `box-guest` 提供 pylon、Paseo 和基础工具，
启动时固定 generation。另有两个**热更新 profile**，宿主切换 generation 后，盒内新启动的
命令就能用新版。已经运行的进程不会自动切换。

| 热更新 profile | 提供的内容 |
|---|---|
| `box-harnesses` | Antigravity CLI、Claude Code、Codex、OpenCode |
| `lark-cli` | [飞书命令和七个配套 skill](guix-packages/lark-cli-guide.md)，登录状态仍由各盒管理 |

首次升级时，先在宿主按同名 `.scm` 清单开头的命令构建这两个 profile，再更新宿主 pylon
和 `box-guest`。新版 `box-guest` 已移出这些程序，缺少对应 profile 时不会自动安装。
旧盒子需停下再启动或重建一次，才会挂载 `/run/box-profiles`。在此之前，
`pylon box sync-policy` 只从启动时登记的 guest profile 取配套 skill。
运行中的盒子缺少有效的 guest GC root 时，同步保留原有的 guest 链接，避免误用其他版本。
停机盒子使用当前选中的 guest profile。

盒内 `PATH` 依次查找 `~/.local/bin`、`/run/box-helpers`（启用嵌套 Podman 时）、
`$PYLON_BOX_GUIX_PROFILE/bin`、`/etc/pylon/wrappers`（装有 OpenCode 包装脚本时）、
`/run/box-profiles/box-harnesses/bin`、`/run/box-profiles/lark-cli/bin` 和启动时的
guest profile 的 `bin`。本盒自行安装的 `opencode` 会优先于包装脚本。
宿主增删配套 skill 后运行 `pylon box sync-policy`。
本盒可以单独覆盖 skill 和 hook，见[盒内链接与本地覆盖](skills.md#盒内链接与本地覆盖)。

盒子启动时，如果热更新 profile 或 guest profile 提供了 OpenCode，管理程序就会安装
`/etc/pylon/wrappers/opencode`，无需重建 `box-guest`。脚本只监看 `opencode serve`，
其他命令直接执行。切换 `box-harnesses` 的 generation 后，如果 `PATH` 指向了另一个
OpenCode 可执行文件，脚本会通过回环地址查询旧服务的 `/api/session/active`，
并逐个检查已加载的项目目录。只有连续两次确认没有活跃会话、运行中的后台命令或伪终端（PTY），
也没有待处理的权限请求或表单，脚本才会停止旧服务。检查失败时旧服务继续运行。
下次交互时 Paseo 会启动新版，无需重启盒子。设置 `PYLON_OPENCODE_WRAPPER=0` 可关闭自动退出。

**回滚到不支持热更新 profile 的 pylon** 时，按以下顺序操作，避免重启后找不到客户端。

1. 先用新版 pylon [撤销受管 hook 并处理本地覆盖](skills.md#盒内链接与本地覆盖)，确认各盒同步成功。
2. 将 `box-guest` 切回包含四个客户端和 `lark-cli` 的 generation。单独指定 profile 的盒子也要核对。
3. 再回滚宿主 pylon 和常驻更新程序，重启各盒，核对命令和 skill 链接。启动时要重新指定原有的限制选项。

`pylon-box`、`box-software`、`github-credentials`、`agent-connect`、`schedule-guard` 和 `agent-browser`
等说明来自本仓库顶层 `skills/`。将 `pylon` 配成[全局 skill 来源](skills.md#与-boxes-的分工)
后，更新说明无需重建盒子。从回收站恢复旧盒子时，管理程序会按当前快照和 profile 更新链接。

`box-guest.scm` 同时提供 `agent-browser` 与 `browser-profile`；盒内 `agent-browser` skill 位于本仓库顶层
`skills/agent-browser/`，随 `pylon` 的全局 skills 来源热更新分发（若宿主 Home 已有由独立 Home 示例等安装的本地
`agent-browser` skill，宿主侧会保留原文件并报链接冲突，不影响盒内快照接收）。容器启动时默认将 `/dev/shm` 上限设为 `256m`（按需分配）。
每个盒子的浏览器状态完全独立，保存在各自 HOME 的 `~/.local/state/agent-browser/`（`identity/`、
`published/`、`tasks/`、`daemons/`、`runtime/`），与宿主及其他盒子隔离；宿主侧的
`~/.local/state/agent-browser`（以及启盒进程环境中可见的绝对路径 `BROWSER_PROFILE_ROOT` /
`BROWSER_PROFILE_PUBLISHED`，连同状态目录树内全部符号链接解析目标）禁止通过 `shared_paths`
共享进盒子（启用 `shared_paths` 时，若上述环境变量为相对路径或宿主浏览器状态树不可检查/存在无法解析的符号链接环，
启盒会直接拒绝；已访问目录自动去重；若宿主仅在交互 shell 中用自定义环境变量将浏览器状态放到其他目录，启盒进程无法自动识别）。盒内日常任务通过
`browser-profile create` 从本盒已发布的快照复制独立副本；需要保存或刷新本盒持久登录时，
在盒内运行 `browser-profile login`、通过 dashboard 由人完成登录再运行 `browser-profile publish`
（工具命令见[浏览器指南](guix-packages/browser-guide.md#浏览和登录)；与独立 Home 指南禁止 agent
代为发布不同，盒内 `identity/` 本身与同盒进程处于同一信任边界，在人明确同意保存并确认完成登录后，
允许由盒内 agent 执行 `browser-profile publish`）。在盒内通过 dashboard 交接页面时，
统一用 `browser-profile handover start <TASK_ID|identity>` 与 `browser-profile handover stop <HANDOVER_ID>`：
命令内部会先核对 `pylon box-publish list` 第一列 `guest_port` 排除已有 `lan` 转发的端口，
验证 `/api/sessions`、同步 viewport 并确认 WebSocket 真实画面帧后仅以 `--scope localhost`
发布，再复核该端口不存在 `lan` 转发，结束后仅清理本交接创建的 dashboard 与 `localhost` 转发。

所有盒子启动时都会在只读的 `/etc/codex/config.toml` 中设置
`features.omit_skill_descriptions = false`。盒内命令行和 Paseo 启动的 Codex 默认会在
初始列表中向模型提供 [skill 描述](https://learn.chatgpt.com/docs/build-skills)，方便模型按用途选择。
列表超出预算时，Codex 先缩短描述，仍然放不下时会省略部分 skill。
此设置不加载正文，也不改宿主或盒内的用户配置。
用户、受信任项目和命令行的显式设置[优先](https://learn.chatgpt.com/docs/config-file/config-basic)。
宿主更新 pylon 后，已运行的盒子需要停下再启动或重建，单独同步策略不会生效。
在盒内运行 `codex features list | grep omit_skill_descriptions` 可核对生效值，默认应为 `false`。

Google Antigravity CLI（`agy`）的终端沙箱需要读取 `/gnu/store` 里的动态链接器和命令。
缺少这项权限时，`Auto` 模式下执行命令可能报 `exec /proc/self/exe: no such file or directory`，
在沙箱外重试时可能反复要求确认。新建或启动盒子时，pylon 会在盒内
`~/.gemini/antigravity-cli/settings.json` 的 `permissions.allow` 中补上 `read_file(/gnu/store)`。
这只让沙箱读取盒内已有的只读挂载，不增加盒子对宿主的访问权限。

- pylon 保留其他设置和规则，补写时用紧凑 JSON 原子替换文件，权限为 `0600`。
  已有这一项时不重写文件。手动删除后，下次启动会再补上。
- 新建盒子时写入失败会中止创建。已有盒子的配置无法安全读写时，pylon 会警告并跳过这一步。
  修复配置后可手动补上规则，或等下次启动时自动补齐。pylon 不跟随符号链接。
  如果 `~/.gemini` 本身是符号链接，后续同步全局偏好或 hook 的安全检查仍可能阻止启动。
- 宿主更新 pylon 后，已运行的盒子需停下再启动或重建才会补齐。单独同步策略不会改这个文件。

在宿主运行 [`bin/pylon skills update`](skills.md#用法) 即可把获准的全局偏好和 skills
同步到所有盒子，包括已停止的盒子。运行中的盒子和 Paseo 都不会重启。新会话可以
读取新版，已有会话加载到上下文里的指令不会自动替换。

- `bin/pylon box sync-policy` 从宿主已接受的干净 `main` 重新分发，不联网。
  显式配置 `[policy]` 下的 `sources = {}` 时，命令发布空快照并清理指定盒子的旧受管链接。
  可以在命令后列出一个或多个盒名，只维护这些盒子 HOME 中的链接。快照始终共享，
  其他盒子的已有链接也会看到新版内容，已删除的目标可能暂时留下断链。
- 命令逐盒加锁，遇到盒子忙或全局偏好入口冲突会报告盒名和原因，继续处理其他盒子，
  最后返回非零。共享快照和成功的盒子保留更新。例如只有 `dev` 盒子忙，等它空闲后
  运行 `bin/pylon box sync-policy dev` 就能补齐它的链接。也可以直接重跑
  `bin/pylon skills update`。同步不切换 guest profile，也不更新认证或网络规则。
- 未登记的偏好链接即使指向同一目标也会报冲突。skill 和 hook 的本地覆盖会列在
  `box-local overrides` 中，不阻止同步或启动。若报 `rollback incomplete`，
  先逐项核对列出的盒内相对路径，移走确认要让给程序管理的入口，再重试。
- 删除旧链接前，程序会把待删对象移到宿主上 `box.json` 旁边核对。若盒内同时保存了
  本地文件，程序会尝试放回原处，不覆盖后续保存。放回或清理失败时，请核对报错中
  的 `.policy-link-*` 和盒内原路径，保留所需内容再重试。核对时不要跟随盒内链接。
- 启动时即使还没有已接受的来源，也会只读挂载快照目录。若旧版启动的盒子缺少
  `/run/box-agent-policy` 挂载，链接要等它下次启动才能使用。

启用网络（默认 `pasta`）的盒子在启动后由宿主通过
`nsenter` 与 `nft` 在盒内 netns 写入 `table inet pylon_box_egress` 规则（失败则回滚停盒），
规则落地后才释放 `/run/box/.network-ready` 允许盒内初始化脚本拉起 Paseo 等业务进程：
放行本盒回环、已建立连接的回包（`ct direction reply`）、pasta DNS（`169.254.1.1:53`）、IPv6 邻居发现、公网以及
[盒子策略](projects/261126-contained-agent-v2/box-policy-design.md#字段默认值与拒绝条件)中 `[network].allow_egress` 列出的端点。
其余宿主映射地址（`169.254.1.2`）、私网、链路本地、特殊与 IPv6 过渡网段及本机同链路的全局前缀均被拒绝。

在 `boxes/<name>.toml` 按盒名放行。只想在本机放行时，把逐盒文件放在宿主配置目录里。
**若写入策略仓库，共用这份策略的各台宿主上，同名盒子都会取得授权。**
批准前要逐台核对同名盒子和目标地址，同一个内网地址在不同宿主上可能指向不同机器。例如：

```toml
version = 1

[network]
allow_egress = ["192.168.10.8:4000", "[fd00::1]:53/udp"]
```

省略协议表示 TCP。逐盒规则追加到 `boxes/_default.toml` 的共用规则上，空数组不会取消共用规则。
两处都不填就没有额外放行。`--no-network` 禁用盒子联网，仍允许已获准的特权盒子通过 Unix socket 登录宿主。

首次使用 `network`、[`ssh.host`](boxes/host-ssh-guide.md) 或
[`github.permissions`](boxes/github-credentials-guide.md#按仓库读取检查结果和提交状态) 前，
先升级所有共用策略的宿主，重启正在运行的 `pylon-auto-update`、`pylon-agent-connect`
（`pylon agent-connect serve`）和受影响盒子的 GitHub 凭据服务。微信接入服务每次检查授权时
也会读取盒子策略。仅更新代码不会让常驻进程重新加载，旧版会因未知字段拒绝同步、接入或签发。
在 `boxes/_default.toml` 中加入新字段会影响所有继承默认策略的盒子。

宿主用 `pylon skills update` 接受仓库更新或人修改本机策略后，新启动的盒子使用新规则。运行中的盒子保留旧规则，
须逐盒执行 `pylon box apply-network <name>`，核对输出的放行清单。修改默认策略时要覆盖所有联网盒子。
更新失败时不要假定旧授权已撤销。撤销成功后，原本受限的端点在下一次发包时就会被拒绝
（TCP 返回 `tcp reset`，其他协议返回 ICMP `admin-prohibited`）。

启用网络的盒子同时启动每盒宿主侧服务发布代理（`pylon.box.publish`），向盒内只读挂载
`/run/box-publish/publish.sock`。盒内 agent 可通过 `pylon box-publish publish <port> [--scope lan|localhost] [--scheme http|https] [--path /...]`、
`unpublish`、`list`（宿主侧对应 `pylon box publish/unpublish/ports <name>`）按需将盒内服务
（含仅监听 `127.0.0.1` / `::1` 的开发服务器）发布到宿主 `127.0.0.1` 或 `[network].lan_address`：
`lan_address` 默认 `auto`，仅接受主路由探测到的 RFC 1918 私网 IPv4（`10/8`、`172.16/12`、`192.168/16`），
宿主无 RFC 1918 主路由地址或启用 VPN/TUN 默认路由时需在 `~/.config/pylon/host.toml` 中显式配置
`[network].lan_address`（显式配置允许 RFC 1918 与 `100.64.0.0/10` 如 Tailscale，拒绝公网 IPv4、回环及链路本地地址）。
宿主端口优先尝试与盒内同端口（`1024-65535`），冲突时在 `[network].publish_port_range`（默认 `40000-49999`）
内自动分配空闲主机端口且不覆盖主机或其他盒子的已有监听；支持 HTTP、重定向与 WebSocket，
重复发布幂等复用原端口，单盒默认限制最多 32 个已发布端口与 256 条并发转发连接，取消发布、容器退出或停盒时立即释放本盒监听。
修改 `[network].lan_address` 或 `[network].publish_port_range` 需重启盒子生效（`pylon box apply-network` 不改变发布配置）。
宿主还可在 `~/.config/pylon/host.toml` 中配置
`[github_app]`（自动启停每盒凭据服务，也供宿主更新策略）与 `[paseo]`（通过 `paseo host add` 幂等登记 connected
hosts）。配置 `[paseo]` 时，`host`（宿主 daemon 地址）与 `home`（宿主 Paseo 数据目录）
必须二选一，分别对应 CLI 的 `--host` 和 `--home`。

app 只需与宿主 daemon 配对一次，就能发现它已登记且已识别身份的盒子。多台宿主上有同名盒子时，
可在各自的 `[paseo]` 下设置 `label_suffix = "-lab"`，让 `dev` 在首次发现时显示为
`dev-lab`。分隔符写在后缀里。pylon 仍按 `metadata.sourceKey` 中的盒子名匹配已有登记，
盒子的 `server-id` 不变。

启动盒子或用 `pylon box autostart dev` 核对登记时应用后缀。后者会启动停着的盒子。
只更新显示名不会断开连接。省略该项时，新登记用盒子名，地址未变的已有登记保留原显示名。
要恢复为盒子名，显式设为 `label_suffix = ""` 后重新核对登记。
Paseo v0.21.3 的 [app 会保留已保存的名字](https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/types/host-connection.ts#L374)
（原名等于 `server-id` 时除外），已有客户端需要在本地改名。

`pylon github-credentials` 提供前台凭据服务和显式领取入口；领取后原生 gh 复用本次盒子
运行期间的临时登录，Git 使用 gh 自带 helper。用法、OpenSSL 依赖、宿主输入与停止恢复
见 [GitHub 凭据入口](boxes/github-credentials-guide.md)。
凭据实现位于 `src/python/pylon/credentials/`，从已接受的策略仓库和本机文件读取授权，并复用盒子策略
字段检查；不自行批准或推进来源。

### 在盒内安装软件

每盒都有自己的可写 Guix profile，停盒或重建后仍可用。首次使用前，在宿主按
[`box-guest.scm`](../env/guix/manifests/box-guest.scm) 开头的命令更新 guest profile，
再用新版 pylon 启动或重建盒子。联网盒子默认可连接宿主 `guix-daemon`。
在盒内可用以下命令安装和检查软件，其他安装方法见 [box-software](../skills/box-software/SKILL.md)。

```sh
guix package -p "$PYLON_BOX_GUIX_PROFILE" -i jq
jq --version
```

宿主把 `$XDG_STATE_HOME/pylon/boxes/<name>/guix-profiles/`（默认在 `~/.local/state` 下）
按解析后的同一绝对路径挂入盒子。初始目录为空，第一次安装时 Guix 创建 `user` 链接。
如果挂载点位于盒内 HOME，创建盒子和添加仓库时都不能把仓库放在与它重叠的路径。
若挂载点已有文件，启动会中止。先移走这些文件，避免挂载后看不到它们。
每次运行 `guix package` 都要用 `-p "$PYLON_BOX_GUIX_PROFILE"` 指定这个链接，
这样宿主才能按登记的路径找到每个 generation，保留它的 GC root。不要在盒内使用默认的 `~/.guix-profile`。
宿主用 `pylon box status <name>` 查看 `box_guix_profile` 和当前目标，链接缺失或失效时显示 `empty`。

也可以把可信的 Linux 可执行文件放进 `~/.local/bin`。盒子默认提供部分 FHS 兼容路径，
包括 `/lib64/ld-linux-x86-64.so.2` 和 `/etc/ld.so.cache`。新版 guest 提供
`glibc-for-fhs`、`libstdc++` 和 zlib。普通 Guix glibc 的加载器会跳过系统缓存。
加载器缺失或不可执行时，pylon 会告警并跳过 FHS 设置。缺少可执行的 `ldconfig` 时，
盒子仍有兼容路径，但会告警并跳过缓存生成。

缓存不包含 `$PYLON_BOX_GUIX_PROFILE/lib`。单独把库装进本盒 profile，不能让下载的
程序自动找到它。可用 Guix 安装工具本身，让程序通过自己的 `RUNPATH` 找到依赖，
也可以用嵌套 Podman 运行工具。

`start` 和 `create --start` 输出的 `fhs` 和 `guix_daemon` 分别表示是否配置了加载器、
是否挂载了 daemon 目录。以下选项适用于 `start`、`rebuild` 和 `restore --start`，
只对本次启动有效。`create --start` 和自动启动使用默认值。

| 选项 | 本次启动的效果 |
|---|---|
| `--no-fhs` | 不创建兼容路径和库缓存。 |
| `--no-guix-daemon` | 保留盒子联网能力，跳过宿主 Guix socket。 |
| `--no-network` | 同时关闭盒子联网和宿主 Guix socket，已授权的宿主 SSH 仍可用。 |

没有 socket 时仍挂载本盒 profile，之前装好的软件可以继续使用。

### 本机盒子分工

不同机器可以用不同的盒子做同一类工作。需要让 agent 知道这台机器上的任务该交给谁时，
可在宿主的 `~/.config/pylon/host.toml` 中按盒名写一句分工。先更新本机读取此文件的
pylon 和常驻更新进程，旧版本会拒绝未知字段。

```toml
[boxes.roles]
tools = "维护开发工具"
lab = "复现实验，分析获准共享的日志"
```

每项使用合法盒名和非空的单行可打印文字。盒内用 `PYLON_BOX_NAME` 确认当前盒名。
分工由人维护，不会随盒子创建、改名或删除自动更新。它不证明盒子存在、正在运行或具有某项权限，
也不改变自启动和授权。分工不清时先问人。

已有盒子且已接受所有配置的来源时，在宿主运行 `pylon box sync-policy` 即可刷新 `box-roles.toml`。
如果在 `[policy]` 中显式设置了 `sources = {}`，该命令也会刷新已有盒子的分工表。
创建、启动、恢复盒子和 `pylon skills update` 同步盒子时也会刷新。即使只同步一个盒子，
本机共用该挂载的盒子重新读取 `/run/box-agent-policy/box-roles.toml` 时都能看到新表。
删除或清空 `[boxes.roles]` 后再同步就会移除该文件。配置解析失败时保留上次的表，
修正后重新同步。核对结果时直接看盒内文件，已有会话可能还记着旧分工。

### 定时反思

先把全局 skill `reflection` [同步到各盒](skills.md#用法)，再在宿主
`~/.config/pylon/host.toml` 加入顶层的 `[reflection]`。这项配置跳过 `privileged`，适用于其他盒子，
不要求配置用于登记 connected hosts 的 `[paseo]`。

```toml
[reflection]
provider = "claude"
mode = "bypassPermissions"
cron = "0 9 1,15 * *"
timezone = "Asia/Shanghai"
cwd = "~"
```

`provider` 和 `mode` 必填。上例使用默认的时间、时区和目录。每台宿主可以单独选模型。
下面是 OpenCode 搭配 DeepSeek Flash 的配置示例。

```toml
[reflection]
provider = "opencode"
model = "deepseek/deepseek-flash"
mode = "build"
# thinking = "high"
```

下面是 Codex 搭配 GPT-6 Luna 的配置示例。

```toml
[reflection]
provider = "codex"
model = "gpt-6-luna"
mode = "full-access"
# thinking = "medium"
```

请确认各盒已登录，所选模式能在无人值守时完成反思。所有字段都要用非空的单行可打印
字符串，首尾不能有空白，开头不能是 `-`。

- `provider` 只写提供方 ID，不能含 `/`。`model` 可选，填写该提供方在 Paseo 中可用的
  模型 ID，保留 ID 内的 `/`。省略时由 Paseo 自动选择模型（优先选标为默认的模型，否则
  选目录第一项）；需要固定模型时请显式填写 ID。
- `thinking` 可选。要指定推理强度，取消注释并填写所选模型支持的选项 ID。省略时
  新任务不指定推理强度。`provider`、`model` 和 `thinking` 都不能含空白。
- `cron` 依次指定分、时、日、月和星期。支持数字列表、升序区间、`*` 以及在区间或
  `*` 后指定步长。星期日可写 `0` 或 `7`，pylon 会把 `7` 换算为 Paseo 使用的 `0`。
  `timezone` 使用 IANA 时区名，由 Paseo 在创建或更新时核验。默认在每月 1 日和 15 日
  北京时间 09:00 运行。
- `cwd` 可写绝对路径、`~` 或 `~/...`，默认从本盒家目录开始。该路径在每个盒子里
  都必须是已有目录。触发时若目录不存在或路径指向普通文件，Paseo 会把任务标为
  `completed`，下次 pylon 核对时会报错。

每次触发会新建 agent，按 `reflection` skill 回顾本盒会话，结束后自动归档工作区。
反思会消耗模型额度，能执行的操作受本盒已有授权限制。

- `start`、`create --start`、`rebuild`、`restore --start` 和 `autostart` 启动盒子时，
  pylon 等盒内 Paseo 就绪，先核对名为 `reflection` 的任务，再按 `[paseo]` 登记盒子。
  任一步失败都会中止启动并清理本次启动的容器，已写入盒内家目录的任务会保留。
  只有 `start`、`rebuild` 和 `restore --start` 接受 `--no-paseo`，此时两步都跳过。
- 要换模型，修改宿主 `host.toml` 中的 `model`，按需一起修改 `provider` 和 `mode`。
  已运行的盒子可以重启，也可以在宿主执行 `pylon box autostart <name>`。
  后者只要盒内 Paseo socket 就绪就会核对任务，失败时报告 `failed`，保留运行中的盒子。
- 省略 `[reflection]` 时 pylon 不管理反思任务。移除配置不会删除已保存在各盒
  `~/.paseo/schedules` 的任务。要停用反思，移除配置后还须在各盒核对任务 ID，
  执行 `paseo schedule delete <id>`。只删除任务而保留配置，下次核对时会重新创建。

请把 `reflection` 这个名字留给反思。任务缺失时 pylon 会创建它，已有任务仅在配置
变化时原地更新。任务必须以新建 agent（`new-agent`）为目标，状态为 `active` 或
`paused`，暂停的任务不会自动恢复。pylon 管理提示词、周期、时区和目标配置中的
`provider`、`model`、`thinkingOptionId`、`modeId`、`cwd`、`archiveOnFinish`。
核对时，Paseo CLI 返回的模型和推理选项缺失或为 `null` 都按未指定处理；Paseo 0.23.0
的持久存储不接受这两个字段为 `null`，不要手工在任务文件里写 `null`。以下情况会报错并
保留原任务。

- 任务已指定模型，但宿主省略了 `model`。请显式填写要用的模型。要恢复由 Paseo 自动选择
  模型，须删除任务再由 pylon 重建。
- 任务的 `thinkingOptionId` 与宿主的 `thinking` 不一致。Paseo 0.23.0 的命令行只在创建时
  接受 `--thinking`，新增、修改或取消这个选项都须删除任务再重建。
- 有多个同名任务，或任务设有运行次数上限（`maxRuns`）、到期时间（`expiresAt`）或其他
  额外目标配置。

遇到冲突或 `completed` 时，按以下步骤处理。

1. 若启动已回滚，可先在宿主暂时移除 `[reflection]` 再启动该盒。此期间其他盒子
   启动时也会跳过核对。
2. 在盒内运行 `paseo schedule ls --all --json` 查看所有同名任务，包括发给已有 agent 的
   任务。对 `new-agent` 任务用 `paseo schedule inspect <id> --json` 查看详情。
3. 保留所需内容，处理重名或移除额外选项。对已完成或设有次数、期限限制的任务，先检查
   工作目录，再用 `paseo schedule delete <id>` 删除确认要重建的任务。
4. 恢复宿主配置后运行 `pylon box autostart <name>`，让 pylon 重新核对并补建任务。
   重建的任务默认为 `active`。若要继续暂停，请在盒内对新任务执行 `paseo schedule pause <id>`。

### 认证与模型路由

Codex 认证初始化使用 `pylon.box.codex_auth`；Claude Code、OpenCode 与 Google Antigravity CLI 认证初始化和显式同步使用
`pylon.box.agent_auth`。建盒时普通盒子的 Codex 默认使用共享目录（`shared`），`privileged` 盒子的 Codex 默认独立登录
（`login`，且禁止使用 `shared`），其余三个 provider 默认按需从宿主复制认证（`copy-host`）。

- **Codex 共享认证（普通盒子默认）**：将宿主专用目录 `$XDG_STATE_HOME/pylon/codex-auth/`（默认
  `~/.local/state/pylon/codex-auth/`，权限 `0700`）以可读写方式挂载到盒内 `/run/box-codex-auth`，
  并把盒内 `~/.codex/auth.json` 和 `~/.codex/auth.lock` 软链到该目录。初始化不会自动复制宿主 `~/.codex/auth.json`；
  首次使用时在任一 `shared` 普通盒内执行一次 `codex login`，其他 `shared` 普通盒即可共用同一份凭据。
  已用 `codex-cli 0.180.0` 验证 `codex login` 会解析 `auth.json` 软链并在共享目录内原子替换、同时维护 `auth.json.lock`；
  多盒并发 OAuth 刷新尚未实机验证。宿主自身的 `~/.codex` 保持独立，**不要**软链到该共享目录（原因见[影响范围](#影响范围)）。
  需要独立副本或独立登录时，建盒可显式传入 `--codex-auth copy-host` 或 `--codex-auth login`。
- **已有普通盒子切到 `shared`**：先停止待切换的盒子及使用该凭据的客户端，修改对应 `box.json` 的 `codex_auth` 为
  `"shared"`，移除盒内旧的 `~/.codex/auth.json` 和 `~/.codex/auth.lock` 后再启动或重建。
  每次启动 `shared` 盒子时管理程序会核对并补建缺失软链；遇到普通文件或指向他处的软链则报错并保留原文件，
  `box.json` 中的非法 `codex_auth` 取值也会直接报错。
- **Codex 共享登出与恢复**：`codex logout` 只删除当前盒内的 `~/.codex/auth.json` 软链，不会清除共享目录中的凭据文件；
  若此时直接在同一盒内重新 `codex login`，会生成本地普通文件并导致下次启动/重建因冲突报错。
  在盒内误执行 `codex logout` 后，重新登录前请先重启/重建盒子或手动恢复软链（已有本地普通文件时先确认是否需要保留）。
  要统一清除各普通共享盒的本地登录文件，请删除实际的 `$XDG_STATE_HOME/pylon/codex-auth/auth.json`
  （默认 `~/.local/state/pylon/codex-auth/auth.json`，或在共享盒内删除 `/run/box-codex-auth/auth.json`）并保留软链；
  删除本地文件不代表已发出的 token 或仍在运行中的会话会立即失效。
- Claude Code 复制已有的 `.credentials.json`，从 `settings.json` 复制整段 `env`、
  `model` 和 `skipDangerousModePermissionPrompt`，不复制宿主顶层 `hooks`。
- OpenCode 从宿主的 `~/.local/share/opencode/opencode.db` 导出凭据，
  导入本盒的数据库，并复制宿主整份 `~/.config/opencode/opencode.json`（如有）。
- Google Antigravity CLI 从宿主私有 OAuth 文件或已解锁的桌面 Secret Service keyring
  导出凭据，写入盒内 `~/.gemini/antigravity-cli/` 文件存储。

也可通过 `--codex-auth` / `--claude-auth` /
`--opencode-auth` / `--antigravity-auth` 显式选择认证模式；已有认证保留。宿主更新认证后可通过 `pylon box sync-auth <name> --force` 同步进盒子并自动刷新运行中盒子的
provider/模型快照（使用 `shared` 模式的盒子会跳过 Codex 并报告 `shared`，即使传入 `--agent codex` 或 `--force` 也不改写共享目录）：仅更新 Claude/Codex/Antigravity 时通过 Paseo WebSocket 发送无损 `refresh_providers_snapshot_request`
（不重启 daemon，不中断运行中的会话）；更新 OpenCode 时仅在盒内无运行中 agent 时自动执行 `paseo restart`
以重载 `opencode.json`，若检测到运行中 agent 则降级为无损刷新并提示空闲后执行
`pylon box refresh-paseo <name>`（盒内直接登录后也可手动执行，`--soft` 仅无损刷新，`--force` 强制重启）。

#### OpenCode 凭据

建盒和同步时，管理程序依次从 `box-harnesses`、`lark-cli`、guest profile、宿主 profile
和 `PATH` 查找 `opencode`。对尚未挂载 `/run/box-profiles` 的运行中旧盒子，`sync-auth`
跳过前两个 profile，从启动时登记的 guest generation 开始查找。
宿主与盒内的 `opencode.db` 及已有的 `-wal`、`-shm`、`-journal` 文件必须是当前用户拥有的普通文件，
不能有其他硬链接。宿主数据库权限必须为 `0600`。管理程序只读打开宿主文件，把数据库和日志复制到
权限为 `0700` 的临时目录，让 SQLite 在副本上重建共享内存索引。管理程序只在这份快照上运行
`opencode auth export --standalone`，不会写入或迁移宿主数据库。导出结束后清理快照。
需要导出时，如果找不到命令、复制期间检测到数据库或日志变化，或导出失败，同步就会报错。

- 不加 `--force` 时，只要盒内已有 `opencode.json`（包括符号链接）、`auth.json`
  或数据库中已有凭据，就保留本盒认证和配置。空数据库本身不阻止同步。导入前或单独复制配置前
  会再检查盒内登录状态，如果这时已经有人登录，就保留本盒登录，也不写入宿主配置。
- 执行 `pylon box sync-auth <name> --agent opencode --force` 从宿主数据库更新凭据时，
  管理程序先导出盒内凭据，再用 `opencode auth logout --standalone` 逐条移除。
  先移除未激活的凭据，最后移除已激活的凭据，避免 OpenCode 自动切换到同一服务的其他账号。
  强制替换成功后会删除盒内旧的 `auth.json`。
- 管理程序通过标准输入把宿主凭据交给 `opencode auth import --standalone`，导入后重新导出，
  在内存中逐条核对凭据 ID、所属服务、激活状态和凭据内容。如果并发登录等操作导致结果不符，同步会报错，
  不会自动撤销并发登录。请在盒内核对账号后再决定是否重试。
- 注销或导入命令失败时，管理程序只清除与本次导入的 ID、服务和内容都匹配的凭据。
  即使某条清除失败，也会继续恢复不冲突的旧凭据，优先恢复原先激活的账号。
  恢复后按相同标准与替换前的记录核对。清除、恢复或核对出错时会报告恢复失败。
  操作中断或恢复失败可能让本盒只剩部分凭据，请在盒内核对登录状态，必要时重新登录或重试同步。
- 只要宿主有数据库，就以它为准。即使导出为空，也不会读取或复制遗留的 `auth.json`，
  以免重新启用已经注销的账号。空结果不会清除盒内凭据，宿主的 `opencode.json` 仍可单独同步，
  内容为 `{}` 时也会复制。
  只有宿主没有数据库时，管理程序才尝试复制旧版 `auth.json`。
  OpenCode 只在首次建库时迁移该文件。如果盒内已有数据库，管理程序会拒绝用旧文件更新凭据，
  即使加了 `--force` 也一样。请在盒内登录，或在宿主用新版 OpenCode 登录后再同步。

#### 模型路由

建盒、执行 `pylon box sync-models [name ...] [--force]` 或 `pylon box sync-auth <name>` 时，若宿主有
`~/.config/agent-collaboration/models.toml`，管理程序会把整份文件复制到盒内同一路径。
这样，委派 agent 时就能沿用宿主的模型路由和默认列表。每盒可以独立修改这份副本，
启动和重建都保留本盒修改。宿主没有该文件时跳过同步，盒内已有文件也会保留。

只需更新模型路由而不改动凭据或 Paseo 时，使用 `pylon box sync-models`。省略盒名时默认同步
所有已配置盒子，传入一个或多个盒名时只同步这些盒子，已停止的盒子也会同步。命令逐盒加锁，
不依赖 Podman，也不会刷新或重启 Paseo；遇到某盒正忙、权限错误或路径冲突时，会报告该盒名称和原因、
继续处理其余盒子，并在最后返回非零。不加 `--force` 时保留盒内已有副本，加 `--force` 时覆盖
盒内副本。

宿主的 `models.toml` 必须是当前用户拥有、大小不超过 1 MiB 的普通文件，文件本身不能是
符号链接。即使盒内已有副本，宿主文件不符合要求也会导致建盒或同步失败。
同步时，盒内的 `models.toml` 及其父目录都不能是符号链接。OpenCode 也会检查共用的
`~/.config` 和它下面的 `opencode` 目录，遇到目录符号链接就停止。
执行 `sync-auth` 时会先处理认证，认证同步报错退出时不会覆盖本盒的模型配置；默认全量同步可能将无效的
Codex 认证记为 `absent` 后继续同步模型配置。如果复制认证后模型配置同步失败，
命令会提示已复制哪些认证。修复配置后可重试，并按需执行 `pylon box refresh-paseo <name>`。

`sync-auth --agent` 只筛选认证，仍会同步 `models.toml`。加 `--force` 会一并覆盖盒内已有的
`models.toml`。命令输出中的 `copied`、`retained`、`absent` 分别表示已复制、保留本盒副本、
宿主没有该文件。只更新这份配置不会刷新或重启 Paseo。

### 删除和恢复

在宿主运行 `pylon box delete <name>`。建议在盒子运行时检查，阅读摘要后输入 `y` 确认，
直接回车取消。`--yes` 跳过确认，即使发现未保存的工作或检查不完整也会继续。

- `clean` 表示检查范围内没有发现风险。`findings` 列出未提交改动、未跟踪文件、
  stash、可能未推送的提交、非空 Podman 卷或正在启动和运行的 Paseo agent。
  Git 只比较本地已有的远端跟踪引用，不联网核实。扫描覆盖已登记仓库、盒内 HOME
  下带 `.git` 的目录及 Git 列出的关联 worktree，跳过符号链接、Git 内部目录、
  session 笔记、本盒的 `guix-profiles/` 挂载点、Podman 存储目录及共享路径。主仓库在共享目录、
  关联 worktree 在盒内时，仍检查盒内工作文件，跳过共享的分支和 stash。
  主仓库在盒内、关联 worktree 在共享目录时，仍检查
  盒内 Git 元数据中的未推送提交和暂存区改动。卷单独检查。
- `incomplete` 表示有项目无法核实，例如盒子已停、疑似裸仓库、卷不可读或 Paseo
  无响应。可先取消，启动盒子或排查警告后重试。

确认后会停止本盒、释放发布端口和凭据服务，按宿主配置注销 Paseo host，再把整份专属数据移入
`$XDG_STATE_HOME/pylon/trash/<id>/box`（默认在 `~/.local/state` 下）。注销失败时盒子已停，
数据仍在原处，修复后重试。app 中保存的连接需要手动清理。回收站仍含登录状态和会话，
请像保护盒内 HOME 一样保护它。

用 `pylon box trash` 查看 ID、删除时间和到期时间。保留期 30 天，当前到期仅标记
`expired`，数据还在就能恢复。`pylon box restore <name-or-id>` 默认恢复到停机状态，
同名记录有多份时用 ID，已有同名盒子时拒绝覆盖。加 `--start` 可立即启动，沿用原
`server-id` 和会话，按当前策略授权并按配置重新登记。若恢复已成功但启动失败，
修复后用 `pylon box start <name>` 重试。需要的服务端口须重新发布。

`guix-profiles/` 随盒子移入回收站。宿主 `/var/guix/gcroots/auto/` 中的 GC root
仍指向原路径。盒子在回收站期间，Guix 垃圾回收可能清除失效的登记和失去引用的包。
`restore` 把目录放回原路径后，会为仍在 store 中的各代 profile 重新登记 GC root。
已被回收的代次和登记失败的代次会分别列出警告。盒子仍会恢复，不会自动下载软件。
恢复后核对 `box_guix_profile` 和实际命令，必要时在联网盒子中重新安装。

### 无桌面登录时启动

宿主用 System Shepherd 以目标普通用户运行服务。常驻的 `paseo-host-v2` 执行
`pylon paseo-host run`，一次性的 `pylon-boxes-autostart` 执行 `pylon box autostart`；
定时更新入口由 `pylon-auto-update` 服务执行 `pylon auto-update run`，每 5 分钟快进宿主
受管 pylon 检出并同步各来源，不读写 `~/src/pylon`，不重建或切换 profile，也不重启服务，见
[skills 的定时更新](skills.md#定时更新)。服务定义和开机创建目录由宿主配置负责；
`pylon-auto-update` 需要目标用户的 `HOME`。有来源使用 `auth = "github_app"` 时还需配置
`[github_app]` 并提供可读的私钥。
`box-host` profile 提供 OpenSSH、Git、`gh`、OpenSSL 和 CA 证书。宿主直接申请
[只读 App token](skills.md#更新策略用的-github-身份)，无须先启动盒子或登录桌面。
这个用途不增加盒内可领取的仓库或权限。
启用[特权盒子登录宿主](boxes/host-ssh-guide.md)时，另由 `pylon-host-ssh` 服务常驻监听专用 Unix socket，
每次连接以目标普通用户运行一次 `pylon box ssh-session`。
需要微信或飞书收发的宿主单独注册 [`pylon-agent-connect`](boxes/agent-connect-guide.md#接入-system-shepherd)。
它以同一普通用户运行 `pylon agent-connect serve`，不依赖宿主 Paseo 或桌面登录。
需要跨盒转交审批的宿主单独注册 [`pylon-approvals`](boxes/approvals-guide.md#2-启动宿主审批服务)，
以同一普通用户运行 `pylon approvals serve`，向各盒提供专用请求 socket 并向 `paseo-host-v2`
提供单一回执 socket。
安装 profile 不会启动服务。Guix Home 的用户
Shepherd 只管跟桌面会话一起起停的服务。首次从 Secret Service 导出 Google Antigravity CLI
认证仍须在已解锁的桌面会话里建盒或同步。以后开机沿用盒内家目录中权限为 `0600` 的文件。

宿主 Paseo 使用独立数据目录，默认是 `~/.local/state/pylon/paseo-host`。先由人准备
`config.json`，保留配对身份，关闭本地 provider。可用以下命令核对启动参数：

```sh
pylon paseo-host --listen 127.0.0.1:6768 check --json
```

`--host-profile` 和 `--paseo-home` 可在 `check` 或 `run` 前指定。默认宿主 profile 是
`~/.local/state/pylon/profiles/box-host`。Paseo 数据目录须与盒子、Podman、策略快照、
profile、策略来源、宿主的 session 笔记和运行目录分开。`check` 检查程序和 CA 证书，确认
`config.json` 是 JSON 对象，准备运行目录与容器内的账号、名称解析文件，保留 `paseo.pid`。
`run` 取得独占锁后登记 GC root、移除旧 PID 文件，以前台方式执行 `bwrap`。
两个入口都不改写 `config.json`。同一运行目录已有实例时拒绝重复启动。
DNS 只读挂载宿主的 `/etc/resolv.conf` 文件。宿主替换文件后，容器可能仍读到旧内容。

在 `~/.config/pylon/host.toml` 选择已创建的盒子。以下例子按顺序启动两个盒子，
并通过与宿主 daemon 一致的地址登记：

```toml
[paseo]
host = "127.0.0.1:6768"

[boxes]
autostart = ["system-dev", "web"]
```

`pylon box autostart` 对清单和命令行指定的盒子都按首次出现的顺序去重。
没有目标时直接成功退出。有目标时需要安装宿主 profile，找不到 Podman 或 Paseo 时不会
从登录环境的 PATH 补选。创建、启动和恢复盒子时，策略快照检查使用所选宿主 profile
中的 Git。随盒启动的 GitHub 凭据服务在每次核对授权时也使用启动时选定的这一版 Git。
`pylon box autostart web --wait-paseo 30` 只处理指定的盒子。配置了 `[paseo]` 且有目标时，
先等宿主 `paseo host ls --json` 成功，默认等 20 秒，超时则整次退出。已运行的盒子保留
原会话，socket 就绪时按配置重新核对登记和[定时反思](#定时反思)任务。
逐盒输出 `started`、`already_running` 或 `failed`，
单盒忙、元数据损坏或启动失败时继续处理后续盒子，最后退出码为 1。修正后可重跑。移出清单只影响下次启动，
立即停盒用 `pylon box stop <name>`。

### 运行目录与 generation

宿主开机在服务启动前创建目标用户所有、权限为 `0700` 的 `/run/pylon/<uid>`。桌面终端和
服务共用该目录，不受 elogind 注销时清理 `/run/user/<uid>` 的影响。非空的绝对路径
`PYLON_RUNTIME_DIR` 优先级最高。没有指定且系统目录不存在时，依次使用绝对路径
`$XDG_RUNTIME_DIR/pylon`、`/tmp/pylon-runtime-<uid>`。系统目录不安全时拒绝运行。

| 相对路径 | 内容和访问范围 |
|---|---|
| `boxes/<name>/` | 盒子的 `rootfs`、`runroot`、凭据与发布代理的 socket、PID 文件和日志，宿主 Paseo 不挂载 |
| `paseo/<name>/` | 挂到本盒 `/run/box`，用于 `paseo.sock` 和 `.network-ready`。宿主 Paseo 只读挂载整个 `paseo/` |
| `agent-connect/<name>/` | 微信或飞书收发用的 `connect.sock`，只读挂到获准盒子的 `/run/agent-connect` |
| `approvals/host/` | 跨盒审批回执用的 `decision.sock`，只读挂到宿主 Paseo 的 `bwrap` 容器 |
| `approvals/boxes/<name>/` | 本盒专用的审批请求 `request.sock`，只读挂到该盒子的 `/run/box-approvals`，宿主 Paseo 不挂载 |
| `xdg-runtime/` | 宿主侧 Podman、pasta 和 Paseo CLI 调用共用的独立 `XDG_RUNTIME_DIR` |
| `paseo-host-etc/` | 宿主 Paseo 容器的最小账号和名称解析配置 |
| `gcroots/` | `box-<name>-guest` 和所用的 `box-<name>-host`，另有宿主 daemon 的 `paseo-host` |

启动时用 `register-root.scm` 向 Guix 登记解析后的 store 路径。停盒等容器和辅助进程退出后
再释放本盒的 GC root。宿主 daemon 的 root 随下次启动替换，重启主机后由启动入口重新登记。
`pylon box status <name>` 的 `selected_box_profile` 是当前选择，`running_box_profile`
是运行时登记的盒内 profile。二者不同时，等任务空闲后再用 `pylon box rebuild <name>`
切换，随后复查。缺少运行记录时显示 `None`，不能据此确认切换成功。
指定 `rebuild --box-profile` 时，停盒成功后才保存新选择。随后启动失败也会保留这个选择。

`hot_profile[名称]` 显示宿主当前选中的路径，缺失时显示 `absent`。它不能证明旧盒子已有挂载，
也不代表某个进程正在用这个版本。热更新 profile 不按盒登记 GC root。盒子运行期间，
执行 `guix gc` 前要保留最近几代，尤其是仍有进程使用的 generation。

停止辅助进程前核对本次开机标识、PID 和进程启动时间。内核支持时通过 `pidfd` 发送信号，
否则在核实身份后调用 `kill`。起停时清理旧版纯数字或损坏的 PID 文件，不据此发信号。
`status` 和 `list` 不修改 PID 文件。若无法核实专用 SSH agent 的进程身份，且 socket 仍可连接，
`status` 显示 `host_ssh_agent: unknown`，停盒会报错。

**更新宿主 `box-host` 前需要停盒吗？** 先核对本次变动的软件包，确认新版能读取现有的
运行记录，并在停盒时清理旧版启动的辅助进程。启用了[宿主 SSH](boxes/host-ssh-guide.md#接入-system-shepherd)
时，还要确认新版能管理已有会话，并能用当前盒子的密钥和授权文件接受新连接。

- 确认兼容时，可以直接切换 `box-host`。例如，只改建盒和启动时写入的 Antigravity 配置，
  可以等各盒下次启动时生效。切换 profile 不会重启盒子或常驻服务。仍有进程使用的旧 generation 要保留。
- 如果不兼容或无法确认，先用旧版正常停止受影响的盒子，确认清理成功后再切换。例如，
  旧版只记录了 PID，新版无法核实进程身份，直接切换可能留下仍在运行的辅助进程。

主机重启后若 Podman 仍报运行，起停入口会核对容器 PID、conmon 和 `rootfs`。
检查失败且无法确认容器状态时，保留数据库、文件树和 GC root。
旧 runroot 和相邻 `rootfs` 都还在时，先回原运行目录停盒再迁移。确认已停止且
`podman rm` 失败时，只清理外层容器数据库 `~/.local/state/pylon/podman/boxes/<name>`
和运行目录下的 `runroot`，保留本盒 HOME 和嵌套 Podman 存储。

盒子的边界与生命周期设计见
[box-design](projects/261126-contained-agent-v2/box-design.md)。实现与验收由
[contained-agent-v2](projects/261126-contained-agent-v2/README.md)推进，证据和未完成项
只记在其 [TODO](projects/261126-contained-agent-v2/TODO.md)。

## 影响范围

- **GitHub 默认分支保护。** 人用自己的 `gh` 登录运行 `pylon github protect OWNER/REPO`，
  关闭指定仓库的自动合并、添加默认分支规则集。工具不保存仓库清单，也不定期同步。
  中断时已写入的设置仍然有效。给同一条命令加 `--verify` 只读检查，再按[指南](boxes/github-protection-guide.md)
  恢复。仓库管理员可修改规则，因此不能把管理权限或本人的凭据交给盒子。

- **消息通道接入（`agent-connect`）。** 宿主以普通用户身份向微信或飞书服务收发消息，保管绑定凭据（微信配置或飞书 App Secret / `app_secret_file`）、收件进度和待处理问题。
  盒内只挂载本盒的接入目录，盒内接收进程能使用本盒 Paseo 的全部权限。
  授权单位是整个盒子，同盒程序都能调用发送工具、查看或修改本盒的消息关联。
  绑定者的追问会以原会话权限执行，能够使用该会话可用的工具和数据。只授权可信盒子。
  单独归档普通会话不会使旧引用或旧话题失效。工作区未归档、原会话和原目录仍在时，追问能重新打开原会话。
  归档整个普通工作区会阻止新的追问，但已经通过工作区检查的追问仍可能执行。
  停止宿主接收程序可停止收发。撤销逐盒授权后，新请求会被拒绝，
  已投递的问题仍可能执行，已发送的消息和微信/飞书端凭据不会自动撤回。
- **盒内浏览器。** `box-guest.scm` 为所有盒子提供私有显示浏览器（`agent-browser` 与 `browser-profile`），配套说明由顶层 `skills/agent-browser/` 随全局 skills 来源分发。
  各盒的浏览器登录态与任务副本独立保存在本盒 HOME 的 `~/.local/state/agent-browser/`，不自动读取宿主或
  其他盒子的浏览器数据，也不写回宿主；`shared_paths` 禁止挂载宿主 `~/.local/state/agent-browser`。
  同盒内所有同用户进程均可读写本盒的 `identity/`、`published/` 和未 `finish` 的任务目录（与盒内其他
  本地登录凭据处于同一信任边界），只在盒子内登录允许该盒访问的账号。`agent-browser` dashboard 没有
  身份鉴权，经 `pylon box-publish` 转发时只能使用 `--scope localhost`，启动和发布前后均须确认该端口
  不存在旧的 `lan` 转发。
- **定时任务守卫（schedule-guard）。** 随启用 Paseo 且 `box-guest` 支持该子命令的盒子容器启动，
  仅访问本盒 `/run/box/paseo.sock`、专用状态目录 `~/.local/state/pylon/schedule-guard/`（权限 `0700`）
  以及检查原运行工作目录是否存在，不联网、不跨盒、也不增加宿主权限。只对已登记的本地目录定时运行
  最多执行一次取消归档（Paseo 会同时恢复所属项目与同次归档的会话）并尝试更新标题，不向会话发送提示词、
  不重建 worktree。旧版 profile 回滚或升级前会告警并跳过守卫（`schedule_guard=False`）；运行中的旧盒子需更新
  profile 并重建后才会自动拉起。停盒即停止服务；从提示词移除登记步骤可停用后续运行的自动恢复。
- **全局 hook。** 新启动的盒子提供 [Codex 系统级 hook](skills.md#盒内-codex-的系统级-hook)
  和 [OpenCode 插件](skills.md#盒内-opencode-插件)，可自动读取工作目录和本盒待办。
  [Antigravity CLI 的笔记 hook](skills.md#盒内-antigravity-cli) 还会在本机检查本次会话末尾，
  避免重复注入。待办和索引会进入模型上下文。Codex 项目 hook 仍需另行信任。升级、停用和恢复见上述说明。
- **跨盒转交审批。** 宿主 `pylon approvals serve` 以宿主普通用户运行，把待审队列与记录
  保存在 `$XDG_STATE_HOME/pylon/approvals/approvals.sqlite3`（权限 `0600`）。每盒只拿到
  本盒专用的 `/run/box-approvals/request.sock`，不能冒用他盒身份、读取他盒请求或直接调用
  决定接口；`paseo-host-v2` 只额外只读挂载 `approvals/host/`（仅含 `decision.sock`）和插件目录，
  不直接接触 `podman`、策略仓库或 `approvals/boxes/`。插件的 `approvals.list`、`approvals.get`、
  `approvals.decide`、`approvals.links.list`、`approvals.links.renew`、`approvals.links.close` RPC
  和 `approvals.changes` 订阅均声明 `daemon.manage` 权限，但宿主 `paseo-host-v2` 容器内可开终端，
  同 UID 终端能直接访问容器内的 `decision.sock` 与各盒 `paseo.sock`；上线前必须为
  `paseo-host-v2` 启用 `paseo access` 并仅向 owner 设备开放，禁止向非 owner 签发 collaborator
  或终端权限。批准跨盒转交只在目标盒创建新的可见主 agent（由宿主决定默认 provider/模型，不采信
  发起盒的越权模式参数），不自动授权修改宿主配置或执行 `sudo`。当来源会话经宿主向来源盒
  `paseo.sock` 核实未归档时，批准可同时为两端会话建立有租约
  的[跨盒连接](boxes/approvals-guide.md#双向跨盒连接租约回传与续期)（默认普通盒 30 分钟、
  `privileged` 5 分钟，可改时长或选 `--one-way` 仅单次转交）：租约期内双方可显式排队发消息，
  普通盒向 `privileged` 方向受租约约束、超时后须人审批续期或仅放行本条并关闭，`privileged`
  向原普通盒的显式回传在连接关闭前保持可用；对端停机不自动启盒，任一端会话归档或删除会自动关闭
  连接，不新建替身会话。
  普通盒子无法访问宿主
  `paseo-host-v2`，但已获得宿主普通账号的 `privileged` 盒子同用户进程仍能触及宿主 Paseo 与
  审批服务，因此 `sudo` 提权不得经此通道直接批准。停止 `pylon-approvals` 服务可立即关闭提交、
  审批与跨盒消息投递入口。
- **权限与主机。** 管理服务以宿主普通用户运行，操作该用户的盒子容器、获准挂载、
  网络、设备和每盒凭据 socket。宿主 Paseo 的 `bwrap` 容器保留宿主网络供回环监听与 relay
  使用，能访问宿主回环服务。它有独立的临时 HOME，只读访问 store、证书、名称解析文件、
  盒子 Paseo socket 目录和宿主审批回执目录，可写自己的持久数据目录。配对的 app 仍可在该容器里开终端。
  系统部署、服务重启及新增目标机权限须另有人的明确授权。
- **热更新 profile。** 每盒只读挂载宿主整个 `$XDG_STATE_HOME/pylon/profiles`
  （默认 `~/.local/state/pylon/profiles`）到 `/run/box-profiles`。即使没有加入 `PATH`，
  目录中的其他内容也对所有盒子可见。这里仅放可共享的软件，切勿存放私有数据。
- **盒内安装与 FHS。** 本盒可以改写自己的 `guix-profiles/` 和 `~/.local/bin`，其中的命令
  能覆盖宿主提供的同名工具。默认把 `/lib`、`/lib64`、`/usr/lib`、`/usr/lib64` 链到
  启动时的 guest profile。管理程序用其中的 `ldconfig` 生成本盒缓存，不设置
  `LD_LIBRARY_PATH`。需要停用时用 `--no-fhs` 重建。
- **宿主 Guix 服务。** 联网时，只有 `/var/guix/daemon-socket` 是真实目录、路径各级都没有
  符号链接，且其中的 `socket` 本身是 Unix socket，才会默认只读挂载该目录。
  只读限制目录改动，盒内进程仍可连接并请求下载或构建。
  宿主发起的下载绕过盒内出站 `nftables` 规则，构建和下载占用宿主资源，可能耗尽
  共享的 `/gnu/store` 磁盘。盒内仍只读挂载 store。需要限制这项访问时，停盒后用
  `--no-guix-daemon` 或 `--no-network` 启动。共享路径也不能覆盖 daemon 目录。
- **数据。** 本盒 HOME、仓库与 worktree、Paseo 身份、Podman 数据和回收站是持久状态。
  [本机盒子分工](#本机盒子分工)只导出 `[boxes.roles]`，本机所有盒子都能读到，
  包括特权盒子。不要写入秘密或只供某一个盒子看的信息。
  `agent-collaboration/models.toml` 的副本保存在本盒 HOME，权限为 `0600`，不进入共享的
  `agent-policy` 快照。盒内程序能读取全部内容，请勿在其中存放秘密。
  `~/.paseo/schedules` 随 HOME 保留。盒内创建的定时任务与 heartbeat 在重启或重建后
  仍存在，daemon 启动后会恢复调度已启用的任务，可能持续消耗模型额度或执行本盒已获授权的操作。
  不再需要时须显式删除任务。
  重建与删除分别处理，清理不得删除共享路径原件、其他盒子或仍在使用的数据与 GC root。
  按 `boxes/<name>.toml` 或 `boxes/_default.toml` 授予的 `rw` 共享路径允许盒内直接修改宿主原目录，多盒同时挂载同一可读写路径时彼此可见并可互相改写；默认策略会同时授权所有盒子和以后新建的盒子，须确认范围并自行隔离写入冲突。
  `allow_git` 只控制启动前的检查；挂载固定检查过的目录身份，不冻结其内容，其他写入者之后添加的文件会对盒子可见。
  只共享写入者可信的目录。允许读写 Git 仓库时，其他盒子也能更改其配置与钩子。
  应用数据与秘密不能写入公开 store。
- **宿主登录。** [特权盒子](boxes/host-ssh-guide.md)通过专用 Unix socket 和每次启动生成的临时密钥登录。
  登录后继承宿主账号的主组和补充组，能以人的身份读写宿主文件、使用凭据和修改其他盒子。普通盒子没有这两个专用 socket。
  在宿主执行 `pylon box stop privileged` 断开连接并清理临时密钥和专用 agent，容器异常退出后也用这条命令清理。
  已经启动的宿主任务可能继续运行，其他登录入口也会保留。
  要防止下次启动重新开放登录，还须移除并同步 `ssh.host` 授权。
- **秘密。** App 私钥与公开贡献 PAT 留在宿主，SSH key 由每盒专用 agent 提供签名。
  `github.repositories` 列出开发仓库，`github.permissions` 可按仓库追加读取检查结果
  （`checks: read`）和提交状态（`statuses: read`）的权限。`boxes/_default.toml` 里的仓库和
  额外权限由所有现有和以后新建的盒子继承，删除或清空逐盒文件不会撤销默认授权。
  普通盒子的 Codex 默认以 `shared` 模式将宿主 `$XDG_STATE_HOME/pylon/codex-auth/`（权限 `0700`）可读写挂入各 `shared`
  盒子，使这些普通盒子读写同一份 Codex 凭据。任一 `shared` 盒子内的进程均可读取、改写、损坏、删除该目录中的文件，
  或将 `auth.json` 替换为指向其他路径的二级软链；已用 `codex-cli 0.180.0` 验证，当其他 `shared` 盒子执行 `codex login`
  或写入凭据时会继续跟随二级软链并原子覆写该盒内对应的用户可写文件（并在目标旁生成 `.lock`）。
  为把这一覆写面限制在普通共享盒之间，宿主 `~/.codex` 必须保持独立、不要软链到该目录，且 `privileged` 盒子禁止使用
  `shared` 模式（默认 `login`）。删除盒子不会删除该共享目录；删除其中的 `auth.json` 仅清除本地凭据文件，不证明已发出的
  token 或运行中会话立即失效。
  其余三个 provider 默认按需复制宿主认证（Codex 选择 `copy-host` 时同理），本盒与宿主共用模型账号和额度。Claude Code 复制
  整段 `env`，可能带入宿主自定义环境变量和其他秘密。Google Antigravity CLI 因盒内无 D-Bus
  桌面会话，会将 Google OAuth 凭据以 mode `0600` 写入盒内 `~/.gemini/antigravity-cli/`。
  选择 `login` 时在盒内单独提供认证。
  非共享模式下已有盒内认证与后续刷新均保留，不回写宿主；仅在显式执行 `pylon box sync-auth --force` 时覆盖。
  盒内取得的 token 和文件登录仍可被同盒程序读取；provider key 与脚本额度 key 的隔离
  尚待项目验证。日志不记录 token、私钥或完整环境，真实凭据目标与获准范围按任务选择。
- **OpenCode。** 本盒获得宿主导出的全部凭据，包括未激活的凭据。强制替换会移除本盒独有的
  登录。宿主临时快照包含数据库中的会话，导入盒内的只有凭据。整份 `opencode.json` 可能
  带入密钥、MCP 服务、插件或权限设置。管理程序用宿主的 `bwrap` 分别隔离两端的认证命令，
  宿主导出只挂入临时快照，盒内操作挂入本盒数据目录。两端都挂入运行程序所需的文件，
  不传入宿主的 provider 环境变量。数据路径不允许符号链接。写入凭据时，管理程序将盒内数据目录
  权限设为 `0700`，导入数据库时将其权限设为 `0600`。提前返回 `retained` 时不会调整这些权限。
- **网络。** 限制盒子可以主动连接哪些地址，管理 Paseo socket 与已批准的服务发布；
  共用同一策略的宿主上，逐盒规则覆盖所有同名盒子，默认规则覆盖所有盒子，包括今后新建的盒子。
  执行 `pylon box apply-network <name>` 收回内网放行后，已建立的出站连接
  在下一次发包时立刻被拒（TCP 收到 `tcp reset`，其他协议收到 ICMP `admin-prohibited`）。
  默认同时拦截 IPv6 过渡前缀（`::ffff:0:0/96`、`2002::/16`、`64:ff9b:1::/48` 与 `64:ff9b::/96`）：
  拦截 `64:ff9b::/96` 可防止经公用 NAT64 绕过私网限制，代价是纯 IPv6 宿主无法经 NAT64 访问公网。
  动态探测仅覆盖盒内路由表中的同链路前缀；若宿主在其他网卡上还有公网地址（如多网卡服务器或额外公网 IPv6 地址），
  盒内仍可能经 pasta 访问宿主在这些地址上监听的服务。
  局域网入口可能被同网段其他设备访问。正常发布业务服务不会附带暴露 Paseo Unix socket
  或未发布端口。但发布代理接受盒内任意 `127.0.0.1` 端口，盒内进程若主动发布 Paseo 内部
  回环端口，代理也能转发 TCP 连接。内部 HTTP 端点仍校验回环 `Host`，MCP 请求还须提供
  运行时 Bearer 凭据，终端活动上报须提供对应终端的 token。`OpenCodeBridge` 另验自己的 Bearer 凭据。
  凭据服务从宿主通过 HTTPS 查询目标仓库的 App 安装并签发受限 App token，不跟随重定向；
  盒内经每盒 Unix socket 取用，不接触 App 私钥。
- **失败影响。** 错误授权可能泄漏宿主数据、凭据或扩大访问目标；错误清理可能损坏本盒
  持久状态。共享实现错误可能影响多盒，须逐盒记录结果、未清理的文件和仍可使用的权限。
- **停止访问。** 停盒清理本盒监听和运行资源，持久状态按生命周期保留；禁用凭据取用
  停止新签发与续签。GitHub 已发出的 installation access token（下文简称 App token）
  最多继续有效一小时，已发 PAT 的到期或平台撤销另管；
  仍打开的文件、尚未结束的 SSH 会话与仍有效的 sudo 授权分别记录，是否重建由人决定。
- **恢复。** 从保留数据与获准的 profile generation 恢复，先核对当前策略，再恢复授权与发布入口。
  失败时保留仍在使用的数据和 GC root，报告未恢复的部分；停盒用 `pylon box stop <name>`，误删见[删除和恢复](#删除和恢复)。
