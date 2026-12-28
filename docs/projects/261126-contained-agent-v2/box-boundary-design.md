# 盒子边界清单

这份清单把 v1 负责的环境隔离逐项对应到 v2，说明已定处理方式及接入时需核对的细节。
**v1 行为已对照公开源码核对，未重新启动 v1 容器实测。** 盒子总体边界见
[盒子设计](box-design.md)，环境的已定方向见[下文](#已定的处理方式)；实现进度和验收
证据只记在 [TODO](TODO.md)。

v1 来源固定为 uraj `1e434fd433fb872225f2d20cca9df174ff278d77`，核对通用 launcher 和
公开的 agent specs；某台机器、某个项目的附加挂载与凭据不由这份公共清单推断。

## 文件系统与运行时

| 对象 | v1 已核对的行为 | v2 的处理与边界 |
|---|---|---|
| 软件与系统文件 | `guix shell --container`，只读挂完整 `/gnu/store`，工具来自 profile 与获准 manifest；[`run-agent-container`][v1-launch] | **已定：** Guix rootfs、只读 store 和盒内 profile；主机 daemon 可用，接受下载绕过盒子网络限制的代价。`/etc/passwd`、`/etc/subuid` 等须归盒内 root，见[盒子怎么起](box-design.md#盒子怎么起) |
| 仓库和 Git 数据 | 工作树与宿主公共 Git 目录可写，`config`、hooks 和 worktree 管理文件叠加只读；[`git-mounts`][v1-git] | **已定：** clone 出独立仓库，盒内 `.git` 可写，主机不在其上运行 Git；不搬 v1 那套共享 Git 目录的保护挂载，见[文件怎么进盒子](box-design.md#文件怎么进盒子) |
| HOME | 主目录由容器构造；部分 agent 目录用临时 overlay，退出丢失，其中特定路径写回宿主；[spec 说明][v1-spec-guide] | **已定：** 盒内家目录由每盒独立保存，沿用宿主路径，同盒 session 共用；配置和信任跨重建保留，见[HOME 的持久化](#home-的持久化) |
| 主机参考目录 | 公共只读清单含 `~/src`、`~/.llm-wiki`、`~/.gitconfig.local`，存在才挂；[公共 specs][v1-common] | **已定：** HOME 只放声明过的东西，主机目录走共享路径授权。目录只读仍可泄露内容；不由“路径相同”自动继承 v1 公共清单 |
| 全局偏好和 skills | 只读挂 `~/.agents`、`~/.local/share/agent-policies`；Codex、Pi 又对 skills 加临时 overlay；[公共 specs][v1-common]、[Codex/Pi specs][v1-codex] | **已定：** 所有盒子共用相同的已批准偏好、全局 skills 及其配套文件，由宿主更新；宿主保留生效来源副本，见[agent 策略的提供方式](#agent-策略的提供方式) |
| 旧全局记忆 | `~/.llm-memory` 实际用 `share`，是可写挂载；注释却写只读，不能只按注释判断；[公共 specs][v1-common] | **已定：** 不默认搬入这条旧挂载。[reflection](../261122-reflection/reflection-design.md)已采用偏好、文档和 wiki 保存结论；确有共享数据需求再列授权 |
| session 笔记 | 公共 specs 未列 `~/.local/state/agents/`；项目附加挂载另算；[公共 specs][v1-common] | **已定（12/18）** 各盒分开保存[笔记](privileged-box-design.md#防止普通盒子给特权会话写指令)，重建后保留 |
| Paseo 状态与附件 | 公共清单只读挂主机 `~/.cache/paseo-tmp`、`~/.paseo/uploads`，其他 Paseo 状态不提供；[公共 specs][v1-common] | **已定：** 每盒独立 daemon、`$PASEO_HOME` 和附件目录，保留会话、worktree、`server-id`，只给本盒 socket；connected hosts 的图片和文件路径在原型实测 |
| Guix 缓存与 roots | `(guix-daemon)` 开 `--nesting`，用项目缓存覆盖主机缓存，并可写挂宿主用户的 `profiles`、`inferiors`；[`guix-daemon-options`][v1-guix] | **已定：** 盒内可用主机 daemon。**待原型确定：** 每盒缓存和 profile/GC root 的落点；同盒缓存复用见[现有待定](README.md#待定)。只挂 socket 不代表客户端能枚举主机 roots，查询可参考[真实构建记录](store-artifact-measure-20261202.md) |
| 浏览器登录和任务数据 | 非 Podman remote 路径只读挂已发布快照，任务副本在临时 HOME；remote 路径不挂快照与 GPU；[浏览器说明][v1-browser]、[`browser-options`][v1-browser-code] | **已定：** render nodes 默认提供；各盒在本盒 HOME 独立维护浏览器登录、快照与任务副本，不挂载宿主快照，见[浏览器登录](#浏览器登录) |
| Podman、设备与运行时 socket | v1 可接独立的项目 Podman runtime，只给内层 socket，不给主机通用 Podman socket；[`podman-remote`][v1-podman] | **已定：** Podman 直接在盒内，默认 `/dev/fuse` 和 GPU render nodes，其余设备按盒授权；不迁 broker 与旧 remote 包装，见[设备](box-design.md#设备)和[权限边界](box-design.md#权限边界) |

“只读 socket 挂载”仍允许连接、请求服务。例如 v1 的 SSH socket 还支持删除已加载的
key，不是只签名接口；见 [SSH 说明][v1-ssh]。因此 socket 的实际能力必须按其服务核对，
不能用文件系统的只读标志描述成只读权限。

## 各 agent 的配置和状态

以下是 v1 写回宿主的实际边界，不是 v2 应照搬的路径清单。根据
[agent specs][v1-spec-guide]与对应源码核对：

| Agent | 会话内可写、退出丢失 | 直接持久到宿主的部分 |
|---|---|---|
| Claude Code | `~/.claude` 中未单列持久的配置、plugins、skills；`~/.claude.json` 从宿主复制后丢弃 | projects、sessions、session-env、file-history、paste-cache、todos、plans、tasks、history；[Claude spec][v1-common] |
| Codex | `~/.codex` 的配置、信任、rules、plugins、`session_index.jsonl`；`~/.agents/skills` | contained-sqlite、sqlite、sessions、archived_sessions、thread-writer-locks、log、history，以及启动前已存在的 auth；[`codex-spec`][v1-codex] |
| OpenCode | `~/.config/opencode` 的改动 | `~/.local/share/opencode`、`~/.local/state/opencode`，包含其认证和会话；[OpenCode spec][v1-common] |
| Pi | `~/.pi/agent` 和 skills 中未单列持久的部分 | sessions 与 settings；[`pi-spec`][v1-codex] |

v2 已定同盒 agent 彼此不设防，配置和数据库属于每盒 HOME 中的同盒共享数据。
不要继续套用 v1 的逐 session 临时配置，然后只保留聊天记录，否则 Codex 信任仍会丢失。
SQLite 要保留整个数据库目录及其 WAL、SHM、journal，避免把单个数据库文件独立挂载，
见 [v1 挂载约束][v1-container]；这仍需在真实盒子中验证并发与重建。

v2 正式支持 Claude Code、Codex、OpenCode 和 Google Antigravity CLI 四个 provider，
认证与同步见 [boxes](../../boxes.md#用法与接入)。上表的 Pi 仅供对照 v1。

## 凭据和环境

| 对象 | v1 已核对的行为 | v2 已定边界或待定项 |
|---|---|---|
| GitHub / Git HTTPS | 中央配置可把 token 文件单独只读挂入，helper 清空继承的凭据助手，gh 按当前仓库选 token；[凭据说明][v1-project] | **已定：** 自有仓库用 GitHub App 的 installation access token（下文简称 App token），私钥留宿主，每盒 socket 按当前策略签发和续签；只向明确需要上游贡献且获准的盒子提供机器账号 PAT。具体启用清单另定；旧 public/personal/world 档不搬 |
| SSH | 宿主专用 ssh-agent 持 key，盒内拿 socket、known_hosts 和 client config；key 可用 `ssh-add -h` 限制目标；[SSH 说明][v1-ssh] | **已定：** 先验证按盒提供专用 ssh-agent，目标与网络能力走盒子策略，进入目标后走当地 sudo；身份、主机信任和刷新细节在原型确定，见[SSH 凭据](#ssh-凭据) |
| Provider key 和其他环境秘密 | 公共 specs 保留 `PASEO_.*`，各 agent 保留 `OPENAI_.*`、`ANTHROPIC_.*` 等前缀；中央 `(env ...)` 还能按文件注入；[公共 specs][v1-common]、[凭据说明][v1-project] | **已有要求：** 只提供获准秘密，区分 agent 自用和脚本额度 key；具体机制尚未定。不把宿主环境整体复制进去，也不沿用宽前缀就声称完成隔离；测试须同时检查子进程环境和可读的配置文件 |
| Git 配置与 direnv | 生成会话自己的 `~/.gitconfig`，写 push/LFS/hooks 配置；复制获准 `.envrc` 的 direnv 记录，退出丢弃；[启动代码][v1-bootstrap] | **已定：** Git 在盒内独立仓库运行，manifest 在盒内加载不必申请。**待原型明确：** 盒内 Git 身份、配置初始化和 direnv 的本地使用方式；不再把项目 manifest 交主机求值 |
| 主机管理权限 | 通用挂载拒绝主机服务、秘密和私人运行目录；[`%denied`][v1-denied] | **已定（12/18）** 由[特权盒子](privileged-box-design.md)登录主机。不给盒子挂整个主机 `/run/user`、服务管理 socket 或秘密目录。管理员操作另走[审批](box-design.md#审批通道和-sudo) |

这里区分“数据可以不可以进入盒子”和“进入后由哪些同用户进程可读”。去掉一个环境
变量，不等于子进程不能从配置或认证文件取得同一个秘密；也不能把同盒内不设防描述成
coding agent 与它运行的任意脚本已经相互隔离。额度 key 的方案继续在[项目要求](README.md#目标)
下讨论，不借这次盘点新增凭据服务或权限。

## 已定的处理方式

### HOME 的持久化

- 每盒独立的持久 HOME，同盒 session 共用；配置、信任、插件和状态跨重建保留，盒子
  专属数据随回收站恢复。它与长期盒子和同盒不设防一致，也减少逐工具维护持久文件清单。
- HOME 沿用宿主路径，内容由盒内数据和获准挂载组成；不直接共享宿主 HOME 或所有认证
  文件。首次配置、agent 策略和凭据的接入清单见[家目录初始化](home-init-design.md)，正式磁盘
  路径与真实凭据仍在接入时明确。

### agent 策略的提供方式

- 所有盒子共用同一套已批准的偏好、全局 skills 及它们实际需要的文件；解析现有链接，
  保留工具使用的路径，由宿主更新，核对文件清单和链接完整性。不按盒筛选这些内容，
  也不因 skill 可见而授予它所需的资源访问权限。
- 保留来源校验与更新流程；盒内不因 skill 链接而获得无关策略和 Git 历史。涉及
  [skills 领域](../../skills.md)的来源批准、格式检查与共用全局策略分发，按领域入口的标准和
  影响范围接入；盒子运行与授权执行由 [boxes](../../boxes.md)承接，两者均为 operate。

### SSH 凭据

- 先验证按盒提供专用 ssh-agent：私钥留宿主，盒内通过专用 socket 请求签名来登录目标，
  并取得服务器公钥记录（`known_hosts`）与 SSH 客户端配置。`known_hosts` 用于核对所连
  服务器的身份，正式目标的公钥或指纹先由人核对。以 v1 实现作对照，细化 key 解锁、
  刷新和 socket 重建。
- 原生 ssh-agent 还允许管理 key，不能称为只签名代理；不用人的通用 ssh-agent 自动
  替代。接入时明确每盒可用的 key、获准 SSH 目标和具体限制，目标机 sudo 与 SSH 登录
  授权分别检查。

[增量更新原型与实测](ssh-agent-incremental-measure-20261203.md)按人的确认区分宿主
提供的 key 与 agent 自加的其他 key。增量更新只增删宿主提供的 key，保留盒内自行添加的 key。
例如，宿主原来提供 A、B，现在允许 B、C，盒内另加了 D；更新撤掉 A、加入 C，保留 B 和 D。
采用以下处理：

- 宿主在盒外保存自己已提供的公钥及约束，用于判断本轮应保留、添加和撤销哪些 key，
  只增删自己提供的部分。用已保存公钥撤销，不依赖原 key 文件仍存在；保留其他 key，
  不在日常刷新中使用 `ssh-add -D`。同一公钥若已由盒内
  程序加载，报告归属冲突，不自动接管。
- 先撤销不再获准的身份；约束变化时先删除旧身份，再尝试加载新约束。新增或替换失败
  要报告未完成，不恢复已撤销的身份，其他仍获准的 key 和 agent 自加 key 保留。
- 无法确认撤销成功、无法查询身份、加载结果与声明公钥不符或宿主管理记录丢失时，
  停止并等待该专用 agent 退出。
  此时自加 key 也会丢失，需要原持有者重加；不承诺从 ssh-agent 导出私钥恢复。
- 宿主用锁保证同一专用 agent 一次只有一个更新程序执行，加载前保存未完成记录；
  失败后重试时据此先清理这些不确定身份，再按当前批准清单更新。这些记录帮助宿主
  程序管理自己提供的 key。ssh-agent 原生接口仍允许盒内客户端增删 key，宿主的锁只
  约束宿主更新程序；更新时须核对身份列表，但列表不能读回完整约束以证明它们没有变化。
- 正常增量更新保留进程和 socket。进程重建后可重载宿主 key，自加 key 由其持有者重加；
  接入原型把只含该盒 socket 的目录只读挂入，`known_hosts` 与测试用客户端公钥也按
  专用目录只读挂入，使盒内仍能连接重建后的 socket，也能读取写完后通过改名替换的完整文件。
  只读挂载不限制 socket 的 key 管理协议。
  [主机实测](home-ssh-box-host-measure-20261203.md)已在 rootless Podman 中验证这些挂载
  行为与清理；实际加密 key 解锁仍待接入。
- 到期或移除 key 针对新签名；不能据此声称已关闭 SSH 会话或撤销目标机已取得的权限。

[先前的行为实测](ssh-agent-measure-20261203.md)保留作底层行为证据，其中推导的全量
重载与所有加载失败均停止的处理，已由上述增量方案替代。两次底层实验均未验证盒子
隔离或目标机登录；后续挂载原型的验证范围与限制见下文。

### 公开贡献 PAT

只向明确需要上游贡献且获准的盒子提供；其他盒子仍只拿各自获准的 App token。沿用
已接受的 PAT 范围和禁用取用后已交出的 PAT 仍可使用的风险，具体启用清单由人决定。

### 浏览器登录

- 各盒在本盒 HOME 的 `~/.local/state/agent-browser/` 独立维护自己的 `identity/`、`published/`
  与 `tasks/`，不挂载宿主浏览器登录快照；宿主的 `~/.local/state/agent-browser`（以及启盒进程
  环境中可见的绝对路径 `BROWSER_PROFILE_ROOT` / `BROWSER_PROFILE_PUBLISHED`，连同状态目录树内
  全部符号链接解析目标）禁止通过 `shared_paths` 共享进盒子，存在 `shared_paths` 时遇到相对路径
  环境变量或不可检查/无法解析的符号链接环会直接拒绝启动（已访问目录去重）。
- 与同盒不设防一致，盒内同用户进程可读写本盒的 `identity/` 与 `published/`（与盒内 `lark-cli`、
  各 agent 登录处于同一信任边界）；日常任务仍通过 `browser-profile create` 从本盒快照复制独立副本，
  任务改动不写回 `identity/` 或 `published/`。
- 需要在本盒保存或刷新持久登录时，通过盒内 `browser-profile login` 与仅经
  `pylon box-publish publish PORT --scope localhost` 发布到宿主回环的 dashboard 由人完成登录，人确认后再执行
  `browser-profile publish`。实机验收项记在 [TODO](TODO.md#盒内浏览器)。

## 接入原型要验证的行为

以下是由边界清单推导的验证建议，随人确认的近期范围选用；没有新增已批准的验收标准。

- 新建、重建、回收站恢复后，HOME 的路径、用户和权限正确，Codex 信任和完整数据库
  目录仍在；同盒第二个 session 可正常使用，宿主原配置没有被改写。
- 盒内全局偏好和 skills 的链接能解析、更新能到达；其余宿主 HOME、其他盒子专属数据、
  不在授权中的源检出与附件不可见。每个盒子使用独立的持久 session 笔记目录，另验跨重建
  保留，并分别核对普通盒子不能读取、不能改写其他盒子的笔记。
- GitHub helper/gh 真正续签，SSH 只提供获准身份与目标，换机器或端口后的信任更新有
  明确流程；不把启动成功当成撤销与隔离已经通过。
- Guix 包安装、profile/GC root、嵌套 Podman 和 GPU 按已有设计实测；缓存用两个不同
  worktree 的真实构建测复用、并发和失败恢复，不凭目录相同推断有效。
- 从桌面与手机经 connected hosts 上传图片和文件、查看实际结果；服务访问继续满足
  既有局域网验收。浏览器另验任务副本不写回本盒已发布快照与 `identity/`，且不访问宿主浏览器目录。

这些检查补充[第 3 步已有验收](box-design.md#实测和第-3-步的验收)，不替代近期范围的
确认，也不授权修改主机配置、部署或重启服务。

### 最小原型的初始化清单

这份清单只定义临时测试输入，正式的配置、认证文件启用名单仍需随真实任务确定。
实现位于 [`exp/home-ssh-box_20261203/`](../../../exp/home-ssh-box_20261203/)，
结论和证据在 [TODO](TODO.md)。`podman` 后端沿用既定方向；显式选择的 `bwrap` 后端
只验证挂载与凭据，不是新的盒子运行方案。

| 输入 | 初始化与挂载 |
|---|---|
| HOME | 每盒新建空目录，以当前普通用户运行，挂到该用户原有 HOME 的绝对路径；重建 rootfs 时沿用它。不复制宿主 HOME |
| 配置与数据库 | 由测试 worker 在盒内生成合成信任配置与 SQLite 数据，作为重建保留的样本；没有导入真实 Codex 配置或认证 |
| 软件与 rootfs | 只读挂 `/gnu/store`，使用当前 Python、OpenSSH 等 store 程序；rootfs 只提供测试用户、shell 与挂载点；`/tmp` 每次新建 |
| SSH socket | 盒外起每盒专用 ssh-agent，只读挂仅含该盒 socket 的目录到 `/run/box-agent`；管理清单与宿主 key 不在此目录 |
| 主机信任 | 挂测试专用目录到 `/run/box-trust`，包含生成的测试主机公钥和客户端公钥；不开自动信任，不挂宿主 `~/.ssh` |
| 客户端自加 key | 盒内生成于自己的 HOME，供验证增量更新保留和 ssh-agent 重建后重加；与宿主管理记录分开 |
| SSH 目标 | 当前用户临时启动、只监听 `127.0.0.1` 的 sshd，只接受生成的测试 key，强制返回固定内容；测试与宿主共用网络环境，通过本机地址连接，不接实际管理目标或 sudo |

脚本退出时停止自己的进程、移除临时 HOME 与生成的 key，保留输出目录中的命令日志与
报告。Podman 使用单独的临时 storage/runroot；不使用或清理人的现有容器。
OpenSSH 工具从 `ssh-keygen` 所属的同一包取得，不调用登录 PATH 中的个人 SSH 包装脚本；
也可用 `--openssh PACKAGE` 指定完整包。Podman 在自己的 user namespace 中用绝对路径的
`rm` 清理整个临时目录，覆盖 rootfs 与 storage。等 Podman 退出后，再由外层清理它在
关闭存储时重新生成的普通用户控制文件；未清理的目录和文件清单保存在 `cleanup-residuals.jsonl`。
实验检查和清理分别记录，全部成功才报告通过。失败日志和遗留目录路径保存在输出目录中。
这个原型不加载 agent-policy、不分发 skills，也不实现 Guix daemon 接入、嵌套 Podman、
网络规则和 Paseo。完整盒子的这些责任仍按既定设计接入。

### 在主机终端重跑原型

需要人协助的是主机上的 Podman 实测。agent 已跑过的 `bwrap` 局部实验不用人重复，旧
实测记录里的“当前同类 namespace 环境”不是另一个待办，也不要求人进入 agent 的容器。

从本分支的仓库根目录，在普通 Guix 主机终端执行，无需 sudo：

```sh
guix shell podman openssh python coreutils -- \
  python3 exp/home-ssh-box_20261203/run.py \
    --backend podman --output out/home-ssh-box-podman-retry
```

输出目录须不存在。退出后看终端 JSON 的 `status`；完整报告在该目录的 `report.json`，
其中 `checks_status` 是实验结果，`cleanup.status` 是清理结果。出现失败时由 agent 读取
同一工作区的日志排查，不要求人逐个复制日志。

如果此前失败遗留了 `/tmp/pylon-box-*`，可在上面命令末尾加
`--cleanup-previous /tmp/pylon-box-实际目录名`，先清掉指定的旧实验再运行新的实验。
可重复该选项指定多个旧目录。只接受当前用户所有、位于临时目录下且包含原型 rootfs，
或仅剩 `storage`/`runroot` 的私有目录；不扫描或清理其他临时目录。
前提仍是主机上已有可用 rootless Podman；脚本不改主机规则。

### Codex 新 session 的测试初始化

[`exp/codex-home_20261203/`](../../../exp/codex-home_20261203/)沿用上述 rootfs、HOME
挂载和清理，验证真实 Codex 客户端的配置、信任、数据库和会话跨重建保留，以及索引在
新 session、手动压缩和恢复旧 session 时重新生成；证据与下一步在 [TODO](TODO.md)。

- 临时 HOME 只生成本地 `fixture` provider 配置，复制 pylon 的项目配置、wiki 页面和
  获准 workshop 索引脚本。原项目配置不改，不导入宿主 Codex 配置或 auth。
- 用 app-server 的配置接口在测试副本中分别保存项目和精确 hook hash 的信任；不使用
  bypass。先检查未信任项目、只信任项目时都没有索引，再检查两层信任后的实际模型请求。
- 启动新 session、手动压缩和恢复旧 session 时，修改测试页的随机标记，通过请求的
  developer 上下文确认索引重新生成；同时检查真实 Codex SQLite 数据与另盒隔离。
- 原生 Codex 程序由 `--codex` 显式指定，不能传人的包装脚本。本地测试模型服务只返回
  固定文本；这个初始化不包含远端认证、模型推理或生产入口的自动信任方案。

主机复跑命令和输入版本见[主机实测记录](codex-home-host-measure-20261203.md#输入与执行)。
正式接入仍需明确首次配置、登录与人信任项目和 hook 的流程；保存项目路径的信任不能
替代精确 hook 内容的信任，hook 改动后须重新审阅。
下一轮使用[家目录初始化入口](home-init-design.md#临时入口)提供明确选定的 agent 策略与初始
配置；该入口不写项目或 hook 信任，真实登录与人的首次信任仍按该设计另验。

## 参考

以下均为公开源码和文档的固定提交，不包含机器实际凭据或本地策略内容。

[v1-launch]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L1153-L1275
[v1-git]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L171-L220
[v1-common]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guix/uraj/home/llm.scm#L104-L152
[v1-codex]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L995-L1046
[v1-guix]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L712-L759
[v1-browser-code]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L376-L422
[v1-podman]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L316-L374
[v1-bootstrap]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L1276-L1354
[v1-denied]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L224-L238
[v1-spec-guide]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/agent-specs-guide.md
[v1-container]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/container-guide.md
[v1-project]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/project-config-guide.md#credentials
[v1-ssh]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/ssh-agent-guide.md
[v1-browser]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/browser-guide.md
