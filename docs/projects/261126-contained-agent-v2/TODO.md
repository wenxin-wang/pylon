# contained-agent-v2 进度

状态：进行中。正式宿主上的 `system-dev` 已通过初版验收，覆盖桌面和手机 Paseo、局域网网页预览、
首次 Bot review 及新 Workspace 补授权和协作。回收站删除与恢复已通过宿主实测，待核对桌面和手机的连接记录。

预期结果：[近期结果](README.md#近期结果)；完整设计与已定决策见 [box-design](box-design.md) 和 [README](README.md#决定)。

## 已有正式实现（`src/python/pylon/`）

以下模块已合入 `main` 并有单元测试，直接供 `box-manager` 复用：

- `policy/source_approval.py`（#82）：检查 `agent-policy` 的 GitHub activity，确认 `main` 变更均由人批准。
- `policy/box_policy.py`（#88）解析并校验 `boxes/<name>.toml` 与可选的共用 `boxes/_default.toml`，
  把默认策略合并进每个盒子的策略并检查冲突。当前支持 `version = 1`、`github.repositories`、
  `github.permissions`、`shared_paths`、`network.allow_egress`、`ssh.host` 与 `agent_connect.weixin`。
- `policy/skills.py`（#82、#88、#94）：`pylon skills update` 串联来源批准、盒子策略校验与全局偏好/skills 同步。
- `pylon skills update` 会刷新共享快照并逐盒同步链接，支持[按盒重试](../../boxes.md#用法与接入)。
  单元测试覆盖运行中和已停止的盒子、冲突与恢复。真实盒子中新开会话读取新版仍待宿主验证。
- `update.py`：`pylon auto-update once/run` 按 5 分钟固定周期更新独立受管检出
  `~/.local/share/pylon/main`（不读写 `~/src/pylon`）并运行上述策略更新，带轮次/常驻/
  宿主安装锁、Git 超时、脱敏日志、完整工作树核对与不覆盖本地文件的保留现场处理；不
  重建、切换 profile 或重启服务。自动更新用[只读 App token](../../skills.md#更新策略用的-github-身份)
  读取策略，宿主完整验收见第 7 项。
- `credentials/{app,broker,client}.py`（#89）：`pylon github-credentials serve/acquire`，宿主用 OpenSSL 签 JWT 换 App token，经每盒 Unix socket 提供；盒内领取后直接用原生 `gh` 和 Git。
- `box/codex_auth.py`、`box/agent_auth.py`、`box/secret_service.py`（#90、#102、#103）：建盒时默认从宿主按需复制 Codex / Claude Code / OpenCode / Google Antigravity CLI 认证（`copy-host`，Antigravity 支持宿主私有文件与已解锁 Secret Service 导出到盒内文件存储），支持显式 `login`、`pylon box sync-auth` 同步及自动刷新盒内 Paseo provider/模型快照。
- `box/{config,snapshot,rootfs,paseo,network,publish,lifecycle}.py` + `env/guix/manifests/box-{host,guest}.scm`（#96、#97、#102、#103、#104、#105）：`pylon box` 单盒生命周期、每盒独立 Podman `--root`/`--runroot`、持久 HOME 与 Podman 存储、`agent-policy` 快照、GitHub 凭据自动启停、盒内 Paseo daemon（路线 C）+ `refresh-paseo`、多 Agent（Claude Code 2.1.287 + Codex 0.177.3 + OpenCode 2.5.1 + Google Antigravity CLI 1.5.30）、`[paseo]` connected hosts 幂等登记、嵌套 Podman、GPU render nodes、盒内 netns `nftables` 出网隔离（`apply-network` 与 `[network].allow_egress` 热更新），以及每盒按需服务发布（`pylon box-publish` / `pylon box publish|unpublish|ports`，支持 `lan`/`localhost` 与盒内 `127.0.0.1` 服务）。
- `box/paseo_host.py`、`box/gc_roots.py` 与 `box/{config,lifecycle,paseo}.py` 提供
  [无桌面登录时启动](../../boxes.md#无桌面登录时启动)的两个入口。`pylon paseo-host check/run`
  准备并隔离宿主 daemon，`pylon box autostart` 等待就绪、按清单逐盒启动或重新登记。
  共用 `/run/pylon/<uid>`，隔离 Podman 运行目录与 Paseo socket，识别重启后的失效 PID 和
  旧 runroot，登记运行时 GC root 并显示 generation。单元测试覆盖恢复与失败回滚，
  System Shepherd 开机、桌面注销和真实 GC 保留仍待宿主验收。

## 约束

- `exp/261126-contained-agent-v2/` **冻结**，不再新增功能、兼容层或针对临时脚本的验收流程。
- 不为一次性操作步骤或单次检查单独开文档 PR；结论直接写进设计文档或代码 PR 说明。

## 已完成：box 初版最小闭环

1. **已完成：** 最小 `box-manager` 初版（#96、#97）与盒内 Paseo daemon（路线 C）+ 嵌套 Podman + GPU render nodes（已通过隔离目录与正式宿主端到端实测）。
2. **已完成：多 Agent 支持（Claude Code + OpenCode + Google Antigravity CLI）与真实桌面/手机 Paseo 验证**（#102、#103、#106）
   - 将 Claude Code（2.1.287）、OpenCode（1.17.14）与 Google Antigravity CLI（1.5.30）补进 `src/guix/pylon/packages/llm.scm` 与 `box-guest.scm`，升级 Paseo 至 `0.21.3`，新增 `agent_auth.py`、`secret_service.py`、`sync-auth` 与 `refresh-paseo`。
   - 宿主以独立 `paseo-host-v2`（Shepherd 托管）接入 `system-dev`，已在桌面与手机 Paseo 实机验证连接状态、workspace、多 Agent（含 Antigravity 模型刷新）与完成通知。
3. **已完成：局域网网页预览转发与基本网络隔离**（#104、#105）
   - **基本网络隔离（#104）：** 盒子启动时自动在盒内 netns 写入 `nftables` 规则（`box-host.scm` 补入 `nftables` 与 `util-linux`），禁止主动访问宿主映射、私网、IPv4-mapped IPv6 与同链路全局 IPv6 前缀（TCP 返回 `tcp reset`），放行公网、pasta DNS、已建立连接回包和获准端点，支持 `pylon box apply-network` 热更新；已在隔离盒子与正式 `system-dev` 实测通过。
   - **按需服务发布（#105）：** 采用宿主侧 `asyncio` 转发服务 + `nsenter` netns `SCM_RIGHTS` dialer（`pylon.box.publish`），提供盒内 `pylon box-publish` 与宿主 `pylon box publish/unpublish/ports`，并改为每盒独立 Podman `--root`/`--runroot`；已在双盒隔离实测与正式 `system-dev` 手机局域网浏览器实机复核通过（仅监听 `127.0.0.1` 的页面经局域网地址实时往返正常，停盒与取消发布后监听清理）。
4. **已完成：真实使用与 Bot review 验收**（#107）
   - **首次真实 Bot review：** 在 `system-dev` 盒内以真实 GitHub App 身份（`wwx-boxer[bot]`）领取 `development` 凭据并复用原生 `gh`，对公开 [PR #93](https://github.com/wenxin-wang/pylon/pull/93#pullrequestreview-6343820084) 完成正式 review（与人的审阅区分）。
   - **缺权限申请与新 Workspace 闭环：** 在 `system-dev` 盒内确认未授权私有仓库被拒后，以 `permission-issue` 凭据（仅 `issues: write`，经 `gh api` REST 接口）向 `agent-policy` 提权限申请 issue；人在盒外合并策略 PR 并为仓库安装 App、宿主 `pylon skills update` 校验生效后，在盒内无须重启即完成 `sketchpad` 的原生 `git clone` / `push` / Bot 身份 Draft PR，并在新 Workspace 启动全新 Paseo session 验证免配置沿用本盒授权与独立续领。
   - **验收顺带补齐：** 更新 [GitHub 凭据入口](../../boxes/github-credentials-guide.md)（`permission-issue` 改用 `gh api`，补充 `gh auth setup-git` 的 store 路径说明），并在 `box-guest.scm` 补入 `grep`、`less`、`which`。

## 下一步：补齐 boxes 维护标准与日常能力

1. 验收[删除和恢复](../../boxes.md#删除和恢复)。
   - **已实现与单测：** 宿主端已实现 `pylon box delete`、`trash`、`restore`。Python 全套 204 项测试通过（覆盖真实 Git 仓库与 worktree、模拟 Podman 卷、同名冲突、删除失败回滚和策略链接更新），并在断网命名空间内用两个 Paseo 0.21.3 daemon 验证了 agent 列表查询、host 登记、注销、重复注销和重新登记。
   - **宿主实测（临时测试盒，Podman 6.2.1 / Paseo 0.21.3）：**
     - **删前检查：** 验证了 `clean`（无风险）、`findings`（检出未保存工作）和 `incomplete`（停机或无法核实）三种结果；其中非空卷包含了只有盒内嵌套 UID 可读的目录，通过 `podman unshare` 正常识别，未漏报。
     - **删除与容错：** 删除后会自动释放本盒之前通过 `publish` 暴露的端口监听，且不改动宿主机共享目录（如当时共享的笔记、策略快照原件）；若向宿主 Paseo 注销 host 失败，盒子数据留在原地不进回收站，修复配置后重跑 `delete` 即可完成。
     - **恢复与安全状态：** 按回收站 ID 恢复并立即启动（`--start`）、按盒名恢复并保持停机均通过。恢复后 Git 仓库、关联 worktree、stash、嵌套卷内容与文件属主、`server-id` 及一条人为构造的空闲会话记录均原样保留；宿主 Paseo 登记数按“1 → 0 → 1”正常变化。启动时会切到最新的 `agent-policy` 策略链接，之前撤销的网络放行规则和旧的 `publish` 端口转发都不会自动复活。
   - **尚未实测 / 延后项：** 桌面和手机 app 手动清理旧连接及恢复后是否出现重复 host 仍待实机核对；运行中 agent 检查仅靠模拟数据覆盖，尚未实测真实凭据撤权；30 天到期自动清理仍按计划延后。
   - **实测顺带发现的既有问题（已修复）：** 宿主以 `umask 077` 启动新盒时，rootfs 里生成的目录和 `/etc/passwd`、`/etc/group`、`/etc/subuid`、`/etc/subgid` 等文件受 umask 影响变成 `0700`/`0600`，其中 root 所有的文件对盒内普通用户不可读，导致嵌套 Podman 读不到映射、退回单 UID。已改为在 `build_rootfs` 中显式设置目录 `0755` 和普通文件 `0644`（先于 `chown`），并在 `umask 077` 下补齐回归测试。
2. **已完成**（#138）[每盒单独保存 session 笔记](privileged-box-design.md#防止普通盒子给特权会话写指令)。
   - 在两个断网的临时 Podman 6.2.1 盒子里用同一个会话 ID 验证。旧版能读写对方的测试笔记。
     换用新版后，两盒都不能读取或改写对方的笔记，宿主旧笔记原样保留。
   - 重建和从回收站恢复后，给 `session-notes` 钩子传入模拟的压缩和恢复事件，只读到本盒待办。
     正式盒子仍需[切换挂载](../../boxes.md#用法与接入)，第 5 项接入前再用 Claude Code 实测压缩。
3. **已完成核心路径与隔离持久化实测，真机联网 Claude 端点与宿主机盒子重启/重建待复验**（#116 先将 `claude-code` 升至 `2.1.348`，#173 升级至 `claude-code 2.1.358`、`codex 0.180.0`、`opencode 2.6.7`、`antigravity-cli 1.6.4` 与 `paseo 0.23.0`；2027-01-01 完成盒内 Unix socket 实测）。
   - **`dev` 盒在线实测（三家通过，`/run/box/paseo.sock`）：** Antigravity `1.6.4`（ACP，`gemini-helium`）、OpenCode `2.6.7`（原生 bridge，`github-copilot/gemini-helium`）与 Codex `0.180.0`（`auto` 沙箱，`gpt-6.2-sol`）均完成 Paseo MCP `list_hosts`、子 agent 委派（`create_agent`）、自动完成回调与子 agent 归档。
   - **Codex `auto` 沙箱边界：** 原生 Paseo MCP 经父进程 `app-server` 连接内部回环端点可用（每个 MCP 工具首次调用触发审批），但 shell 侧 `paseo --host unix:///run/box/paseo.sock` CLI 兜底会被内层 `workspace-write` 沙箱以 `connect EPERM /run/box/paseo.sock` 拦截；在沙箱外或 `full-access` 模式下显式传 `--host unix:///run/box/paseo.sock` 可正常连接。
   - **Claude Code `2.1.358` 隔离实测通过：** 因当前盒内 Claude 端点指向受出网隔离拦截的私网地址，改在隔离 `/tmp` Unix socket Paseo `0.23.0` 实例中用本地回环模拟 Messages API 驱动真实 `claude 2.1.358` 二进制；确认 Paseo 注入 47 个延迟 MCP 工具，经 `ToolSearch` 加载并跑通 `list_hosts`、子 agent 委派、完成回调与归档。
   - **定时任务与 heartbeat 持久化（隔离实测）：** 在隔离 Unix socket Paseo `0.23.0` 实例（配本地回环模型服务端）创建每分钟执行的 schedule 与 heartbeat：
     - 首次运行：schedule 与 heartbeat 各触发 1 次；
     - 清理 `paseo.pid` 重启后：`server-id` 与 `active` 状态保留，各触发第 2 次；
     - 清空旧运行目录、仅保留持久 `$HOME` 模拟重建后：`server-id` 与 `active` 状态保留，各触发第 3 次；
     - 显式删除两者后：从 `paseo schedule ls --all` 消失，跨分钟边界等待 70 秒零新触发。
   - **未覆盖项：** 未在 `dev` 盒验证联网 Anthropic API（需可达的远端端点），也未在宿主机对真实 Podman 盒执行停机重启与 `pylon box rebuild` 复验 schedule 与 heartbeat。
4. 和人确认[后续范围](README.md#待定)，包括 sudo 审批和宿主部署接口。
   [定时反思](../../boxes.md#定时反思)已有宿主配置入口，实机验收见 [reflection 第 4 步](../261122-reflection/TODO.md)。
5. 实现[特权盒子](privileged-box-design.md)。
   - **已完成逐盒网络放行（#140）。** 用临时 Git 策略仓库和两个 Podman 盒子实测。两盒都能访问默认放行的测试端口，
     只有指定盒子能访问专属端口。移除逐盒规则并热更新后，已有 TCP 连接收到重置，新连接被拒，共用端口仍可访问。
     再移除默认放行并逐盒热更新，两盒都被拒。改给另一盒授权后重建，只有它能访问专属端口。
     单独放行 UDP 时，同端口的 TCP 连接仍被拒绝。
   - **已实现[通过 Unix socket 登录宿主](../../boxes/host-ssh-guide.md)（#141）。** 用独立的 Shepherd 1.0.9、
     OpenSSH 和两个临时 Podman 盒子验证。联网和断网时均只有特权盒子拿到两个 socket。
     单独停止测试服务会断开已有连接，重启后原盒子可再次登录。
   - 重建后两对密钥都变更，删除后恢复可再登录。强制停止容器后临时 agent 仍在，下次启盒时旧 agent
     已退出并切换新身份。移除策略授权再重建，盒内没有登录和签名 socket。
   - 在两个临时 Podman 盒子中复验停盒清理。停盒断开两条已登录的 SSH 连接，停止专用 agent
     并清理临时密钥，Shepherd 仍监听，新登录被拒绝。删除盒子也会停止专用 agent。
     单测覆盖认证中断连、旧普通盒子恢复、跳过全局反思、运行目录错配和会话或 agent 记录损坏时报错。
   - 用仓库锁定的 Guix 提交展开服务定义，在隔离容器中由 Shepherd 运行。专用 socket 权限为 `0600`，
     另一 UID 无法连接，重启服务后复验通过。主组配错时服务拒绝监听。SSH 登录后组集合与测试账号一致，
     能读 `root:log-readers 0640` 的样例日志，仅有主组时读取被拒。
   - 隔离实测中，删除或损坏 agent 的 PID 记录后，`status` 显示 `unknown`。模拟 Podman 查询失败时，
     停盒报错，但已登录的 SSH 连接断开，agent 退出，临时密钥已清理，新登录被拒绝。
   - 下一步经人批准后接入正式宿主，验收实际登录、旧任务、跨盒转交和恢复，
     按[初版验收提议](privileged-box-design.md#初版怎样验收提议)核对结果。后续另做 [sudo 审批试点](privileged-box-design.md#试点还要决定什么)。
   - [Arbiter 通用审批](arbiter-handoff.md)已用本地样例核对请求展示、批准与拒绝的签名和回传，
     [Arbiter #6](https://github.com/wenxin-wang/arbiter/pull/6) 已合入 `main` 并发布审批页。
     待签发扩展 0.3.1 后，在安卓 Firefox 上用公共 ntfy.sh 验证两种签名；Arbiter 后续专供 `sudo` 接入。
   - **已实现跨盒转交审批服务与宿主 Paseo 插件（`pylon approvals` + `pylon-approvals` 插件）**：
     提供每盒独立请求 socket、宿主 SQLite 队列与防重放、`paseo-host-v2` 最小回执挂载、
     目标盒 `workspace.create.request` 可见主 agent 创建、双向跨盒连接后端与 CLI（来源会话核实、
     默认 30 分钟/特权盒 5 分钟租约、`privileged` 回传放行、排队投递与超时续期审批）、
     Paseo 插件双向租约选择、`link_renew` 续期审批卡片与活跃/到期连接管理界面，以及 System Shepherd
     服务定义（见[跨盒转交审批指南](../../boxes/approvals-guide.md)）；待在宿主部署验收真机桌面/手机
     `paseo-host-v2` 插件审批与 `paseo access` 收紧。
   - **已补齐特权盒子的接单指引并收紧普通开发边界。** `skills/pylon-box/references/privileged.md`
     已移除跨盒通信就位前的普通开发临时放行条款，改为严格拒绝在 `privileged` 内进行普通开发，并新增
     跨盒转交接单核对流程（核验宿主生成的 `Verified Cross-Box Handoff Record`、区分批准转交与批准
     修改宿主配置、缺明确范围先询问、变更前先只读核对并呈报方案等人直接批准、经双向连接回传时脱敏并
     在收尾后关闭连接）；`src/python/pylon/approvals/protocol.py` 在特权盒转交头中显式要求加载
     `pylon-box` skill 与 `references/privileged.md`。真机接收转交的端到端验收随宿主部署一并进行。
6. 逐项盘点宿主服务的日志，集中存放后[验证 system-dev 只能读取日志](shared-mounts-design.md#怎样验证提议)。
   另和人确认[共享路径扩展范围](shared-mounts-design.md#还要支持哪些路径)，实测网络硬盘卸载后再访问和删盒的行为。
7. 验收无人登录时的宿主自动更新。
   - 12/18 宿主隔离实测已排除个人登录和桌面总线。无凭据时 Git 认证失败，现有 App
     签发的单仓库只读 token 能克隆策略来源并通过有实际变更的 `source_approval.check`。
     撤销返回 HTTP 204，已清理临时目录。
   - 用新版 `box-host` 在无桌面会话时验收 `pylon skills update` 和 `pylon auto-update`。
     确认人的新合并通过来源批准、宿主和盒子收到新版、上一轮凭据过期后仍能更新。
     检查签发失败时保留旧策略，恢复后下一轮补上。

## 盒内飞书 skills

1. [lark-cli 与配套 skill](../../guix-packages/lark-cli-guide.md) 已补齐 `lark-im`
   和 `lark-event`，沿用现有建盒流程。12/19 在开发盒子中做了临时构建和模拟测试，
   尚未把新包部署到真实盒子。
   - 在隔离的临时目录用锁定的 Guix 运行了 `lark-cli` 包的构建阶段。两个新 skill
     仅含 70 个 Markdown 文件，内容与上游 1.0.101 一致，本地文档链接均可打开。
   - 用模拟的 Podman 新建、重启和重建盒子。每次在断网沙箱里重新运行 Codex、
     Claude Code 和 Qoder CLI，三个客户端都发现七个 skill。Qoder CLI 单独取自
     Guix store。单测还验证了遇到同名用户文件会报错并保留原件。
   - 另用已有盒子的独立登录验证了文档、电子表格、多维表格和知识库读写。按新增说明检索并
     回读一条真实消息，正文、时间、消息 ID 和原链接一致。离线查到了机器人收件的
     身份和权限要求。
2. 待实机验收。在宿主构建新版 `box-guest`，分别在新建、重启和重建的盒子里开新会话，
   核对七个 skill 都能被发现，安装过程不启动监听、不申请授权。在已授权的聊天中
   复测检索和回读，核对缺权限时 agent 能说明所缺权限及对应身份。

## 盒内浏览器

1. 已完成代码与单元测试（#170）：`box-guest.scm` 加入 `agent-browser` 与 `browser-profile`，`browser.scm` 附带
   盒内专用 `agent-browser` skill（由 `snapshot.py` 仅链接到盒内，不与宿主 Home 的同名 skill 冲突）；
   `box_policy.py` 与 `shared_paths.py` 禁止将宿主 `~/.local/state/agent-browser`（以及启盒进程环境中
   可见的绝对路径 `BROWSER_PROFILE_ROOT` / `BROWSER_PROFILE_PUBLISHED`，连同状态目录树内全部符号链接
   解析目标；存在 `shared_paths` 时拒绝相对路径环境变量与不可检查/无法解析的符号链接环，已访问目录去重）
   通过 `shared_paths` 共享进盒子；`lifecycle.py` 将容器 `--shm-size` 设为 `256m`。各盒在盒内家目录的
   `~/.local/state/agent-browser/` 独立维护自己的 `identity/`、`published/` 与 `tasks/`，不挂载宿主快照。
2. **已完成主要实机验收（12/28）：** 在正式宿主部署新版 `box-host` 与 `box-guest` profile 并重建开发盒子（未修改 `agent-policy`），随后在第二台宿主完成同版部署。
   - **盒内环境与 skill 发现：** 重建后的开发盒子切至新 generation，`agent-browser 0.45.0` 与 `browser-profile` 均可用；`~/.agents/skills/agent-browser`、`~/.claude/skills/agent-browser` 与 `~/.qoder/skills/agent-browser` 均指向新 profile 的盒内 skill，新会话能够发现该 skill。容器 `/dev/shm` 为 `256M`，未注入 `BROWSER_PROFILE_*` 环境变量，状态目录独立建在盒内家目录 `~/.local/state/agent-browser/`。
   - **页面渲染与 dashboard 转发：** 尚无浏览器登录快照时，`browser-profile create` 返回 `logins: false`，能正常打开网页并截图；WebGL 2.0 经 `/dev/dri/renderD128` 走硬件 Vulkan 渲染且像素读取正常。启动 dashboard 并执行 `pylon box-publish publish <port> --scope localhost` 后，WebSocket 画面流推送真实帧，人从宿主 `127.0.0.1` 确认画面与交互流畅，且核对仅存在 `localhost` 转发而无 `lan` 转发；收尾后停止 dashboard、取消发布并结束任务，未留残留进程或转发。
   - **登录快照发布与任务隔离：** 由人在宿主将既有浏览器登录快照复制到开发盒家目录的 `identity/` 后，盒内执行 `browser-profile publish` 成功生成本盒的 `published/current` 快照。新建任务顺利继承该快照（不再返回 `logins: false`）；首个任务在网页写入 `localStorage` 标记并结束后，第二个新任务读回空值，确认任务内变更不回写 `identity/` 或 `published/`。
   - **第二台宿主部署：** 人随后在第二台宿主按同版 `box-host` 与 `box-guest` profile 重建目标盒子，并确认目标盒子可用。
   - **未覆盖项：** 本轮通过人手动平移既有浏览器登录快照完成验证，未单独实测盒内 `browser-profile login` 交互式登录流程，未在本轮记录宿主 `pylon skills update` 的实机无冲突输出，也未单独实测无 `/dev/dri/renderD*` 节点时的软件渲染回退路径；后续遇到对应场景时再顺手补验。
3. 后续服务发布增强（独立改动，不阻塞本轮接入）：
   - 为 `pylon box-publish` 增加独占 `localhost` 保护，避免交接无鉴权 dashboard 期间同盒并发会话对同一盒内端口额外发布 `lan` 转发；
   - 为 `pylon box-publish publish` / `list` 补充 `reused` 标记或机器可读输出，便于并发交接时可靠判断转发归属与 `guest_port`。

## 明确延后（初版日常可用后再加）

- 宿主与远端 SSH＋sudo 及手机 passkey 审批通道
- 公开上游贡献的机器账号 PAT
- 日常工作迁入 v2 盒子后，确认没有服务依赖宿主临时安装，再撤掉
  [lark-cli 独立 profile 和 skill 链接](../../guix-packages/lark-cli-guide.md)，保留宿主登录。
- 同盒多 session 共享构建缓存优化
- 盒子回收站自动过期清理
- 历史实测记录（`docs/projects/261126-contained-agent-v2/*-measure-*.md`）随项目后续阶段一并整理归档
