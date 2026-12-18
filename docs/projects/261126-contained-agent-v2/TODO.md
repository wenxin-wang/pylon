# contained-agent-v2 进度

状态：进行中：初版最小闭环（含真实桌面/手机 Paseo、局域网网页预览、首次真实 Bot review 与新 Workspace 补授权/协作流）已在正式宿主 `system-dev` 实机验收通过；回收站删除与恢复已通过宿主实测，待核对桌面和手机的连接记录。

预期结果：[近期结果](README.md#近期结果)；完整设计与已定决策见 [box-design](box-design.md) 和 [README](README.md#决定)。

## 已有正式实现（`src/python/pylon/`）

以下模块已合入 `main` 并有单元测试，直接供 `box-manager` 复用：

- `policy/source_approval.py`（#82）：检查 `agent-policy` 的 GitHub activity，确认 `main` 变更均由人批准。
- `policy/box_policy.py`（#88）：解析并校验 `boxes/<name>.toml` 与可选的共用 `boxes/_default.toml`（当前支持 `version = 1`、`github.repositories` 与 `shared_paths`；默认策略合并进每个盒子并检查冲突）。
- `policy/skills.py`（#82、#88、#94）：`pylon skills update` 串联来源批准、盒子策略校验与全局偏好/skills 同步。
- `pylon skills update` 会刷新共享快照并逐盒同步链接，支持[按盒重试](../../boxes.md#用法与接入)。
  单元测试覆盖运行中和已停止的盒子、冲突与恢复。真实盒子中新开会话读取新版仍待宿主验证。
- `update.py`：`pylon auto-update once/run` 按 5 分钟固定周期更新独立受管检出
  `~/.local/share/pylon/main`（不读写 `~/src/pylon`）并运行上述策略更新，带轮次/常驻/
  宿主安装锁、Git 超时、脱敏日志、完整工作树核对与不覆盖本地文件的保留现场处理；不
  重建、切换 profile 或重启服务。宿主 `pylon-auto-update` 服务定义和实机验收仍待部署侧
  接入。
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
   - **基本网络隔离（#104）：** 盒子启动时自动在盒内 netns 写入 `nftables` 规则（`box-host.scm` 补入 `nftables` 与 `util-linux`），禁止主动访问宿主映射、私网、IPv4-mapped IPv6 与同链路全局 IPv6 前缀（TCP 返回 `tcp reset`），放行公网、pasta DNS、已建立连接回包及 `host.toml` `[network].allow_egress` 白名单，支持 `pylon box apply-network` 热更新；已在隔离盒子与正式 `system-dev` 实测通过。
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
     - **删除与容错：** 删除后会自动释放本盒之前通过 `publish` 暴露的端口监听，且不改动宿主机共享目录（如共享笔记、策略快照原件）；若向宿主 Paseo 注销 host 失败，盒子数据留在原地不进回收站，修复配置后重跑 `delete` 即可完成。
     - **恢复与安全状态：** 按回收站 ID 恢复并立即启动（`--start`）、按盒名恢复并保持停机均通过。恢复后 Git 仓库、关联 worktree、stash、嵌套卷内容与文件属主、`server-id` 及一条人为构造的空闲会话记录均原样保留；宿主 Paseo 登记数按“1 → 0 → 1”正常变化。启动时会切到最新的 `agent-policy` 策略链接，之前撤销的网络放行规则和旧的 `publish` 端口转发都不会自动复活。
   - **尚未实测 / 延后项：** 桌面和手机 app 手动清理旧连接及恢复后是否出现重复 host 仍待实机核对；运行中 agent 检查仅靠模拟数据覆盖，尚未实测真实凭据撤权；30 天到期自动清理仍按计划延后。
   - **实测顺带发现的既有问题（已修复）：** 宿主以 `umask 077` 启动新盒时，rootfs 里生成的目录和 `/etc/passwd`、`/etc/group`、`/etc/subuid`、`/etc/subgid` 等文件受 umask 影响变成 `0700`/`0600`，其中 root 所有的文件对盒内普通用户不可读，导致嵌套 Podman 读不到映射、退回单 UID。已改为在 `build_rootfs` 中显式设置目录 `0755` 和普通文件 `0644`（先于 `chown`），并在 `umask 077` 下补齐回归测试。
2. 验证 session 笔记能否跨重建保留。在测试盒已挂载的 `~/.local/state/agents/` 中写入一条笔记，重建测试盒后核对内容是否一致。
3. 升级盒内 Claude Code（当前固定为 `2.1.287`，Paseo v0.21.3 注入 MCP 需要 `>= 2.1.326`），在主监听为 Unix socket 的测试盒中实测以下行为。
   - 分别用升级后的 Claude Code、Codex（`auto` 沙箱）、OpenCode 2.5.1 原生 bridge 和 Google Antigravity CLI 1.5.30 ACP 核对工具实际送达，发起委派并确认主 agent 收到 `notifyOnFinish` 回调。Codex 同时验证原生 MCP 的回环连通性和 `paseo` CLI 兜底（显式传 `--host unix:///run/box/paseo.sock`）。
   - 创建定时任务和 heartbeat，分别重启和重建测试盒，核对任务、启用状态和后续触发情况，显式删除后确认不再运行。
4. 按 [README 待定项](README.md#待定) 与人的优先级确认后续阶段范围，包括 SSH＋sudo 审批与宿主部署接口。Paseo 已默认提供 `schedules` 工具，v2 定时启动盒内 session 的[反思任务](../261122-reflection/README.md)仍待正式接入。
5. 讨论、核查并确定特权盒子（privileged box）的近期范围与接入细节，设计记录见 [特权盒子设计](privileged-box-design.md)。
   - **已定路线（12/18）：** 专用宿主操作盒子命名为特权盒子（privileged box），沿用独立普通盒子形态，与日常开发盒子彻底分开；允许直接 SSH 登录宿主普通用户，统一处理不暴露给一般盒子的宿主配置编辑（盒子配置、飞书配置等）、宿主用户态管理命令（如 `pylon box`、`pylon skills update`、跨盒 Paseo 操作）以及后续 SSH＋sudo 提权，不再为其单独做宿主文件按需挂载或放宽共享路径禁止目录规则。普通盒子无权 SSH 回宿主，宿主操作也不混入日常任务的提示词和模型配置。盒子配较好的模型，并计划以后收紧会话权限（例如禁止 auto accept）。
   - **宿主普通用户免密 `sudo` 走审批的注意事项：** 后续将宿主普通用户自己的 `sudo` 改为免输密码走审批通道时，审批后端、PAM 模块和 passkey 公钥等信任根必须由 `root` 持有且对宿主普通用户不可写；目标机必须按来源区分人的本机终端与特权盒子的 SSH 会话，且禁止按用户共享 `sudo` 凭据缓存导致授权串用；同时须如实界定同 UNIX 用户下的横向篡改边界（防范不可信代码仍依赖日常任务留在普通盒子）。
   - **待讨论与候选验收：** 明确 SSH 凭据常态策略（常驻专用凭据配合按需启停 vs 登录本身也走短期授权）、宿主目标服务清单与 `sudo` 有效期、默认模型与禁止 auto accept 的 Paseo 配置，以及普通盒子经盒外确认向特权盒子或其他盒子转交任务并创建可见主 Agent 的入口；最终验收随近期范围确认。
6. 讨论、核查 `system-dev` 的宿主日志访问和共享路径与绑定挂载扩展，设计记录见 [共享路径与绑定挂载扩展设计](shared-mounts-design.md)。
   - **`system-dev` 日志范围（待确认）：** 至少需要只读访问 `/var/log`（包括 `/var/log/pylon` 中的宿主 Paseo 日志）和 `~/.local/state/shepherd`，并需要查看 Paseo 自身的日志；具体目录、文件和权限范围待确认。核对盒内 `--group-add=keep-groups` 是否保留 `log-readers` 附加组，使 `root:log-readers 0640` 的日志可读，而仅 root 可读的日志仍不可读；日志授权通过 agent-policy 的 `boxes/system-dev.toml` 表达。
   - **Paseo 日志与单文件挂载：** `~/.local/state/pylon/paseo-host/` 中日志与 `config.json`、凭据、会话数据库混在一起，且 `~/.local/state/pylon` 是当前策略拒绝共享的宿主目录，不能整目录只读挂入。候选方案是调整宿主 Paseo 日志落点到 `/var/log/pylon` 下的专用日志目录，或为指定日志文件增加受控的单文件挂载例外；同时核对日志轮转、文件改名或重建后盒内是否仍能看到新内容。单文件挂载也用于其他不能暴露整个目录的宿主文件。
   - **共享挂载扩展：** 已确认需要单文件挂载、源与目标不同路径、符号链接路径（如 `/core-data` → `/mnt/storie/core-data`）以及 NFS automount 挂载点；对照 uraj 的 `expose`/`share` 行为逐项确定语义。因特权盒子已改走直接 SSH 登录宿主普通用户，本项不再为特权盒子规划运行中按需临时挂载。
   - **NFS 与未来盒子：** 读写访问 NFS 共享数据是其他尚未创建的盒子的需求，不先授权给现有盒子。核查 uraj 把宿主挂载设为 shared、命名空间使用 `MS_SLAVE` 而非 private 的做法，实测 pylon 当前 rootless Podman 和共享路径目录描述符固定挂载的行为：启动时是否触发 NFS 挂载、空闲卸载后盒内访问和重新挂载是否正常、`allow_git` 的递归检查是否会遍历 NFS，以及只读/读写挂载和删盒清理边界；按实测结果确定实现或限制并更新设计文档。
   - **候选验收（待讨论）：** 例如：`system-dev` 能读所需日志而读不了仅 root 可读的文件及不应进入盒子的凭据、数据库；获准的挂载形式按预期工作；NFS 空闲卸载与重新访问不损坏或丢失数据；删除盒子不修改宿主共享目录。最终验收随近期范围确认。

## 明确延后（初版日常可用后再加）

- 宿主与远端 SSH＋sudo 及手机 passkey 审批通道
- 公开上游贡献的机器账号 PAT
- 浏览器登录快照接入
- 日常工作迁入使用 `box-guest.scm` 的 v2 盒子后，撤掉宿主临时的
  [lark-cli 独立 profile 和 skill 链接](../../guix-packages/lark-cli-guide.md)。
- 同盒多 session 共享构建缓存优化
- 盒子回收站自动过期清理
- 历史实测记录（`docs/projects/261126-contained-agent-v2/*-measure-*.md`）随项目后续阶段一并整理归档
