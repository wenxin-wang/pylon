# contained-agent-v2 进度

状态：进行中：初版最小闭环（含真实桌面/手机 Paseo、局域网网页预览、首次真实 Bot review 与新 Workspace 补授权/协作流）已在正式宿主 `system-dev` 实机验收通过；回收站删除与恢复已通过宿主实测，待核对桌面和手机的连接记录。

预期结果：[近期结果](README.md#近期结果)；完整设计与已定决策见 [box-design](box-design.md) 和 [README](README.md#决定)。

## 已有正式实现（`src/python/pylon/`）

以下模块已合入 `main` 并有单元测试，直接供 `box-manager` 复用：

- `policy/source_approval.py`（#82）：检查 `agent-policy` 的 GitHub activity，确认 `main` 变更均由人批准。
- `policy/box_policy.py`（#88）：解析并校验 `boxes/<name>.toml`（当前支持 `version = 1` 与 `github.repositories`）。
- `policy/skills.py`（#82、#88、#94）：`pylon skills update` 串联来源批准、盒子策略校验与全局偏好/skills 同步。
- `credentials/{app,broker,client}.py`（#89）：`pylon github-credentials serve/acquire`，宿主用 OpenSSL 签 JWT 换 App token，经每盒 Unix socket 提供；盒内领取后直接用原生 `gh` 和 Git。
- `box/codex_auth.py`、`box/agent_auth.py`、`box/secret_service.py`（#90、#102、#103）：建盒时默认从宿主按需复制 Codex / Claude Code / OpenCode / Google Antigravity CLI 认证（`copy-host`，Antigravity 支持宿主私有文件与已解锁 Secret Service 导出到盒内文件存储），支持显式 `login`、`pylon box sync-auth` 同步及自动刷新盒内 Paseo provider/模型快照。
- `box/{config,snapshot,rootfs,paseo,network,publish,lifecycle}.py` + `env/guix/manifests/box-{host,guest}.scm`（#96、#97、#102、#103、#104、#105）：`pylon box` 单盒生命周期、每盒独立 Podman `--root`/`--runroot`、持久 HOME 与 Podman 存储、`agent-policy` 快照、GitHub 凭据自动启停、盒内 Paseo daemon（路线 C）+ `refresh-paseo`、多 Agent（Claude Code 2.1.287 + Codex 0.177.3 + OpenCode 2.5.1 + Google Antigravity CLI 1.5.30）、`[paseo]` connected hosts 幂等登记、嵌套 Podman、GPU render nodes、盒内 netns `nftables` 出网隔离（`apply-network` 与 `[network].allow_egress` 热更新），以及每盒按需服务发布（`pylon box-publish` / `pylon box publish|unpublish|ports`，支持 `lan`/`localhost` 与盒内 `127.0.0.1` 服务）。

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
   - 已实现宿主 `pylon box delete`、`trash`、`restore`。Python 全套 203 项复跑通过，含真实 Git 仓库与 worktree、模拟 Podman 卷、同名冲突、失败恢复和策略链接更新。断网命名空间内用两个 Paseo 0.21.3 daemon 验证 agent 空列表、登记、注销、重复注销和重新登记。
   - 宿主可丢弃测试盒（Podman 6.2.1、Paseo 0.21.3）实测 `clean`、`findings`、`incomplete` 三种摘要，非空卷含仅嵌套 UID 可读的目录。删除后发布监听释放，共享原件不变，注销失败保留原数据且能重试。按 ID 恢复并启动、按名恢复为停机均通过。仓库、关联 worktree、stash、卷内容与属主、`server-id` 和合成空闲会话保留，宿主登记数 1 → 0 → 1。恢复后应用新策略链接，已撤销的网络放行规则和旧发布均未恢复。
   - 待核对桌面和手机 app 手动清理连接及恢复后的重复 host。运行中 agent 用模拟数据覆盖，未实测真实凭据撤权。自动过期清理仍延后。
   - 实测发现既有启动问题：`umask 077` 时 rootfs 的 `/etc/subuid`、`/etc/subgid` 为 root 所有且权限 0600，嵌套 Podman 退回单 UID 映射。卷验收使用 `umask 022`；后续单独修复文件权限并回归。
2. 验证 session 笔记能否跨重建保留。在测试盒已挂载的 `~/.local/state/agents/` 中写入一条笔记，重建测试盒后核对内容是否一致。
3. 升级盒内 Claude Code（当前固定为 `2.1.287`，Paseo v0.21.3 注入 MCP 需要 `>= 2.1.326`），在主监听为 Unix socket 的测试盒中实测以下行为。
   - 分别用升级后的 Claude Code、Codex（`auto` 沙箱）、OpenCode 2.5.1 原生 bridge 和 Google Antigravity CLI 1.5.30 ACP 核对工具实际送达，发起委派并确认主 agent 收到 `notifyOnFinish` 回调。Codex 同时验证原生 MCP 的回环连通性和 `paseo` CLI 兜底（显式传 `--host unix:///run/box/paseo.sock`）。
   - 创建定时任务和 heartbeat，分别重启和重建测试盒，核对任务、启用状态和后续触发情况，显式删除后确认不再运行。
4. 按 [README 待定项](README.md#待定) 与人的优先级确认后续阶段范围，包括 SSH＋sudo 审批与宿主部署接口。Paseo 已默认提供 `schedules` 工具，v2 定时启动盒内 session 的[反思任务](../261122-reflection/README.md)仍待正式接入。

## 明确延后（初版日常可用后再加）

- 宿主与远端 SSH＋sudo 及手机 passkey 审批通道
- 公开上游贡献的机器账号 PAT
- 浏览器登录快照接入
- 同盒多 session 共享构建缓存优化
- 盒子回收站自动过期清理与 `agent-policy` 每分钟定时自动同步
- 历史实测记录（`docs/projects/261126-contained-agent-v2/*-measure-*.md`）随项目后续阶段一并整理归档
