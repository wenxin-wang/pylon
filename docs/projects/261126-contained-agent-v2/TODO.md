# contained-agent-v2 进度

状态：进行中：转向直接实现最小可用的正式 `box-manager`（`src/`），用初版盒子跑通日常使用与首次真实 Bot review。

预期结果：[近期结果](README.md#近期结果)；完整设计与已定决策见 [box-design](box-design.md) 和 [README](README.md#决定)。

## 已有正式实现（`src/python/pylon/`）

以下模块已合入 `main` 并有单元测试，直接供 `box-manager` 复用：

- `policy/source_approval.py`（#82）：检查 `agent-policy` 的 GitHub activity，确认 `main` 变更均由人批准。
- `policy/box_policy.py`（#88）：解析并校验 `boxes/<name>.toml`（当前支持 `version = 1` 与 `github.repositories`）。
- `policy/skills.py`（#82、#88、#94）：`pylon skills update` 串联来源批准、盒子策略校验与全局偏好/skills 同步。
- `credentials/{app,broker,client}.py`（#89）：`pylon github-credentials serve/acquire`，宿主用 OpenSSL 签 JWT 换 App token，经每盒 Unix socket 提供；盒内领取后直接用原生 `gh` 和 Git。
- `box/codex_auth.py`、`box/agent_auth.py`、`box/secret_service.py`（#90、#102、#103）：建盒时默认从宿主按需复制 Codex / Claude Code / OpenCode / Google Antigravity CLI 认证（`copy-host`，Antigravity 支持宿主私有文件与已解锁 Secret Service 导出到盒内文件存储），支持显式 `login`、`pylon box sync-auth` 同步及自动刷新盒内 Paseo provider/模型快照。
- `box/{config,snapshot,rootfs,paseo,network,publish,lifecycle}.py` + `env/guix/manifests/box-{host,guest}.scm`（#96、#97、#102、#103、#104、#105）：`pylon box` 单盒生命周期、每盒独立 Podman `--root`/`--runroot`、持久 HOME 与 Podman 存储、`agent-policy` 快照、GitHub 凭据自动启停、盒内 Paseo daemon（路线 C）+ `refresh-paseo`、多 Agent（Claude Code 2.1.287 + Codex 0.177.3 + OpenCode 1.17.14 + Google Antigravity CLI 1.5.30）、`[paseo]` connected hosts 幂等登记、嵌套 Podman、GPU render nodes、盒内 netns `nftables` 出网隔离（`apply-network` 与 `[network].allow_egress` 热更新），以及每盒按需服务发布（`pylon box-publish` / `pylon box publish|unpublish|ports`，支持 `lan`/`localhost` 与盒内 `127.0.0.1` 服务）。

## 约束

- `exp/261126-contained-agent-v2/` **冻结**，不再新增功能、兼容层或针对临时脚本的验收流程。
- 不为一次性操作步骤或单次检查单独开文档 PR；结论直接写进设计文档或代码 PR 说明。

## 下一步：box 初版最小闭环

1. **已完成：** 最小 `box-manager` 初版（#96）与盒内 Paseo daemon（路线 C）+ 嵌套 Podman + GPU render nodes（已通过隔离目录与临时主机 daemon 端到端实测）。
2. **多 Agent 支持（Claude Code + OpenCode + Google Antigravity CLI）与真实桌面/手机 Paseo 验证**
   - **已完成：** 将 Claude Code（2.1.287）、OpenCode（1.17.14）与 Google Antigravity CLI（1.5.30）补进 `src/guix/pylon/packages/llm.scm` 与 `box-guest.scm`，新增 `agent_auth.py`、`secret_service.py`、`sync-auth` 与 `refresh-paseo`，并通过隔离盒子端到端验证四 agent 发现与快照刷新。
   - **待验证（需宿主接入）：** 接入正式主机 Paseo daemon（挂载 `$XDG_RUNTIME_DIR/pylon/boxes` 或起独立 v2 主机 daemon），验证桌面与手机 app 的 workspace、agent 状态与完成通知。
3. **局域网网页预览转发与基本网络隔离**
   - **已完成（基本网络隔离，#104）：** 盒子启动时自动在盒内 netns 写入 `nftables` 规则（`box-host.scm` 补入 `nftables` 与 `util-linux`），禁止主动访问宿主映射、私网、IPv4-mapped IPv6 与同链路全局 IPv6 前缀（TCP 返回 `tcp reset`），放行公网、pasta DNS、已建立连接回包及 `host.toml` `[network].allow_egress` 白名单，支持 `pylon box apply-network` 热更新；已通过隔离盒子与嵌套 Podman 端到端实测。
   - **已完成（按需服务发布，#105）：** 实测确认 `pesto` 无法触达盒内仅监听 `127.0.0.1` 的服务且端口冲突时返回码为 0，改为宿主侧 `asyncio` 转发服务 + `nsenter` netns `SCM_RIGHTS` dialer（`pylon.box.publish`）；提供盒内 `pylon box-publish` 与宿主 `pylon box publish/unpublish/ports`，同时修复多盒共用 Podman `--root` 的 `runroot` 冲突；已通过双盒隔离端到端实测（含 `127.0.0.1` 服务、重定向、WebSocket、端口冲突自动分配、不覆盖宿主监听与停盒清理）。手机实机访问随宿主更新 profile 后复核。
4. **真实使用与 Bot review 验收**
   - 在初版 `system-dev` 盒子内完成首次真实 Bot review（真实 App 身份、`gh` 复用登录、与人的审阅区分）。
   - 验证新 Workspace（如 sketchpad）的 clone / push / 提 PR，以及缺权限时向 `agent-policy` 提 issue、人在盒外批准后生效的完整流程。

## 明确延后（初版日常可用后再加）

- 宿主与远端 SSH＋sudo 及手机 passkey 审批通道
- 公开上游贡献的机器账号 PAT
- 浏览器登录快照接入
- 同盒多 session 共享构建缓存优化
- 盒子回收站自动过期清理与 `agent-policy` 每分钟定时自动同步
- 历史实测记录（`docs/projects/261126-contained-agent-v2/*-measure-*.md`）随项目后续阶段一并整理归档
