# contained-agent-v2 进度

状态：进行中：转向直接实现最小可用的正式 `box-manager`（`src/`），用初版盒子跑通日常使用与首次真实 Bot review。

预期结果：[近期结果](README.md#近期结果)；完整设计与已定决策见 [box-design](box-design.md) 和 [README](README.md#决定)。

## 已有正式实现（`src/python/pylon/`）

以下模块已合入 `main` 并有单元测试，直接供 `box-manager` 复用：

- `policy/source_approval.py`（#82）：检查 `agent-policy` 的 GitHub activity，确认 `main` 变更均由人批准。
- `policy/box_policy.py`（#88）：解析并校验 `boxes/<name>.toml`（当前支持 `version = 1` 与 `github.repositories`）。
- `policy/skills.py`（#82、#88、#94）：`pylon skills update` 串联来源批准、盒子策略校验与全局偏好/skills 同步。
- `credentials/{app,broker,client}.py`（#89）：`pylon github-credentials serve/acquire`，宿主用 OpenSSL 签 JWT 换 App token，经每盒 Unix socket 提供；盒内领取后直接用原生 `gh` 和 Git。
- `box/codex_auth.py`（#90）：建盒时默认从宿主复制一次 Codex 文件认证（`copy-host`），支持显式 `login`。
- `box/{config,snapshot,rootfs,paseo,lifecycle}.py` + `env/guix/manifests/box-{host,guest}.scm`（#96、#97）：`pylon box` 单盒生命周期、持久 HOME 与 Podman 存储、`agent-policy` 快照、GitHub 凭据自动启停、盒内 Paseo daemon（路线 C）与 `[paseo]` connected hosts 幂等登记、嵌套 Podman（subuid/`setcap`/`/dev/fuse`/`/dev/net/tun`/`unmask=/proc/*`）与 GPU render nodes。

## 约束

- `exp/261126-contained-agent-v2/` **冻结**，不再新增功能、兼容层或针对临时脚本的验收流程。
- 不为一次性操作步骤或单次检查单独开文档 PR；结论直接写进设计文档或代码 PR 说明。

## 下一步：box 初版最小闭环

1. **已完成：** 最小 `box-manager` 初版（#96）与盒内 Paseo daemon（路线 C）+ 嵌套 Podman + GPU render nodes（已通过隔离目录与临时主机 daemon 端到端实测）。
2. **多 Agent 支持（Claude Code + OpenCode）与真实桌面/手机 Paseo 验证**
   - 将 Claude Code、OpenCode 补进 `src/guix/pylon/packages/llm.scm` 与 `box-guest.scm`，支持按需复制宿主认证（类似 `codex_auth`）或盒内独立登录。
   - 认证更新或升级后触发盒内 Paseo 刷新 OpenCode provider/模型快照，避免 v1 中 `opencode serve` 与 Paseo 快照滞后导致新登录的 provider/模型（如 Copilot 的 Gemini 4）不可见。
   - 接入正式主机 Paseo daemon（挂载 `$XDG_RUNTIME_DIR/pylon/boxes` 或起独立 v2 主机 daemon），验证桌面与手机 app 的 workspace、agent 状态与完成通知。
3. **局域网网页预览转发与基本网络隔离**
   - 盒内服务按需发布，返回宿主电脑和同一局域网手机可直接打开的地址；停盒时释放监听。
   - 盒子 netns 配置 nftables，禁止主动访问宿主回环与内网地址，公网与 Paseo relay 正常。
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
