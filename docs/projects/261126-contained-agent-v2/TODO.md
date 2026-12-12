# contained-agent-v2 进度

状态：进行中：转向直接实现最小可用的正式 `box-manager`（`src/`），用初版盒子跑通日常使用与首次真实 Bot review。

预期结果：[近期结果](README.md#近期结果)；完整设计与已定决策见 [box-design](box-design.md) 和 [README](README.md#决定)。

## 已有正式实现（`src/python/pylon/agent/`）

以下模块已合入 `main` 并有单元测试，直接供 `box-manager` 复用：

- `source_approval.py`（#82）：检查 `agent-policy` 的 GitHub activity，确认 `main` 变更均由人批准。
- `box_policy.py`（#88）：解析并校验 `boxes/<name>.toml`（当前支持 `version = 1` 与 `github.repositories`）。
- `skills.py`（#82、#88、#94）：`pylon skills update` 串联来源批准、盒子策略校验与全局偏好/skills 同步。
- `github_app.py` / `github_credentials.py` / `github_credential_client.py`（#89）：`pylon github-credentials serve/acquire`，宿主用 OpenSSL 签 JWT 换 App token，经每盒 Unix socket 提供；盒内领取后直接用原生 `gh` 和 Git。
- `codex_auth.py`（#90）：建盒时默认从宿主复制一次 Codex 文件认证（`copy-host`），支持显式 `login`。

## 约束

- `exp/261126-contained-agent-v2/` **冻结**，不再新增功能、兼容层或针对临时脚本的验收流程。
- 不为一次性操作步骤或单次检查单独开文档 PR；结论直接写进设计文档或代码 PR 说明。

## 下一步：box 初版最小闭环

1. **设计并实现最小 `box-manager`（进 `src/` 与 `bin/pylon`）**
   - 先和人确认初版命令接口与磁盘目录布局，再动手写代码。
   - 覆盖单盒生命周期：创建、启动、进入（`podman exec`）、重建（保留 HOME / 仓库 / Paseo 状态）、停止。
   - 运行时：rootless Podman + Guix rootfs + 持久 HOME + 克隆仓库（远端或本地 `--no-hardlinks --dissociate`）+ 挂入共用全局偏好/skills + 接入 `pylon github-credentials` socket + `codex_auth` 初始化。
   - 按 [box-design](box-design.md#包和用户服务的部署) 采用独立 Guix profile / 用户级服务，不依赖 uraj 整仓迁移，与 v1 并存。
2. **盒内 Paseo daemon（路线 C）与嵌套 Podman**
   - 盒内 daemon 直接监听 `/run/box/paseo.sock`，主机 daemon 通过 connected hosts 连接，验证桌面与手机 app 的 workspace、agent 状态与完成通知。
   - 盒内开启嵌套 Podman（subordinate ID、seccomp、`/dev/fuse`）与 GPU render nodes，验证基本容器运行与端口透明访问。
   - 评估盒内 OpenCode 运行、认证初始化（类似 `codex_auth` 按需复制宿主 `~/.local/share/opencode/auth.json` 或盒内登录），以及认证更新或升级后触发盒内 Paseo 刷新 OpenCode provider/模型快照，避免 v1 中 `opencode serve` 与 Paseo 快照滞后导致新登录的 provider/模型（如 Copilot 的 Gemini 4）不可见。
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
