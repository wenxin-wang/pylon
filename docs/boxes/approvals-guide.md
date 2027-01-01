# 跨盒转交审批

领域：[boxes](../boxes.md)。

本指南说明怎样在宿主启用跨盒转交审批服务和宿主 Paseo 插件，让普通盒子提交转交请求、
人在桌面或手机 Paseo 里查看并批准，再由宿主在目标盒子的 Paseo 中创建可见主 agent。

宿主和远端的 `sudo` 提权仍使用 Arbiter（通行密钥在 root 侧独立验签），不经 Paseo
直接批准。插件保留外部链接入口，后续可展示 `sudo` 提醒并一键打开 Arbiter 签名页。

## 分工与隔离边界

- **宿主审批服务（`pylon approvals serve`）**：以宿主普通用户运行，把待审队列与历史
  记录保存在 `$XDG_STATE_HOME/pylon/approvals/approvals.sqlite3`（权限 `0600`）。
  每个盒子只拿到自己的专用请求目录 `/run/pylon/<uid>/approvals/boxes/<box>/`（只读挂载到
  盒内 `/run/box-approvals`），服务端按接入 socket 确定真实来源盒名，不采信请求体自报的名称。
- **宿主 Paseo 插件（`pylon-approvals`）**：运行在宿主 Paseo（过渡期主名 `paseo-host-v2`，同时提供别名 `paseo-host`）的 `bwrap` 沙箱内。
  `pylon paseo-host` 只额外只读挂载 `/run/pylon/<uid>/approvals/host/`（仅含 `decision.sock`，
  不挂载 `approvals/boxes/`），并通过环境变量 `PYLON_APPROVALS_SOCKET` 告知插件。
  插件只负责列表展示、推送通知和把批准/拒绝写回 `decision.sock`，不调用 Podman，也不直接操作目标盒。
- **目标盒执行**：人点批准后，由宿主审批服务通过 `/run/pylon/<uid>/paseo/<target>/paseo.sock`
  以幂等键 `pylon-handoff-<id>` 调用 `workspace.create.request`，在目标盒创建新的可见工作区和主 agent。
  若请求带目标项目名（省略 `--cwd` 时 CLI 自动按当前 Git 仓库或 worktree 推导，或显式传 `--project`），
  宿主先通过目标盒 `project.list.request` 匹配目标盒中唯一对应的同名活跃项目并挂入该项目的 `projectId` 与目录；
  目标盒无匹配、存在多个同名项目或项目列表查询失败时，自动回退到目标盒默认家目录（`~`）。
  发起盒不能指定目标盒的 `provider`、`model`、`modeId` 或 `bypassPermissions`。

## 宿主接入步骤

### 1. 可选：在 `~/.config/pylon/host.toml` 调整默认项

省略 `[approvals]` 时，宿主标识默认取主机名（不拼接 `[paseo].label_suffix`，避免出现如 `lappie-lappie` 的重复后缀），
请求有效期默认 1800 秒（30 分钟），单盒最多 10 条待审；目标盒主 agent 按三层顺序选择：

1. `host.toml` 中显式配置的 `[approvals.boxes.<目标盒>]` → `[approvals]`；
2. 宿主 `$XDG_CONFIG_HOME/agent-collaboration/models.toml`（默认 `~/.config/agent-collaboration/models.toml`）的 `[defaults].spawn`（主 agent 顺序，未配置该文件时沿用内置 `spawn` 默认顺序 `gemini-4-neon → claude-opus-5-5 → gpt-6.3-astra`），按序选目标盒中第一个 `status == "ready"` 且支持对应模型的候选，并带入其 `provider`、`model` 与 `thinkingOptionId`（不传递越权 `modeId`）；
3. 若上述候选在目标盒均不可用，最后兜底选用目标盒 Paseo 返回的第一个 `ready` provider 并沿用目标盒默认模型。

平时无需重复维护顺序；仅当需要固定宿主名、超时或给特定盒子（例如 `privileged`）指定专用模型时才需填写：

```toml
[approvals]
host_label = "lappie"
ttl_seconds = 1800
max_pending_per_box = 10

[approvals.boxes.privileged]
provider = "codex"
model = "gpt-6.3-astra"
```

### 2. 启动宿主审批服务

前台测试可直接运行：

```sh
pylon approvals serve
```

在 Guix 宿主上，推荐通过 `src/guix/pylon/services/boxes.scm` 接入 System Shepherd，在启动前自动准备 `/run/pylon/<uid>` 以消除开机时序竞态。统一入口 `pylon-host-services` 需同时传入 `#:uid`（限定来源盒子用 `#:approvals-boxes`），独立入口 `pylon-approvals-service` 则按位置传入 `account uid`（限定来源盒子用 `#:boxes`）：

```scheme
(pylon-host-services account #:uid 1000
                     #:approvals? #t
                     #:approvals-boxes '("dev" "privileged"))

(pylon-approvals-service account 1000 #:boxes '("dev" "privileged"))
```

若仅单独调用 `src/guix/pylon/services/approvals.scm` 的 `pylon-approvals-shepherd-service`，需由调用方先保证 `/run/pylon/<uid>` 存在。省略来源盒子列表时默认自动发现 `$XDG_STATE_HOME/pylon/boxes/` 中的所有盒子并每 5 秒同步新增或删除的盒子；限定来源盒子只限制哪些盒子获得请求 socket，目标盒仍校验为本机已存在的盒子。

### 3. 在宿主 `paseo-host-v2` 启用插件并收紧访问控制

先用 `pylon paseo-host check --json` 查看本次宿主 profile 对应的 `approvals_plugin_dir` 和
`approvals_socket`。确认 `paseo-host-v2` 的 `config.json` 已开启 `"pluginsEnabled": true`，
再把插件安装到宿主 Paseo（不要装在盒内 Paseo）：

```sh
paseo plugin install <approvals_plugin_dir> --home ~/.local/state/pylon/paseo-host
```

安装完成后，在桌面和手机 Paseo 首次打开时确认信任客户端代码，侧边栏顶部即出现 **Approvals**。
因为跨盒转交审批依赖宿主 Paseo 已配对会话而不是单次通行密钥签名，上线前**必须**在宿主
`paseo-host-v2` 上启用 `paseo access` 并仅向人自己的 owner 设备开放：虽然插件的
`approvals.list`、`approvals.get` 和 `approvals.decide` RPC 均声明了 `daemon.manage` 权限，
但宿主 `paseo-host-v2` 容器内允许打开终端，且容器内已挂载 `decision.sock` 与各盒 `paseo.sock`；
任何拿到宿主 Paseo 终端权限（例如拥有 `workspace.write` 的 collaborator 凭证）的客户端都能
以同 UID 直接连接这些 socket。因此不得在 `paseo-host-v2` 上向非 owner 签发 collaborator 或
终端凭证。

升级或回滚 `box-host` profile 后，`approvals_plugin_dir` 对应的 `/gnu/store` 路径会变化。
先运行 `pylon paseo-host check --json` 获取新的 `approvals_plugin_dir`，在重启宿主 Paseo 前
执行 `paseo plugin remove pylon-approvals --home ~/.local/state/pylon/paseo-host` 并重新
`paseo plugin install <new_approvals_plugin_dir> --home ~/.local/state/pylon/paseo-host`；回滚时切回旧 generation 的路径即可。
在 `guix gc` 回收旧 generation 前务必先切到新路径。涉及审批协议新增字段（如目标项目匹配）的升级时，
请先同步更新宿主 `pylon-approvals` 插件和 `pylon-approvals` 服务，再更新盒内 `box-guest` CLI
（旧插件不能直接批准带 `project` 的新请求，宿主服务会返回升级提示；过渡期盒内可显式传 `--cwd` 兼容旧服务）。

已知限制：Paseo 0.23.0 在 3 分钟内有任意客户端活跃时会抑制手机推送，离桌或推送未到达时
可直接在桌面或手机侧边栏打开 **Approvals** 查看。审批界面默认只按摘要加载列表，批准前须
先核对全文：既可点击摘要下方的大号「展开查看完整交接内容」按钮，也可直接点一次主按钮
「审批（先展开全文）」展开全文，阅读后主按钮切换为「确认批准并创建会话」，再次点击才真正批准。

## 盒内提交与宿主终端兜底

在盒内提交跨盒转交请求（正文中不要包含秘密；长正文建议用 `--prompt-file` 或标准输入）：

```sh
pylon approvals request --to privileged --title "核对宿主服务日志" <<'EOF'
来源进度与需要宿主登录执行的步骤说明……
EOF
```

- 省略 `--cwd` 和 `--project` 时，CLI 会自动从当前目录的 Git 仓库（含 worktree）推导项目名，
  批准后优先落入目标盒 Paseo 的同名活跃项目；目标盒无同名项目时回退到默认家目录（`~`）。
  需要显式指定项目名时传 `--project <name>`，需要固定目录或跳过项目匹配时传 `--cwd <path>`（两者互斥）。
- 加 `--wait` 可等待结果直至批准、拒绝、过期或失败；不加则立即返回请求 ID。
- `pylon approvals status <id>` 和 `pylon approvals ls` 只返回当前盒子自己提交的请求。
- 宿主 Paseo 离线或排障时，可在宿主终端先核对全文再决定：

```sh
pylon approvals list
pylon approvals show <id>
pylon approvals approve <id>
pylon approvals reject <id> --note "改在原盒处理"
```

## 故障与恢复

- **重复批准**：SQLite 事务保证每条待审请求最多进入一次 `executing`；重复点击批准或
  过期后批准都会被拒绝，不会在目标盒重复创建主 agent。
- **执行中断或回执超时**：若宿主审批服务在创建目标会话中途崩溃，或创建请求发出后超时/断连
  未收到明确结果，记录会标记为 `uncertain`（保留已返回的部分 `workspace`/`agent` ID），
  不会自动重放；请先在目标盒 Paseo 核对会话是否已创建，再决定是否重新提交。
- **停用审批**：停止 `pylon-approvals` 服务即关闭所有盒内请求入口和宿主回执入口；
  盒内已挂入的 `/run/box-approvals` 目录不包含状态数据。
