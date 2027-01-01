# 跨盒转交审批

领域：[boxes](../boxes.md)。

本指南说明怎样在宿主启用跨盒转交审批服务和宿主 Paseo 插件，让普通盒子提交转交请求、
人在桌面或手机 Paseo 里查看并批准，再由宿主在目标盒子的 Paseo 中创建可见主 agent，并按需为
两端会话建立有编号、有时效的[跨盒连接](../glossary.md#contained-agent-v2)以便往返通信。

宿主和远端的 `sudo` 提权仍使用 Arbiter（通行密钥在 root 侧独立验签），不经 Paseo
直接批准。插件保留外部链接入口，后续可展示 `sudo` 提醒并一键打开 Arbiter 签名页。

## 分工与隔离边界

盒子之间不直接互通，全部经由宿主常驻审批服务中转，人通过宿主 Paseo 插件（或宿主终端 CLI）查看并控制开关：

```text
  普通盒（如 dev）                  宿主（普通用户态）                       目标盒（如 privileged）
┌──────────────────┐        ┌──────────────────────────────┐        ┌──────────────────────────┐
│ pylon approvals  │  只读  │  pylon approvals serve       │  宿主  │ 盒内 Paseo daemon        │
│ request / send   │───────▶│  - 每盒专用 request.sock     │───────▶│ /run/box/paseo.sock      │
│ ls-links / close │  挂载  │  - SQLite 状态机             │ 主动连 │ (宿主侧位于              │
└──────────────────┘        │  - 宿主专用 decision.sock    │        │  paseo/<box>/paseo.sock) │
                            └──────────────▲───────────────┘        │ 新建会话 / 排队投递      │
                                           │ 只挂 decision.sock     └──────────────────────────┘
                            ┌──────────────┴───────────────┐
                            │ 宿主 paseo-host-v2 (bwrap)   │
                            │  pylon-approvals 插件服务端  │
                            │  ↔ 桌面 / 手机 Paseo 客户端  │
                            └──────────────────────────────┘
```

- **盒内入口（`box-guest`）**：盒内会话使用 `pylon approvals request`、`send`、`ls-links`、
  `close`、`status` 与 `ls`。每个盒子启动时只拿到本盒专用目录
  `/run/pylon/<uid>/approvals/boxes/<box>/`（只读挂载到盒内 `/run/box-approvals`），
  从容器挂载面上只能连自己的 `request.sock`，碰不到其他盒子，也接触不到宿主审批入口
  `decision.sock`（双向连接建立后，目标盒同样通过自己的 `request.sock` 显式回传；已获宿主
  普通账号登录权限的 `privileged` 盒子同用户进程仍可经宿主侧触及审批服务，见
  [boxes](../boxes.md#影响范围)）。
- **宿主审批服务（`pylon approvals serve`）**：以宿主普通用户运行，把待审队列、双向连接与消息
  审计记录保存在 `$XDG_STATE_HOME/pylon/approvals/approvals.sqlite3`（权限 `0600`）。
  服务端按接入的是哪个 `request.sock` 确定真实来源盒名，不采信请求体自报的名称；同时在
  `decision.sock` 上提供查询、批准/拒绝、连接管理与 `subscribe` 实时事件流。
- **宿主 Paseo 插件（`pylon-approvals`）**：运行在 `paseo-host-v2` 的 `bwrap` 沙箱内。
  `pylon paseo-host` 只额外只读挂载 `/run/pylon/<uid>/approvals/host/`（仅含 `decision.sock`，
  不挂载 `approvals/boxes/`），并通过环境变量 `PYLON_APPROVALS_SOCKET` 告知插件。
  插件只负责列表展示、推送通知和把批准/拒绝写回 `decision.sock`，不调用 Podman，也不直接操作目标盒。
- **目标盒执行**：人点批准后，由宿主审批服务通过 `/run/pylon/<uid>/paseo/<target>/paseo.sock`
  以幂等键 `pylon-handoff-<id>` 调用 `workspace.create.request`，在目标盒创建新的可见工作区和主 agent
  （会话标题统一加「来自 `<来源盒>`：」前缀以标明转交来源）。
  若请求带目标项目名（省略 `--cwd` 时 CLI 自动按当前 Git 仓库或 worktree 推导，或显式传 `--project`），
  宿主先通过目标盒 `project.list.request` 匹配目标盒中唯一对应的同名活跃项目并挂入该项目的 `projectId` 与目录；
  目标盒无匹配、存在多个同名项目或项目列表查询失败时，自动回退到目标盒默认家目录（`~`）。
  若请求的目标目录（显式 `--cwd` 或已匹配项目对应的路径）在目标盒内不存在，且目标盒 Paseo 明确返回目录不存在错误、
  确认未创建任何工作区或 agent，宿主审批服务会自动改用目标盒默认家目录（`~`）并以区分性幂等键
  `pylon-handoff-<id>-home-fallback` 重试创建，同时在目标会话的宿主已核实头部写明原目录不存在及已回退到 `~`，
  并在审批记录的 `effective_cwd` 字段中记录最终生效目录。
  发起盒不能指定目标盒的 `provider`、`model`、`modeId` 或 `bypassPermissions`。

## 宿主接入步骤

### 1. 可选：在 `~/.config/pylon/host.toml` 调整默认项

省略 `[approvals]` 时，宿主标识默认取主机名（加 `[paseo].label_suffix` 如有），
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

在 Guix 宿主上，将 `src/guix/pylon/services/approvals.scm` 导出的
`pylon-approvals-shepherd-service` 加入 System Shepherd 服务列表。默认自动发现
`$XDG_STATE_HOME/pylon/boxes/` 中的所有盒子并每 5 秒同步新增或删除的盒子；需要限定允许发起
请求的来源盒子时，可传 `#:boxes '("dev" "privileged")`（只限制哪些盒子获得请求 socket，目标盒
仍校验为本机已存在的盒子）。

### 3. 在宿主 `paseo-host-v2` 启用插件并收紧访问控制

先用 `pylon paseo-host check --json` 查看本次宿主 profile 对应的 `approvals_plugin_dir` 和
`approvals_socket`。确认 `paseo-host-v2` 的 `config.json` 已开启 `"pluginsEnabled": true`，
再把插件安装到宿主 Paseo（不要装在盒内 Paseo）：

```sh
paseo plugin install <approvals_plugin_dir> --home ~/.local/state/pylon/paseo-host
```

安装完成后，在桌面和手机 Paseo 首次打开时确认信任客户端代码，侧边栏顶部即出现 **Approvals**
（存在待审批请求时会实时在行尾显示待审数量角标，并在图标右上角标出红点）。
因为跨盒转交审批依赖宿主 Paseo 已配对会话而不是单次通行密钥签名，上线前**必须**在宿主
`paseo-host-v2` 上启用 `paseo access` 并仅向人自己的 owner 设备开放：虽然插件的
`approvals.list`、`approvals.get`、`approvals.decide`、`approvals.links.list`、
`approvals.links.renew`、`approvals.links.close` RPC 和 `approvals.changes` 订阅均声明了
`daemon.manage` 权限，
但宿主 `paseo-host-v2` 容器内允许打开终端，且容器内已挂载 `decision.sock` 与各盒 `paseo.sock`；
任何拿到宿主 Paseo 终端权限（例如拥有 `workspace.write` 的 collaborator 凭证）的客户端都能
以同 UID 直接连接这些 socket。因此不得在 `paseo-host-v2` 上向非 owner 签发 collaborator 或
终端凭证。

升级或回滚 `box-host` profile 后，`approvals_plugin_dir` 对应的 `/gnu/store` 路径会变化。
宿主 `pylon-approvals` 服务与 `pylon-approvals` 插件随同一份 `box-host` profile 配套发布，
升级或回滚时需同步完成：先运行 `pylon paseo-host check --json` 获取新的 `approvals_plugin_dir`，
执行 `paseo plugin remove pylon-approvals --home ~/.local/state/pylon/paseo-host` 并重新
`paseo plugin install <new_approvals_plugin_dir> --home ~/.local/state/pylon/paseo-host`，
再重启宿主 `pylon-approvals` 服务与 `paseo-host-v2`，并同步更新盒内 `box-guest` profile。
在 `guix gc` 回收旧 generation 前务必先切到新路径。

已知限制：Paseo 0.23.0 在 3 分钟内有任意客户端活跃时会抑制手机推送，离桌或推送未到达时
可直接在桌面或手机侧边栏打开 **Approvals** 查看。审批界面默认只按摘要加载列表，批准前须
先核对全文：既可点击摘要下方的大号「展开查看完整交接内容 / 完整消息内容」按钮，也可直接点一次主按钮
「审批（先展开全文）」展开全文，阅读后再执行批准。

- **跨盒转交卡片（`handoff`）**：若来源盒绑定了当前会话，卡片默认选中双向连接租约（普通盒默认 30 分钟，可选 15 分钟 / 30 分钟 / 2 小时；`privileged` 默认 5 分钟，可选 5 分钟 / 15 分钟 / 30 分钟），也可切换为「仅单次（不建连）」。批准成功后，如果目标盒已注册在宿主 Paseo 的已连接宿主中且当前客户端已接入该宿主，界面会自动跳转到目标盒新建的会话，但不改动客户端侧边栏的宿主筛选状态；「最近记录」中已生成目标会话的条目也提供「打开会话」按钮。若目标盒尚未接入当前客户端或客户端不支持插件导航，则停留在审批页并保留提示文案。
- **连接续期卡片（`link_renew`）**：展示已核实的连接 ID、发送会话与方向，并把待投递消息正文放在未核实区块。展开全文后提供三个明确操作：选择租约时长并「批准并续期」（延长租约并立刻排队投递本条消息）、「仅发本条并关闭」（仅投递本条消息后立即关闭连接）或「拒绝」。侧边栏红点与待审角标同时计入待审的转交与续期请求。
- **双向连接区块**：位于待审批下方，直接展示当前活跃与租约已到期的双向连接（已关闭连接默认折叠），支持随时提前续期、立即「关闭连接」，以及一键跳转到来源或目标会话。

若批准返回失败（`failed`）、结果未确认（`uncertain`）、RPC 报错或触发显式 `--cwd` 回退到默认目录，
界面会在视口顶部固定区域显示对应红/橙色醒目横幅（不随列表滚动消失），同时在对应卡片内展示醒目告警块或目录回退提示。

## 盒内提交与宿主终端兜底

在盒内提交跨盒转交请求（正文中不要包含秘密；长正文建议用 `--prompt-file` 或标准输入）：

```sh
pylon approvals request --to privileged --title "核对宿主服务日志" <<'EOF'
来源进度与需要宿主登录执行的步骤说明……
EOF
```

- 默认直接省略 `--cwd` 和 `--project`（包括转交 `privileged` 执行宿主操作时，只需将宿主路径写在交接正文中）：
  CLI 会自动从当前目录的 Git 仓库（含 worktree）推导项目名，批准后优先落入目标盒 Paseo 的同名活跃项目；
  即使目标盒无同名项目，宿主也会自动回退到默认家目录（`~`），无需手动传 `--cwd ~`。
  需要显式指定项目名时传 `--project <name>`；仅在明确需要固定**目标盒内目录**或主动跳过自动项目匹配时才传
  `--cwd <path>`（两者互斥；注意显式传 `--cwd ~` 同样会关闭自动项目匹配）。
  切勿向 `--cwd` 传入仅存在于来源盒的路径或宿主 SSH 路径；若显式 `--cwd` 在目标盒不存在，宿主会自动回退到
  目标盒 `~` 并在交接头部与审批记录中标明。
- 加 `--wait` 可等待结果直至批准、拒绝、过期或失败；不加则立即返回请求 ID。
- 加 `--one-way` 可跳过附带 `PASEO_AGENT_ID`，仅发起单次转交、不建立双向连接。
- `pylon approvals status <id>` 和 `pylon approvals ls` 只返回当前盒子自己提交的请求。
- 宿主 Paseo 离线或排障时，可在宿主终端先核对全文再决定：

```sh
pylon approvals list
pylon approvals show <id>
pylon approvals approve <id>            # 默认开启双向租约（普通盒 30 分钟，特权盒 5 分钟）
pylon approvals approve <id> --lease 600
pylon approvals approve <id> --one-way  # 仅单次转交（续期请求上表示仅发本条并关闭连接）
pylon approvals reject <id> --note "改在原盒处理"
```

## 双向跨盒连接（租约、回传与续期）

当盒内会话带着环境变量 `PASEO_AGENT_ID` 提交转交且未传 `--one-way` 时，宿主会先向来源盒
`paseo.sock` 核实该会话真实存在且未归档。人在宿主 Paseo 插件或宿主终端 CLI 批准后，
宿主在目标盒新建可见主 agent 的同时，会以同一请求 ID 在
`approvals.sqlite3` 中建立一条双向连接（`links` 表），把连接 ID 和显式回复命令写进目标会话的
宿主核实头部。

- **默认租约时长**：目标为普通盒子时默认 **30 分钟（1800 秒）**，目标为 `privileged` 时默认
  **5 分钟（300 秒）**；批准时可用 `--lease <秒>`（范围 60–86400）调整，或用 `--one-way` /
  `--lease 0` 退回单次转交。
- **租约期内显式双向通信**：任一端调用 `pylon approvals send <link_id>`（支持 `--prompt`、
  `--prompt-file` 或标准输入）发送整理后的消息。宿主按接入 socket 核实来源盒并核对当前
  `PASEO_AGENT_ID` 与该连接绑定的会话一致，随后向对端 `paseo.sock` 以排队模式
  （`activeTurnBehavior: "queue"`）投递消息并附带两行宿主核实来源头，不打断对端当前轮次。
  人在 Paseo 界面中与任一端单独进行的对话绝不会自动转发给另一盒子。
- **特权盒回传放行**：当普通盒向 `privileged` 建立连接后，5 分钟租约只约束**普通盒 → `privileged`**
  方向；只要连接尚未关闭且来源会话未归档，**`privileged` → 原普通盒**的显式结果回传在 5 分钟后仍
  可直接送回原会话，避免每次排障收尾都额外审批。批准连接或续期依然不授权修改宿主配置、重启服务
  或执行 `sudo`。
- **超时续期与关闭**：
  - 非放行方向在租约到期后继续调用 `pylon approvals send <link_id>` 时，宿主先核实对端盒子在线且
    两端会话均未归档，再自动创建一条 `link_renew` 待审请求（同一连接同一来源盒同时最多 1 条待审，
    并计入单盒待审上限）；加 `--wait` 可等待人审批。
  - 人批准 `link_renew` 时可延长租约并立刻投递该消息，或加 `--one-way`（`lease_seconds = 0`）仅
    放行本条消息并随即关闭连接（若在投递回执前发生断连或服务重启，请求记为 `uncertain` 且连接仍会按单次放行意图关闭，防止继续复用）；拒绝则保持到期、不投递消息。
  - 若对端盒子已停机，发送直接报错且**不会自动启盒**，连接保留；若任一端会话已被归档或删除，宿主
    拒绝投递并自动关闭该连接（同时撤回该连接下待审的续期请求），不会悄悄新建会话替代。
  - 宿主审计表 `link_messages` 只记录消息编号、方向、字节数、状态、时间戳与报错，不落盘正常往返消息正文；
    但租约到期触发 `link_renew` 的待审消息正文会与普通转交一样保存在 `requests.prompt`（首行存入 `requests.summary`）中供人审阅。
  - 若启动 `pylon approvals serve` 时用 `--box` 限定了来源盒列表且目标盒不在该列表内，目标盒没有请求 socket 无法回传，此时默认按单次转交批准（显式传 `--lease > 0` 会报错提示）。

盒内与宿主连接管理命令：

```sh
# 盒内查看与使用连接
pylon approvals ls-links [--status active|expired|closed|all]
pylon approvals send <link_id> --prompt "整理好的结果或下一步说明" [--wait]
pylon approvals close <link_id>

# 宿主查看、提前续期或立即断开
pylon approvals links [--status active|expired|closed|all]
pylon approvals link-show <link_id>
pylon approvals link-renew <link_id> [--lease 600]
pylon approvals link-close <link_id>
```

## 故障与恢复

- **重复批准**：SQLite 事务保证每条待审请求最多进入一次 `executing`；重复点击批准或
  过期后批准都会被拒绝，不会在目标盒重复创建主 agent。
- **执行中断或回执超时**：若宿主审批服务在创建目标会话中途崩溃，或创建请求发出后超时/断连
  未收到明确结果，记录会标记为 `uncertain`（保留已返回的部分 `workspace`/`agent` ID），
  不会自动重放；请先在目标盒 Paseo 核对会话是否已创建，再决定是否重新提交。
- **停用审批**：停止 `pylon-approvals` 服务即关闭所有盒内请求入口和宿主回执入口；
  盒内已挂入的 `/run/box-approvals` 目录不包含状态数据。
