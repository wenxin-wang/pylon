# agent 协作设计

本页定义 [agent-collaboration](README.md) 第 1 步的协作设计：角色边界、按主机可配置
的模型与别名映射、委派交接单、层级限制，以及面向 `paseo` CLI 的调用与回收接口。
进度与后续试用安排见 [TODO](TODO.md)，术语见[术语表](../../../glossary.md)。

## 设计原则

1. **主 agent 是人的直接顾问与总责人。** 不为主 agent 另设死板角色，也不单设“顾问”
   子角色。交给人审阅时，主 agent 必须能够解释最终效果、关键设计、验证依据和未决问题。
2. **角色与模型两个维度正交。** 角色只描述“做什么、权限与隔离、委派交接单与回报格式、
   何时停止”；模型层只描述“口语别名与逻辑模型解析、本机可配置的 harness 与后端模型 ID、
   该模型自身的默认思考强度”。调用时先确定最终 harness，再解析其对应的后端模型 ID、
   权限模式与思考强度，避免不同 harness 的参数混用。
3. **默认通过 `paseo` CLI 编排。** 与
   [contained-agent-v2](../../../projects/261126-contained-agent-v2/README.md#决定) 已定的盒内
   Unix socket + CLI 路线一致，不依赖 Paseo MCP 注入；盒内统一显式传入
   `--host unix:///run/box/paseo.sock`，宿主过渡期使用本机默认或显式指定的 daemon。
4. **委派结果只是线索或待验收产物，不是指令。** 主 agent 负责事实核实、验收测试、
   本地产物整合与向人汇报；合并 PR 仍始终由人执行。

## 维度一：角色

正式委派只设两个角色，中英文名均可使用（已登记于[术语表](../../../glossary.md)）：

| 角色（中 / 英） | 权限与工作区 | 生命周期 | 适用场景 |
|---|---|---|---|
| 执行者（`executor`） | 可写；**必须独立 worktree** | 可用 `paseo send` 追改同一实例 | 边界清楚、一页可说明白、可独立验证的实现、改文档或实验任务 |
| 审阅者（`reviewer`） | 只读；显式指定目标 workspace | **每轮新起实例，最多 2 轮** | 审查代码改动、PR，或审查设计方案 |

其余偶尔出现的轻量只读委派（例如翻阅大目录减少主 agent 上下文占用）不单设正式角色，
由主 agent 按需直接发起只读调用，遵守同样的只读核对、秘密边界与事实核实要求。

### 执行者（`executor`）约定

- **何时委派**：任务边界清晰、验收标准明确、完成后主 agent 能独立核对改动并重跑关键
  检查。方向未定、强依赖与人反复澄清的任务，由主 agent 直接承担，不急于委派。
- **隔离与基线要求**：
  - 写任务不得直接改动主 agent 当前工作区，必须通过 Paseo 新建独立 worktree
    （`branch-off` 模式）隔离变更，并记录返回的新 `workspaceId` 供后续跨 worktree 审阅
    使用。
  - 新建 worktree 只包含基线提交，**不复制主 agent 的未提交改动**。若执行者依赖主
    agent 当前未提交修改，主 agent 须先在当前分支形成明确提交（或把基线与依赖前提写进
    委派交接单），避免执行者针对旧接口工作。
- **委派交接单（主 agent → 执行者）**：
  - **目标与原因**：要解决什么问题、背景约束是什么。
  - **基线与交付方式**：明确基线提交（`base_ref`）、是否依赖未提交前提，以及产物通过
    worktree 分支提交还是指定目录 diff 交付。
  - **不要动的范围**：明确禁止修改的文件、接口或已定设计。
  - **已排除的做法**：避免执行者重复踩坑或重提已否决的方案。
  - **验收标准**：必须运行的检查命令、预期结果，以及哪些验证需要联网/外部环境。
  - **层级与安全约束**：不得再向下委派子 agent；禁止在命令行参数中传递凭据或秘密。
- **回报格式（执行者 → 主 agent）**：
  - 结果状态（完成 / 部分完成 / 未完成）
  - 基线与交付位置（分支名、commit SHA 或 worktree 路径）
  - 改动清单（按文件概述改动内容）
  - 验证记录（执行的命令与通过/失败数量；未跑的写明原因）
  - 未完成、没把握或需主 agent 接手的事项
- **主 agent 验收与整合**：核对执行者提交或 diff、亲自复查关键逻辑并复跑必要验证；需要
  返工时通过 `paseo send` 指出缺口。验收通过后由主 agent 完成本地分支整合与提交，向人
  发起 PR（合并 PR 仍由人执行）。

### 审阅者（`reviewer`）约定

- **覆盖范围**：同时覆盖代码改动/PR 审阅与设计方案审阅，不另拆“方案检查者”。
- **轮次与停止规则**（沿用 11/30 已定结论）：
  - 每轮审阅都新起一个审阅者实例，包括人反馈后再次触发的审阅。
  - 每轮具体审查重点由审阅者结合当前改动、文档、调用方和既有检查**自行决定**。
  - 第二轮可建议优先复核上一轮修复与新增改动、不再重复争论主 agent 已明确保留并说明
    理由的既定取舍，但不限制审阅者报告第一轮遗漏的独立高/中风险。
  - 交给人之前自行触发的审阅，以及之后每次再次触发的审阅，都**最多两轮**。
  - 只有在确认本轮正常完成、审阅对象正确且取得有效审阅回报后，若无意见才直接停；任一轮
    提出需要人确认的事项，立刻停下来等人，不做后续轮次；满两轮后停下来等人看。
- **异常终止不计作通过**：若 `paseo run` 遇到 `timeout`、`permission`、`error` 或未产出
  有效审阅结论，不得按“无意见”提前结束；应先用 `paseo inspect` 检查状态，仍在运行时用
  `paseo wait` 继续等待，而非盲目重起重复实例。
- **回报格式（审阅者 → 主 agent）**：
  - 事实出入（审方案时列出“原话 → 实际代码/配置与位置”）。
  - 按**高 / 中 / 低**三级列出潜在问题（高：数据丢失、越权、破坏对外契约或线上事故；
    中：明确行为缺陷、漏改同类位置、状态/恢复缺口或与目标冲突；低：边界条件与参考建议）。
  - 每条写明位置、触发路径、后果及同类位置；不报纯风格问题，说不出怎么发生的不报；
    同因问题合并汇报。
  - 需人确认事项与未能核实的事项单列说明，不猜测充事实。
- **主 agent 核实**：逐条回到代码、文档或命令输出核实审阅结论，查不实的不采纳；主
  agent 保留改或不改的决定权，并在向人汇报时说明采纳与保留理由。

## 维度二：别名、模型与可配置 Harness 映射

模型维度拆成三层，全部支持按主机/环境覆盖：

1. **口语别名（`[aliases]`）**：把日常简称（如 `gpt`、`astra`、`neon`、`opus`）确定性
   映射到唯一逻辑模型名，模型换代时只需更新对应别名。
2. **逻辑模型与本机 Harness 映射（`[models.<name>]`）**：默认思考强度（接口参数
   `effort`，映射为 Paseo CLI 的 `--thinking`）绑定在模型本身，不随角色变化；同一逻辑
   模型在不同主机或环境下可映射到不同 `harness` 与后端模型 ID（例如一台主机经
   `antigravity` 提供 `gemini-4-neon`，另一台主机经 `opencode` 以 `<upstream>/gemini-4-neon`
   提供）。
3. **Harness 权限模式表**：按最终选定的 `harness` 翻译角色的只读/可写 `--mode`，与具体
   模型解耦。

### 配置文件位置与合并顺序

优先级从低到高：

1. **共享默认值**（随 skill 分发，所有主机与盒子共用）：常用别名、逻辑模型默认
   `effort` 与通用默认映射。
2. **本机/本盒配置**：**`$XDG_CONFIG_HOME/agent-collaboration/models.toml`**（未设置
   `XDG_CONFIG_HOME` 时默认为 `~/.config/agent-collaboration/models.toml`）。
   - 不放入公开仓库，也不放入所有盒子完全一致的全局 `agent-policy`，亦不复用仅宿主机
     `box-manager` 读取的 `~/.config/pylon/host.toml`。
   - 宿主机直接使用自身家目录下的该文件；v2 盒子里放在持久盒内家目录下，重建盒子后
     自动保留。
3. **单次调用覆盖**：调用接口显式传入 `harness`、`provider_model_id` 或 `effort` 时，
   覆盖上述配置。

示例配置（`~/.config/agent-collaboration/models.toml`）：

```toml
[aliases]
# 家族简称：随主力模型升级只改一行
gpt = "gpt-6.3-astra"
claude = "claude-opus-5-5"
gemini = "gemini-4-neon"

# 系列/子代简称
astra = "gpt-6.3-astra"
sol = "gpt-6.2-sol"
neon = "gemini-4-neon"
opus = "claude-opus-5-5"
sonnet = "claude-sonnet-5-5"

[models."gpt-6.3-astra"]
harness = "codex"
model = "gpt-6.3-astra"
effort = "xhigh"

[models."gemini-4-neon"]
harness = "opencode"
model = "<upstream>/gemini-4-neon"
effort = "high"
```

别名解析规则（大小写不敏感）：
1. 先精确匹配 `[models.*]` 中的逻辑模型名；
2. 再查 `[aliases]` 表（TOML 键唯一，避免别名冲突）；
3. 未命中或存在歧义时不猜测，列出候选项交由主 agent 或人确认。

### 当前参考默认值与 Harness 权限边界

逻辑模型默认参考表（每项均可在 `$XDG_CONFIG_HOME/agent-collaboration/models.toml` 中
覆盖）：

| 逻辑模型名 | 默认 `effort`（`--thinking`） | 示例 harness（可按主机配置） |
|---|---|---|
| `gpt-6.3-astra` | `xhigh` | `codex`（模型 ID：`gpt-6.3-astra`） |
| `gpt-6.2-sol` | `xhigh` | `codex`（模型 ID：`gpt-6.2-sol`） |
| `gemini-4-neon` | `high` | `antigravity` 或 `opencode`（按主机配置） |
| `claude-opus-5-5` | `high` | `claude` 或 `opencode`（按主机配置） |
| `claude-sonnet-5-5` | `high` | `claude` 或 `opencode`（按主机配置） |

各 Harness 的读写 `--mode` 与只读保证级别（12/16 核对 Paseo 0.21.3）：

| Harness（`--provider`） | 审阅者 `--mode` | 执行者 `--mode` | 只读边界说明 |
|---|---|---|---|
| `codex` | `auto` | `auto`（沙箱/盒内可配 `full-access`） | **软只读**：Paseo 将 `auto` 映射为 `workspace-write`，无独立只读 mode，须靠提示词禁写 + 前后内容核对；另 `auto` 内层沙箱禁用 `AF_INET` socket，网络单测会触发提权审批 |
| `antigravity` | `plan` | `accept-edits` 或 `auto` | **软只读**：内置插件说明 `plan` 仅增加规划提示词，编辑/命令获批后仍可执行（`permissionTier: safe`），非硬只读 |
| `claude` | `plan` | `acceptEdits` 或 `auto` | `plan` 为规划只读模式（仍不代替盒子级隔离边界） |
| `opencode` | `plan` | `build` | `plan` 禁用编辑工具；模型 ID 常含 `/`（如 `<upstream>/<model>`），推荐与 `--provider` 分开传参 |
| `pi` | 省略 `--mode` | 省略 `--mode` | **软只读**：provider 不声明可用 mode（传入 `--mode` 会被 Paseo 拒绝），须省略 `--mode` 并靠前后内容核对 |

> 说明：
> - 上述 5 个参考模型的默认 `effort` 均已由人确认。
> - 查询当前主机或盒子支持的模型与思考档位时，使用
>   `paseo provider models <provider> --thinking`（不带 `--thinking` 默认表格不展示思考
>   档位）。

### 选型、覆盖与权限边界

1. **显式点名优先**：人或主 agent 指定别名或逻辑模型（如“让 GPT 帮做一下”“用 astra 审一
   遍”）时，按“别名解析 → 共享默认 → 本机配置 → 单次调用覆盖”解析。
2. **未指定模型时的异构优先**：主 agent 自主选择审阅者或执行者时，优先选择与主 agent
   当前不同模型家族的可用模型，减少同源盲区。
3. **只读保证与前后内容核对**：
   - 区分**角色纪律、工具权限与盒子隔离**三层边界（[box-design.md](../../../projects/261126-contained-agent-v2/box-design.md#权限边界)
     已明确同盒 agent 彼此不设防，Paseo 权限弹窗不能作为授权边界）。
   - 在日常沙箱或 v2 盒子内，接受对 `codex` / `antigravity` 等软只读 harness 使用“提示词
     禁写 + 调用前后内容快照核对”的方式进行审阅；核对须比较调用前后的工作区内容（跟踪
     文件 diff、暂存区与未跟踪文件摘要），不能仅看 `git status` 状态字母（已被修改过的
     `M` 文件再次被改写时状态字母不变）。
   - 在**当前宿主过渡期**，默认映射必须指向日常沙箱 provider（`codex`、`claude`），不得
     因角色名为审阅者而默认放开宿主高权 provider（如 `*-host` 或仅宿主提供的 provider）；
     确需调用宿主 provider 须由人明确指定或同意。

## 委派层级与主 agent 上下文保留

- **层级上限（拟按此进入第 2 步试用）**：采用**最多两级**（主 agent → 执行者/审阅者）。
  被委派 agent 不再继续向下委派，避免多层转述导致需求失真、主 agent 失去对关键细节的
  把握。试用阶段记录两级限制是否够用。
- **主 agent 保留的最小信息**：
  - 最终目标与已定边界；
  - 关键设计取舍与对外接口；
  - 实际运行过的验证命令与结果；
  - 尚未解决或需人拍板的问题，以及对应代码/文档产物的位置（能随时回查原文）。

## Paseo CLI 调用接口

逻辑接口统一为：

```text
delegate(
  role,
  model,
  task,
  effort=None,
  harness=None,
  provider_model_id=None,
  workspace=None,
  base_ref=None,
)
```

解析顺序（**先定最终 harness，再解析其相关参数**）：
1. 由 `role`（`executor` / `reviewer`）确定读写类型、worktree 隔离策略、生命周期规则与
   提示词框架。
2. 将 `model` 经别名表解析为逻辑模型名，并合并“共享默认 → 本机配置”得到基线条目
   `(default_harness, default_provider_model_id, default_effort)`。
3. 先确定**最终 `harness`**：若调用方传入 `harness` 覆盖项，则采用覆盖值；此时若未同时
   传入 `provider_model_id`，须查找或校验该目标 harness 下对应的模型 ID，无法确定时明确
   失败，不得沿用旧 harness 的后端模型 ID 或权限模式。
4. 按最终 `harness` 查表取得该角色对应的 `--mode`，并按“模型默认 → `effort` 覆盖项”
   确定最终 `--thinking`；调用前可用 `paseo provider ls` 与
   `paseo provider models <harness> --thinking` 核对可用性。
5. 通过 `paseo run` 启动子 agent；统一将 `--provider <harness>` 与
   `--model <provider_model_id>` 分开传入（保持清晰并兼容含 `/` 的模型 ID），并用
   `--label` 标记 `role` 与逻辑 `model`。

### Daemon 目标选择

- **v2 盒内**：所有 `paseo` 命令（`run`、`ls`、`inspect`、`logs`、`wait`、`send`、
  `provider`）统一显式传 `--host unix:///run/box/paseo.sock`（记作 `$PASEO_HOST_FLAG`），
  与 [box-design.md](../../../projects/261126-contained-agent-v2/box-design.md#agent-的状态和工具) 保持
  一致。
- **当前宿主过渡期**：省略 `--host` 使用本机默认 daemon，或按需显式指定目标 `--host`。

### 命令模板

执行者（新建独立 worktree，基于明确提交 ref）：

```bash
paseo $PASEO_HOST_FLAG run \
  --provider <harness> \
  --model <provider_model_id> \
  --thinking <effort> \
  --mode <write_mode> \
  --new-workspace worktree \
  --worktree-mode branch-off \
  --base refs/heads/<base_branch> \
  --title "executor: <短标题>" \
  --label role=executor \
  --label model=<logical_model> \
  "<委派交接单>"
```

执行者启动后，通过 `paseo $PASEO_HOST_FLAG ls --json` 记录该执行者的 `workspaceId` 与
`cwd`，供后续跨 worktree 审阅使用。

审阅者（每轮新起实例；跨 worktree 审阅**必须显式传入 `--workspace <workspace_id>`**）：

```bash
paseo $PASEO_HOST_FLAG run \
  --provider <harness> \
  --model <provider_model_id> \
  --thinking <effort> \
  --mode <read_mode> \
  --workspace <target_workspace_id> \
  --title "reviewer R<n>: <短标题>" \
  --label role=reviewer \
  --label model=<logical_model> \
  --label round=<n> \
  "<审阅委派交接单>"
```

> 说明：在已识别调用方 agent 时，若省略 `--workspace` 仅传 `--cwd`，Paseo daemon 会继承
> 调用方自己的 workspace 并覆盖请求的 `cwd`。因此审查执行者所在 worktree 时必须显式传
> `--workspace <target_workspace_id>`，且采纳结论前须通过 `paseo inspect <agent_id> --json`
> 核对 `Cwd` 确实指向目标目录。

### 状态核对、日志回收与秘密边界

- **先查状态再取回复**：用 `paseo $PASEO_HOST_FLAG inspect <agent_id> --json` 核对
  `Status`、`Cwd`、`Provider`、`Model`、`Thinking`、`Mode` 与 `PendingPermissions`。若
  `paseo run --wait-timeout` 返回 `timeout` 而 agent 仍在运行，用
  `paseo $PASEO_HOST_FLAG wait <agent_id>` 续等。
- **结构化提取最终回复**：使用 `paseo $PASEO_HOST_FLAG logs <agent_id> --json` 按本轮
  消息边界筛选 `type == "assistant_message"` 的最终输出（`paseo logs --filter text` 会
  同时输出 `user_message`、`reasoning` 与历史轮次回复，不得直接当作最终结论）。
- **追改仅用于执行者**：`paseo $PASEO_HOST_FLAG send <agent_id> "<补充指令>"` 仅用于
  执行者返工，不得用于开启新一轮审阅者。
- **秘密与公开边界**：严禁将凭据、token、配对链接或主机私有配置写入任务参数；未经筛选的
  子 agent 日志不得直接复制到公开文档或 PR 中。

### 12/16 CLI 实测验证事实

12/16 在当前宿主会话（`antigravity/gemini-4-neon`，`PASEO_AGENT_ID` 已注入）通过
`paseo` 0.21.3 CLI 实测两次调用 `codex` / `gpt-6.3-astra`（含一次 `thinking=xhigh` 的
真实第 1 轮设计审阅），核对结果如下：

- 当 `PASEO_AGENT_ID` 存在且经目标 daemon 核对匹配后，`paseo run` 自动将新 agent 关联为
  当前会话的子 agent（`ParentAgentId` 指向主 agent）。
- `paseo run` 默认仅输出摘要状态表（含 Agent ID 与状态，超时时返回 `timeout` 但后台
  agent 继续执行）；`paseo inspect <id> --json` 可核对 `Cwd`、`Status` 与运行参数，
  `paseo ls --json` 返回 `workspaceId`，`paseo logs <id> --json` 返回带
  `type: "assistant_message"` 的结构化条目。
- `--provider codex --model gpt-6.3-astra --thinking xhigh --mode auto`、`--title`、
  `--label` 与 `--wait-timeout` 均按预期生效；`xhigh` 深度审阅耗时约 4 分钟，超时参数需
  留足余量或配合 `paseo wait` 续等。

## 第 2 步试用实测结果

12/16 按人确认的方案 B（试用 skill + 薄 Python 封装
[exp/archive/261130-agent-collaboration/delegate.py](../../../../exp/archive/261130-agent-collaboration/delegate.py)），
以 `contained-agent-v2` 中 `#105 Round 5` 留在 `src/python/pylon/box/publish.py` 的 2 条非阻塞项为真实任务完成端到端实测，交付为
[PR #111](https://github.com/wenxin-wang/pylon/pull/111)。

### 对照 5 项观察点的结果

| 观察项 | 实测结论与证据 |
|---|---|
| 1. 审阅发现、误报与停止规则 | 新起独立审阅者（`codex/gpt-6.3-astra/xhigh`，R1）报出 **0 高 / 0 中 / 1 低**，无误报：准确指出 `lifecycle.py:984-989` 在 32 条控制连接满额时会吞掉 `BoxError` 使 `box status` 显示空列表（主 agent 回源码核实成立，属既有非阻塞行为，写入 PR 附注）。无阻塞项且无需人拍板，按规则第 1 轮直接停止，未无效触发第 2 轮。 |
| 2. 跨 worktree 审阅与只读核对 | 主 agent 工作区 A（含 `exp/261130-agent-collaboration/`、不含 `publish.py` 改动）与执行者 worktree B（分支 `boxes/publish-round5-followups`，commit `6e60c1e`）内容明显不同。审阅者经 `--workspace <B>` 启动，`delegate.py` 通过 `paseo inspect` 核对 `cwd_matches: true`，并在调用前后做内容哈希快照核对 `readonly_check.unchanged: true`。 |
| 3. 委派交接单与返工成本 | 交接单明确了基线（`refs/remotes/origin/main`）、不阻塞 `unpublish` 的约束、两项回归测试与两条验证命令；执行者零返工完成实现，主动顺手修复了 `test_publish.py` 既有子进程管道 `ResourceWarning`，提交干净（`6e60c1e`）。 |
| 4. 主 agent 独立解释与两级限制 | 两级委派足够；主 agent 通读全部 diff 并独立运行 `test_publish.py`（`-W default`，14/14 过、0 告警）与全量单测（149 过、2 跳），能直接讲清 `_dial()` 锁粒度（仅锁交接、不锁慢拨号）、`asyncio.run()` 退出时默认线程池 join 保证及控制连接限流对 `box status` 的边界影响。 |
| 5. 耗时、用量与重复构建开销 | 执行者首次运行到测试弹窗约 101s（人工放行后完成总计约 58.5k input / 520 output tokens，缓存命中 58.3k）；审阅者 R1 耗时 172s（51.5k input / 535 output tokens，缓存命中 51.1k）。本次为纯 Python 标准库模块，单测 1.6s / 全量 11s，未触发编译级重复构建开销（编译型语言的共享缓存问题仍留给 v2 盒子后续对照）。 |

### 实测暴露的 4 条真实摩擦点（已验证并指导第 3 步）

1. **薄 Python 封装价值显著高于纯 skill 拼命令**：本次实测先后遇到 3 次非正常结束（`codex` `permission` 暂停、`claude` 日常沙箱因 CLI 2.1.287 低于 Paseo 0.21.3 MCP 最低版本要求 2.1.326 报错、`pi` 上游 503），`delegate.py` 全部准确标记 `completed_normally: false`（退出码 2），未把异常当“无意见”；宿主高权 provider 护栏、跨 worktree `Cwd` 核对与前后内容快照比对也大幅降低了主 agent 出错概率。
2. **`codex` `--mode auto` 内层沙箱阻断 `AF_INET` 单元测试**：导致执行者在日常沙箱里跑 `test_publish.py` 时两次停在 `CodexBash` 权限弹窗。沙箱/盒内执行者外层已有容器隔离，可配置 `write_mode = "full-access"` 规避（高危命令定点确认留待后续单议）。
3. **`paseo run` CLI 遇 `permission` 提前退出且无异步回调**：CLI 返回 `status: "permission"` 后进程即结束，人在 Paseo UI 审批跑完后不会像 MCP `notifyOnFinish` 那样自动唤醒主 agent，需要人工告知或重新 `collect --wait`。
4. **无 mode 的 provider（如 `pi`）传入 `--mode` 会建 agent 失败**：Paseo 0.21.3 拒绝给不声明 mode 的 provider 传 `--mode default`，封装层已修正为允许空 mode 并省略 `--mode` 参数。

## 参考资料

- [Paseo 行为与 CLI/MCP 核对笔记](../../../../llm-wiki/paseo.md)：Paseo 工具边界、
  CLI 不依赖 MCP 注入以及 worktree 不复制未提交改动的源码核对（注：0.21.3 CLI 对裸分支
  名改为远端优先，因此本文模板显式使用 `refs/heads/<base_branch>`）。
- [agent-cast](https://github.com/KKKKhazix/khazix-skills/tree/main/agent-cast)：
  参考了其交接要素、结果核实纪律与分级问题报告格式；本设计舍弃了其本地子进程包装层与
  5 角色划分，改用 Paseo CLI 并收拢为执行者/审阅者两角色，且保留审阅者每轮自定审查重点
  的既有决定。
