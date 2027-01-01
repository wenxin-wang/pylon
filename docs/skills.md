# skills

领域：skills（[领域表](../README.md#areas)）。

把全局 skill 装给 Claude Code、Codex 和 Qoder CLI，声明的 hook 装进宿主 Claude Code，
盒内 Codex、OpenCode 和 Antigravity CLI 各自加载全局 hook。
人的偏好同时提供给 Claude Code、Codex、OpenCode、Google Antigravity CLI 和 Qoder CLI。

维护标准：获准来源的 `main` 上的全局 skill 和偏好在预定工具中可用，声明的 hook 装入
宿主 Claude Code，盒内 Codex 启动时加载受支持的 SessionStart hook，OpenCode 加载获准的插件，
Antigravity CLI 加载会话笔记 hook。
来源更新经过批准与盒子策略格式检查，所有盒子能取得相同的获准 agent 策略。
更新只改本程序创建的链接、安装的 hook、策略快照及其当前版本记录，并由 boxes 刷新
[本机盒子分工](boxes.md#本机盒子分工)。已有的其他配置保持完整。
范围包括来源同步、生效前检查、链接和 hook 安装、向盒子分发全局偏好和 skills；
项目 skill 由各仓库自行提供。

- **全局 skill**：来自一个或多个来源仓库的 `skills/<name>/`（里面有 `SKILL.md`）。
  每个来源有一份只跟 `main` 的检出，所以人在自己的工作副本里切分支，不会改变 agent
  读到的 skill。宿主可以[配置来源](#配置来源)，默认使用 `agent-policy`。
- **全局 hook** 由各工具分别加载。宿主 Claude Code 读取合并进 `~/.claude/settings.json`
  的 skill `hooks.json` 声明。盒内 [Codex](#盒内-codex-的系统级-hook)、
  [OpenCode](#盒内-opencode-插件) 和 [Antigravity CLI](#盒内-antigravity-cli)
  按同一份只读策略快照登记入口，执行时使用本盒选中的 skill。
  宿主 Codex 的配置保持不变。
- **偏好**：策略仓库里的 `preferences.md`，链接成各工具的全局说明文件，每个 session
  都会加载。所有盒子共用这份偏好，只写工作要求，不写个人或组织的隐私。
- **项目 skill** 不归这个模块管：只在一个仓库里用的 skill 放在那个仓库的
  `.claude/skills/<name>/`，`.agents/skills` 是指向 `.claude/skills` 的符号链接。
  工具直接从当前检出的分支读取，随仓库分支变化。

级别：能管。

## 与 boxes 的分工

本领域负责确认来源获准、盒子策略格式有效，再准备所有盒子共用的全局偏好和 skills；
[boxes](boxes.md)负责运行盒子、执行授权和收到通知后应用盒子策略。
全局 skills 都可被各盒发现和按需加载；资源访问权限仍由盒子策略决定。
[盒内配套 skill](guix-packages/lark-cli-guide.md) 由 boxes 从软件包链接到盒内，不经过策略快照。

要把本仓库顶层 `skills/` 作为全局来源，先升级宿主 pylon，在原策略来源中移除同名 skill，
再把 `pylon` 配成 `role = "skills"` 并运行 `pylon skills update`。若需启用 `session-notes`
和 `workshop` 的全局 hook，须显式设置 `allow_hooks = true`。旧盒子若仍登记了
`share/pylon/skills/` 或 `share/browser-profile/skills/` 的同名链接，能确定盒子实际使用的
guest profile 时，同步会直接迁移链接。无法确定时，同步仍会报重名冲突，直到盒子重启或重建。

顶层的 [box-software](../skills/box-software/SKILL.md) 说明如何在[盒内安装软件](boxes.md#在盒内安装软件)，
以及如何只在本盒升级 `lark-cli` 和七个配套 skill。顶层的
[scheduled-handoff](../skills/scheduled-handoff/SKILL.md) 说明长会话遇到较长等待或跨小时轮询时，
如何通过 Paseo 定时任务交接给新会话续跑。它们随全局 skill 来源同步。

- 批准与格式检查放在现有 `pylon skills update`，两道都过才推进生效来源；失败保留
  上一版，不另建同步程序。格式校验与 boxes 共用一份实现，至少按 operate 维护，
  校验入口不要求先启动管理服务。
- 从已核实的固定提交准备完整偏好、全局 skills 及其配套文件，检查通过后再供盒子读取，
  记录文件清单与文件内容的 SHA-256 值，用于核对内容是否相同。程序只更新自己创建的
  偏好、skill 和 hook 链接。来源删除内容时处理旧版本
  与程序创建的对应链接，清理失败报告未删除的文件与链接。
  创建、启动、恢复盒子和更新来源时共用同一套 agent 策略快照与链接检查。
  程序拒绝跟随盒内 HOME 中的父目录符号链接。
- 来源同步、批准检查和策略文件准备由本领域维护；boxes 读取盒子策略时再次校验格式，
  按配置执行挂载、网络、设备与凭据授权，每次领取凭据时重新检查当前授权。
  实际模块或命令依赖随接入登记在领域表，保持一份共享实现。

### 盒内链接与本地覆盖

盒内先用本盒放在工具入口的文件、目录或符号链接（也可以指向本盒自己的 profile）。
其余入口由宿主提供，依次来自共享策略快照、热更新 profile、旧版 guest profile。
宿主对重名的检查独立于本地覆盖。Git 来源之间、快照和软件包之间、两个热更新 profile
之间或同一个 profile 的多个配套目录之间重名都会报错。升级期间，热更新 profile 和旧版
guest profile 同时提供同名 skill 时，采用热更新 profile。

- 要在本盒试用某个 skill，先确认对应入口是受管链接，移走链接后再放入本地版本。
  `~/.agents/skills/<name>`、`~/.claude/skills/<name>` 和 `~/.qoder/skills/<name>`
  各自独立。只替换第一个入口会同时影响通过它加载的 hook。
- 也可以直接替换 `~/.config/opencode/plugins/pylon-<name>.js` 或 `~/.gemini/config/hooks.json`。
  同步和启动会保留这些位置的本地内容，并从 `box.json` 撤下对应的受管记录。
  未登记的链接即使指向预期目标也归本盒管理。旧版已登记且仍指向快照的 hook 链接只迁移一次。
  `box.json` 记下 `hook_links_format = 2` 后，手动改回旧绝对路径也算本地覆盖。
- `pylon box status <name>` 的 `local_overrides` 列出覆盖项。三个入口都覆盖时只列 skill 名，
  部分覆盖时标明目录，hook 列出相对路径。移走本地版本后，下次同步或启动会补回仍需的链接。
- 全局偏好入口被占用仍会报错。管理程序不会沿盒内 HOME 的父目录符号链接查找或写入文件。

回滚到旧版 pylon 前，先用新版将相关来源的 `allow_hooks` 设为 `false`，运行
`pylon skills update` 撤销受管 hook 链接。逐盒检查 `pylon box status <name>`，
备份并移走会与旧版冲突的本地覆盖，重跑 `pylon box sync-policy` 确认成功。
然后将 `box-guest` 切回包含客户端和 `lark-cli` 的 generation，
再回滚宿主 pylon 和常驻更新程序，按[盒子回滚顺序](boxes.md#用法与接入)重启各盒。
`pylon skills remove` 只清理宿主。

## 用法

所有命令共用 `bin/pylon` 入口，`bin/pylon --help` 列出子命令。

策略仓库和宿主的 `~/.config/pylon/` 都可以放
`boxes/<盒子名>.toml` 和可选的共用 `boxes/_default.toml`，当前支持 `version = 1`、
`github.repositories`、`github.permissions`、`shared_paths`、`network.allow_egress`、`ssh.host`
与 `agent_connect.weixin`，规则见
[盒子策略格式](projects/261126-contained-agent-v2/box-policy-design.md)。批准与格式
检查读取同一个固定提交，通过后才更新宿主受管副本。格式错误、与本地策略的盒子
重名或重复默认策略时，拒绝本来源的候选提交，保留其上一版及现有链接、hook；不会部分
采用该提交里的授权。
多个来源依次更新，较早通过的来源不会因后一个来源失败而回滚；链接和 hook 安装只在所有
来源检查通过后执行。格式检查不签发凭据或应用授权。宿主上有盒子时，`update` 还会
调用 [boxes 的同步入口](boxes.md#用法与接入)，刷新共享只读快照并逐盒维护偏好和 skill 链接。
运行中的网络规则要[逐盒应用](boxes.md#用法与接入)，仅同步策略不会撤销旧的放行。
微信文字接入默认关闭，只能在逐盒文件中显式开启。在 `_default.toml` 中开启会导致
格式检查失败。同步策略不会启动接入进程。获准盒子下次带 Paseo 启动时才挂载本盒的接入目录。
同步策略不会断开已有的[宿主 SSH 连接](boxes/host-ssh-guide.md#停盒和清理)。要立即断开，在宿主执行 `pylon box stop privileged`。
通过来源检查后，宿主安装和盒子分发分别报告错误，宿主链接冲突不会阻止盒子接收新版。
即便来源提交没变，重跑也能修复缺失的链接。宿主和盒子都可以新开会话使用新版。

```sh
bin/pylon skills update   # 检查批准和格式，更新宿主链接与 hook，再同步到盒子
bin/pylon auto-update once  # 执行一轮：快进宿主 pylon 检出并运行 skills update
bin/pylon auto-update run   # 前台常驻，默认每 300 秒执行一轮
bin/pylon box sync-policy [name ...]  # 用已接受的来源重试分发，默认维护所有盒子的链接
bin/pylon skills status   # 来源提交、各工具的 skill 和全局偏好链接、配置文件中的 hook
bin/pylon skills remove   # 删除宿主受管链接和 hook，保留检出与盒内策略
bin/pylon box-policy check /path/to/source  # 只检查待审工作目录，不同步、不签发凭据
```

从任何一份 pylon 检出运行都行，宿主的全局 skill 链接指向 `~/.local/share/agent-policies/<来源>`。
来源合并新的 skill 后跑一次 `update`；agent 新开的 session 才会读到。

OpenCode 的默认全局指令入口是 `~/.config/opencode/AGENTS.md`，Google Antigravity 的
全局规则入口是 `~/.gemini/AGENTS.md`（对 App、CLI 与 IDE 扩展均生效；安装不会修改
独立 `gemini-cli` 使用的 `~/.gemini/GEMINI.md`，但按 Antigravity 官方规则，若本机已存在
`~/.gemini/GEMINI.md`，Antigravity 仍会累计加载它）。Qoder CLI 的用户级全局指令入口是
`~/.qoder/AGENTS.md`（不读取 `~/.claude/CLAUDE.md`），用户级 skill 入口是
`~/.qoder/skills/<name>/SKILL.md`。`update` 把这些入口都链接到同一份 `preferences.md`，
并把全局 skill 链接进 `~/.qoder/skills/`；`status` 报告链接状态，`remove` 只删除本程序创建的
链接。宿主入口已有其他文件或符号链接时，`update` 报告冲突并保留原内容。更新后新开会话即可使用
获准的偏好。OpenCode 与 Google Antigravity 的接入只安装全局偏好入口（Google Antigravity 的
全局 skill 沿用 `~/.agents/skills/`）。

`pylon box-policy check` 可同时传入多个来源目录，检查每盒文件与可选默认策略，并拒绝
跨来源盒子重名或重复默认策略；无 `boxes` 的来源也可通过。命令不联网，不执行来源脚本，错误只报告来源、文件、字段与原因，
不回显策略内容。检查期间观察到本地文件或目录变化就停止；此检查不批准来源，也不替代
`update` 对提交的检查。

### 配置来源

宿主从 `$XDG_CONFIG_HOME/pylon/host.toml`（默认 `~/.config/pylon/host.toml`）读取来源。
省略 `[policy]` 时沿用内置的 `agent-policy`。一旦指定 `[policy].sources`，它就替换整个默认列表。
下面的例子从一个策略仓库读取偏好、skills 和盒子策略，另从一个公开仓库读取 skills。
使用前请将示例地址换成信任的个人仓库地址。

```toml
[policy.sources.base]
role = "policy"
remote = "https://github.com/OWNER/REPO.git"

[policy.sources.tools]
role = "skills"
remote = "https://github.com/OWNER/TOOLS.git"
```

来源名沿用[盒子名规则](boxes.md#用法与接入)，其中 `host-local` 留给宿主本地盒子策略。
每个来源都要写 `role` 和 `remote`，地址须与示例格式一致。仓库所有者和仓库名忽略大小写后不能重复。

| `role` | 允许提供的内容 | `auth` 默认值 | `allow_hooks` 默认值 |
| --- | --- | --- | --- |
| `policy` | 最多配置一个，可以提供 `preferences.md`、`skills/` 和 `boxes/`。 | `"github_app"` | `true` |
| `skills` | 可以配置多个。提交根目录出现 `boxes` 或 `preferences.md` 就拒绝更新。 | `"none"` | `false` |

可逐个来源设置认证方式和 hook 开关。关闭 hook 或移除来源后，运行 `pylon skills update`。
只有本轮所有来源都更新成功，程序才会统一切换宿主链接和 hook，并向盒子分发新快照。
需要立即停用宿主受管链接和 hook 时，直接运行 `pylon skills remove`。即使 `host.toml` 损坏，
命令也会先清理，再显示剩余状态、报告配置错误并返回 1。此命令不改变盒内快照。

关闭 hook 并成功同步后，宿主会删除该来源的 Claude Code hook，盒内快照会排除
Codex、OpenCode 和 Antigravity 的入口。skill 本身及其他脚本仍然可用，
agent 仍能按说明执行脚本，因此只应添加信任的来源。
重新启用 Codex 入口后需要重新启动盒子才能登记。

只保留 `skills` 来源时，更新会撤下旧的全局偏好。要停用所有 Git 来源，请用下面的配置
替换原来的来源表，再运行 `pylon skills update`。

```toml
[policy]
sources = {}
```

此时宿主清理受管链接和 hook，盒子同步时发布空快照并清理旧链接。
如果已配置来源但一个都还没克隆，盒子会保留原快照。若只有部分来源的检出存在，
同步和启动盒子都会报错，提示先运行 `pylon skills update`，不会发布残缺快照。

宿主按链接目标识别
`~/.local/share/agent-policies/<来源>/skills/<名称>` 和同一来源下的 `preferences.md`，
即使来源已移除也能清理。旧检出、本地普通文件、指向其他位置的链接和盒内配套 skills 均保留。
[本机盒子策略](boxes.md#用法与接入)与 Git 来源分别管理，停用 Git 来源不会撤销本地授权。

### 在盒内启用 workshop

盒内的 [Codex 系统级 hook](#盒内-codex-的系统级-hook) 和 [OpenCode 插件](#盒内-opencode-插件)
可以把全局 `workshop/SKILL.md` 全文发给模型。只改仓库规则不能保证 agent 读到全文。
简化开工要求前，先在目标工作树新开会话，确认所用客户端已收到完整入口。

在 Git 根目录的 [`AGENTS.md`](../AGENTS.md) 开头顶格写下这两句，把 `demo` 换成仓库名
（只用英文字母、数字、点、连字符或下划线）。两句放在同一行，写在首个围栏代码块
或 HTML 注释之前。按任务决定是否加载的仓库可省去这行。

```text
demo is a workshop. Follow the global `workshop` skill.
```

- Codex 在启动和压缩后发送全文。恢复或分叉会话时，历史里可能有旧版，因此只提醒
  agent 重读当前文件。根目录有 `AGENTS.override.md` 时，即使文件为空也不自动发送。
- OpenCode 只在普通请求中发送全文。修改声明或移除 hook 后，两端都要新开会话，
  以免继续沿用旧规则。
- 入口超过 16 KiB 时，hook 会提示 agent 自行读文件。旧注册的 Codex 上限为 8 KiB，
  入口和索引放不下时，索引会缩成分类和页数。入口不可用时，正常运行的 hook 会提示停下询问人。

### 盒内 Codex 的系统级 hook

盒子启动时，pylon 在只读根文件系统写入 `/etc/codex/hooks.json`。只有获准的全局
skill 提供 `scripts/pylon-codex.py` 时，才会注册为系统级 SessionStart hook。
文件可以是指向同一 skill 内脚本的相对链接。单独为 Claude Code 写的 `hooks.json`
不会注册到 Codex，也不会因事件格式不同阻止盒子启动。

- 入口和 OpenCode 插件的 skill 名只匹配 ASCII 字母、数字、下划线和连字符。命令使用
  盒内固定的 `/usr/bin/python3 -I` 执行 `"$HOME/.agents/skills/<name>/scripts/pylon-codex.py"`，
  文件不存在就跳过。执行时设置
  `PYLON_HOOK_HARNESS=codex`。在开工、恢复和压缩后，Codex 会在盒内以当前用户身份
  执行这些命令，包括在未信任项目中。项目 hook 仍走原有信任流程。
- 首次升级时，先让运行中的宿主更新服务和手动命令都使用新版，运行
  `pylon skills update`，再停下并启动或重建盒子。新开 Codex 进程在 `/hooks` 看系统项。
  旧版常驻进程能更新脚本，不能安装新入口。若先启动了盒子，待来源同步后再启动一次。
- 新增入口要重新启动盒子。从来源移除入口并同步后，已注册的命令在脚本不存在时会跳过。
  只有本地覆盖在同一路径保留了脚本，命令才会继续执行它。重启盒子后移除登记。
- [会话笔记](projects/261122-reflection/reflection-design.md#session-笔记)以当前文件为准。
  新会话只有路径、没有待办是正常的。如果连路径也没有，先在 `/hooks` 检查系统项。
  不要把秘密写入待办或索引。

workshop 入口和 wiki 索引共用一个处理器。生成注册文件时，只给 workshop 设置
`additionalContextLimit = 5000`，同时用 `PYLON_CODEX_CONTEXT_LIMIT=5000` 告知脚本。
两个值必须一起更新。只同步脚本的旧盒子仍使用默认限额，脚本也沿用较小的输出预算。
新注册需要用新版 pylon 再次启动盒子。其他处理器和宿主 Codex 不受影响。

### 盒内 OpenCode 插件

获准的全局 skill 提供 `scripts/pylon-opencode.js` 时，快照同步会创建
`~/.config/opencode/plugins/pylon-<skill>.js`，通过相对链接加载
`~/.agents/skills/<skill>/scripts/pylon-opencode.js`。插件从 `~/.agents/skills/` 取脚本，
workshop 仍从快照读取 `preferences.md`。OpenCode 2.5.1
会在构建模型请求和压缩摘要时调用会话笔记插件。它按原生会话 ID 读取待办，用当前项目
目录生成 wiki 索引。没有 `llm-wiki/` 时该插件只送待办。自动起标题不带这些内容。

当来源提供 workshop 插件时，普通请求还会核对根目录 `AGENTS.md` 与客户端已加载的规则。
两处都确认启用才发送全局入口。压缩摘要不会额外加入这份入口。

插件的受管记录保存在 `box.json` 的 `managed_hook_links`。
来源删除插件时同步会移除受管链接。切换版本后要让 OpenCode 服务重新加载插件。
旧版运行中的盒子缺少 `/usr/bin/python3`，定时更新暂不添加插件，下次启动盒子时安装。

### 升级客户端前检查 workshop

测试仓库在根目录 `AGENTS.md` 单独写一行 “demo is a workshop. Follow the global `workshop` skill.”。
仅在文档里提到 workshop 不会启用。检查用的规则和入口都在临时目录中。

更新 [Codex 或 OpenCode 包](../src/guix/pylon/packages/llm.scm)时，在盒内把待测版本放到
`PATH` 前面，确认 `codex --version` 和 `opencode --version`。在 pylon 根目录运行：

```sh
PYTHONPATH=src/python python3 test/python/pylon/box/check_workshop_hooks.py
```

检查使用盒内获准的 workshop 脚本，需同时具备两个客户端的入口。分发前可用
`--workshop` 指定已核对的可信 skill 目录。脚本会实际执行该目录中的代码。
检查用 Bubblewrap 隔离网络、临时 HOME、测试规则和本地模拟端点，不调用线上模型。

- 启用的测试仓库应在首个任务请求收到一份完整的 12 KiB 测试正文。普通仓库不应收到。
- OpenCode 的正文应在全局偏好之后、项目路径之前。无法定位偏好边界时应追加到末尾。
- 失败时先核对待测版本、脚本和报错项，再检查 Codex 的处理器限额或 OpenCode 的规则格式。
  通过检查只说明候选配置能交付全文，运行中盒子的注册和插件仍要单独核对。

### 盒内 Antigravity CLI

管理程序将 `~/.gemini/config/hooks.json` 链接到
`~/.agents/skills/session-notes/antigravity-hooks.json`。其他 skill 放同名文件无效。
配置仅在 `scripts/antigravity.py` 存在时运行它。该脚本先从 `~/.agents/skills/`
查找笔记和索引脚本，找不到时回到随入口一起分发的 skill 目录查找。
从来源删除入口再同步即可撤销受管链接，旧进程需要重新加载。
它和 OpenCode 插件共用受管记录。停机盒子同步时也会更新这两类链接并报告本地覆盖。
运行中的旧盒子如果缺少固定的 `/usr/bin/python3`，则等下次启动再处理。

Antigravity CLI 1.5.30 恢复会话时没有新的 SessionStart。会话笔记 hook 在模型调用前
分别检查待办和 wiki 索引。首次加载、内容变化或压缩后补发需要的部分。没有 wiki 就跳过。
例如只改待办不会再发一份索引，只改页面正文也不会触发索引更新。

仅此 hook 获准在本机检查当前会话记录末尾至多 256 KiB，寻找上次注入的内容标记和
之后的压缩记录。不会保存或转发聊天原文。旧标记超出范围、记录不可读或格式变化时，
可能重复发送待办或索引。旧副本仍可能留在模型历史里，以最新一份为准。

### 更新策略用的 GitHub 身份

设为 `auth = "none"` 的来源使用临时家目录匿名拉取，直接向 GitHub API 匿名查询变更记录，
即使宿主配置了 App 也不用它。只接受指向 `https://api.github.com/` 的下一页链接，
拒绝重定向，每页最多 4 MiB，最多读取 100 页。全为匿名来源或没有 Git 来源时，
自动更新无需 `[github_app]`。

只要有一个来源使用 `auth = "github_app"`，`auto-update once` 和 `run` 就要从
`$XDG_CONFIG_HOME/pylon/host.toml`（默认 `~/.config/pylon/host.toml`）读取
[`[github_app]`](boxes/github-credentials-guide.md) 的 `app_id` 和 `private_key`。
App 的安装范围须包含使用它的来源仓库，且至少能读 Contents。宿主申请的 token 只读，
不用调低同一 App 供盒子开发用的写权限，也无须再保存一份个人登录。缺少配置或签发
失败时，本轮策略更新报错，保留旧版，下轮重新读取配置并申请凭据。公开的 pylon
检出仍独立更新。

用 [Guix 打包的 pylon](guix-packages.md#pylon-策略更新) 运行 `skills` 和 `auto-update`
时，启动脚本优先使用随包指定的 OpenSSL、Git 和 `gh`。直接运行 `box-host/bin/pylon skills update`
无需先把 profile 加进 `PATH`。从源码运行 `bin/pylon` 时仍需自行在 `PATH` 中提供
Git。使用个人登录或 App 时还需要 `gh`，使用 App 签名还需要 OpenSSL。

匿名和 App 拉取策略时都保留 CA 证书和标准代理环境变量（`HTTP_PROXY`、
`HTTPS_PROXY`、`ALL_PROXY`、`NO_PROXY` 及小写形式），不依赖个人 Git 配置。
各工具按自身规则使用这些变量。受管检出的 `origin` 在日常环境和实际拉取环境中都须
匹配来源。若两者不同，核对原始地址和 Git 的 `insteadOf` 重写规则，避免从旧镜像更新。

手动执行 `pylon skills update` 时，对 `auth = "github_app"` 的来源，有 `[github_app]` 就用同一流程，失败时不会换
个人身份重试。未配置 App 的独立 skills 安装仍可用个人 `gh` 登录和
`gh auth setup-git`。如果桌面终端里能用，另一个进程却报 token 无效，先检查该进程
是否能访问已解锁的 keyring 和会话总线，再决定是否需要重新登录。

### 定时更新

`bin/pylon auto-update once` 执行一轮宿主更新，`bin/pylon auto-update run` 是前台常驻入口，
默认按 300 秒（5 分钟）的固定启动时刻运行，可用 `--interval` 改间隔；第一轮立即执行，
单轮超时则跳过错过的周期。每轮开始时取得
`$XDG_STATE_HOME/pylon/auto-update.lock`（默认 `~/.local/state/pylon/auto-update.lock`），
结束时释放；`run` 另持 `auto-update-daemon.lock` 防止重复常驻，但睡眠期间不持轮次锁，
因此服务运行时可以手动执行 `once`。手动 `once` 若与下一周期重叠，常驻进程记录本轮
失败或跳过并继续后续周期。`skills update` 和 `skills remove` 修改宿主链接与 hook 时共用
`skills-install.lock`，不会与定时更新重叠修改这些文件。常驻进程使用启动时加载的 pylon
代码；刚快进的 pylon 检出不会在当前进程内重新加载，下次重启服务或手动运行新版本后生效。

一轮更新依次做两件事，互不取消：

1. 更新宿主受管 pylon 检出 `~/.local/share/pylon/main`（可用 `--pylon-checkout`
   指定），**不改人自己的工作副本 `~/src/pylon`**。受管检出不能是符号链接，`.git`
   须是检出内的独立目录；受管 Git 操作不继承调用者的 `GIT_DIR`、`GIT_WORK_TREE`、
   `GIT_INDEX_FILE` 等仓库定位变量，并禁用 Git replace 对象和 grafts（`GIT_NO_REPLACE_OBJECTS=1`、`GIT_GRAFT_FILE=/dev/null`）。
   首次缺少检出时把它克隆到相邻临时目录，核对仓库根、
   `origin` 和完整工作树后改名放入；已有检出须是仓库根、工作区干净、位于 `main`、不使用
   稀疏检出（`core.sparseCheckout` 或 skip-worktree），且 `origin` 为
   `https://github.com/wenxin-wang/pylon.git`。候选提交 fetch 到独立临时引用
   `refs/pylon-update/<id>`，读取后按旧提交删除；读取失败、fetch 中断或清理失败时残留的
   临时引用不自动删除，按报错路径人工检查清理（`git for-each-ref refs/pylon-update`、
   `git update-ref --no-deref -d <ref> <old>`）。fetch 只采用命令指定的映射（`--refmap=`），
   不应用仓库配置的额外分支映射，`refs/remotes/origin/main` 为符号引用时拒绝更新。快进先
   拒绝符号引用形式的 `refs/heads/main` 并核对旧提交，再持有 Git 索引锁、校验补丁可应用
   性，以 `--no-deref` 的 CAS 更新 `refs/heads/main`，再持 HEAD 锁并核对分支，用
   `git apply --index` 通过临时索引更新工作树和索引，不会移动其他分支，也不受仓库
   squash/autoStash 配置影响；diff/apply 显式固定颜色、外部 diff、textconv、重命名、上下文、
   前缀、submodule 和空白处理等参数，其他会破坏补丁生成的 Git 配置（例如指向不存在文件的
   `diff.orderFile`）仍会报错并保留原检出。配置了影响拉取来源 URL 的 `url.*.insteadOf`
   改写时拒绝更新，仅影响推送的 `pushInsteadOf` 不影响更新。更新前和写入时都会拒绝会
   覆盖未跟踪或被忽略本地文件的冲突；已有 Git 操作（merge、cherry-pick、rebase 等）或
   相关锁存在时拒绝更新。更新后核对当前分支、`refs/heads/main`、`HEAD`、索引和工作树完整。
   有未提交或未跟踪文件、在其他分支、远端不是快进、`origin` 不符、应用后仍有残留文件或
   ref 更新失败时报告错误，下一轮重试；失败或检出不完整时保留现场并报出需要人工恢复，
   **不自动回滚或重置**。受管检出由自动更新独占维护，不支持外部进程同时写入；Git 锁
   只与其他 Git 操作互斥，普通非 Git 并发写入不在数据安全保证范围。Git 超时终止整个
   子进程组。
2. 运行与 `pylon skills update` 相同的来源批准、盒子策略格式检查、宿主链接与 hook 安装，
   以及共享快照和逐盒链接同步。来源更新与宿主安装连续持有来源锁，并在取得宿主安装锁后
   核对检出存在、仓库根和 origin、仍是刚批准的 `main` 提交、干净完整，避免采用残留或
   被替换的检出；来源批准或格式检查失败时保留上一版来源和现有链接、hook；宿主安装或
   单盒同步失败时不回滚已经接受的来源和已经成功的分发，只报告错误并在下一轮重试。Git
   网络操作使用 60 秒超时并禁用交互式凭据提示。检出不完整
   时已安装的宿主链接仍指向该检出，可能读到残留或部分新版文件，直到人工恢复；如果要求
   失败时始终使用完整旧版，需要另设计发布机制。

定时入口只在检出或来源有更新、或出现错误时记录带时间的日志；来源未变但修复缺失
链接成功时不输出，错误不含本地 hook 的完整配置。它**只更新宿主 pylon 检出并更新
agent 策略分发**，不重新构建或切换 `~/.local/state/pylon/profiles/box-host`，也不重启
`paseo-host-v2` 或任何盒子；这些软件 profile 的更新以后由 CI 扩展。宿主服务需要提供
目标用户的 `HOME` 和 CA 证书。使用 App 时还要能读取私钥。工具要求见[更新策略用的 GitHub 身份](#更新策略用的-github-身份)。
宿主上由 System Shepherd 的 `pylon-auto-update` 服务运行 `pylon auto-update run`，服务定义和启停由
宿主配置负责。停止服务即可停止定时更新，不会收回
已经分发的偏好、skills、hook 或盒子策略。

### 来源批准与恢复

每个 Git 来源的受管副本保存在宿主的
`~/.local/share/agent-policies/<来源>`；下面的 `main` 都指这个来源仓库的分支。
它与盒内开发仓库、宿主上供人修改的工作副本分别保存。
每个 Git 来源须是个人 GitHub 仓库，配置为 `https://github.com/OWNER/REPO.git`。
`src/python/pylon/policy/source_approval.py` 通过匿名请求或 `gh api` 读取 `main` 的 activity，按最新到最旧
逐页获取；不按操作者、类型或时间过滤。先固定本次 fetch 的提交，再从它向前核对
`after`、`before` 首尾相接，直到宿主上已安装的来源提交；范围内每次变动的 `actor.type` 都须为
`User`，`actor.login` 都须为配置 URL 中的 `OWNER`。App、其他账号、未知记录、断档、
接口错误或超时均拒绝。检查后只应用那个固定提交，期间再 fetch 不会换成未经检查的版本。

这道检查核实实际操作身份，不依据 commit 的 author/committer，也不证明 PR 曾获 review。
它接受仓库主人执行的 push 或合并；agent 若仍使用人的 token，也会被 GitHub 记作人。
因此不能代替盒子的独立 Bot 身份。组织仓库的批准人规则尚未接入。

- **已有检出**：以宿主受管副本中已经接受的 `main` 版本为信任的基础，检查此后的新增
  变动。受管副本须无未提交改动，`origin` 须与配置来源一致，只允许快进；干净不代表
  程序证明该版本安全。没有新提交时跳过 activity 查询，仍检查盒子策略格式、跨来源盒子
  重名或重复默认策略。App 模式每轮仍要查询安装、签发和撤销 token。
- **首次克隆**：先克隆到宿主临时目录，不检出文件；变动记录须一直查到 `main` 创建时。
  GitHub 用全零的 `before` 值表示此前没有这个分支，它不是一个真实提交。通过后才
  检出并发布到宿主受管路径。失败删除临时克隆，不创建工具链接或安装 hook。
- **历史缺失**：GitHub 文档没有承诺 activity 的保留期限，查不全就停止，不自动跳过。
  人须在宿主核对具体提交并手动建立或快进受管 `main`，以这个已接受的版本为新的检查起点；agent
  不因报错自行放行。之后再运行 `update`，仍会执行盒子策略限制。
- **宿主受管副本分叉、有改动或 origin 不符**：保留文件，由人核对和修复；命令不 reset 已有检出。
- **联网或认证失败**：检查网络和限流情况。使用 App 时核对私钥、安装范围和 Contents
  权限。只有使用个人身份时才需检查 `gh` 登录。修复后重跑。

测试：

```sh
PYTHONPATH=src/python python3 -m unittest discover -s test/python/pylon
python3 -m unittest discover -s test/skills
node --test test/skills/workshop/pylon_opencode.test.mjs
```

## 影响范围

- **写哪些文件**：
  - `~/.local/share/pylon/main`（或 `--pylon-checkout` 指定的根目录）：自动更新独占维护的
    受管 pylon 检出，只在干净的 `main` 上快进工作树和分支；首次缺少时克隆。人自己的
    `~/src/pylon` 工作副本不被读写。被忽略的本地文件、未跟踪文件或其他分支的改动不会
    被覆盖；失败或检出不完整时保留现场并报出需要人工恢复，不自动回滚或重置。
  - `$XDG_STATE_HOME/pylon/auto-update.lock`、`auto-update-daemon.lock`（默认在
    `~/.local/state/pylon/`）：单轮更新和常驻实例的互斥锁；`~/.local/state/pylon/
    skills-install.lock`：宿主安装/删除的互斥锁。锁文件权限 `0600`，所在状态目录权限
    `0700`。
  - `~/.local/share/agent-policies/<来源>`：每个来源的检出，只在 `main` 上快进。首次
    克隆显式使用 `origin`，在临时目录核对独立检出、来源和完整工作树后才发布；检出不在
    `main`、有本地改动（包括未跟踪和被忽略的文件）、是符号链接/外部 Git 目录或使用稀疏
    检出/skip-worktree 时，`update` 报错退出，不动它。fetch 把候选提交写入临时引用
    `refs/pylon-update/<id>` 并通常按旧提交删除；未核实或清理失败时保留并报告路径供人工
    检查，只有检查通过才改本地 `main` 和工作文件；批准失败不修改现有链接与 hook。快进后
    核对分支、`HEAD`、索引和工作树，检出不完整时保留现场并报出需要人工恢复。来源根目录中的 `.update.lock`
    串行化命令的多来源更新，使重名检查读取其他来源的已安装版本；旁边的
    `.<来源>.update.lock` 保证同一来源一次只有一个更新程序执行；初次克隆的临时目录成功
    或失败后删除。
  - `~/.claude/skills/<name>`、`~/.agents/skills/<name>`、`~/.qoder/skills/<name>`：
    符号链接，指向某个检出里的
    `skills/<name>`。同名的东西如果不是这个模块建的链接，就跳过并报错，不覆盖；
    两个来源有同名 skill 时，两边都不链接，报错；来源里删掉的 skill，链接也删掉。
  - `~/.claude/CLAUDE.md`、`~/.codex/AGENTS.md`、`~/.config/opencode/AGENTS.md`、
    `~/.gemini/AGENTS.md`、`~/.qoder/AGENTS.md`：
    符号链接，指向策略仓库的 `preferences.md`。父目录不存在时创建；已有的文件不覆盖，
    跳过并报错；`preferences.md` 删掉后链接也删掉。
  - Claude Code 的配置：`~/.claude/settings.json`，和旁边所有 `settings.json.*` 变体。人用
    `settings.json` 链到其中一个来切换，所以链接本身不动，只顺着链接改真正的文件。只增删
    这个模块装的 hook：命令里跑的是 `~/.agents/skills/<name>/` 下的代码，而 `<name>` 是这个
    模块的链接，或者已经不存在（skill 删了，hook 跟着删）。别的 hook 和设置都不动。
    skill 声明的 hook，命令里要出现 `~/.agents/skills/<name>/`，模块靠它认 hook 归哪个 skill；
    这不算安全检查，人合并来源仓库的 PR 才是那一道。`hooks.json` 读不懂、或者命令里不是
    自己的路径：跳过并报错，这个 skill 已经装上的 hook 也会删掉。人手动贴进配置、跑这些
    skill 代码的 hook 也算这个模块的，`update` 会删掉，要加就写进 skill 的 `hooks.json`。
  - 内容有变才写：先把原文件复制到
    `~/.local/state/pylon/settings-backup/<时间>/<原文件的绝对路径>`，再写临时文件（先建成
    0600，写完再改成原文件的权限）、改名替换，中途出错不会留下半个文件。重写后的 JSON
    统一 2 格缩进，键的顺序不变。`<时间>` 目录是 0700，但里面的副本沿用原文件的权限
    （现在 644）；副本不会自动删。
  - 写不了的文件（只读、在 `/gnu/store` 里）、读不懂的文件、断掉的链接：跳过并报错；手动
    `skills update` 会打出写不了的文件应有的 `"hooks"`，人可以手贴；定时更新的日志只报告
    文件路径和错误，不输出本地 hook 的完整配置。
- **每个 session 都会读到什么**：全局 skill 的名字和描述，以及偏好全文。所以来源
  仓库的 `main` 上有什么，所有 agent 都会看到、照着做。来源仓库的改动要经人批准合并。
- **每个 session 都会跑什么**：允许安装 hook 的来源中，skill 声明的 hook。`update` 之后，来源仓库 `main` 上的这些
  脚本在每个 Claude Code session 开工、压缩等时候自动运行，不经过 agent，用人的权限。
  审批也是那一道：人合并来源仓库的 PR。Claude Code 文档说会自己发现配置文件变了，已经开着的
  session 应该也会用上新的 hook，没实测；这里换文件是改名替换 `settings.json` 链接指向的
  那个文件，文档没说文件监视会不会看到。
- **网络和凭据。** 每轮为每个使用 App 的来源单独申请一个仅限该仓库的只读 App token。宿主只把
  它通过 `GH_TOKEN` 交给策略的 Git 克隆或拉取及 `gh api` 查询，使用临时家目录和
  `gh auth git-credential`，不改个人登录，不交给盒子。读取 activity 的身份不影响
  [谁能批准变更](#来源批准与恢复)。每次 Git 网络操作最多等 60 秒，activity 的全部
  分页查询合计最多等 60 秒。
- **撤销。** 使用 App 的来源更新成功或失败后都尝试撤销本次 App token。未确认撤销时
  报错并给出已核实的到期时间，已批准的版本继续分发。若返回的权限或期限异常，宿主
  拒绝使用，能安全取出 token 时仍尝试撤销。若进程被强制终止，已签发的 token
  可能继续有效到过期（约一小时）。下一轮申请新 token。
- **权限和秘密**：不用 sudo。会读、改上面那些配置文件，里面可能有 `env`（token 之类）；
  副本留在备份目录里，见上。
- **坏了会怎样**：所有 agent 新开的 session 同时受影响；已经开着的 session 不受影响，
  hook 除外，见上。
- **怎么关掉**：`bin/pylon skills remove` 删掉所有链接和装的 hook；配置文件改坏了，把
  备份目录里的文件拷回原路径；要回到旧版本，在检出里
  `git checkout <提交>`，下次 `update` 会因为不在 `main` 而停下，直到人切回 `main`。
  停止 `pylon-auto-update` 服务即可停止定时更新。
- **定时更新**：`pylon auto-update run` 按固定周期执行 `auto-update once`，只更新受管
  pylon 检出并更新 agent 策略分发，不读写 `~/src/pylon`，不重建、切换 Guix profile，也不
  重启服务。来源批准、
  格式检查与失败处理沿用上面的规则；错误只写日志，下一轮重试。
- **容器**：容器里要只读挂载 `~/.local/share/agent-policies`、`~/.agents`，用 Codex 的话还有
  `~/.codex`，用 Qoder CLI 的话还有 `~/.qoder/AGENTS.md` 和 `~/.qoder/skills`，否则链接是断的。
  这种直挂方式只适用于通用容器。
  [盒子](boxes.md#用法与接入)通过共享只读的 agent 策略快照分发偏好和 skills。

### 盒子接入的影响范围

- **全局 hook。** 系统 hook 和插件以盒内用户身份在各项目中执行。本地覆盖可以改变执行的代码，
  不经过宿主来源批准。只把可信脚本放在这些入口。默认的笔记和索引脚本读取本盒的
  待办和当前仓库的索引，工具会把输出交给选定的模型。项目文件仍按不可信输入处理。
  [Antigravity CLI 的笔记 hook](#盒内-antigravity-cli) 还会在本机检查当前会话末尾的标记。
  Codex 项目 hook 的审批独立于全局配置。配置来源、冲突和撤销见[全局 hook](#盒内-codex-的系统级-hook)。
- **网络与身份。** 来源批准已使用上面的 GitHub API 读取与判定；身份只用于读取检查
  所需信息，不因同步或准备策略文件取得目标机 root 权限。
- **写入与数据。** 在已核实的固定来源上校验盒子策略，准备共用的全局偏好和 skills，
  更新本程序创建的偏好、skill 和全局 hook 链接，记录当前文件版本。快照直接读取提交中的文件，
  不复制工作目录里被 Git 忽略的本地文件，也不包含盒子策略或 Git 历史。
  本盒新增 skill 和用户文件由本盒维护，不被来源更新覆盖。
- **失败与未清理内容。** 分发期间共享持有来源的 `.update.lock`，避免检出被并发更新。
  快照构建失败时保留原 `current`。切换后逐盒更新链接与 `box.json` 中的受管路径，
  单盒失败不回滚共享快照、已接受的来源或其他盒子。修复后重跑 `box sync-policy`。
  旧版本仍留在快照目录中，进程已经打开的文件也可能继续可读。
  同一只读挂载下的 `box-roles.toml` 由 boxes 从本机配置单独生成，放在版本目录之外。
  分工表先于全局快照更新，后续构建快照或同步链接失败不会回滚分工表。
- **启停与恢复。** 通知 boxes 应用盒子策略，不代执行 root 命令。宿主上
  `pylon-auto-update` 服务的身份、启停、恢复及未清理内容的处理由宿主配置负责，服务定义
  与实机验收待部署侧接入；停止定时同步不会收回已发内容或停止正在运行的盒子，运行授权
  的撤销由 boxes 处理。

## 项目

- [boxes（原 contained-agent-v2）](projects/261126-contained-agent-v2/README.md)：盒子策略生效前检查、
  全局 agent 策略分发及与运行授权的衔接。

## 为什么不经 Guix

reconfigure 慢，skill 和偏好要合并后马上生效，所以直接用只跟 `main` 的 git 检出。
备选是单独一个 Guix profile，里面只装 skill：比 reconfigure 快，有代数能回退，
容器共享 store 时直接可见；代价是每次更新都要过一遍 Guix。容器需要时再看。

## 参考

- [Antigravity CLI hooks](https://antigravity.google/docs/hooks/?tab=cli) 说明新会话、模型调用和注入消息的保留方式。
- [Codex hooks](https://developers.openai.com/codex/hooks/)：系统和项目来源、信任与 SessionStart 的触发时机。

- [GitHub repository activity API](https://docs.github.com/en/rest/repos/repos#list-repository-activities)：
  操作者、分支变动、读取权限和游标分页。
- [gh api](https://cli.github.com/manual/gh_api)：认证、`--hostname` 与 `--paginate --slurp`。
- [OpenCode instructions](https://opencode.ai/docs/instructions/)：默认全局指令入口与加载规则。
- [Antigravity rules](https://antigravity.google/docs/rules.md)：Google Antigravity 的全局规则路径（`~/.gemini/AGENTS.md`）与加载规则。
- [Qoder CLI memory](https://docs.qoder.com/cli/memory.md)：Qoder CLI 的用户级全局指令入口（`~/.qoder/AGENTS.md`）与加载规则。
- [Qoder CLI skills](https://docs.qoder.com/cli/Skills.md)：Qoder CLI 的用户级 skill 目录（`~/.qoder/skills/`）。
