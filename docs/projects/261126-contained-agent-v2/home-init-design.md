# 盒子家目录初始化

这里的 HOME 是每盒独立的合成 HOME：盒内沿用人的家目录绝对路径，内容单独保存。
它与另一项目使用的 **Guix Home** 分工不同：后者管理用户的软件、配置和服务环境；
这里明确盒子第一次启动时提供哪些数据、以后由谁更新。总体边界沿用
[盒子边界清单](box-boundary-design.md)，进度和证据见 [TODO](TODO.md)。

本阶段产物是[项目工作目录](../../../exp/261126-contained-agent-v2/)中的临时入口，
用于接续真实登录与人的首次信任。下表给出接入清单；正式宿主存储路径、盒子策略字段和
分发接入还未确定，不据此新增领域或改变 skills 的安装行为。

## 首次提供什么

| 对象 | 初始化、所有者与更新 | 临时入口的覆盖 |
|---|---|---|
| 合成 HOME | 每盒新建，0700；同盒配置和数据持续保留。重建 rootfs 不重置 HOME | `STATE/home` 挂到人的家目录路径；每次进入创建新 rootfs |
| Codex 用户配置 | 只给明确选择的初始配置；以后由 Codex 和人在盒内修改，重建时不覆盖 | 默认启用 hooks、使用文件认证存储；可选导入模型和 provider 配置，字段限制见下文 |
| 全局偏好 | 从获准来源导出所需文件，盒外更新；两个工具保持原有入口路径 | 显式 `--preferences FILE`，链接到 `.codex/AGENTS.md` 和 `.claude/CLAUDE.md` |
| 全局 skills | 每个 skill 明确列出，导出其所需文件，不带无关检出和 Git 历史；来源更新继续经过盒外批准 | 显式 `--skill NAME=DIRECTORY`，复制选定目录，只读挂载；两工具的 skills 链接均可解析 |
| 项目 | 按已有仓库来源设计 clone，只带已提交内容，沿用宿主目录布局；一盒可放多个仓库 | 重复传入本地 `--repository PATH`，以 `--no-hardlinks --dissociate` clone 到盒内相同绝对路径；本例同盒放 sketchpad 与 pylon |
| 项目信任、hook 信任 | 由人在首次使用时分别确认；Codex 保存进本盒用户配置 | 初始化不写任何信任，也不传 bypass；人通过 TUI 和 `/hooks` 审阅 |
| Codex 登录 | 首次在本盒内完成；认证状态随 HOME 保留 | 可执行原生 `login`。文件存储用于这个临时实验，不据此决定全部 provider 的秘密投放方式 |
| Git 配置 | 明确盒内身份和所需 helper；不继承人的全局凭据配置 | clone 时不加载宿主全局 Git 配置；保留来源的远端 `origin`，没有远端时移除临时本地 `origin`；身份和凭据 helper 尚未初始化 |
| SSH | 专用 agent、获准身份和主机信任资料；宿主管理 key 用已定增量规则更新 | 每次进入只有空的专用 agent，无真实 key 和目标。真实管理目标仍待接入 |
| session 笔记 | 按已定要求可读写挂入宿主的 `~/.local/state/agents/`，是共享数据 | 可显式 `--notes DIRECTORY`；离线检查只使用生成的共享目录 |
| Paseo、Guix、Podman 与缓存 | 保留各盒状态；软件及启动环境接环境组合项目，缓存与 GC root 另验 | 当前入口提供 Codex、Python、Git、shell 和 OpenSSH 等实验工具；显式暴露调用环境中已安装的原生 `bwrap`、`rg` 与 `find`。不启动 Paseo、不接 Guix daemon 或嵌套 Podman |
| GitHub 凭据、浏览器登录、其他秘密 | 依既定授权逐项投放；公开贡献 PAT 仍须列获准盒子 | 此入口不投放这些数据，也不继承宿主 provider key、代理和其他环境变量 |

初始 Codex 配置只接受字符串形式的 `model`、`model_provider`、
`model_reasoning_effort`、`web_search`、`personality`，以及 `features.hooks`。
`model_providers` 的每项只接受 `name`、`base_url`、`wire_api`、
`requires_openai_auth`；URL 不接受用户名、密码、查询或 fragment。
`cli_auth_credentials_store` 固定为 `file`。项目和 hook 信任、MCP、权限设置、环境 key
及内联 bearer token 等不能从 seed 导入。该限制控制导入字段，不证明人选的文件没有秘密。
已有 HOME 再执行初始化会报错；配置升级不能通过再次导入 seed 完成。

## 指令怎样提供

`STATE/instructions` 只包含显式选定的偏好和 skills，整体只读挂到
`/run/box-instructions`，HOME 中的标准入口链接到这里。不挂来源仓库、源检出的父目录
或整个宿主 `.agents`。选定 skill 内的相对/绝对内部链接转换后仍可解析，指向所选目录外
的链接、断链和特殊文件会拒绝，失败初始化移除自己的半成品；`.git` 与 `__pycache__`
不导出。正文里引用的外部文件仍须逐 skill 盘点，不能只靠链接检查声称依赖已经齐全。

临时入口不验证来源仓库的批准状态，也不运行 `pylon-skills update`；调用者要先选定
获准输入。正式接入继续复用 [skills](../../skills.md) 的来源与更新流程，再增加每盒的
导出清单，不在本次实验中改宿主链接、hook 或来源检出。实验用盒外修改快照验证下一次
进入可见更新；自动分发、更新事务和运行中刷新仍待实现。

只读挂载保护提供的文件，同盒程序仍能改自己的 HOME 或替换入口链接。它不强制 agent
遵守偏好，也不在同盒进程间隔离秘密。Codex 的 hook 信任针对 hook 定义，不能当成
脚本文件及其依赖的完整性校验；来源更新仍须经过盒外批准。

## 临时入口

本例是一项跨仓库任务：开发 sketchpad 中的系统配置，同时修改 pylon 中的共用实现。
假设宿主的两份仓库分别位于 `~/src/sketchpad` 和 `~/src/pylon`，盒内沿用这两个路径：

```text
~/                         # 每盒独立、持久的合成 HOME
├── src/
│   ├── sketchpad/          # 独立 clone
│   └── pylon/              # 独立 clone
├── .codex/                # 本盒配置、登录与 session
├── .claude/
└── .agents/skills/         # 获准 skills 的入口
```

在 pylon 仓库根目录执行，按实际宿主路径替换下面的两个来源；不要求宿主仓库搬到
`~/src/`。`STATE` 必须是新目录；其中以后可能有真实认证信息，不加入 git。
这里只选择已安装的 workshop skill，其他偏好和 skills 由人按实际任务明确添加。

```sh
python3 exp/261126-contained-agent-v2/home_init.py \
  --state out/box-first-use init \
  --repository "$HOME/src/sketchpad" \
  --repository "$HOME/src/pylon" \
  --skill workshop="$HOME/.agents/skills/workshop"
```

`--repository` 可重复，来源可用绝对路径、`~/...` 或相对当前目录的路径，目标固定为
盒内同一绝对路径。这个临时入口只处理人的 HOME 下的本地仓库；远端 URL、自选目标和
运行中添加仓库仍由后续正式入口接入。重复、嵌套或与工具配置重叠的目标会被拒绝；任一
clone 失败会移除本次初始化的半成品。来源中的未提交、未跟踪文件不带入。

若要提供初始模型配置，加 `--codex-config FILE`；提供全局偏好则加
`--preferences FILE`。不自动复制宿主 Codex 配置或认证。入口需要 Guix store 中的原生
Codex ELF，不接受人的宿主包装脚本。以下路径是本次验证的 0.174.0；在其他机器上用
已安装原生程序的路径。此前 0.163.0 缺少共享 daemon 所需的完整本地包布局，TUI 首次
启动曾报错；临时入口保留 `--no-daemon`，使用前台运行路径，适用于新开、resume 和
login。0.174.0 的真实 TUI 恢复与新 turn 已通过，daemon 路径仍另验。
原生 Codex 自己的 Linux 命令沙箱还需要 `bwrap`；下面的 Guix shell 同时提供它及仓库
查找工具。入口只从调用环境选择这些原生程序的 store 目录，不继承宿主整个 PATH；
所选路径记在 entry 报告的 `entry_tools` 中。缺少 `bwrap` 时，登录和 TUI 仍可能启动，
但模型执行沙箱命令会失败，不能只凭 TUI 能启动判定可用。

旧的 0.163.0 在主机 Podman 内出现 `Can't mount proc on /proc`，只读任务需要额外
审批；外层 `/proc` 子挂载可在本地触发同一故障。改用仓库已有的 0.174.0 后，三种
挂载布局、两种命令沙箱策略的 39 项本地检查通过，PID 隔离、写入拒绝和网络拒绝仍
有效，见[命令沙箱兼容性实测](proc-sandbox-measure-20261204.md)。随后
[主机回归](proc-sandbox-host-measure-20261204.md)通过 63 项 Podman 检查，pylon
恢复后的真实沙箱工具调用直接成功。这里切换传给临时入口的程序路径，沿用已登录 HOME。

```sh
box_test_codex=/gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex

guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use enter --backend podman \
    --directory "$HOME/src/sketchpad" \
    --codex "$box_test_codex" -- --version
```

`enter` 默认从第一个仓库（这里是 sketchpad）启动；把 `--directory` 换成
`"$HOME/src/pylon"` 就从同盒的 pylon 启动，也可以选已加入仓库的子目录。两个仓库的
修改分别提交、提 PR。临时入口直接使用这些 clone；正式 session 的 worktree 仍按
[既有设计](box-design.md#文件怎么进盒子)交给盒内 Paseo，本轮不启动 Paseo。

每次进入新建并清理自己的 rootfs 和 Podman storage/runroot，HOME 与指令快照留存。
一次只允许一个入口进程；这不是同盒多 session 并发的验收。退出状态原样返回；
`STATE/runs/entry-*/report.json` 记录运行和清理结果，清理失败同时写出临时目录。
恢复这类 `/tmp/pylon-box-*` 遗留可使用原 HOME/SSH 实验的
[定点清理参数](box-boundary-design.md#在主机终端重跑原型)，不扫描其他目录。
前台登录/TUI 的输入输出不复制进入口日志；Codex 自己的文件仍留在 HOME。

默认网络关闭。离线初始化检查只需：

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/selftest.py \
    --backend podman --codex "$box_test_codex" \
    --output out/home-init-sketchpad-pylon-host
```

复跑时使用新的 `--output` 目录。此前多仓库入口的
[59 项离线 namespace 检查](home-layout-measure-20261204.md)及同组
[主机 Podman 检查](home-layout-host-measure-20261204.md)均已通过；增加真实命令沙箱
后的 63 项在 0.174.0 下通过离线 bwrap 和[主机 Podman 回归](proc-sandbox-host-measure-20261204.md)。
各轮均包含两代运行环境的清理。进度与下一项见 [TODO](TODO.md)。

`bwrap` 仅供 agent 做离线局部检查。显式 `--network` 才在 Podman 中用 pasta 提供网络，
并只读挂系统 CA bundle，默认 `/etc/ssl/certs/ca-certificates.crt`；该路径不存在或需要
专用 CA 时显式加 `--ca-bundle FILE`。这条临时路径还没有 v2 的目的地址限制，不是完整盒子边界。
真实登录和 TUI 的主机 Podman 证据见 [TODO](TODO.md)。独立网络检查入口已通过
认证与模型端点的[主机 pasta 实测](first-use-followup-host-measure-20261204.md#主机运行与清理)。

## 登录前的网络检查

`check-network` 复用同一份 HOME、pasta 和只读 CA 挂载，用隔离的 Python 检查名称解析、
TCP 连接、证书链与主机名。它不读取认证文件，不发送 HTTP 请求或模型请求。URL 只用于
选择主机和端口，路径不请求；只接受没有用户信息、query 和 fragment 的 HTTPS URL。

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use check-network \
    --codex "$box_test_codex" \
    --url https://auth.openai.com
```

设备码登录先检查 `https://auth.openai.com`，ChatGPT 模型连接另查 `https://chatgpt.com`；
使用 OpenAI API key 时另查 `https://api.openai.com`。检查网关时换成所选 provider 的
HTTPS URL。需要专用 CA 则和 `enter` 一样传
`--ca-bundle FILE`。成功输出的 `dns`、`tcp`、`tls` 均为 `true`，退出 0；失败只报告完成
到哪层及异常类，不输出服务响应或凭据。工作进程最多运行 40 秒，超时后停止并清理。

结果另存于这次 `STATE/runs/entry-*/report.json` 的 `network_check`，超时则记为
`timed_out`；清理结果仍在 `cleanup`。交互登录和 TUI 的输出不写入这些报告。
DNS/TLS 成功只说明该主机的连接与证书检查通过；认证和真实模型 turn 分别验收。

[本地检查记录](network-check-measure-20261204.md)覆盖临时证书的正反例、入口超时清理
及原有离线回归；[主机实测](first-use-followup-host-measure-20261204.md)另覆盖真实
认证与模型端点，两次均退出 0、清理通过。

## 真实首次使用的下一轮

1. 12/04 人选择本轮先用 ChatGPT 设备码登录。使用默认 provider，不导入宿主认证或
   网关配置。先按上节检查认证与模型端点的网络；选择其他 provider 时另选非秘密配置，
   使用 OpenAI 认证的 provider 设 `requires_openai_auth = true`。
2. 人在测试目录对应的盒内登录：在上面的 `enter` 命令中加 `--network`，末尾换成
   `-- login --device-auth`，在浏览器完成设备码确认。按 OpenAI Docs，需要先在 ChatGPT
   安全设置或 Workspace 权限中启用设备码登录。本轮不使用 API key；其他 API key 实验
   可走 `login --with-api-key` 的 stdin 路径，key 不作为命令参数或测试日志内容。
3. 同样加 `--network`、不传 Codex 子命令进入 TUI。先从 sketchpad 开始，再用
   `--directory "$HOME/src/pylon"` 进入 pylon；人分别确认实际项目路径的信任。
   在 pylon 的 `/hooks` 审阅并信任索引 hook，然后新开 session 检查 hook 生效。
4. 做一项小任务，退出后再进入：先 `-- login status`，再新开 session 和
   `-- resume --last`，核对登录、信任和记录保留。每次进入已经替换了 rootfs。
   自动压缩另留真实上下文触发的证据，不用手动压缩代替。

上述临时入口已完成两仓库恢复及 pylon 自动压缩后索引的
[主机验证](first-use-followup-host-measure-20261204.md#pylon-自动压缩与索引)。自动压缩
仅本次 CLI 设 `-c model_auto_compact_token_limit=24000`，真实原会话在新 turn 开始时
触发 `PreTurn` 压缩，随后索引重新注入、工具调用成功；持久配置未改。复跑按实际上下文
选择临时阈值，不把这个结果推广成默认阈值或 turn 中途压缩的验收。

这轮的小任务先做只读检查：在 sketchpad 读项目入口并找出系统配置所在目录；在 pylon
读 `README.md` 与 `.codex/config.toml`，核对领域和实际收到的 llm-wiki 索引。各完成一个
真实模型 turn，记录 session 标识；恢复时沿用同一标识核对上下文。两个仓库的信任提示、
pylon 的 hook 审阅和浏览器登录由人操作，不通过配置接口代写信任。

文件认证会使同用户脚本读到本盒 `auth.json`。去掉环境变量仍不满足 agent 自用 key 与
脚本额度 key 的隔离要求；其通用机制继续待定。这一轮先取得首次使用的具体证据，
再把配置、凭据和指令分发接入正式入口。

## 参考

以下为 2026-12-04 核对的 OpenAI Docs；本机行为与限制以 [TODO](TODO.md) 的实测链接为准。

- [Authentication](https://learn.chatgpt.com/docs/auth)：文件存储、device code、stdin API key
  和自定义 provider 的认证方式。
- [Config basics](https://learn.chatgpt.com/docs/config-file/config-basic)：用户配置和 trusted
  项目配置的层次。
- [Hooks](https://learn.chatgpt.com/docs/hooks)：项目与精确 hook 定义分别信任，CLI `/hooks`。
- [Connect to a gateway](https://learn.chatgpt.com/docs/enterprise/connect-to-a-gateway)：
  ChatGPT 凭据的上游模型端点为 `https://chatgpt.com/backend-api/codex`；端点的 TLS
  检查不代替真实模型请求。
