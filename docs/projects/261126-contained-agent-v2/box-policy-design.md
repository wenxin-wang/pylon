# 盒子策略首版格式

盒子策略写明每个盒子可访问的资源，供宿主检查授权并执行变更。首版先定义 GitHub App
开发仓库清单。格式检查确认字段、类型和仓库名符合本页规则，由 skills 更新入口和
盒子管理服务共用同一份检查代码。所有盒子共用的全局偏好和 skills 按
[agent 策略分发设计](home-init-design.md#agent-策略怎样提供)提供，不由这份文件选择。
已有决定见 [README](README.md#决定)，基础边界见[盒子策略](box-design.md#盒子策略)。

`pylon skills update` 在来源批准后检查本页格式，通过后更新宿主上的全局偏好和 skills。
`pylon box-policy check` 可独立检查一个或多个待审来源目录；两者使用同一份字段检查。
格式错误、跨来源盒子重名或重复默认策略时拒绝更新，不签发凭据或应用授权。正式能力见
[skills](../../skills.md#用法)，进度只记在 [TODO](TODO.md)。

## 当前支持什么

每个文件都要声明 `version`。`github.repositories` 指定本盒可向宿主领取哪些开发仓库的
installation access token（下文简称 App token）。开发用途默认有 `contents: write` 和
`pull_requests: write`。`github.permissions` 可以按仓库追加读取检查结果（`checks`）
或提交状态（`statuses`）的权限，不改变其他仓库或权限申请 issue 的授权。

`shared_paths` 用于声明本盒启动时可将哪些宿主目录 bind-mount 到盒内同路径。`network.allow_egress`
列出本盒可主动连接的额外端点，不授予登录凭据。`ssh.host` 单独授权[特权盒子登录宿主](../../boxes/host-ssh-guide.md)，
连接走专用 Unix socket，无需放行网络端点。`agent_connect.weixin` 控制本盒的微信文字接入。
`browser.login_snapshots` 控制本盒启动时是否只读挂载宿主的浏览器登录快照。
其他 SSH 目标和额外设备的字段与执行按需逐项增加，
未支持的字段一律报错。

这只是实现顺序。Podman、GPU render nodes、公网访问等已定基础边界仍按
[box-design](box-design.md)接入，session 笔记按[初始化清单](home-init-design.md#首次提供什么)
接入；它们不由空开发仓库清单撤销。全局偏好和 skills 的共用分发也独立于该清单。

## 文件与示例

逐盒策略沿用 `boxes/<盒子名>.toml`，每个盒子有自己文件时各一个，资源授权直接写在
文件里。共用策略的多台宿主按同一个盒子名匹配授权。盒子名用小写字母、数字和单个连字符连接，最长 63 个字符，如 `example-box`；
不接受路径分隔符、空段、前后连字符、重复连字符或大小写不同但指向同一盒子的别名。

所有盒子都要有的授权可以写在可选的 `boxes/_default.toml`，其中不能声明 `ssh.host`，也不能开启微信文字接入或浏览器登录快照。
默认策略对每个盒子生效：没有自己文件的盒子也取得默认授权，有 `boxes/<盒子名>.toml`
的盒子在默认授权基础上追加。默认策略与逐盒文件之间重复的仓库、重复的网络规则、重复或嵌套的共享
路径都报冲突，不覆盖也不去重；也不能逐盒排除默认授权。因此默认策略只放确实所有
盒子（包括以后新建的盒子）都应有的授权。

下面允许本盒向宿主领取 `example-owner/example-repo` 的 App token，并读取该仓库的检查结果和提交状态。
如果仓库已列在默认策略中，逐盒文件只需写 `[github.permissions]` 追加权限，省略示例中的
`[github]` 表和 `repositories` 行。

```toml
# boxes/example-box.toml
version = 1

[github]
repositories = ["example-owner/example-repo"]

[github.permissions]
"example-owner/example-repo" = { checks = "read", statuses = "read" }

[[shared_paths]]
path = "~/src/example-box"
mode = "rw"
allow_git = true
```

要让某个盒子通过宿主收发微信文字，在它的逐盒文件中加入以下表：

```toml
[agent_connect]
weixin = true
```

获准盒子启动时，若同时启动 Paseo，就把宿主为本盒准备的目录只读挂到
`/run/agent-connect`。盒内普通用户运行的 `pylon agent-connect listen` 通过其中的
`connect.sock` 连接宿主。同盒其他进程也能连接这个 socket。宿主保管微信登录和收件进度，
禁止通过 `shared_paths` 共享宿主的 `~/.local/state/agent-connect`。
修改策略不会改变运行中的挂载。要增加或移除挂载和接入进程，须重新启动盒子。

要让某个盒子只读获取宿主的浏览器登录快照，在它的逐盒文件中加入以下表：

```toml
[browser]
login_snapshots = true
```

获准盒子启动时，宿主从根路径起校验并确保 `~/.local/state/agent-browser/published` 为当前用户所有、
权限为 `0700` 且不经过符号链接的目录，在启动期间通过目录文件描述符固定其身份后，再以非递归只读方式挂载到
盒内 `/run/box-browser`，从不暴露宿主的 `identity/`（获准盒子可读取 `published/snapshots/` 下的所有历史快照）。
盒内任务副本保存在各自 HOME 的 `~/.local/state/agent-browser/`，不回写宿主。禁止通过 `shared_paths`
共享宿主的 `~/.local/state/agent-browser`。修改策略后须重启或重建盒子才会增减该挂载。

所有盒子共用的共享路径也可以只写在默认策略里：

```toml
# boxes/_default.toml
version = 1

[[shared_paths]]
path = "~/src/public"
mode = "rw"
allow_git = true
```

某个盒子的逐盒文件不需要额外领取用于开发仓库的 App token 时，可以只写版本，也可以
明确写空清单；默认策略里的授权仍然有效：

```toml
# boxes/no-development.toml
version = 1

[github]
repositories = []
```

## 字段、默认值与拒绝条件

| 字段 | 类型与省略行为 | 含义与检查 |
|---|---|---|
| `version` | 必填整数 `1` | 拒绝布尔、浮点、字符串和其他版本；以后扩展时由代码明确处理兼容范围 |
| `agent_connect.weixin` | 布尔，省略为 `false` | 仅逐盒文件允许设为 `true`，在 `_default.toml` 中开启会报错 |
| `browser.login_snapshots` | 布尔，省略为 `false` | 仅逐盒文件允许设为 `true`，在 `_default.toml` 中开启会报错；控制启动时是否只读挂载宿主 `~/.local/state/agent-browser/published` 到 `/run/box-browser` |
| `github.repositories` | 字符串数组，省略为 `[]` | 每项是 `owner/repo` 全名；不接受 URL、通配符、空段或 `.git` 后缀；转成小写后匹配，转换后重复报错 |
| `github.permissions` | 表，省略或留空都不追加权限 | 键按 `github.repositories` 的仓库名规则校验和判重。每个仓库的值必须是非空表，只接受 `checks` 和 `statuses` 中的一项或两项，值只能是字符串 `"read"`。 |
| `network.allow_egress` | 字符串数组，省略为 `[]` | 每项为 `IPv4:端口` 或 `[IPv6]:端口`，可加 `/tcp`（默认）或 `/udp`。端口为 1–65535 的十进制整数，不带前导零 |
| `ssh.host` | 布尔，省略为 `false` | 仅 `boxes/privileged.toml` 可声明，其他文件即使写 `false` 也报错。设为 `true` 允许登录宿主，不改变 `network.allow_egress` |
| `shared_paths` | 表数组，省略为 `[]` | 每项支持 `path`（必填规范化 `~/...` 或 `/...` 路径）、`mode`（必填 `"ro"` 或 `"rw"`）和 `allow_git`（可选布尔，默认 `false`）。拒绝未知键、相对路径、`..`、`~` 形式的敏感目录、系统与盒内保留路径及重复或嵌套重叠路径；绝对路径的宿主 HOME 敏感目录在启动解析时按实际 HOME 拒绝 |

网络规则只接受单个数字 IP 地址，拒绝域名、网段、区域标识、回环、未指定、多播、IPv4 映射的 IPv6 地址
及 Python `ipaddress` 的 `is_reserved` 判为保留的地址。按规范化的地址、端口和协议判重，同一清单内和默认与逐盒清单之间都不能重复。
例如 `192.168.10.8:4000` 与 `192.168.10.8:4000/tcp` 冲突，换成 `/udp` 则是另一条规则。
省略 `network` 与空表相同。生效和撤销步骤见 [boxes](../../boxes.md#用法与接入)。

不能共享整个 `~/.cache` 或 `/tmp`。可以单独授权已有的普通子目录，例如 `/tmp/pylon-shared`。
`/tmp/pylon-gh` 和运行时保留目录的所有子目录也禁止共享。启动时检查目录内容，并在启动容器期间
固定核对过的目录身份与实际挂载目标；更新授权后需要重启或重建盒子，见 [boxes](../../boxes.md#用法与接入)。

例如 `Example-Owner/Example-Repo` 按 `example-owner/example-repo` 匹配；同一清单同时
填写这两种写法时拒绝。策略文件只写仓库全名；Git 客户端请求中可能带有 `.git` 后缀，
由[取凭据入口](home-init-design.md#凭据的取得续期与撤销)转换后核对，不把远端 URL
直接当作策略条目。

`github.permissions` 不授予清单外的仓库访问权。默认策略只能为本文件的 `github.repositories`
追加权限。逐盒文件可以引用本盒清单或默认清单里的仓库，合并后仍找不到仓库就报错。
同一仓库在默认策略中获准读取 `checks`、在逐盒文件中获准读取 `statuses` 时，本盒取得两项权限。
两处为同一仓库声明同一项权限会报冲突。

`github` 表可省略，空表与省略相同。合并默认策略与逐盒文件后，如果开发仓库清单为空
（例如没有默认策略，且本盒文件没有 `github` 表、只写 `version = 1`、省略 `repositories`
或显式写 `[]`），就不向本盒签发用于开发仓库的 App token。
空 TOML 文件缺少版本，报错；无法读取的文件也报错，不能当作没有授权文件。
逐盒文件与默认策略都只接受表中定义的字段，包括 `agent_policy` 在内的其他键均拒绝。

GitHub 清单沿用[已有授权边界](box-design.md#app-的权限和仓库范围)：宿主按当前
清单、目标仓库和用途检查授权，再选择获准 App 安装并缩小 App token 范围。盒子文件只声明开发
仓库和额外只读权限。App 安装的授权上限、installation ID、token 和私钥不写入盒子文件。
格式检查通过，表示配置符合本页的字段、类型和名称规则；实际安装与凭据服务仍须单独
接入和验证。

每个盒子都能向 agent-policy 创建授权申请 issue。宿主为此单独提供仅限该仓库、只有
Issues 写权限的 App token，开发仓库清单为空时也可领取；该用途不授予策略仓库的代码
读写权限。公开贡献 PAT 的启用盒子和范围另由人选择，不从开发仓库清单推导授权。
全局偏好和 skills 始终按共用设计提供；新增、清空或删除本盒授权文件或默认策略都不
改变它们的分发内容。

多个来源声明同一盒子或各自声明 `_default.toml` 时报冲突，不取授权并集或按处理顺序
覆盖；一个来源的默认策略可以对另一个来源声明的盒子生效。宿主自己的全局安装继续沿用
[现有用法](../../skills.md#用法)。

## 盒子策略格式检查怎样接入

维护一份 `pylon.policy.box_policy` 实现，由 skills 的同步入口、独立校验命令和
`box-manager` 共用。解析只用标准库 `tomllib`，校验不启动服务，也不执行来源里的脚本。

- **固定输入。** 同步入口读取已经核对批准的同一提交中的 Git tree 和 blob，不先
  checkout 新文件，也不重新解析可能已移动的 `origin/main`。独立校验入口可读待审
  工作目录；两种读取方式调用相同的字段检查。
- **完整检查。** `boxes` 可以不存在；存在时必须是目录，其中只允许普通 UTF-8
  `<盒子名>.toml` 文件和可选的 `_default.toml`。链接、子目录、其他文件、无效编码或
  TOML、未知键、错误类型以及默认策略与逐盒文件之间的冲突均拒绝。不把读取失败当作
  无策略，也不读取来源外的内容。
- **更新失败。** 默认策略有误、任一逐盒文件有误或与默认策略冲突时，`pylon skills update`
  拒绝该来源的整个候选提交，保留上一版受管副本、链接与 hook。
- **运行时复核。** 读取已生效来源时，如果 `_default.toml` 本身有误，服务会拒绝所有继承它的
  盒子的新授权请求。如果逐盒文件有误或与默认策略冲突，服务只拒绝该盒的新授权请求。
  已经生效的内容保持原样，沿用[运行时边界](box-design.md#生效前检查)。
- **错误输出。** 报告来源名、文件名、字段和拒绝原因，便于人改 PR；不回显整个策略
  文件或凭据。校验不联网验证 App 安装或仓库是否存在。

来源批准和格式检查通过后，宿主更新受管副本。创建或启动盒子时，`pylon.box.snapshot`
从已接受的来源构建或复用所有盒子共用的只读 agent 策略快照，并维护本盒 HOME 中的偏好
与 skill 链接。版本切换与入口冲突处理见[家目录初始化设计](home-init-design.md#agent-策略怎样提供)。
凭据服务另行检查资源授权，定时同步、通知及运行中应用授权的进度见 [TODO](TODO.md)。

从 `github.repositories` 移除仓库时，也要删除所有引用它的 `github.permissions` 条目。
同一来源可以在一个提交中完成。若 `boxes/_default.toml` 和 `boxes/<盒子名>.toml` 分属不同来源，
先删除逐盒文件中的引用，确认宿主已同步，再从默认策略中移除仓库。顺序相反会导致格式检查失败，
宿主仍沿用旧授权。

运行中仓库清单从 A、B 改为只有 A 后，A 仍可领取 App token，B 停止新签发和续签。
清空或删除逐盒文件不会撤销默认授权。凭据服务每次向盒子返回 App token 前，都重新
检查当前授权，包括使用缓存时。已发出的 App token 最多继续有效一小时，沿用
[已定撤销方式](box-design.md#宿主怎样提供-app-token)。执行结果须说明新签发是否已停止、
仍有效 App token 的期限和失败原因，不能只凭格式检查就宣称撤销已经完成。

## 实现时的验收

在独立临时仓库和 HOME 中验证，不更新宿主真实来源或调用真实凭据：

| 场景 | 预期结果 |
|---|---|
| 合并默认与逐盒策略后开发仓库清单为空（无 `boxes`、无默认策略也无本盒文件、仅版本字段、空 `github` 表或空清单） | 均不签发用于开发仓库的 App token；盒子仍可创建授权申请 issue，共用全局 agent 策略分发仍可用 |
| 只有 `_default.toml`、盒子没有自己的文件或有自己的文件 | 默认授权对每个盒子生效，逐盒授权追加；凭据、共享路径和网络放行都继承默认授权 |
| 示例策略、大小写不同的合法仓库名 | 格式检查通过，仓库名转为小写后匹配 |
| 默认策略为仓库授予 `checks: read`，逐盒文件为该仓库追加 `statuses: read` | 本盒仅在该仓库的开发用途取得两项只读权限。未配置的仓库沿用基础开发权限，权限申请用途仍只有 `issues: write`。 |
| `github.permissions` 引用清单外仓库、重复授权、指定空仓库表、未知权限或写权限 | 工作目录、Git 提交与独立命令检查均拒绝，不回显仓库名、未知权限名或输入值。 |
| 签发期间撤销单项权限，或返回的权限比请求多、少或级别不同 | 凭据服务拒绝交付。GitHub 自动附带的 `metadata: read` 允许保留。 |
| 未知键（含 `agent_policy`）、错误版本或类型、`github.repositories` 中的重复仓库/URL/宿主路径/通配符，以及 `shared_paths` 中的非法模式/保留路径/重叠路径 | 明确拒绝，不忽略字段或部分采用授权 |
| 默认策略与逐盒文件重复仓库、重复网络规则、重复或嵌套共享路径 | 明确拒绝，不覆盖、不去重 |
| `boxes` 为普通文件或链接，目录内含链接、子目录、其他文件、无效盒子名、无效编码或 TOML | 明确拒绝，不读取来源外的内容 |
| 任一盒子配置错误、默认策略配置错误或读取失败 | 不把候选提交应用到宿主，保留来源的上一版受管副本、链接和 hook；运行时复核按逐盒拒绝规则另验 |
| 检查期间远端或工作目录发生变化 | 同步只使用检查过的提交，或在本地状态变化时停止 |
| 多来源声明同盒或各自声明默认策略 | 报冲突，不合并权限 |
| 新增、缩小、清空或删除逐盒清单，以及修改或删除默认策略 | 凭据服务合并默认与逐盒清单后按当前范围接受或拒绝新请求，缓存也须复核；清空或删除逐盒文件不撤销默认授权；已发 App token 的期限单独报告，共用偏好和 skills 保持一致 |

实际 App 安装、仓库、PAT 获准盒子、SSH 目标和主机路径仍由人按任务选择；格式定义
不替代真实接入授权，也不把真实目标写成 pylon 的硬编码。
