# 盒子的设计

盒子是 agent 工作的地方：一个长期存在的容器，coding agent 和它用的 Podman 都在里面，
每个盒子对应一件事。设计从 uraj 的 [v2 README][uraj-v2] 按节迁入并讨论，原始讨论和
原型上下文保留在那里；迁移和讨论的进度见 [TODO](TODO.md)。

## 盒子怎么起

盒子由盒子管理服务 `box-manager` 直接调 rootless Podman 起（11/27），rootfs 换成
Guix 的：一个几乎空的目录，只读挂 `/gnu/store`，软件全部来自一个 Guix profile，不用
Fedora 镜像。原型和实测见 uraj 的
[box-prototype-design-20261115][box-prototype]：嵌套 Podman 跑得起 Postgres 这类切换
UID 的镜像，盒子里访问发布的端口是透明的。

为什么不直接用 Guix 容器当盒子：

- 非特权的 `guix shell --container` 和 `guix system container` 只往 `uid_map` 写自己
  一个 UID，盒子里的 Podman 拿不到 subordinate ID，切换 UID 的镜像跑不起来。
- 补上 `newuidmap` 的启动器只能做成主机侧的长期服务（会话里用不了 subordinate ID，
  会话结束还会杀掉盒子）。再加上 exec 和 stdio、cgroup 委托、pasta、空闲回收，就是在
  重写 rootless Podman 的外层。
- `guix system container` 以 root 运行时，盒子里就是真 root，太宽。

原型里定下的做法：

- `newuidmap`、`newgidmap` 要 file capability，setuid 副本写 `uid_map` 报 EPERM。
  `/gnu/store` 里的文件不能带特权位，所以启动时由盒子里的 root 复制到 tmpfs 再
  `setcap`，不需要主机 root。
- 盒子的 PID 1 要用会回收孤儿的 init（`podman run --init` 或盒子里的主管进程）：Podman
  起的 pasta 会 fork 到后台成为孤儿，不回收就留成 zombie，见 uraj 的
  [pasta-zombie-debug-20261115][zombie-debug]。
- 盒子里有主机的 Guix daemon，agent 在盒子里装包、重新加载 manifest 不用申请授权。
  代价：Guix daemon 在主机上下载，绕过盒子的网络限制；接受这个风险，不给盒子单独做
  store。
- 每个盒子默认有 Podman（11/27）：盒子有一段 subordinate ID、放宽的 seccomp 和
  `/dev/fuse`。

还没做：盒子的 seccomp 基础规则仍从 Fedora 镜像取，要换来源；盒子 rootfs 里的
`/etc/subuid`、`/etc/passwd` 等要归盒子里的 root，原型里归 agent 自己的 UID。

## 网络

- 盒子不能访问主机回环，也不能访问内网；公网和 Paseo relay 放行。
- 做法：pasta，加盒子 netns 里的 nftables。规则由盒子管理服务设，运行中可改；不换
  bridge。

为什么：

- 默认 pasta 下，盒子连不到主机上只监听回环的服务，包括主机的 Paseo daemon；但主机上
  监听所有地址的服务经 `169.254.1.2` 能连到，局域网也通（uraj 的
  [box-network-measure-20261115][network-measure]）。所以只靠 pasta 不够。
- pasta 本身不能按目的地址过滤，原来以为要换 bridge 加 root 侧接 veth。实测
  （uraj 的 [grants-measure-20261115][grants-measure]）发现主机用户不用 root 就能进盒子的 netns
  设 nftables，规则生效后主机端口连不上、公网和 relay 照通，盒子里的 agent 改不了规则。
  所以留在 pasta。

还没测：内网网段的规则（测试目标本来就不响应，规则写法和 `169.254.1.2` 那条一样）；
嵌套容器经盒子里的 pasta 出网是否同样受这些规则约束（按理是）。正式实现对 TCP 用
`reject with tcp reset`，让程序立刻失败，而不是等超时。

## 文件怎么进盒子

- 一个盒子可以放多个仓库，不限一个 workshop（12/01）。仓库统一 clone 进去，支持代码
  托管平台的 Git 远端 URL 和本地仓库路径；建盒子时和运行中都能加入仓库。
- 本地 clone 用 `git clone --no-hardlinks --dissociate`，建立独立的 `.git`，不硬链接宿主
  的对象文件，也不借用宿主对象库；暂不做目录复制或 reflink 导入（12/01）。
- 本地已提交、尚未 push 的当前提交可以带入；未提交、未跟踪及被忽略的工作文件不随
  clone 带入。需要带入的改动先提交，不要求先 push（12/01）。
- 远端 clone 使用相应仓库的读取授权，公开仓库只读 clone 不用申请。本地来源要明确源
  目录和盒内目标；初次接入主机目录由人确认，导入过程只读访问来源及所需 Git 数据。
  所需挂载、linked worktree 的公共 Git 目录和 UID 映射在第 3 步验证。
- [本地 clone 实测](local-clone-measure-20261201.md)已验证从 linked worktree 得到独立
  仓库，移除来源后 `git fsck --full` 通过；正式服务及真实盒子接入尚未实现。
- Git 在盒子内或受限导入环境中以普通 agent 用户运行；主机不在盒子里的仓库上运行 Git。
  盒内 `.git` 可写，仓库与宿主来源各自独立，后续改动经远端 push、fetch 交换。
- agent-policy 不在盒子里另行 clone；agent 缺权限时向它提 issue，流程见“运行中改授权”。
  主机仍保留用于校验和生效的策略检出，偏好和 skill 继续按已有机制分发。
- 路径沿用主机的 layout：仓库放在和主机相同的绝对路径，HOME 也是同一路径。HOME 是合成
  的，只放声明过的东西。
- worktree 用盒子里 Paseo 建的（11/27），一个 session 一个；删盒子时一起删。

仓库列表放在盒子的创建配置或显式添加仓库的请求里，与 agent-policy 中的授权策略分开。
字段示例如下，完整请求格式仍待定：

```toml
[[repositories]]
source = "https://github.com/wenxin-wang/pylon.git"
target = "~/src/pylon"

[[repositories]]
source = "~/src/other"
```

`source` 为 Git 远端 URL（HTTPS、SSH 等 Git 远端写法）时做远端 clone；为本地绝对路径
或 `~/...` 时做上述本地 clone。本地来源可以省略 `target`，默认用展开后的来源绝对
路径作为盒内目标，沿用主机的 layout，不必重复填写（12/01）。远端 URL 本身不包含
本地目录，示例仍显式给出 `target`。

本地 `source` 和 `target` 都允许用 `~` 或 `~/...` 代替具体 HOME 路径。由管理服务按
盒子所属人的主机 HOME 展开，盒内合成 HOME 沿用同一路径；不取服务进程或初始化 root
的 HOME，也不交给 shell 展开。展开后的绝对路径用于授权检查和确认摘要，省略目标
不省略本地来源的授权。其他相对路径和 `~其他用户` 暂不支持，无法识别的来源拒绝，
clone 失败如实报错。

本地 clone 后须核对 `origin`，让后续 push、fetch 指向需要的代码托管平台，不能保留为
临时的宿主来源路径；没有可用的 forge 远端时明确报告，需要发布前再补齐。

这份列表描述创建或添加时的输入；更改列表不自动覆盖或删除已经加入的仓库，生命周期
仍是显式操作。

为什么：

- 统一 clone，让 Git 处理 linked worktree 的仓库关系，减少手写目录复制与外置 Git 数据
  整理；接受只导入已提交内容。Git 2.55 的本地优化默认是对象硬链接，禁用后是普通复制，
  没有原生 reflink。选择独立对象库，代价是本地 clone 不享受 reflink 的空间和复制优化。
- 用 Paseo 的 worktree，少维护一套逻辑和代码。uraj 原来定的是 agent 自己建、不放在
  Paseo 的 worktree 根目录下，理由没有记下来；推测是当时还在比较路线 A，daemon 留在
  主机上，用它建 worktree 就成了主机在盒子的仓库上跑 git。路线 C 下盒子 daemon 的
  worktree 根目录在盒子里，这条理由不成立了。代价：worktree 在盒子 daemon 的
  `$PASEO_HOME` 下面，重建盒子要连它一起保留；`$PASEO_HOME` 本来就要保留 `server-id`。
  以后换掉 Paseo 时再重新考虑。

### 共享路径

有的目录不进盒子的仓库副本，直接把主机上的原目录挂到盒子里的同一路径，例如
traj-record 的 `instances`、`out`：

- 共享路径是盒子策略里的一类授权，写在 agent-policy 里。仓库里可以放一份默认清单，但
  只是建议。
- 下面不能有 `.git`，挂载前检查。
- 运行中追加，和其他授权一样改盒子策略，见“运行中改授权”。
- 多个盒子挂同一份时，要按 session 分子目录。

## 访问盒子里的服务

12/01 人明确：agent 提供的服务链接要能在宿主电脑和同一局域网的手机上直接打开，
人不用逐次手工配置端口转发。只转发到主机回环不能满足手机访问；第一版支持局域网，
手机在外网或移动网络下访问另行讨论。

- 按需转发：agent 启动本盒服务后，请盒子管理服务发布这个端口；管理服务分配主机端口，
  返回实际可用的访问 URL，agent 把这个链接交给人。端口号尽量和盒子里相同，冲突时
  另分一个，不覆盖主机或其他盒子的监听。同一局域网的电脑和手机使用主机局域网地址，
  例如 `http://192.168.1.10:43000/report/`；地址和端口以管理服务返回值为准。
- `127.0.0.1`、`localhost` 指打开链接的设备自身；盒内原始链接不能原样交给手机。
  发布链接保留服务所需的路径、查询和片段；若服务的重定向、资源或 WebSocket 地址写死
  了 localhost，agent 要配置成发布地址，并验证完整页面可用。盒子自己的 IP 也不能当作
  人可达的局域网地址。
- 保留只向主机 `127.0.0.1:<端口>` 转发的入口；这一范围 agent 可以自己开，不用确认。
  局域网发布限定在盒外配置的主机局域网监听地址，agent 只能请求发布本盒端口，不能
  自选主机监听地址或把接口当作访问其他主机的代理。所选局域网中的其他可达设备也可能
  访问发布的服务；本次不把端口开放到公网，也不开放主机或盒子的 Paseo 管理接口。
- 从局域网进入已发布的服务，与盒子主动访问内网是两个方向；保留“网络”一节的出站
  限制。转发的回包要能通过现有规则，具体规则与主机防火墙的配合在第 3 步实测。
- 做法（11/27）：能用 pesto 就用 pesto，不行就用 socat。
  - pesto：passt 带的客户端，能在运行中给 pasta 增删端口转发。`box-manager` 起盒子时给
    盒子的 pasta 传 `-c <控制 socket>`，回环转发用 `pesto -A -t 127.0.0.1/<端口>`，
    关掉用 `-D`；局域网发布改用选定的监听地址。盒子里和主机上都不用多跑进程。
  - socat：盒子里用 socat 把端口转成 `/run/box/` 下的 unix socket；`box-manager` 在主机上
    把它接到主机监听端口。代价：每个转发在盒子里有一个 socat 进程，`box-manager` 要为每个
    端口跑一个 TCP 到 unix socket 的转接。局域网发布时监听上述局域网地址。
- 转发由管理服务跟踪，关闭发布、停止或删除盒子时释放本盒监听，不影响其他盒子的
  转发；恢复或重新发布时，agent 重新取得当前链接。
- 以后再做：按域名分发 HTTP 的反向代理，以及从局域网以外访问。

Paseo v0.18.1 已有远端桌面浏览器代理，但[路由判定源码][paseo-browser-routing]明确对
`routed` 返回 `routed_unsupported`；[上游功能说明][paseo-browser-proxy-pr]也不支持
手机或外部浏览器。因此不能用它代替路线 C 的服务转发，也不能把 app 经 relay 连接
成功当作服务 URL 可达的证据。这里给人的局域网链接应能在普通浏览器中打开，不依赖
Paseo 的内置浏览器。

为什么：

- 建盒子时用 `-p` 发布、或者 pasta 的 `-t auto`，都不采用：运行中加不了，多个盒子的端口
  会冲突。
- pesto 从 passt 2026_05_07 起有（[Fedora 的更新说明][fedora-passt]、
  [pesto(1)][pesto-man]）。主机系统固定的 Guix（uraj 的 `env/guix/channels-lock.scm`，
  10/21 的提交）里 passt 还是 2024_12_11，没有 pesto；Guix 上游 10/24 升到了
  2026_10_02。`box-manager` 用的 Podman 和 passt 可以来自另一个 channel 版本的 profile，
  不用等主机系统升级。

还没测：Podman 的 `--network pasta:...` 能不能把 `-c` 传给 pasta。Podman 自己用 pesto
的地方是 rootless bridge 下的实验选项 `rootless_port_forwarder`
（[podman#28478][podman-pesto]），不是 pasta 模式。第 3 步做原型时测；测不通就用 socat。

### 服务访问验收

服务发布尚未接入真实盒子。第 3 步验证：

- 盒内服务只监听 `127.0.0.1` 时，agent 请求发布后，宿主电脑和同一局域网的手机都能
  从消息中的链接打开页面；不用人配置转发。分别核对页面资源、重定向和 WebSocket。
- 两盒同时使用相同盒内端口，主机端口冲突时正确另分，链接指向各自的内容；不覆盖主机
  已有服务。重复请求不积累监听，关闭、停止或删除后本盒监听释放，其他盒子仍可访问。
- 主机防火墙允许选定范围访问，盒子的内网出站限制仍有效；只向回环发布的服务不能从
  手机访问，未发布端口和 Paseo 管理接口不因服务发布而暴露。

## 盒子策略

- 放在 agent-policy 的 `boxes/<盒子名>.toml`，一个盒子一个文件（11/28）。没有文件的盒子
  只有默认授权。
- 写的是这个盒子的授权：SSH 目标、GitHub 令牌的范围、设备、网络放行、共享路径等，具体
  的键迁到各节时定。设备只写 `kvm` 这类名字，实际路径由 `box-manager` 在主机上查。暂不做
  共用授权，每个盒子把授权直接写在自己的文件里，真要复用时再加一种共用文件。
- 格式是 TOML，用 Python 标准库的 `tomllib` 读。严格校验：未知的键、类型不对都报错。
  校验代码在 pylon，主机上和 CI 里用的是同一份。
- 盒内 agent 不用 clone agent-policy 或直接改策略；需要授权就向 agent-policy 提 issue，
  说明本盒和所需权限，由人在盒外修改策略并批准。

### 生效前检查

agent-policy 的新提交要过两道检查才在主机上生效。做在 `bin/pylon-skills update` 里，
它本来就在维护 agent-policy 那份只跟 `main` 的检出：

1. fetch 之后，取本地检出到 `origin/main` 之间的提交。
2. 查批准：用 GitHub 的 repository activity API（`GET /repos/{owner}/{repo}/activity`）
   列出这段时间里 `main` 的每次变动（`before`、`after`、操作者、类型），要首尾相接覆盖
   整段，操作者都是仓库主人。
3. 查格式：用盒子策略的校验检查 `origin/main` 上的 `boxes/`。
4. 两道都过才快进，打出哪些盒子的策略变了，再让 `box-manager` 对运行中的盒子对账（见
   “运行中改授权”）；有一道不过，就保留上一版并报错。

触发（11/28）：每台主机上一个 Shepherd 定时器，每分钟用 `git ls-remote` 查一次 `main` 的
提交号，变了才跑完整的 `update`；没变就只让 `box-manager` 对账，它发现提交没变就什么都不做。
连不上网只记一行日志，下一分钟再试，网络恢复后自动补上。

`box-manager` 只读这份检出，不读人的工作副本（里面可能有没合并的改动）。它读策略时再校验
一遍兜底：某个文件不合格，只拒绝那个盒子新的授权操作，已经生效的不动。

agent-policy 里另有一个 CI workflow：checkout 公开的 pylon，跑同一份校验，PR 上显示
✓ 或 ✗。它拦不住合并，人看到 ✗ 就不合。

批准这一道等 agent 换成 GitHub App 身份后才有用：在那之前 agent 用人的 token，操作者
永远是人。所以和“agent 的 GitHub 身份”一节一起做。

为什么：

- 一个盒子一个文件：PR 的 diff 看文件名就知道动的是哪个盒子，`boxes/` 目录本身就是所有
  盒子权限的汇总，不用另外生成。
- TOML：标准库能读，不加依赖，也不用手写解析器；能写注释，`no` 这类字符串不会被当成布尔
  值。JSON 不能写注释；YAML 标准库里没有。
- 校验在 pylon，不在 agent-policy：策略里每个键都要 `box-manager` 去执行，加一个新授权，
  pylon 本来就要先改；只有一份规则，CI、主机上的检查和 `box-manager` 才不会对不上。
- 检查放进 `pylon-skills update`，不另写一个同步程序：偏好和 skill 带的 hook 也用人的
  权限跑，本来就该过同一道检查。
- 用 activity API：agent-policy 是免费账号下的私有仓库，用不了 ruleset 和分支保护（11/28
  读 ruleset 接口，GitHub 回答要升级 Pro）；activity API 在这个仓库上能用（11/27 试过，
  最近 5 次都是人的 `pr_merge`）。App 合并 PR、直接推 `main`、force push，操作者都是
  App 的 bot，都会被拦下。
- 格式也在每台主机上查，不只靠 CI：写错的策略到不了主机，上一版保留着，盒子不会突然
  用不了。
- 定时查，不用推送：定时器本身没有任何权限，检查都在 `update` 里，所以怎么触发都不影响
  安全，选最简单的。GitHub webhook 要主机能被访问到；经 Paseo relay 叫醒主机上的监听程序
  能做，但要写 relay 客户端、借用 Paseo 的公共 relay，断网时发来的消息还会丢，最后仍要定时
  查兜底。self-hosted runner 不行：同仓库的 PR 也会在 runner 上跑 PR 分支里的 workflow，
  等于让 agent 用人的权限在主机上执行代码。

代价：

- pylon 要先支持新的键，策略才能用；CI 用 pylon `main` 上的版本，主机上用本机装的那份。
- skills 模块要调用盒子策略的校验代码，这段代码至少是“能管”级；`box-manager` 大概率是
  “能讲”级，所以实际不抬级别。skills 模块多调一个 GitHub API，`update` 还会改运行中盒子的
  授权，做的时候更新它的影响范围。
- agent 暂无 Workflows 写权限，不能发布新的 CI workflow 内容；仍能修改校验代码和被 CI
  调用的脚本，检查是否被削弱要由人读 diff。主机上的检查跑的是本机的 pylon，不受影响。
- 合并就是唯一的关口：人不再自己跑 `update`，偏好、skill、hook 和盒子策略合并后一分钟内
  就到了所有主机上。
- 检查失败只记在日志里，有了通知通道才会推给人。
- 每台主机的 Guix Home 要加一个定时服务。
- 没核实：activity 记录保留多久，文档没写。查不到时，人可以在检出里手动快进来放行。

以后：

- 生效时推送通知，等有了通知通道再做。
- 有 pylon 不读、只属于 agent-policy 的检查（例如偏好或 skill 的写法）时，让 `update` 在
  批准通过后顺带跑 agent-policy 里的检查脚本。
- 同一流程以后可以接主机上的自动部署（Guix、agent-policy）：拉 `main`、查批准、跑检查，
  最后一步从快进检出换成部署。

## 运行中改授权

- 盒内 agent 需要权限时向 agent-policy 提 issue（12/01），说明盒子、目标资源、所需权限和
  用途，不在盒子里 clone 策略仓库。人在盒外改盒子策略，经 PR 批准合并；加、撤授权仍以
  这份策略为准，不另设授权确认卡片。issue 是申请，不是批准，关闭 issue 也不触发授权。
- 生效：生效前检查通过、快进之后，`pylon-skills update` 让 `box-manager` 拿新策略和每个
  运行中的盒子对账，缺的加上，多的撤掉（11/28）。`box-manager` 没在跑就跳过；没运行的盒子
  下次启动时按当时的策略起。
- 做法（uraj 11/15 定）：`box-manager` 以普通用户身份完成，不用 root。
  - 挂载：先进 rootless Podman 的 user 和 mount namespace（这里看得到主机路径），用
    `open_tree(OPEN_TREE_CLONE | AT_RECURSIVE)` 克隆主机目录，再进盒子的 user 和 mount
    namespace，`move_mount` 挂到目标路径；撤销用 `umount2(MNT_DETACH)`。
  - 网络：进盒子的 netns 改 nftables。
  - 凭据：走 socket，处理新请求时查当前策略，不用对账。已经交给盒子的 GitHub 安装令牌
    最多残留一小时，见“agent 的 GitHub 身份”。
- 撤销（11/28）：卸载、删规则立刻做，但已经打开的文件描述符收不回。`box-manager` 报告哪个
  盒子撤了什么、要彻底收回得重建盒子；重不重建、什么时候重建，由人定。
- 要 root 的操作（sudo、部署）不归 `box-manager`，交给[特权执行器](#审批通道和特权执行器)。
  审批通道已有原型，执行器还没有实现。

为什么：

- 只走 PR：策略在 agent-policy，人合并 PR 就是批准，再加一张卡片是重复的。
- 由生效前检查的最后一步触发对账：主机上“拉 `main`、查、生效”是同一个流程，以后接自动
  部署也是在这一步加东西。
- 不自动重建盒子：重建会打断盒子里正在跑的 agent。
- 不用 root 就够：uraj 实测（[grants-measure-20261115][grants-measure]），主机用户在
  运行中的盒子里改 nftables、增减挂载都成功；盒子里的 agent 没有特权，`nft`、卸载挂载、
  自己 bind mount 都失败，进不了盒子的 netns。

代价：

- 慢：要等 issue 被处理、策略 PR 合并，再等最多一分钟的定时器。临时授权的策略变更
  仍需一次加、一次撤。
  以后有了审批通道，可以再加限时的临时授权。
- skills 模块要知道 `box-manager`。
- 撤销收不干净，直到重建盒子。设备也一样。

还没测：uraj 实测时盒子由 `contained-podman` 起，进的是它的 user namespace；改成
`box-manager` 自己调 Podman 后，入口换成 rootless Podman 自己的 user namespace，按理是
同一个，第 3 步做原型时测。

## 设备

- GPU 每个盒子默认就有（11/29）：每个 `/dev/dri/renderD*`，加上 Mesa 找设备要读的
  `/sys/dev/char` 和这个设备自己的 `/sys/devices/...` 目录，只读。不给
  `/dev/dri/card*`、debugfs 和可写的 sysfs。
- 其余设备（例如 `/dev/kvm`）按盒子写进策略。运行中加、撤和挂载一样，见“运行中改授权”；
  撤销时把目标处的占位文件一起删掉。
- 盒子里的进程带上主机用户的附加组，内核按主机上的组检查设备权限：主机用户没有的权限，
  盒子里也没有。
- KVM 等 Guix system 那部分迁进 pylon 后再开（11/29），到时在主机配置里把用户加进 `kvm`
  组。在那之前，策略里写了 `kvm` 而主机用户打不开，`box-manager` 报错，不默默跳过。
- 资源上限（11/29）：每个盒子用同一组内存、CPU、进程数上限，数值第 3 步实测后定；策略里
  暂不加键，哪个盒子不够用了再加。做法：`box-manager` 以普通用户身份在 `/sys/fs/cgroup`
  下建子 cgroup，开 `cpu`、`memory`、`pids` 控制器，用 `--cgroup-parent` 交给 Podman。
- 真实 USB 设备现在不设计。用 adb 连网络上的 Android 容器算网络授权，不算设备。

为什么：

- GPU 默认给：大多数盒子都要用浏览器，没有 render node 时浏览器退回软件渲染
  （SwiftShader）。v1 也是每个会话都给，不能关。
- 不用 root 就够：uraj 实测（[devices-measure-20261115][devices-measure]），运行中挂进
  render node，盒子里读出了驱动版本；附加组带进了盒子；agent 自己 `mknod` 失败。
- KVM 晚开：用户进了 `kvm` 组，这个用户在主机上的所有进程都能用 KVM，不只是盒子；主机
  配置还在 uraj，先不改。

代价：

- 任何盒子里的 agent，包括被提示注入的，都能向 GPU 驱动发 ioctl、提交 GPU 任务：内核的
  攻击面变大，任务卡死时可能影响桌面。单用户主机上接受。
- 大的构建可能撞上限而失败，要调默认值，或者给那个盒子加键。

还没测：

- Mesa 实际用 GPU，实测只发了 ioctl；KVM 真正起虚拟机。
- 附加组怎么带：uraj 经 Podman 的远程 API 起盒子，`--group-add keep-groups` 不支持，用的是
  crun 的 annotation `run.oci.keep_original_groups=1`。`box-manager` 直接调 `podman`，
  按理 `--group-add keep-groups` 也行。
- 资源上限的做法：依据是 Guix 的 rootless Podman 服务让 `cgroup` 组拥有
  `/sys/fs/cgroup`（[Guix 手册][guix-podman]），没在主机上看过；Podman 上游也说，不经
  systemd 的 rootless cgroupfs 要手动配好权限（[podman#21578][podman-cgroupfs]）。

## Paseo 接盒子（路线 C）

每个盒子跑自己的 Paseo daemon，主机 daemon 用 Paseo 自带的 connected hosts 连各盒子，
app 只和主机 daemon 配对（11/15）。盒子里的 daemon 直接起 agent，git、终端、仓库脚本、
文件读写也都在盒子里做。

为什么选 C：daemon 留在主机、用包装程序把执行转进盒子（路线 A），会漏掉仓库脚本等
执行点，每次升级都要重新查；自写代理向 app 冒充一个 daemon（路线 B），则要跟着 Paseo
的协议维护路由和状态。C 复用上游的连接和 app，不用维护这两套东西，具体比较见 uraj 的
[路线调研][route-design]。

### 连接和身份

- 盒子 daemon 直接监听 `/run/box/paseo.sock`，主机 daemon 经这个 unix socket 连接
  （11/30）。`/run/box/` 每盒独立，主机 daemon 看得到各盒子的 socket，每个盒子只看得到
  自己的。
- 盒子 daemon 关 relay、不设密码。unix socket 连接不支持密码，访问控制靠 socket 和
  所在目录的权限。
- 盒子管理服务调 `paseo host add` 在主机 daemon 登记盒子，`sourceKey` 用盒子名来保证
  重复登记不多建一份；删盒子时 `host rm` 注销。盒子在 app 里是单独的 host，名字用盒子名，
  新建 workspace 时选这个 host（11/15 接受）。
- 重建盒子保留 `$PASEO_HOME`，包括 `server-id`、会话状态和 worktree；启动新 daemon 前
  删旧的 `paseo.pid`。主机 daemon 按 `server-id` 认出同一个盒子，PID 锁不删会把新进程
  当成旧 daemon，直接退出。
- 互联网访问的路径是：手机或桌面 app → relay → 主机 daemon → unix socket →
  盒子 daemon。app 到主机 daemon 经 relay 端到端加密，主机 daemon 看得到明文。
  connected hosts 的“一跳”指主机 daemon 到盒子 daemon；app 经 relay 连主机不算这一跳，
  所以不妨碍从互联网访问。限制的是到了盒子 daemon 后不能再转到下一个 daemon。

### agent 的状态和工具

人只需要 Paseo 直接启动的 agent，不需要在 Paseo 终端里手动启动 coding agent（11/30）。
这些 agent 的运行中、等待输入、完成状态和完成通知必须保留；状态来自 provider 的接入，
例如 Codex provider 处理 app-server 的 `turn/started`、`turn/completed` 事件，见
[provider 源码][paseo-codex-provider]。

终端里手动启动的 agent 另靠 hook 向本盒 daemon 的 `/api/terminal-activity` 报告状态，
`createTerminalActivityUrl` 只为 TCP 监听生成回调地址。这条路径这次不需要，因此盒子
daemon 直接监听 unix socket，不启用 `daemon.enableTerminalAgentHooks`，也不用为了它
增加回环 TCP 监听和 socat。依据见上游的 [bootstrap.ts][paseo-bootstrap] 和
[终端活动文档][terminal-activity]（11/30 核对 v0.18.1）。

agent 创建 workspace、管理 agent 用 `paseo` CLI 配合 skill，不依赖 MCP 工具
注入；上游的 [orchestration 文档][paseo-orchestration] 也明确 CLI 不依赖它。CLI 显式传
`--host unix:///run/box/paseo.sock` 指向本盒 daemon。只监听 unix socket 也不会给 agent
生成 Paseo MCP 的 URL；这次接受这个限制。

### 权限边界

- 同一盒子里的 agent 彼此不设防。任何能连本盒 daemon 的进程，都能用 CLI 或 API 建
  agent、开终端、给别的 agent 发消息、回答同盒其他 agent 的权限请求。设密码也隔不开
  同用户进程，它们能读 daemon 的本地凭据。所以 Paseo 权限弹窗不能作为盒子授权或主机
  特权操作的批准；加授权走盒子策略 PR，主机特权操作走[盒外审批通道](#审批通道和特权执行器)。
- 盒子之间的隔离靠文件和网络边界：盒子只拿到自己的 socket，连不到主机回环和其他盒子的
  daemon，本盒也不登记其他 host。connected hosts 登记不给反向访问，“一跳”限制是额外
  的约束，不代替这些边界，见上游的 [connected hosts 文档][connected-hosts]。
- 主机 daemon 不跑 agent、不配 provider、不放项目（11/27）。它仍关在 Guix 容器里，只挂
  `~/.paseo` 和放盒子 socket 的目录；因为即使不配 provider，app 仍能让它开终端、跑 git，
  不关起来就等于给配对的 app 人在主机上的 shell。代价是继续维护这层容器服务。
  v1 退役后不留 agent 直接跑在主机上的那一档；以后真有要主机权限的需求，另起带特权的
  盒子，现在没有这种需求。登记由 `box-manager` 调 CLI 完成，主机 daemon 不用反过来找它。
- 盒子里的 agent 不经 v1 的 Paseo broker，盒子本身就是沙箱（11/27）。broker 在 v2 稳定后
  和 v1 一起退役，不迁进 pylon；它的共用 SSH agent 在迁 SSH 时另定。

### 实测和第 3 步的验收

uraj 的 [路线 C 原型][route-c-measure] 用 Paseo 0.15.4 验证了 TCP 加 socat、主机登记
盒子、重建后连回同一 `server-id`，以及桌面 app 里的 host 发现、workspace、终端、文件和
diff。测试主机 daemon 开了 relay，但记录没有确认 app 实际经 relay 还是本机直连。
原型没装 coding agent 和凭据，也没同时跑嵌套 Podman。
直接监听挂到主机上的 unix socket 还没测，原型的 TCP 加 socat 不能代替这一项验证。

第 3 步必须验证：

- 盒子 daemon 直接监听 `/run/box/paseo.sock`，主机 daemon 经挂出来的 socket 连接，
  盒子内 CLI 显式传 `--host` 能创建 workspace、管理 agent。
- 盒子里同时运行 Paseo daemon、真实 coding agent 和嵌套 Podman。
- 由 Paseo 直接启动 Claude Code、Codex，确认运行中、等待输入、完成状态经主机 daemon
  显示到桌面和手机 app，完成通知能收到。不能把 daemon 启动或终端能打开当成通过。
- 手机经互联网、确认实际走 relay，发现盒子 host、打开 workspace 和终端、收发 agent
  消息和权限请求；同时核对权限请求的手机显示。
- 手机推送登记到盒子 host，并能由盒子 daemon 经公网直接发出；原型没测推送。
- 删除登记后 app 里残留 host 怎么清，见[删除后的 app 记录](#删除后的-app-记录)。

## agent 的 GitHub 身份

自己的个人和组织仓库用 GitHub App 的安装令牌，私钥留在宿主上，盒子只拿一小时过期的
令牌；公开上游贡献用独立机器账号和公开仓库范围的 PAT（11/30）。v1 的凭据不改；这套
身份和盒子策略的生效前检查一起在 v2 做。

为什么：v1 的 agent 用人的 token，GitHub 上的操作者也是人，无法据此区分人合并的 PR
和 agent 自己推的提交。安装令牌的 API 操作记在 App 身上，人的批准才能由“生效前检查”
核实。这个区别来自请求使用的凭据，不来自 git commit 的 author 或 committer；后两者
可以由 agent 自己填写。[GitHub 的安装身份说明][github-installation-auth]确认操作归属 App。

### App 的权限和仓库范围

- App 装在人的个人账号或组织上，只勾 agent 要用的仓库。“安装”是人在 GitHub 上授权
  App 访问哪些仓库，不是在盒子里装软件。这个范围是可授权的上限，盒子的实际范围由盒子
  策略再限制。给新仓库安装 App 由人操作，改盒子策略不能代替安装。
- 开发仓库使用 Contents（推代码）和 Pull requests（提 PR、审查）写权限；向 agent-policy
  申请授权另需 Issues 写权限（12/01）。不给 Workflows，暂不支持 CI 编辑；遇到实际需求
  再讨论，不自动扩权。不给 Administration，不让 App 修改仓库设置或分支规则。权限的
  含义见 [GitHub 权限文档][github-app-permissions]。
- 每盒列出能拿令牌的仓库，运行中新增私有仓库或写权限走盒子策略 PR（11/30），和其他
  授权用同一个流程。清单写在盒子策略的 `github.repositories`，每项是 `owner/repo` 全名；
  没有这一项或清单为空，就不签发开发仓库令牌。公开仓库的只读 clone 不需要 GitHub 凭据，盒子
  已放行公网，不用为此申请授权。
- 每个盒子都要能向 agent-policy 提授权申请 issue，无须先取得该仓库的代码读取或写入
  权限。主机为这个用途单独签发限定该仓库、只含 Issues 权限的安装令牌，不混进开发仓库的
  代码令牌，也不给 Contents 或 Pull requests 权限。此用途与 `github.repositories` 的开发
  仓库清单分开，不能因开发清单为空而堵住权限申请。GitHub 的
  [创建 issue 接口][github-issues]要求 Issues 写权限；公开贡献 PAT 不能访问这个私有仓库。
  具体凭据接口在实现时核对，不因此在盒子里 clone agent-policy；主机仍只接受人的批准。
- 主机特权操作的审批页仓库不向盒子发写令牌（uraj 11/16），见
  [审批通道和特权执行器](#审批通道和特权执行器)；执行器与 sudo 审批程序的关系仍待讨论。

人的其他组织里的私有仓库，沿用同一条 App 授权路径：

1. 由组织 owner 安装或批准 App，选 Only select repositories 并勾选所需仓库；不需要把
   公开贡献的机器账号加成协作者，也不扩大 PAT 到私有仓库。GitHub 允许同一个 App 安装在
   个人账号和多个组织；仓库管理员是否可自行安装取决于 App 权限和组织限制，见
   [安装要求][github-install-app]。
2. 复用同一个 App 跨账号安装时，App 的安装范围需选 Any account。Only on this account
   只能安装在拥有 App 的那个账号上，即使其他组织也由同一个人拥有也不例外。GitHub 将
   前者称为 public App；它允许别人安装这个 App，不会使已授权的私有仓库公开，也不要求
   上架 Marketplace。见 [App 的安装范围][github-own-app]和[可见性说明][github-app-visibility]。
3. 把 `组织名/仓库名` 加入对应盒子策略的 `github.repositories`，经人的策略 PR 批准后
   才给该盒子签发令牌。组织里安装 App 不会自动授权所有盒子。

不同个人账号和组织的安装各有 installation ID。宿主根据目标仓库找到对应安装，并按当前
盒子策略缩小仓库范围；跨组织不能把一枚安装令牌当成通用令牌。Git credential helper 和
gh 的取凭据逻辑须按目标仓库选择安装，见 [令牌签发说明][github-installation-token]。

### 宿主怎样给盒子令牌

沿用 uraj 11/16 的做法，由 `box-manager` 持有宿主上的 App 私钥，向 GitHub 换安装令牌，
经每盒独立的凭据 socket 交给盒子。私钥由宿主的 SOPS 秘密管理提供，不挂进盒子。请求来源由
挂给哪个盒子的 socket 决定，不信请求里自报的盒子名。

开发仓库令牌每次签发都读当前生效的盒子策略，显式指定仓库和权限；没有授权或清单为空
就拒绝。申请权限的 issue 用途按上面的独立范围签发；两种用途都不省略参数来退回整个
安装的范围。GitHub 允许签发时缩小安装令牌的仓库和权限，不能扩大到
App 没有的范围，令牌一小时后过期，见 [GitHub 的签发说明][github-installation-token]。

盒子里的 Git credential helper 和 gh 调用凭据 socket 取令牌，过期后重新取，不把令牌写进
远端 URL 或持久配置。具体怎样给 gh 续签，在第 3 步实测；不能靠启动时设一次环境变量，
那样一小时后就失效了。

撤销只停止签发和续签，已经交给盒子的令牌最多继续有效一小时（11/30）。运行中的策略
缩小后，新签发的令牌按新范围给；旧令牌等它自行过期。选择这个方案是因为实现简单，
不用在宿主上持久保存每枚令牌并管理主动吊销。代价是接受这段残留时间，不能承诺立即收回。
GitHub 虽有 [主动吊销接口][github-revoke-token]，本方案暂不使用。

### main 和 Actions secrets

支持 ruleset 的仓库，`main` 要求 PR 和人工代码所有者批准（11/30），绕过只给人，App
不在绕过名单里。只要求普通“一次批准”不能保证批准来自人：[普通批准规则][github-required-review]
接受有写权限的 reviewer，App 的 Pull requests 写权限允许[提交 APPROVE][github-create-review]，
Contents 写权限又允许调用[合并接口][github-merge-pr]。

按这些官方规则可推断：同时拿到两种凭据的盒子，可用公开贡献账号 fork 人的公开仓库并
提 PR，再用 App 批准、合并；机器账号不需要本仓写权限，App 也不需要绕过规则。这条路径
尚未用真实 App 实测。“agent 不合并”在普通 ruleset 下仍有行为约束的成分，不能只给
免费私有仓库标这项限制。

人工必审的配置（11/30）：把所有文件（包括 CODEOWNERS 自身）只指定给人或纯人工团队
作为代码所有者，开启代码所有者必审，并在新提交改变 diff 时取消旧批准。逐仓库配置后，
须验证下面列出的双身份场景。GitHub 使用目标分支的 CODEOWNERS，且任一匹配所有者的
批准即可满足规则，因此不能把 agent 身份列为
可满足批准的所有者，也不能只加文件而不开必审规则。见 [代码所有者说明][github-codeowners]。

免费账号的私有仓库用不了 ruleset（[套餐限制][github-rulesets]）。这些仓库里“agent 不推
main、不合 PR”仍是行为规则，安装令牌在技术上有写权限；agent-policy 靠主机上的 activity
检查拒绝 App 造成的变动，已经在“盒子策略”一节定下。这只能防止策略生效，不能阻止
GitHub 上的分支被改，也不能保护其他仓库的 `main`。

12/01 人决定先接受这些残余权限风险，沿用当前 GitHub 路径；集中发布和换平台的复杂
方案[以后再讨论](README.md#以后再讨论)，已定的人工必审和禁写 CI 继续保留。

暂不支持 CI 编辑，App 不给 Workflows 权限，公开贡献 PAT 也不给 `workflow` scope
（11/30）。原因是当前没有明确的 CI 编辑需求，先保留较小的权限范围。把新建或修改的
`.github/workflows/` 文件推上 PR 分支也需要这项权限，不存在“仍能正常提 CI PR，只限制
合并”的承诺；GitHub 的[文件写入接口][github-contents]和[更新分支引用接口][github-refs]
列出了这项额外权限。

只禁写 workflow 不能保证 secrets 对 agent 不可见：已有 CI 可能执行 agent 可改的构建或
测试脚本，若这些任务拿到 secrets，同样能把它们带出去。接入实际仓库时检查已有 CI；
有 secrets 的仓库沿用受保护 environment 的方向，要求人审批，或只允许受保护的 `main`
使用，不放任意分支可用的仓库级 secrets。GitHub 的 [Actions 安全说明][github-actions-security]
也把仓库写权限视为能读仓库 secrets。

仅限制 environment 给受保护 `main` 使用，也不能替代人工批准：若 `main` 只用普通
“一次批准”，上面的双身份路径仍可能把未获人批准的代码带进可用 secrets 的分支。依赖
这条分支边界前，须验证它的人工必审规则对所有 agent 身份都有效。

environment 保护有套餐前提：[GitHub 文档][github-environments]说明，免费账号的私有仓库不能用
environment secrets；Pro 的私有仓库能限部署分支，但 required reviewers 仍只对公开仓库
提供。启用 App 前须逐仓库确认保护可用；不满足的仓库，怎样处理 secrets 再给写权限，
仍是待定项，不能照搬“放进 environment 就安全”。限制部署分支还须核对 workflow 执行的
代码来源；受保护分支里的 workflow 若执行未审的 PR 代码，仍可能泄漏 secrets，见
[Actions 安全说明][github-actions-security]。

### 给别人的仓库贡献

安装令牌只覆盖 App 已获授权的仓库，不能当成旧 `world` 档那样通用的用户凭据。GitHub 的
[fork 接口][github-forks]支持安装令牌，但要求 App 在来源账号有源仓库权限，在目标账号
能访问全部仓库；不能据此认为它能任意 fork 上游项目。

公开贡献用专用机器账号，自动 fork、开 issue、提 PR（11/30）。开 issue 不需要先 fork，
[issue 接口][github-issues]允许有读取权限的用户创建 issue，但凭据仍须能在该仓库操作，
给安装令牌加 Issues 权限不能扩大安装范围。

自己的仓库继续用 App；对外贡献的机器账号只给 `public_repo` scope 的 classic PAT，
不给 `repo` 或 `workflow`，不给账号人的仓库写权限。GitHub 的 [scope 说明][github-scopes]
把 `public_repo` 限在公开仓库；私有仓库走上面的 App 授权路径。
[PAT 文档][github-pats]目前把向非成员的公开仓库贡献列为 fine-grained PAT 的限制，不能
直接认为换成 fine-grained 就能覆盖这些操作。

这条路径使用普通用户身份，agent 可通过常规 Git 和 gh 完成公开项目的 fork、推分支、提
PR、开 issue，无需每次由人 fork。只把人的 token 缩到 `public_repo` 仍会覆盖人有写权限的
公开仓库，并把操作记在人身上；独立账号才把这部分身份和人的批准分开。成本是人一次性
创建账号和 PAT，并管理到期、撤销；PAT 没有安装令牌的每盒仓库限制和一小时自动过期，
仍可在任意公开项目发言，不能直接套用 App 的授权承诺。

PAT 留在宿主，只给获准使用公开贡献身份的盒子取用，哪些盒子获准在第 2 步的边界清单中
明确；不作为所有盒子的全局环境变量。命令按目标仓库和操作选择身份；App 授权失败须
报告，不能自动换成人的 token。CI 编辑不在这条自动贡献路径的能力范围内。

### 候选：集中代码发布

12/01 人决定先接受上面现有 GitHub 方案的残余权限风险，保留已定的人工必审和禁写 CI。
本节候选、通过本地仓库部署各自分支、以及私有仓库换平台都留到以后讨论，不作为当前
实现或验收的前置条件；接受风险不授权 agent 直推 `main`、合并 PR 或部署服务。

11/30 人提出收紧大多数盒子的代码写权限：先把分支推到本地，再由一个相对特权的角色
发布远端分支和 PR。同时明确保留普通盒子只读访问其他 GitLab 仓库、自主开 issue 的
能力。下面是设计候选，还没有取代上面每盒取得 App 写令牌和公开贡献 PAT 的方案。

以后若采用这个候选，可让这个角色使用代码发布服务，写凭据只交给程序；即使由 agent
协调发布，agent 也只调用受限接口。把同一枚宽权限令牌转交另一个可执行任意命令的
agent，仍须依赖那个 agent 遵守“不合并”的指令，不能形成这里希望增加的技术边界。

| 操作 | 普通盒子 | 代码发布服务 |
|---|---|---|
| 读取远端代码 | 可以；公开仓库直接读，私有 GitLab 仓库按授权取只读凭据 | 按发布需要读取 |
| 开 issue | 可以自主发起；使用独立权限或受限接口 | 不要求与代码发布绑定 |
| 推本地分支 | 只能推该盒子获准仓库的分支 | 读取请求指定的提交 |
| 推远端代码、建或更新 PR | 请求发布服务执行，不持有代码写凭据 | 只准目标仓库的工作分支和 PR；公开贡献可代做 fork |
| 直推 main、合并 PR、改保护规则 | 不提供 | 不提供相应接口；人负责合并 |

GitLab 的具体只读与 issue 授权，按目标实例的版本和能力选择：

- 支持[细粒度访问令牌][gitlab-fine-grained]时，按获准项目限定资源范围；Git 的
  [Code: Download 与 Code: Push 分开][gitlab-git-permissions]，只给前者。创建 issue 对应
  [Work Item: Create][gitlab-rest-permissions]，它还涵盖部分讨论等创建操作，不能说成
  仅有单个 issue 接口的权限。所需读取权限、Git 和 CLI 的实际兼容性仍要实测，不给代码
  推送、合并和管理权限来绕过兼容问题。
- 不支持时，给盒子 `read_repository` 凭据用于 clone/fetch，开 issue 走宿主持有凭据的
  受限接口，调用时核对盒子和目标项目。传统 `api` scope 很宽，不能为了开 issue 就把
  它作为只读凭据交给盒子，见 [GitLab scope 说明][gitlab-token-scopes]。

这两条都不需要人先 fork 才能开 issue。新增私有仓库的读取或 issue 授权仍走策略 PR；
公开仓库只读 clone 不增加审批。令牌期限和撤销按实际 GitLab 凭据设计，不能套用 GitHub
安装令牌的一小时约定。

本地接收仓库由独立服务拥有，只向盒子开放 Git 协议，不把仓库目录可写挂进盒子。Git
接收时会执行服务端 hooks（[git-receive-pack][git-receive-pack]）；若盒子能改仓库配置或
hooks，发布进程就可能执行盒子写入的命令。接收进程与持有远端凭据的发布进程也应隔离。
宿主按盒子身份限定仓库和分支范围，不能信请求自报的盒子名。

发布请求固定目标仓库、目标工作分支和提交 OID，不接受任意远端 URL、Git 参数或 shell
命令；发布服务不检出、构建或执行提交中的代码与指令。策略须允许目标，发布的是请求中
确定的提交，避免等待期间分支移动后发布了另一份内容。测试仍在普通盒子里运行。

这把普通盒子的代码发布边界放到本地程序上，可作为继续使用现有平台的候选，代价是维护
接收与发布服务及其 Git/PR 适配。它不会缩小远端令牌本身的能力：若发布服务被攻破，仍
可能动用令牌原有的写权限；平台侧可用的人工必审和分支保护仍保留。

若选此方案，另验：两盒不能覆盖彼此本地分支；请求不能改目标、越权推 main 或调用合并；
提交确定后再改分支不改变发布内容；恶意 hooks、配置和仓库指令不会被发布进程执行；
普通盒子可读获准的私有 GitLab 仓库并开 issue，但不能通过 Git、文件 API 或其他写接口
修改远端代码。这里只核对了文档，尚未实现或实测。

### 还没实测

- 用真实 App 跑 HTTPS clone、fetch、push、gh 提 PR、读 CI 和审查；按实际 API 核对是否
  还缺读取权限，再由人定。其他私有仓库的 issue、Actions 日志等不能假定已有权限。
- 在盒子没有 agent-policy clone、开发仓库授权清单为空时，仍能提交权限申请 issue；
  该用途的令牌不能 clone、push 或提策略 PR。issue 提交或关闭不改变授权；人在盒外批准
  策略 PR 后，主机才校验并生效。
- 同盒内访问个人账号和不同组织的已授权仓库，按目标选择正确安装，只能取得相应安装中
  盒子策略已授权的仓库令牌。新 session 沿用盒子授权，不能要求人逐 session 配置。
- 连续工作超过一小时，Git 和 gh 能续取令牌；同盒不同 session 都可用，其他盒子的 socket
  和仓库令牌拿不到。
- 开发仓库未授权或清单为空时拒绝签发代码令牌；缩小策略后新的令牌范围正确，旧令牌过期后不能再用，
  也不能按旧范围续签。
- App 改 `main` 的 activity 操作者和“生效前检查”的拒绝；有 ruleset 的仓库另测推分支、
  提 PR 可用，以及直推 `main`、缺少规则要求的批准时合并被拒绝。普通批准数不代表人的
  批准。用公开贡献账号 fork、提 PR，再用 App APPROVE 并尝试合并，验证两种身份配合的
  完整路径；不能在人的在用仓库上做破坏性测试。
- 验证已定的人工代码所有者必审：双身份路径在缺少人的批准时合并被拒绝；人批准后新增
  改动须重新取得人的批准，CODEOWNERS 本身的改动也须过这道规则。再核对只允许 `main`
  使用 secrets 的边界，不能仅因分支名匹配就认为已有人工批准。
- 用无敏感值的测试 secret 验证环境保护；不能用真实 secrets 做泄漏测试。
- App 的 Workflows 权限和公开贡献 PAT 的 `workflow` scope 均未授予，不能发布新的 CI
  文件内容；普通代码 PR 仍可用。
- 公开贡献账号跑 fork、push、issue 和 PR，核对操作归该账号；不能直推人的仓库或访问
  未安装 App 的私有仓库。验证 PAT 到期和主动撤销后操作失败。

## 审批通道和特权执行器

盒子管理、授权和主机 root 操作分开处理，不能因为共用审批通道就共用执行权限：

| 请求 | 批准依据 | 执行方 |
|---|---|---|
| 增减挂载、网络、设备、凭据等盒子授权 | 人批准的盒子策略 PR，经生效前检查 | 用户级 `box-manager` 按生效策略对账 |
| 建删盒子、从主机本地来源导入仓库 | 盒外确认；审批通道做好前用主机终端 | 用户级 `box-manager`，不能借创建确认增加授权 |
| 需要 root 的主机操作 | 盒外批准；须支持范围内重复执行，具体授权机制见下方建议 | 独立于 `box-manager` 的特权执行器，在 root 一侧检查授权和执行 |

前两类的流程见[生命周期设计](#建盒子和删盒子)和[文件导入](#文件怎么进盒子)。人自己敲
sudo 的分级、PAM 和应急口令仍在 uraj 的 [sudo-tiers][sudo-tiers] 里讨论；本节只迁
v2 要共用的审批方式和执行器边界，不改主机 sudo 配置。

### 已定的审批方式

- 盒子生命周期和特权执行器共用盒外审批通道（uraj 11/15–11/16 定）。手机批准用
  passkey、[arbiter 静态页][approval-page]和 ntfy.sh；方向是“批准就是对请求内容 hash 的签名”。
  Paseo 可以发通知和链接，盒内权限弹窗不能作为人的批准。
- 请求放在静态页 URL 的 fragment 中；页面展示内容，计算原始请求字节的 SHA-256，
  用它作 WebAuthn challenge，再经请求指定的回复 topic 送回签名。主机以登记过的公钥
  核对签名、请求和页面来源。请求标识与有效期也属于被批准的内容，不能只签一句摘要。
- 展示分成宿主核实的事实（请求者、命令或摘要、内容 hash）和标明未核实的“agent 自述”
  （uraj 11/15 定）。复杂命令另开 PR，批准绑定具体提交和内容 hash，执行时使用这份代码，
  不能批准后再读可变分支或 agent 工作目录里的新内容；执行环境须另行明确。
- 页面使用独立域名，页面仓库不向盒子发写令牌。通知和回复可以经不可信的中转，
  但页面代码必须可信：它若显示一份内容、实际签另一份，签名不能保护人的判断。
  登记公钥、验签配置和执行快照也不能由盒内 agent 改写。
- uraj 11/16 接受请求内容明文经过 ntfy.sh，不加密；这不包括令牌、口令或私钥。
  11/17 定拒绝不签名，伪造拒绝最多使该请求失败；无效或畸形回复忽略，继续等到有效期。

为什么：不自建公网审批 server，手机打开通用静态页即可。通知可以走不同通道，批准
仍绑定同一份请求；代价是要维护页面、登记与验签，通知送达也要单独验证。fragment
不会随页面 HTTP 请求发给托管方，但页面脚本和承载完整链接的通知通道仍能读到它；
这不是保密机制，见 [RFC 3986][uri-fragment]。

WebAuthn 验签还要核对预期 origin、RP ID、challenge 和用户在场、用户验证标志，不能只
校验公钥签名。依据是 [W3C 的验签步骤][webauthn-verification]；原型覆盖了其中部分
检查，不等于完整协议和执行器已经验收。

### 执行快照与原型的边界

特权执行器负责保存请求、验签和执行，均在盒子不能改写的主机 root 一侧完成。它不把
root shell、sudo 凭据或主机管理 socket 交给盒子；`box-manager` 仍是普通用户服务。
审批通道没做好前，人在主机终端确认；不能回退到让 agent 自己输入口令或回答 Paseo
权限框。

11/17 的[原型代码][approval-prototype]以人的身份运行，不是 root 边界。它把 `argv`、
`cwd` 和可选脚本文本放进签名请求，`--exec` 却直接执行 `argv`，沿用当前 `PATH` 和环境；
`--script` 只展示脚本，没有让执行使用这份内容。因此有效签名并不证明后来运行的程序
和展示的一样，这个原型不能直接接成特权执行器。

### 用 store 产物准备代码和软件环境

uraj 11/17 的 [sudo 用法盘点][sudo-inventory]已经提出 System 部署的路径：普通用户先
`guix system build` 得到系统的 store 产物，审批绑定这个产物，并展示源码提交和 channels
锁文件的 hash；root 一侧只做激活和 bootloader 安装。同一记录还建议把常用脚本打包进
系统 profile。这是已有提议，尚未接入特权执行器，不能把它说成此前完全没有执行路径。

12/01 人提醒了更一般的方向：让 agent 把代码和所需软件环境都准备成 store 产物。
这能处理盒内软件依赖怎样带到执行方的问题，前提是运行所需的解释器、模块、工具和数据
都已显式打包，入口引用确定的 store 路径，不依赖 agent 的可写工作目录或临时 profile。
它不保证盒外具有盒内的文件系统、挂载、socket、设备或运行中服务，也不保证相同代码在
两种环境中产生相同效果。
产物入口引用依赖闭包，不要求把所有文件塞进一个目录。[Guix 的 gexp 和 `program-file`][guix-gexp]
可以生成带依赖引用的程序；uraj 的[运行时模块手册][guix-runtime-modules]也提醒，模块
必须纳入产物，单独构建入口而不执行它不能证明运行时依赖完整。

把旧提议推广到一般特权命令，作为本轮建议：

1. agent 准备命令实现、依赖和构建定义；复杂内容提 PR，以具体提交和锁定的 channels
   为来源。通过已有的主机 Guix daemon 在普通用户阶段构建，不让 root 求值盒内工作树。
2. 得到固定的 store 产物和入口，在明确列出的输入之外不依赖盒内环境；验证入口真的
   能执行并保留依赖闭包的 GC root，避免等批准时被回收。产物与获批源码、构建定义的
   对应关系要核实，不能只凭路径以 `/gnu/store/` 开头就认为已经批准。
3. 执行请求绑定来源盒子、目标主机、具体 store 产物、入口、参数和显式外部输入；附上
   源码 PR、提交、channels 和构建记录。人审代码与授权范围，签名批准具体执行对象。
4. 主机执行器检查产物确实由可信 store 管理、批准与来源相符、参数在范围内，再用确定
   的入口和环境执行。代码及软件依赖从同一个共享 store 取得，不重读 agent 的工作副本。
5. 软件或代码变化产生新的执行对象，重新匹配授权；是否能在某种能力中接受新产物，
   按该能力已批准的规则处理，不能自动继承上一个产物的许可。

这套方案固定代码和软件环境；目标机器的当前状态、设备、待操作文件及秘密仍是显式
外部输入，要由对应能力限定。秘密不写进 store 或审批链接。System 激活和 bootloader
的具体调用、一般命令的打包方式、源码与产物的对应校验，以及私有 PR 的手机展示仍需
原型验证。本轮只恢复旧记录并提出推广方案，没有实际构建产物或执行主机部署。

12/01 人指出，固定执行 binary 仍不能证明它来自获批 PR，而且软件环境之外还有文件
系统等运行状态。这是两个独立问题，不能用一次 hash 校验或执行日志合并解决：

- **源码与产物的对应。** store 路径、agent 自报的构建记录和产物内提交号都不足以认证
  来源。可验证的候选路径是在独立、受控的普通用户构建环境中，从获批提交、锁定 channels
  和固定的其余输入取得预期产物，执行侧只接受该构建路径确认的结果。仍须信任构建环境、
  工具链及所接受的二进制替代品；普通用户启动 Guix 这一点本身不够。重复构建比较可增加
  证据，但不能证明程序行为安全，来源认证也尚未实现。
- **运行时文件系统与权限。** 同一份程序读取不同配置、插件、符号链接或可写目录，
  仍会执行不同操作。作为代码加载的外部文件也要纳入获批实现，不能统称为可变数据而
  放行。需要固定内容的输入可另做不可变副本；必须变化的服务状态、设备和目标文件，
  则需限定允许的交互。还须由执行接口实际约束可见路径与可用权限，不能仅在请求里声明。

现有打包原型即使通过，也不验证上述完整边界。建议先按实现 v2 时盘点的一条真实宿主
操作，核对所需文件、可变状态、允许修改的目标与构建来源，再判断 store 入口适用到哪。
把任意盒内命令作为宿主 root 执行的通用方案仍未确定；临时请求可直接申请的决定不变，
但 PR 审阅不能自动覆盖未说明的运行环境。

### 共用审批与重复执行

12/01 人明确：支持重复执行，整体设计不希望人成为审查瓶颈；人的 sudo 入口与盒内
请求共用宿主审批、验签后端。来源和授权范围要分别核对，人的通用 sudo 授权不自动成为
盒子的授权。原型要用具体流程展示两类请求怎样提交、等待与取得结果，让人在实际使用时
核对交互和请求处理细节。

以下是机制建议，尚待人确认：

- agent 请求由宿主队列保存，用于异步等待批准、查询状态和取执行结果，不依赖人的终端
  一直等待。
- 队列是否共用，主要看等待、取消、恢复、优先级和故障隔离的需求。共用可复用存储、
  通知、状态查询和审计；分开便于独立处理人的终端取消与 agent 的长时间等待，但增加
  维护成本。建议先共用请求管理，按来源分组、限额和安排优先级；人的 sudo 退出怎样
  取消、agent 断线怎样保留请求，分别定义。是否需要拆服务在原型时验证，不作为权限边界。
- 人批准一份操作授权，列明主机、盒子、命令或能力、资源、参数范围、实现版本和期限；
  每次请求都核对这些条件。临时命令可以直接申请一次或限时授权，复杂的先提 PR，
  不必先新增一个长期保留的能力定义。
- 参数变化后重新匹配已批准范围：明确批准过的参数范围内可自动通过，超出范围时重新
  申请。脚本内容、执行位置或必要输入变化也要重新核对授权，不能只按命令名放行。
- 每次主动重复执行生成新的请求标识。旧执行请求或批准消息重放不触发第二次执行；
  可复用的是操作授权，执行请求各自只消费一次。授权可撤销，到期后新请求不能继续使用；
  不因新调用而自动延长。具体有效期和撤销时对运行中任务的处理仍待定。

例如（仅说明授权粒度，不新增实际权限）：人批准“盒子 A 在本次调试期间重启服务 X”，
以后每次重启自动通过；改成服务 Y、变更宿主执行代码或超出期限时才再请求批准。
能否让某种部署操作接受不同提交，须等该操作的输入检查和权限边界定清，不能提前按
命令名给任意新提交以 root 执行的权限。

参数必须每次核对。[polkit 官方规则文档][polkit-rules]也明确提醒，默认临时授权缓存
可能在同一动作的参数变化后继续放行；操作授权不能只按动作名字缓存结果。

12/01 人明确，能力定义、是否允许长期授权和具体参数的批准要分别处理：

- 能力可长期保留在清单里，让人知道已有这项操作；它可以要求每次批准，或只允许临时
  授权，不因此变成常驻免确认权限。允许长期授权的能力仍只在获批参数范围内自动执行。
- 临时需求可以直接处理。反思发现反复使用的命令，或人反馈审批太频繁时，再提出新增
  可复用能力或调整授权的建议，经人批准后生效；不能自动把临时许可变成长期权限。

建议能力清单同时展示用途、参数、允许的授权方式及各盒子当前获准范围，能区分
“已知但需逐次批准”和“本盒已获范围内授权”；清单和策略的具体格式仍待设计。

### 审计与部署

12/01 人接受第一版由宿主保存盒内不能改写的结构化执行记录，关联请求标识、来源盒子、
操作和资源、执行代码的提交号或 hash、批准或策略依据、操作授权标识、起止时间与结果；
自动放行和拒绝也留记录。默认记录经过筛选的元数据，不把完整
环境或可能带秘密的输出直接写入日志。用独立文件还是系统日志、保留和轮转方式，实施时
给出具体方案。

这类日志用于追溯已核实的执行对象、授权依据、目标和结果，不提供完整文件系统快照，
也不证明程序没有其他副作用。程序实际能读写什么，须由权限边界约束；若未记录或固定
某项运行时输入，就不能声称事后可重现或证明当时行为。

12/01 人明确需要部署支持。所需的实际部署行为、目标及权限，要在实现 v2 时根据真实
宿主操作盘点，再提出最小接口和授权供人确认；不要求在第 1 步凭空定完整部署清单。
前述范围内重复执行也要覆盖确认后的部署操作。凭据留在宿主，部署接口与已延后讨论的
集中代码发布、分支部署分开。

### 待定与验收提议

共用审批、验签后端已定，请求管理和交互细节仍待原型验证；store 产物执行方案也待验证。
尚需细化能力清单、授权范围和期限、撤销语义及审计存储；部署清单在实现时盘点，见
[README 待定](README.md#待定)。
共用通道不代表盒内可直接调用主机的免口令 sudo 白名单。

已有证据仅是 uraj 11/17 的[手机原型实测][sudo-tiers-progress]：Firefox 上登记、批准、
拒绝通过，但 ntfy 后台通知收不到；本轮没有重做手机实测。主机终端打印同一审批链接
是已有的兜底方向，手机不在时由人回到主机处理。正式接入时建议至少验证：

- 正常批准只作用于对应主机、来源盒子和请求；改命令、脚本、环境、工作目录或页面来源
  后不能沿用原执行快照的批准。过期、拒绝和已消费的执行请求不能执行，无效回复不会变成批准。
- 操作授权范围内的多个独立请求可重复执行，每次均有记录；换盒子、资源、实现版本或
  参数越界时拒绝。重复投递同一请求或批准只返回原状态，不重做操作；到期或撤销后不
  开始新的执行，也不能借重放旧批准重新建立授权。
- 批准后修改盒内脚本或 `PATH`，不能让未获批代码进入主机特权执行；长脚本取回内容
  不符 hash 时拒绝。把依赖盒内环境的命令打包为 store 产物，在不借用盒内 profile、
  工作目录和 `PATH` 的情况下执行，核对依赖闭包、来源对应和等待期间的 GC 保留。
  盒内不能改登记公钥、验签配置或 store 产物；未打包的运行时依赖应在测试中暴露。
- 临时命令无需先登记为长期能力；已知但不允许长期授权的能力仍需按要求申请。长期
  授权也核对参数，超出批准范围重新申请；反思或人的意见只能产生扩权建议。
- 生命周期确认只能触发获批的建删或本地导入，不绕过生效策略；主机服务和手机通知
  重启、断网后不误执行旧请求。真实手机验证通知与手动打开链接，分别记录证据。
- 用实现 v2 时发现的实际宿主操作验证部署入口：范围内的重复执行、越界拒绝和审计
  可对应到同一授权。具体操作与验收条件在盘点后补齐，不预设通用 root shell 权限。

## 建盒子和删盒子

授权声明式，生命周期命令式（uraj 11/15 定）：盒子策略写授权，建盒子、删盒子要显式
请求。策略文件的增删不等于建、删盒子；盒子里有未推送的提交、worktree 和 Podman 卷，
不能按策略目录对账时顺手删除。盒子的名字和运行状态存在主机侧，不要求人给每个
Paseo workspace 提 PR。

每个盒子对应一件事，可以放多个仓库，不限一个 workshop（12/01）。已有盒子里新建
workspace 沿用本盒授权，由 agent 自己建，不再确认。旧请求中的 area、topic、space
属性不再使用。

### 新建

- agent 可以请求新建盒子，但确认必须在盒外（uraj 11/15 定）。审批通道以后与特权
  执行器共用，做好之前由人在主机终端确认；人在主机上直接建盒子，不再另发手机确认。
  盒子里的 Paseo 权限框不能代替这个确认，原因见[权限边界](#权限边界)。
- 额外授权仍只走盒子策略 PR。创建确认只批准新建这件事，不能顺带批准请求中的挂载、
  设备或仓库写权限；管理服务只用已通过生效前检查的策略，没有策略文件就用默认授权。
  私有远端的 clone 要先取得相应读取授权；本地来源要单独列明源目录、所需 Git 数据和
  盒内目标，并由人确认。
- 批准后的流程按已定设计串起来：`box-manager` 起盒子，设置网络和挂载，按请求在盒内
  从远端 URL 或获准的本地来源 clone 仓库，起盒子 daemon，再向主机 daemon 登记 host。仓库也可以
  在盒子运行后加入；主机不在盒子仓库上运行 git，登记用盒子名作 `sourceKey`。

请求与确认摘要的具体内容仍是建议：每盒独立的管理 socket 确定请求来源，不信请求
自报的盒子名；请求带新盒子名、待加入的仓库列表及目的说明。每项用 `source` 写远端
URL 或本地路径及起始引用；本地来源的 `target` 可省略，默认与来源同路径，路径支持
`~/...`。摘要展示展开后的来源与实际目标、当前生效策略及其提交号，本地来源另列
核对过的源目录及所需 Git 数据，把 agent 自述单列。请求标识、
有效期、待确认请求上限及失败后的重试和清理方式，实施前仍需定清。

### 删除和恢复

- agent 只能请求删除自己所在的盒子，删别的盒子只能由人在主机上做（uraj 11/15 定，
  11/16 起对象从 workspace 改为盒子）。来源仍由本盒管理 socket 确定；盒内请求不能把
  目标改成别的盒子。
- 删除前检查盒子内所有仓库及 worktree 的未推送提交、stash、未提交改动、未跟踪文件，
  以及非空 Podman 卷和运行中的 agent（uraj 11/15 定）。检查在盒子里做；检查干净时
  一次确认，有内容时列出后仍可由人确认删除。检查失败或结果不全不能显示成“干净”。
- 删除先停盒子、清理本盒服务转发，在主机 daemon 上注销 host，再把状态和盒子专属数据放进盒子回收站，
  保留一个月后才清除，期间可恢复（uraj 11/15 定）。保留范围须覆盖仓库、worktree、
  合成 HOME、`$PASEO_HOME` 和盒子内 Podman 的卷等持久数据；主机共享路径的原件不删。
- 恢复沿用原来的 `server-id` 和会话状态，按重建流程去掉旧 PID 锁，
  并重新登记；启动时仍按当前生效策略授权，不因恢复而重新获得已撤销的权限。

一个月保留期是避免误删的缓冲，不替代删前检查；对没有 upstream 的本地分支、多远端
仓库及 Paseo 未登记的仓库，具体怎样找到并判断“未推送”还没实现，确认摘要要说明检查
覆盖范围。

### 删除后的 app 记录

主机 daemon 的 host 登记和 app 自己保存的连接是两份状态。核对 Paseo v0.18.1 的
[发现代码][paseo-host-discovery]，它遍历发现结果新增或更新连接，没有随登记消失而清除
旧连接；app 另有[删除 host 和连接的操作][paseo-host-remove]。因此 `host rm` 后不能承诺
app 里的旧 host 自动消失，也不能把残留记录当成盒子仍在运行。

12/01 人决定：第一版在 app 手动清理残留连接，验证可行后再考虑自动化。这样先复用
已有删除操作，不增加自动清理逻辑；桌面、手机的删除入口和恢复后的显示尚未实测，
第 3 步验证。以后若做自动清理，再验证不会误删独立的直连记录。

### 生命周期的待定项

- 创建请求和确认摘要采用哪些字段，失败后怎样重试和清理。A：采用上面的最小请求和
  摘要，让 agent 请求、人在主机确认，要实现请求标识、有效期和待确认队列；B：第一版
  只提供人的主机命令，agent 准备参数，少做请求队列，但每次要人操作。建议 A，沿用
  agent 代加的方向，具体字段和失败处理先定清。
- profile 和 Paseo 的升级、开机自动启动、worktree 与 Podman 镜像和卷的空间回收，
  旧设计只提出了需求，没有定流程。重建须保住状态和 `server-id`，不能把它当成删除。
  建议先明确手动创建、删除和恢复，再单独讨论升级和自动回收。

### 生命周期验收

生命周期服务尚未实现；[本地 clone 已实测](local-clone-measure-20261201.md)，还没有接入
真实盒子。第 3 步另验：

- 新建确认后，仓库列表、有效授权、daemon 和主机 host 登记一致；拒绝或失败不留下
  可工作的越权盒子。策略文件的增删本身不创建或删除盒子。
- 同盒内加入多个仓库，分别验证远端和本地 clone；本地来源含普通仓库及 linked worktree，
  Git 数据完整、不硬链接或借用盒外对象库，移除来源后仍可用，修改目标不影响来源。
  本地已提交内容带入，未提交、未跟踪文件不带入；`origin` 正确，能够继续开发和 push。
- 验证 URL 与本地路径都走 clone，无法识别的来源被拒绝；失败不发布半成品，不覆盖已有
  目标。修改来源列表不覆盖或删除已有仓库。submodule 和来源使用 alternates 的情况另验。
- 本地来源省略 `target` 时落到盒内同一绝对路径；`source` 和 `target` 的 `~`、`~/...`
  均按盒子所属人的 HOME 展开，服务进程 HOME 不同也不改变结果。确认摘要展示实际路径，
  授权检查不因缩写或默认目标而跳过，目标冲突仍拒绝覆盖。
- 两盒不能伪造对方的请求来源；盒内只能请求删除本盒，不能借创建确认扩大授权。
- 删前检查覆盖多个仓库和 worktree；有未推送提交、stash、脏文件、非空卷、运行中 agent
  或检查失败时如实显示。测试使用专门的测试盒子和可丢弃数据。
- 删除后盒子停止、主机 host 注销、共享路径原件仍在；保留期内恢复仓库、worktree、卷和
  Paseo 身份，撤销过的授权不恢复。到期清理能处理 subordinate ID 所属文件，只清本盒数据。
- 桌面和手机上的残留连接能清理，恢复后没有重复 host；核对运行时实际采用的 Paseo 版本。

## 不用 Paseo 时怎么进盒子

盒子是带 shell 的开发机，Paseo daemon 只是其中一个服务（uraj 11/15 定）。分三层：
盒子本身负责生命周期和授权；独立入口负责进入；Paseo daemon 负责 app 和它托管的 agent。
提供在主机上进入已有盒子的入口，背后用 `podman exec`，可以开 shell 或直接运行某个
coding agent，不单独重做 v1 的启动体验。

Podman 的 [exec 文档][podman-exec]支持指定运行用户和盒内工作目录；入口要进入普通
agent 用户，沿用本盒的合成 HOME 和授权，不能默认进初始化用的 root 身份。不把主机的
Podman 管理 socket 交给盒子。盒内可执行文件和工作目录都由盒内解释，不要求主机上有
同一份 checkout。

这个入口不依赖 Paseo daemon 正常运行；退出 shell 不等于删除盒子。直接启动的 coding
agent 沿用 11/30 的取舍，不增加终端 hooks；Paseo 的状态和完成通知验收针对它直接托管
的 agent。第 3 步验证 daemon 停止时仍能进入，用户、HOME、工作目录和权限正确，退出再
进入后文件仍在。独立入口本身还没实现，v1 在 v2 稳定前照常可用。

[uraj-v2]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/README.md
[sudo-tiers]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261116-sudo-tiers/README.md
[sudo-tiers-progress]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261116-sudo-tiers/TODO.md
[sudo-inventory]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261116-sudo-tiers/sudo-inventory-review-20261117.md
[guix-runtime-modules]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/guix/runtime-modules-guide.md
[guix-gexp]: https://codeberg.org/guix/guix/src/commit/b5a4d619c848bd00cbeec9d27d045112636881aa/guix/gexp.scm#L692-L717
[approval-prototype]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/exp/sudo-tiers-approval_20261116/approve.py
[approval-page]: https://github.com/wenxin-wang/arbiter
[webauthn-verification]: https://www.w3.org/TR/webauthn-3/#sctn-verifying-assertion
[polkit-rules]: https://www.freedesktop.org/software/polkit/docs/latest/polkit.8.html
[git-archive]: https://git-scm.com/docs/git-archive
[uri-fragment]: https://www.rfc-editor.org/rfc/rfc3986#section-3.5
[box-prototype]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/box-prototype-design-20261115.md
[zombie-debug]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/pasta-zombie-debug-20261115.md
[network-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/box-network-measure-20261115.md
[grants-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/grants-measure-20261115.md
[fedora-passt]: https://bodhi.fedoraproject.org/updates/FEDORA-2026-a9cb0876bc
[pesto-man]: https://www.mankier.com/1/pesto
[podman-pesto]: https://github.com/podman-container-tools/podman/pull/28478
[devices-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/devices-measure-20261115.md
[guix-podman]: https://guix.gnu.org/manual/devel/en/html_node/Miscellaneous-Services.html
[podman-cgroupfs]: https://github.com/podman-container-tools/podman/discussions/21578
[route-design]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-route-design-20261115.md
[route-c-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/route-c-measure-20261115.md
[paseo-bootstrap]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/server/src/server/bootstrap.ts#L229-L248
[terminal-activity]: https://github.com/getpaseo/paseo/blob/v0.18.1/docs/terminal-activity.md
[paseo-orchestration]: https://github.com/getpaseo/paseo/blob/v0.18.1/public-docs/orchestration.md
[connected-hosts]: https://github.com/getpaseo/paseo/blob/v0.18.1/docs/connected-hosts.md
[paseo-host-discovery]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2613-L2661
[paseo-host-remove]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2399-L2433
[podman-exec]: https://docs.podman.io/en/latest/markdown/podman-exec.1.html
[paseo-codex-provider]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/server/src/server/agent/providers/codex-app-server-agent.ts#L2829-L2851
[paseo-browser-routing]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/desktop/browser/proxy/internal/classify.ts#L130-L182
[paseo-browser-proxy-pr]: https://github.com/getpaseo/paseo/pull/10944
[github-installation-auth]: https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/authenticating-as-a-github-app-installation
[github-app-permissions]: https://docs.github.com/en/apps/creating-github-apps/registering-a-github-app/choosing-permissions-for-a-github-app
[github-installation-token]: https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-an-installation-access-token-for-a-github-app
[github-revoke-token]: https://docs.github.com/en/rest/apps/installations#revoke-an-installation-access-token
[github-merge-pr]: https://docs.github.com/en/rest/pulls/pulls#merge-a-pull-request
[github-rulesets]: https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-rulesets/about-rulesets
[github-actions-security]: https://docs.github.com/en/actions/reference/security/secure-use
[github-environments]: https://docs.github.com/en/actions/how-tos/deploy/configure-and-manage-deployments/manage-environments
[github-forks]: https://docs.github.com/en/rest/repos/forks#create-a-fork
[github-contents]: https://docs.github.com/en/rest/repos/contents#create-or-update-file-contents
[github-refs]: https://docs.github.com/en/rest/git/refs#update-a-reference
[gitlab-fine-grained]: https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens/
[gitlab-git-permissions]: https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens_other/
[gitlab-rest-permissions]: https://docs.gitlab.com/auth/tokens/fine_grained_access_tokens_rest/
[gitlab-token-scopes]: https://docs.gitlab.com/security/tokens/access_token_scopes/
[git-receive-pack]: https://git-scm.com/docs/git-receive-pack
[github-issues]: https://docs.github.com/en/rest/issues/issues#create-an-issue
[github-scopes]: https://docs.github.com/en/apps/oauth-apps/building-oauth-apps/scopes-for-oauth-apps
[github-pats]: https://docs.github.com/en/authentication/keeping-your-account-and-data-secure/managing-your-personal-access-tokens
[github-install-app]: https://docs.github.com/en/apps/using-github-apps/installing-a-github-app-from-a-third-party
[github-own-app]: https://docs.github.com/en/apps/using-github-apps/installing-your-own-github-app
[github-app-visibility]: https://docs.github.com/en/apps/creating-github-apps/registering-a-github-app/making-a-github-app-public-or-private
[github-required-review]: https://docs.github.com/en/repositories/configuring-branches-and-merges-in-your-repository/managing-rulesets/available-rules-for-rulesets#require-a-pull-request-before-merging
[github-create-review]: https://docs.github.com/en/rest/pulls/reviews#create-a-review-for-a-pull-request
[github-codeowners]: https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/customizing-your-repository/about-code-owners
