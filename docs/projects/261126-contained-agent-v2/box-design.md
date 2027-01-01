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

## 包和用户服务的部署

通用的 profile、启动入口与宿主配置边界见
[Guix 环境组合](../../resources/guix-environment-composition.md)。首例的实机证据保留在
[归档 TODO](../../archive/projects/261203-guix-profile-composition/TODO.md#首例验收汇总)；
下面保留 v2 特有的部署与隔离要求。

12/16 人确定 v2 由 System Shepherd 以目标普通用户启动，独立 Guix profile 提供软件。
不以 uraj 的 system/Home 配置或其他模块迁进 pylon 为前提。软件部署和宿主配置分开：

| 部分 | 部署边界 |
|---|---|
| 主机上的 v2 软件 | pylon 提供 `box-manager` 及所需软件的包定义和 manifest，装到独立 profile；Podman、passt 和辅助程序使用明确的版本与路径，不依赖主机登录 shell 的 PATH |
| 盒子里的软件 | 沿用前节的 Guix rootfs 和盒内 profile；与主机管理程序的 profile 分开，保留盒内按需装包的能力 |
| 用户服务 | 宿主接入 System Shepherd，常驻的 `paseo-host-v2` 运行 `pylon paseo-host run`，可选的 `pylon-host-ssh` 监听专用 Unix socket，一次性的 `pylon-boxes-autostart` 运行 `pylon box autostart`，常驻的 `pylon-auto-update` 运行 `pylon auto-update run`（只更新受管 pylon 检出和策略分发，不读写 `~/src/pylon`，不重建或重启 profile） |
| 宿主条件 | 主机 Guix daemon、subordinate ID、主机上具备特权的 `newuidmap/newgidmap`、cgroup 委托、设备访问及防火墙配置，由宿主配置提供；profile 不能授予这些权限 |

profile 固定所用的 channel 与包定义提交，可独立于主机系统选择包版本。
安装可以先加载本地模块，不以 pylon 成为正式 Guix channel 为前提。需要沿用 uraj
包定义时复用固定版本，不把整个 system/Home 作为部署依赖，不复制共用实现。

开机先准备目标用户所有的 `/run/pylon/<uid>`（`0700`），再启动宿主 Paseo 和盒子。
桌面终端和服务优先共用这个目录，Podman 和 pasta 单独用其中的 `xdg-runtime/` 作为
`XDG_RUNTIME_DIR`，避免 elogind 注销清理影响常驻进程。Guix Home 的用户 Shepherd
只管桌面会话服务。配置了 `[paseo]` 时，自动启动入口先等宿主 daemon 就绪，再按
`[boxes].autostart` 逐盒启动或更新登记。入口、目录和恢复见
[无桌面登录时启动](../../boxes.md#无桌面登录时启动)。

profile 更新或回滚不自动重启服务、不回滚盒子数据。管理服务加载哪个版本、何时
切换运行中的盒子须显式安排，不能在 profile 更新后自动打断 agent。
进程、挂载、网络和凭据的隔离仍由盒子实现；独立裸运行首例不改变 v2 的安全边界。

v1 在 v2 稳定前照常运行。v2 的服务名、可变状态和 Podman 存储须与 v1 区分，避免
新版 Podman 改写 v1 的状态；同一主机用户下的并存和 namespace 行为仍须实测。
通用的启动、版本与 GC 保留建议见
[环境组合设计](../../resources/guix-environment-composition.md)，不能代替 v2 实测。

宿主接入后仍须验证无登录开机、退出桌面后继续运行、版本切换和 GC 保留，核对
channel 锁定、Podman 辅助程序路径、v1 并存、盒子边界、资源限制和服务访问。
KVM 仍按“设备”一节暂缓。

### 从首例复用的约定

这些约定约束 v2 的接入方式；对应实现和运行证据仍在本项目第 3 步取得。

| 事项 | v2 接入时保留的约定 |
|---|---|
| 固定输入 | 记录 pylon 提交、channel 锁文件、manifest 和实际程序路径；包自身携带运行依赖，profile 只选择所需软件 |
| 宿主边界 | 软件构建和更新不依赖整套 System/Home；账号、subordinate ID、设备、网络及特权 helper 由宿主单独提供 |
| 启动入口 | 指定用户、HOME、工作目录、所选 profile、PATH 和证书，前台执行；缺失软件或条件时明确失败，不回退到人的其他环境 |
| 服务管理 | 每项服务只由一个管理者负责。System Shepherd 用普通用户身份运行 v2，软件更新与开机启动分开 |
| generation 切换 | 先构建检查，等任务空闲并暂停新任务，再由管理者停止、切换和启动；等应用就绪后核对实际 worker 的程序与环境 |
| GC 保留 | 启动前用 `register-root.scm` 在 `/run/pylon/<uid>/gcroots/` 登记宿主和盒内 profile，旧进程及子进程退出前不释放对应 root。用 `pylon box status` 比对当前选择与运行时登记的盒内 generation |
| 可变状态 | 身份、登录、配置、会话和盒子数据留在持久可写目录；软件回滚不回滚数据，也不把凭据放入 store |

首例用 Home 提供软件，System Shepherd 以独立服务账号运行程序。v2 使用独立 profile，
System Shepherd 以盒子所属用户运行入口，宿主 daemon 由 `bwrap` 隔离。
第 3 步仍须验证服务加载、版本切换、GC 保留、v1 并存、盒子资源与网络边界；
包能构建或首例可用不能替代这些证据。

参考：[Guix 多 profile 用法][guix-profiles]、[Shepherd 服务加载][shepherd-manual]。

## 网络

回环地址是用于连接自身网络环境内服务的本机地址，例如 `127.0.0.1`。本项目中宿主和
盒子有各自的网络环境，盒内的 `127.0.0.1` 指盒子自身；宿主上只监听回环地址的服务
供宿主本机使用。

- 盒子可以访问公网和 Paseo relay；禁止主动连接宿主上仅监听回环地址的服务或内网地址。
- 做法：pasta，加盒子 netns 里的 nftables。规则由盒子管理服务设，运行中可改；不换
  bridge。

为什么：

- 默认 pasta 下，盒子连不到主机上只监听回环地址的服务，包括主机的 Paseo daemon；但主机上
  监听所有地址的服务经 `169.254.1.2` 能连到，局域网也通（uraj 的
  [box-network-measure-20261115][network-measure]）。所以只靠 pasta 不够。
- pasta 本身不能按目的地址过滤，原来以为要换 bridge 加 root 侧接 veth。实测
  （uraj 的 [grants-measure-20261115][grants-measure]）发现主机用户不用 root 就能进盒子的 netns
  设 nftables，规则生效后主机端口连不上、公网和 relay 照通，盒子里的 agent 改不了规则。
  所以留在 pasta。

正式实现在 `pylon.box.network`：盒子启动时盒内初始化脚本先等待 `/run/box/.network-ready`，
由宿主通过 `nsenter` + `nft` 在盒内 netns 原子写入
`table inet pylon_box_egress`（覆盖 `output` 与 `forward` 链）后再放行启动 Paseo 等业务进程；
规则放行 `lo`、`ct state established,related ct direction reply`（仅放行入站/转发连接的回包）、
pasta DNS（`169.254.1.1:53`）、IPv6 邻居发现与[盒子策略](box-policy-design.md)中
默认和逐盒 `[network].allow_egress` 列出的端点；
对私网、链路本地（含 `169.254.1.2`）、IPv6 过渡前缀（`::ffff:0:0/96`、`2002::/16`、`64:ff9b:1::/48`、`64:ff9b::/96`）
及同链路全局前缀的 TCP 返回 `reject with tcp reset`（非 TCP 返回 `admin-prohibited`），失败回滚停盒，运行中可通过
`pylon box apply-network <name>` 热更新。收回原本受限端点的放行后，已有的出站连接在下一次发包时立刻被拒（TCP 收到 `tcp reset`，其他协议收到 ICMP `admin-prohibited`）。
已实测：盒内与嵌套 Podman 容器经 pasta 出网均受同一规则约束，私网与宿主端口立刻收到 `ECONNREFUSED`，
撤销白名单后存量长连接立即断开、入站 `pasta -t` 转发回包正常，公网与白名单端点正常，盒内普通用户无法修改规则。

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

v1 的公共挂载、各 agent 的配置持久化、凭据和设备的逐项对照见
[盒子边界清单](box-boundary-design.md)。HOME 路径相同不代表共享宿主 HOME；清单里的
[持久化、agent 策略和凭据方向](box-boundary-design.md#已定的处理方式)已获人认可，首次
初始化和接入细节在原型中明确。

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
盒子所属人的宿主 HOME 展开，盒内家目录沿用同一路径；不取服务进程或初始化 root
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
`~/src/public` 或共享数据目录：

- 共享路径是盒子策略里的一类授权，逐盒写在 agent-policy 的 `boxes/<盒子名>.toml` 或
  所有盒子共用的 `boxes/_default.toml` 的 `[[shared_paths]]` 中（`path`、`mode = "ro" | "rw"`，
  可选 `allow_git = true`）。
- 默认禁止目录下出现 `.git`，挂载前检查；确需挂载含 Git 仓库的目录（如 `~/src/public`）时，
  须在该条目显式声明 `allow_git = true`。同时拒绝符号链接、宿主敏感目录与系统/盒内保留路径
  （盒内继续保持独立 `--tmpfs=/tmp`，因为路线 C 下本盒 Paseo daemon 与 agent 共用同一盒内 `/tmp`）。
  跨盒中转可逐盒共享 `/tmp/pylon-shared` 之类的专用子目录，不能共享整个 `/tmp` 或宿主 `~/.cache`。
- 读取授权、发布快照和启动容器前都核对来源与提交，若版本变化就中止启动；最终核对到 Podman 完成
  启动期间持有来源更新锁。共享目录在 `podman unshare` 中逐级无符号链接打开，核对目录身份并检查
  `.git`，通过保持打开的目录描述符以非递归方式 bind-mount 进容器。目录之后的内容变化仍会反映到盒内。
- 挂载在容器启动时生效，修改或移除共享路径后通过重启或重建盒子应用；删前 Git 扫描跳过共享路径挂载点，
  删盒不触碰宿主原件。
- 多个盒子挂同一份可读写目录时，要自行按任务或 session 隔离写入冲突。

## 访问盒子里的服务

agent 在盒子里启动网页或应用后，要给人一个可打开的地址。例如网页预览在盒内监听
端口 43000，管理服务应返回宿主电脑和手机实际可达的 URL，人点击就能查看结果。
12/01 人明确：这个地址要能在宿主电脑和同一局域网的手机上直接打开，
人不用逐次手工配置端口转发。只转发到宿主本机地址（如 `127.0.0.1`）不能满足手机访问；
第一版支持局域网，手机在外网或移动网络下访问另行讨论。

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
  访问发布的服务。发布代理不接受公网监听地址。
- 正常发布业务服务不会附带暴露 Paseo Unix socket 或未发布端口。发布代理接受本盒
  `127.0.0.1` 上任意端口，盒内进程若主动发布 Paseo 内部回环端口，TCP 连接也能转发。
  内部 HTTP 端点仍校验回环 `Host`，MCP 还要求运行时 Bearer 凭据，终端活动上报需要
  对应终端的 token。`OpenCodeBridge` 另验自己的 Bearer 凭据。
- 从局域网进入已发布的服务，与盒子主动访问内网是两个方向。转发的回包可以通过，
  盒子主动连接的地址仍按“网络”一节限制。
- 正式实现（`pylon.box.publish`）：采用宿主侧 `asyncio` 转发服务 + `nsenter` netns `SCM_RIGHTS`
  dialer，不新增 `socat` 依赖，也不在盒内 PID namespace 运行额外进程。宿主在 `pylon box start`
  时为每个联网盒子启动独立发布进程，把只读控制目录挂入盒内 `/run/box-publish/publish.sock`；
  盒内通过 `pylon box-publish publish/unpublish/list`（宿主侧通过 `pylon box publish/unpublish/ports`）
  请求发布本盒端口。`[network].lan_address` 默认 `auto` 仅接受 RFC 1918 私网主路由 IPv4，显式配置
  允许 RFC 1918 与 `100.64.0.0/10`（如 Tailscale），拒绝公网 IPv4 与链路本地地址；宿主侧以非
  `SO_REUSEADDR` 的内核 `bind()` 原子分配主机端口（优先同端口，冲突时在 `[network].publish_port_range`
  内另分；人确认现阶段宿主不按端口段过滤局域网入站，保持优先同端口），连接到达时由运行在宿主 PID
  namespace、盒子 netns 里的 `SOCK_SEQPACKET` 并发 dialer 连接盒内 `127.0.0.1`（或 `::1`）并通过
  `SCM_RIGHTS` 交回宿主中继，天然兼容仅监听回环的开发服务器及 `nftables` 出网隔离。
- 实测排除 `pesto`（`passt 2026_10_02`）：`podman --network=pasta:-c,<ctl>` 虽能接通控制 socket，
  但 `pesto -A` 发入盒子的流量走 tap 接口、无法触达盒内仅监听 `127.0.0.1` 的服务（连接被 reset）；
  且主机端口已占用时 `pesto -A` 仍返回退出码 0 并导致 pasta 切换整张转发表失败。
- 转发由管理服务跟踪，关闭发布、停止或删除盒子时释放本盒监听，不影响其他盒子的
  转发；恢复或重新发布时，agent 重新取得当前链接。
- 以后再做：按域名分发 HTTP 的反向代理，以及从局域网以外访问。

Paseo 自 v0.18.3 引入 `routedNetworkTunnel`。v0.21.3 的[桌面浏览器路由判定][paseo-browser-routing]
已支持经主机 daemon 连接盒子，要求两端 daemon 都支持该能力，盒子还须支持 `networkTunnel`。
v0.18.1 的 `routed_unsupported` 限制已过时。仍保留局域网发布，是为了给人一个在手机和
电脑的普通浏览器里都能直接打开的链接，无需使用 Paseo 内置浏览器。

为什么：

- 建盒子时用 `-p` 发布、或者 pasta 的 `-t auto`，都不采用：运行中加不了，多个盒子的端口
  会冲突。
- 相比盒内跑 `socat`，宿主侧 `nsenter` netns dialer + `SCM_RIGHTS` 不引入新软件包，盒内
  进程无法看见或终止转发器，且每盒仅一个常驻宿主辅助进程即可复用所有动态端口发布。

### 服务访问验收

双盒隔离端到端实测已通过：

- 盒内服务仅监听 `127.0.0.1` 时，盒内通过 `/run/box-publish/publish.sock` 发布后，宿主与局域网
  地址直接访问页面（保留路径与查询）、302 重定向与 WebSocket 双向通信均正常，同时盒内 `nftables`
  出网隔离保持有效；已在正式 `system-dev` 上完成同局域网手机浏览器实机打开与实时往返复核。
- 两盒同时发布相同盒内端口时，首盒获同端口，次盒自动跳过已占用的盒子端口与宿主 `0.0.0.0` 已有服务，
  链接指向各自内容；重复发布幂等复用原端口；`localhost` 范围不暴露到局域网；停盒释放本盒监听且不影响
  另一盒子；未发布端口与 Paseo Unix socket 均未暴露。
- 主机防火墙允许选定范围访问，盒子主动连接内网的限制仍有效；只向宿主本机地址发布
  的服务不能从手机访问。上述验收只覆盖业务端口发布，不能据此推断代理会拒绝 Paseo 内部回环端口。

## 盒子策略

- 放在 agent-policy 的 `boxes/<盒子名>.toml`，一个盒子一个文件（11/28）。没有文件的盒子
  本身没有额外授权；所有盒子共用的授权可以放在可选的 `boxes/_default.toml`，默认策略对每个
  盒子生效，逐盒文件在它基础上追加。默认策略与逐盒文件之间重复或重叠的授权按冲突拒绝。
- 写的是这个盒子的授权：SSH 目标、GitHub 凭据的范围、设备、网络放行、共享路径等，具体
  字段见[盒子策略格式](box-policy-design.md)。设备只写 `kvm` 这类名字，实际路径由 `box-manager` 在主机上查。
- 它采用声明式配置：写明希望允许哪些访问，由盒子管理服务计算并执行所需调整；
  实际权限已经符合配置时不重复修改。全局偏好和 skills 属于所有盒子共用的 agent 策略，
  不在盒子策略里逐盒选择。能加载同一 skill，不代表各盒取得相同的资源权限。
- 格式是 TOML，用 Python 标准库的 `tomllib` 读。严格校验：未知的键、类型不对都报错。
  校验代码在 pylon，主机上和 CI 里用的是同一份。
- 首版 GitHub 开发仓库字段、省略行为与盒子策略格式检查接入见
  [盒子策略首版格式](box-policy-design.md)；更新命令检查通过后接受受支持的字段。
- 盒内 agent 不用 clone agent-policy 或直接改策略；需要授权就向 agent-policy 提 issue，
  说明本盒和所需权限，由人在盒外修改策略并批准。

### 生效前检查

agent-policy 的新提交要过两道检查才在主机上生效。做在 `bin/pylon skills update` 里，
它本来就在维护 agent-policy 那份只跟 `main` 的检出：

这里的来源仓库是 agent-policy，受管副本位于宿主（Host），与盒内开发仓库分开。
下面的 `main` 都指来源仓库的分支，`origin/main` 是宿主 fetch 后保存的远端位置。

1. fetch 之后，固定本次候选提交，检查宿主已安装的来源版本到该提交之间的变动。
2. 查批准：用 GitHub 的 repository activity API（`GET /repos/{owner}/{repo}/activity`）
   列出这段时间里 `main` 的每次变动（`before`、`after`、操作者、类型），要首尾相接覆盖
   整段，操作者都是仓库主人。
3. 查格式：用盒子策略的校验检查同一候选提交上的 `boxes/`。
4. 两道都过才把宿主受管副本快进到这个候选提交，报告哪些盒子的策略变了，再让
   `box-manager` 给运行中的盒子应用新策略（见
   “运行中改授权”）；有一道不过，就保留上一版并报错。

当前正式入口已接来源批准：核对未按操作者或类型过滤的分页 activity，必须由配置来源
的主人以 `User` 身份完成范围内所有变动。以宿主上已经接受的来源版本为信任的基础，
受管副本须无未提交改动；首次克隆要求变动记录一直查到 `main` 创建时，证据不全就
删除临时克隆并拒绝。检查与应用使用同一固定提交，
失败不改已安装文件、链接或 hook，用法与人工恢复边界见 [skills](../../skills.md#来源批准与恢复)。
盒子策略格式检查共用 `pylon.policy.box_policy`，读取同一提交的 tree 和 blob，拒绝未知字段、
非法文件、跨来源盒子重名或重复默认策略；独立命令可检查待审工作目录。更新来源和创建、启动、恢复盒子时，
`pylon.box.snapshot` 从已接受的来源准备[共享只读快照](home-init-design.md#agent-策略怎样提供)，
维护相应盒子的全局偏好与 skill 链接。CI、变更报告与运行中应用盒子策略仍待实现。

触发（12/18）：每台主机上一个常驻入口 `pylon auto-update run`，按 5 分钟固定启动周期
执行 `pylon auto-update once`：先把独立受管检出 `~/.local/share/pylon/main` 的干净
`main` 更新到远端（首次缺少时克隆；拒绝稀疏检出和会覆盖本地文件的冲突，不移动其他
分支，并核对分支、索引和工作树完整；失败保留现场，不自动回滚，等待人工恢复），再用
常驻进程里同一份策略更新流程执行 `skills update`（不重新加载刚快进的 pylon 代码，取得
安装锁后核对检出干净完整）。人的 `~/src/pylon` 工作副本不参与自动更新。没有新提交时不请求 GitHub activity API，但仍检查盒子
策略格式并刷新分发。连不上网或 Git 操作超过 60 秒只记带时间的日志，下一轮再试；手动
`once` 与周期重叠时也记录本轮跳过并继续；来源批准或格式检查失败保留上一版，宿主安装或
单盒同步失败不回滚已成功部分；网络恢复后自动补上。入口只更新检出和策略分发，不重建或
切换 Guix profile，也不重启服务。

`box-manager` 只读这份检出，不读人的工作副本（里面可能有没合并的改动）。它读策略时再校验
一遍兜底：某个文件不合格，只拒绝那个盒子新的授权操作，已经生效的不动。

agent-policy 里另有一个 CI workflow：checkout 公开的 pylon，跑同一份校验，PR 上显示
✓ 或 ✗。它拦不住合并，人看到 ✗ 就不合。

批准这一道等 agent 换成 GitHub App 身份后才有用：在那之前 agent 用人的 token，操作者
永远是人。所以和“agent 的 GitHub 身份”一节一起做。

为什么：

- 一个盒子一个文件，另有所有盒子共用的可选 `_default.toml`：PR 的 diff 看文件名就知道
  动的是哪个盒子，`boxes/` 目录本身就是所有盒子权限的汇总，不用另外生成；共用授权只有一份，
  不必逐盒复制。
- TOML：标准库能读，不加依赖，也不用手写解析器；能写注释，`no` 这类字符串不会被当成布尔
  值。JSON 不能写注释；YAML 标准库里没有。
- 校验在 pylon，不在 agent-policy：策略里每个键都要 `box-manager` 去执行，加一个新授权，
  pylon 本来就要先改；只有一份规则，CI、主机上的检查和 `box-manager` 才不会对不上。
- 检查放进 `pylon skills update`，不另写一个同步程序：偏好和 skill 带的 hook 也用人的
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
  等于让 agent 用人的权限在主机上执行代码。第一版只快进检出和分发策略，不自动部署
  pylon 的 Guix profile，避免合并后的代码绕过人工部署直接进入宿主服务。

代价：

- pylon 要先支持新的键，策略才能用；CI 用 pylon `main` 上的版本，主机上用本机装的那份。
- [skills](../../skills.md)与 [boxes](../../boxes.md)均为 operate（能管），维护分工与
  影响范围已登记；盒子策略格式检查共用一份实现，skills 可独立调用，boxes 读取策略时再次
  校验，并按配置执行挂载、网络、设备与凭据授权；每次领取凭据时重新检查当前授权。
  来源批准代码归 skills，当前不依赖盒子管理服务。
- agent 暂无 Workflows 写权限，不能发布新的 CI workflow 内容；仍能修改校验代码和被 CI
  调用的脚本，检查是否被削弱要由人读 diff。主机上的检查跑的是本机的 pylon，不受影响。
- 定时器接入后，合并的偏好、skill、hook 和盒子策略按上述检查自动到各主机，按 5 分钟
  周期触发（单轮超时则跳过错过的周期）；只更新宿主检出和策略分发，不自动重建或切换
  pylon 的 Guix profile，也不重启服务。人的 token 与 agent 身份仍须分开。
- 检查失败只记在日志里，有了通知通道才会推给人。
- 每台主机要有 `pylon-auto-update` 服务，由宿主 System Shepherd 配置定义和启动。
- 没核实：activity 记录保留多久，文档没写。查不到时停止更新，由人在宿主核对具体
  提交并建立或快进受管 `main`，以已接受的版本重新开始检查，不能由 agent 自行跳过。

以后：

- 生效时推送通知，等有了通知通道再做。
- 有 pylon 不读、只属于 agent-policy 的检查（例如偏好或 skill 的写法）时，让 `update` 在
  批准通过后顺带跑 agent-policy 里的检查脚本。
- 同一流程以后可以扩展成 CI，接主机上的自动部署（Guix、agent-policy）：拉 `main`、查审批、
  跑检查，最后一步从快进检出换成重建并切换各种软件 profile。

## 运行中改授权

以下是长期设计。当前共享路径只在启动时应用，更新策略后要重启或重建相应盒子才会增减挂载。

- 盒内 agent 需要权限时向 agent-policy 提 issue（12/01），说明盒子、目标资源、所需权限和
  用途，不在盒子里 clone 策略仓库。人在盒外改盒子策略，经 PR 批准合并；加、撤授权仍以
  这份策略为准，不另设授权确认卡片。issue 是申请，不是批准，关闭 issue 也不触发授权。
- 生效：生效前检查通过、快进之后，`pylon skills update` 让 `box-manager` 拿新策略和每个
  运行中盒子的现状比较，按配置增加缺少的访问、撤销多出的访问（11/28）。`box-manager` 没在跑就跳过；没运行的盒子
  下次启动时按当时的策略起。
- 做法（uraj 11/15 定）：`box-manager` 以普通用户身份完成，不用 root。
  - 挂载：先进 rootless Podman 的 user 和 mount namespace（这里看得到主机路径），用
    `open_tree(OPEN_TREE_CLONE | AT_RECURSIVE)` 克隆主机目录，再进盒子的 user 和 mount
    namespace，`move_mount` 挂到目标路径；撤销用 `umount2(MNT_DETACH)`。
  - 网络：进盒子的 netns 改 nftables。
  - 凭据：走 socket，处理新请求时查当前策略，无须等待管理服务调整运行状态。GitHub 已发给
    盒子的 installation access token（下文简称 App token）最多继续有效一小时，见“agent 的 GitHub 身份”。
- 撤销（11/28）：卸载、删规则立刻做，但已经打开的文件描述符收不回。`box-manager` 报告哪个
  盒子撤了什么、要彻底收回得重建盒子；重不重建、什么时候重建，由人定。
- 要 root 的操作（sudo、部署）不归 `box-manager`，走[目标机 sudo 与审批后端](#审批通道和-sudo)。
  审批通道已有原型，SSH＋sudo 的审批接入尚未实现。

为什么：

- 只走 PR：策略在 agent-policy，人合并 PR 就是批准，再加一张卡片是重复的。
- 由生效前检查的最后一步触发策略应用：宿主上“拉来源 `main`、查、生效”是同一个流程，以后接自动
  部署也是在这一步加东西。
- 不自动重建盒子：重建会打断盒子里正在跑的 agent。
- 不用 root 就够：uraj 实测（[grants-measure-20261115][grants-measure]），主机用户在
  运行中的盒子里改 nftables、增减挂载都成功；盒子里的 agent 没有特权，`nft`、卸载挂载、
  自己 bind mount 都失败，进不了盒子的 netns。

代价：

- 慢：要等 issue 被处理、策略 PR 合并，再等最多五分钟的定时器。临时授权的策略变更
  仍需一次加、一次撤。
  以后有了审批通道，可以再加限时的临时授权。
- skills 的策略同步实现要通知 `box-manager` 应用盒子策略；生效前校验须能独立运行，
  共享实现与实际依赖按[领域分工](../../boxes.md#与其他领域的分工)维护。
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
- 盒子管理服务按 `metadata.sourceKey` 中的盒子名查找已有登记，找不到才调用
  `paseo host add` 在主机 daemon 登记盒子。删盒子时用 `host rm` 注销。
  盒子在 app 里是单独的 host，新建 workspace
  时选这个 host（11/15 接受）。显示名默认用盒子名，可在[宿主配置](../../boxes.md#用法与接入)
  中为同一宿主的盒子统一加后缀。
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

终端里手动启动的 agent 另靠 hook 向本盒 daemon 的 `/api/terminal-activity` 报告状态。
`ensure_paseo_config` 只在 `daemon.enableTerminalAgentHooks` 缺省时写入 `false`，保留旧盒
的显式值。它不写 `daemon.tools`。按 Paseo v0.21.3 的[默认配置][paseo-mcp]，工具总开关
开启，`orchestration`、`schedules` 和 `changeRequests` 开启，`browser` 关闭。升级旧盒时，
若未设 `daemon.tools.enabled`，须检查旧的 `daemon.mcp.enabled` 和
`daemon.mcp.injectIntoAgents`，其中任一为 `false` 仍会关闭工具。

agent 编排优先使用 Paseo MCP，支持后台 worktree、子 agent 面板、非阻塞 `notifyOnFinish`
回调与 `send_agent_prompt` 纠偏。保留 `paseo` CLI（显式传 `--host unix:///run/box/paseo.sock`）
作为兜底；在 Codex `auto` 沙箱内，原生 MCP 可经父进程回环端点正常连通，但 shell 侧访问该 Unix
socket 会被内层沙箱以 `EPERM` 拦截，需在沙箱外或 `full-access` 下使用 CLI 兜底。Claude Code
已升级至 `2.1.358`，并在隔离 `/tmp` Unix socket Paseo `0.23.0` 实例（配本地回环模拟 Messages API）中通过 MCP 实测（盒内联网端点未验证）；四家 CLI 与定时任务持久化记录见 [TODO](TODO.md)。

Paseo v0.21.3 以 Unix socket 为主监听时，会[自动绑定内部 HTTP 端点][paseo-loopback-endpoint]
`127.0.0.1:0`，供 `/mcp/agents` 与 `/api/terminal-activity` 使用，校验来源地址和
`Host` 头均为回环地址。另有独立的 `OpenCodeBridge` 回环服务。本盒有独立的网络命名空间，
`nftables` 放行本盒回环，无需新增盒外网络权限。这些端口默认只在盒内可达，但可被
[服务发布代理](#访问盒子里的服务)转发。

所有 workshop 统一沿用 pylon 的 llm-wiki 索引规则。开工、恢复会话和压缩后，
若仓库根目录有 `llm-wiki/`，就提供索引。没有该目录就静默跳过。
仓库无需另设开关。盒内 Codex 通过[系统级 hook](../../skills.md#盒内-codex-的系统级-hook)加载，
OpenCode 通过[全局插件](../../skills.md#盒内-opencode-插件)加载，
[Antigravity CLI](../../skills.md#盒内-antigravity-cli) 在模型调用前检查是否需要补发。
若索引未送达，agent 仍按 workshop skill 的指示读取。

> **待议：在 Paseo 里审阅 Codex 项目 hook。** 人不用另开终端。对已信任的项目，
> Paseo 可在 `thread/start` 或 `thread/resume` 前用 `hooks/list` 检查当前目录。
> 只为已启用、尚未信任或定义有变的项目 hook 显示审批卡片。等到 `SessionStart`
> 再询问，就赶不上本次启动。系统管理的全局 hook 不走这张卡片。
>
> 卡片先说明在哪个盒子、哪个仓库、什么时候会执行什么，结果会送到哪里。
> 同时列出配置文件路径、匹配条件、完整命令和本次变更，提醒人信任的是 hook 定义，
> 它调用的脚本内容仍可能变化。
>
> 人可选「信任此版本」「仅本次跳过」或「禁用」。确认时重新核对来源和定义哈希，
> 有变化就重新展示。信任或禁用由 Codex 保存到本盒 HOME，跳过不写记录。
> 若在 Paseo 接入审批卡片过于复杂，可考虑复用尚未接入的[手机 passkey 审批通道](#共用审批与重复执行)，
> 让人确认同一份请求。此处只记录备选方案。

### 权限边界

- MCP 为每个 agent 单独签发运行时 Bearer 凭据，daemon 据此识别调用者。
  通过 MCP 调用 `list_pending_permissions` 和 `respond_to_permission` 时，只能查看和回答后代 agent
  的权限请求。workspace 不是独立安全域，agent 仍可跨 workspace 创建 agent、发消息。
  两级委派和检索、审阅时不修改目标工作区等约定靠协作规范落实，MCP 不强制执行。
- 同盒 agent 彼此不设防。能以同一用户执行命令的进程仍可通过本盒 Unix socket 用
  CLI 或 API 取得 owner 权限，建 agent、开终端、回答同盒任意 agent 的权限请求。
  即使设密码，同用户进程也能读取 daemon 的本地凭据。Paseo 权限弹窗不能代替盒外批准。
  加授权走盒子策略 PR，主机特权操作走[盒外审批通道](#审批通道和-sudo)。
- 每个普通盒子只拿到自己的 socket，连不到主机上只监听回环地址的服务和其他盒子的 daemon，
  也不登记其他 host。只有[特权盒子](../../boxes/host-ssh-guide.md)可获准通过专用 Unix socket 登录宿主。
  登记 connected hosts 不授予反向访问权。上游的[一跳限制][connected-hosts]只能补充这些文件和网络限制。
- 宿主汇集 daemon（`paseo-host-v2`）不跑本地 agent、不配 provider、不放项目。
  可按需在宿主配置中显式设置 `daemon.tools.enabled = false` 作为纵深防御。
  即使不配 provider，配对的 app 仍能让它开终端、跑 git。因此入口用 `bwrap` 创建独立的
  用户、PID、IPC、UTS 和挂载命名空间，清空继承环境，提供临时 HOME，只读挂载 store、
  证书和必要的账号与名称解析文件。保留宿主网络供回环监听和 relay 使用。
  持久可写的挂载只有专用 Paseo 数据目录（默认 `~/.local/state/pylon/paseo-host`）。
  盒子运行目录中只读挂载 `/run/pylon/<uid>/paseo`，各盒子只挂自己的子目录到
  `/run/box`。凭据、发布 socket、rootfs 与 runroot 都在另一棵 `boxes/` 目录下。
  v1 退役后不留 agent 直接跑在主机上的那一档；宿主操作需求由独立的
  [特权盒子](privileged-box-design.md)承担，不回到宿主用户环境直接运行 agent。
  登记由 `box-manager` 调 CLI 完成，主机 daemon 不用反过来找它。
- 盒子里的 agent 不经 v1 的 Paseo broker，盒子本身就是沙箱（11/27）。broker 在 v2 稳定后
  和 v1 一起退役，不迁进 pylon；它的共用 SSH agent 在迁 SSH 时另定。

### 实测和第 3 步的验收

uraj 的 [路线 C 原型][route-c-measure] 用 Paseo 0.15.4 验证了 TCP 加 socat、主机登记
盒子、重建后连回同一 `server-id`，以及桌面 app 里的 host 发现、workspace、终端、文件和
diff。测试主机 daemon 开了 relay，但记录没有确认 app 实际经 relay 还是本机直连。
原型没装 coding agent 和凭据，也没同时跑嵌套 Podman。
当时的原型没有验证直接监听挂到主机上的 Unix socket。正式盒子已采用 Unix socket，
并完成桌面和手机接入验收。实际进度、验收证据和剩余项以 [TODO](TODO.md) 为准。

以下是原计划第 3 步的历史验收门槛，保留用于对照原型的覆盖范围。

- 盒子 daemon 直接监听 `/run/box/paseo.sock`，主机 daemon 经挂出来的 socket 连接，
  盒子内 CLI 显式传 `--host` 能创建 workspace、管理 agent。
- 盒子里同时运行 Paseo daemon、真实 coding agent 和嵌套 Podman。
- 由 Paseo 直接启动 Claude Code、Codex，确认运行中、等待输入、完成状态经主机 daemon
  显示到桌面和手机 app，完成通知能收到。不能把 daemon 启动或终端能打开当成通过。
- 手机经互联网、确认实际走 relay，发现盒子 host、打开 workspace 和终端、收发 agent
  消息和权限请求；同时核对权限请求的手机显示。
- 手机推送登记到盒子 host，并能由盒子 daemon 经公网直接发出；原型没测推送。
- 删除登记后 app 里仍保存的 host 连接怎么清，见[删除后的 app 记录](#删除后的-app-记录)。

## agent 的 GitHub 身份

自己的个人和组织仓库用 App token，私钥留在宿主上，盒子只拿一小时有效的
App token；公开上游贡献用独立机器账号和公开仓库范围的 PAT（11/30）。v1 的凭据不改；这套
身份和盒子策略的生效前检查一起在 v2 做。

为什么：v1 的 agent 用人的 token，GitHub 上的操作者也是人，无法据此区分人合并的 PR
和 agent 自己推的提交。App token 的 API 操作记在 App 身上，人的批准才能由“生效前检查”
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
- `github.permissions` 可按开发仓库追加读取检查结果（`checks: read`）和提交状态（`statuses: read`）的权限。
- 每盒列出能领取 App token 的仓库，运行中新增私有仓库或写权限走盒子策略 PR（11/30），和其他
  授权用同一个流程。清单写在盒子策略的 `github.repositories`，每项是 `owner/repo` 全名；
  合并默认策略与逐盒文件后清单为空，才不签发用于开发仓库的 App token。公开仓库的只读 clone 不需要 GitHub 凭据，盒子
  已放行公网，不用为此申请授权。
- 每个盒子都要能向 agent-policy 提授权申请 issue，无须先取得该仓库的代码读取或写入
  权限。主机为这个用途单独签发限定该仓库、只含 Issues 权限的 App token，不混进用于开发
  仓库的 App token，也不给 Contents 或 Pull requests 权限。此用途与 `github.repositories` 的开发
  仓库清单分开，不能因开发清单为空而堵住权限申请。GitHub 的
  [创建 issue 接口][github-issues]要求 Issues 写权限；公开贡献 PAT 不能访问这个私有仓库。
  具体凭据接口在实现时核对，不因此在盒子里 clone agent-policy；主机仍只接受人的批准。
- Dev Box 可以在 [Arbiter][approval-page] 的开发分支提 PR。人按
  [默认分支保护指南](../../boxes/github-protection-guide.md)限制 `main` 的更新。
  分支保护本身不能保证发布安全。接入真实审批前，人还须核实
  [发布来源和管理权限](privileged-box-design.md#怎样防止审批被绕过)。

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
   才给该盒子签发 App token。组织里安装 App 不会自动授权所有盒子。

不同个人账号和组织的安装各有 installation ID。宿主根据目标仓库找到对应安装，并按当前
盒子策略缩小仓库范围；跨组织不能把一枚 App token 当成通用凭据。盒内领取凭据时
须按目标仓库选择安装，见 [App token 签发说明][github-installation-token]。

### 宿主怎样提供 App token

沿用 uraj 11/16 的做法，由 `box-manager` 持有宿主上的 App 私钥，向 GitHub 换 App token，
经每盒独立的凭据 socket 交给盒子。私钥由宿主的 SOPS 秘密管理提供，不挂进盒子。请求来源由
挂给哪个盒子的 socket 决定，不信请求里自报的盒子名。

用于开发仓库的 App token 每次签发都读当前生效的盒子策略，合并默认策略与逐盒文件，显式指定仓库和权限；合并后没有授权或清单为空
就拒绝。申请权限的 issue 用途按上面的独立范围签发；两种用途都不省略参数来退回整个
安装的范围。GitHub 允许签发时缩小 App token 的仓库和权限，不能扩大到
App 没有的范围，App token 一小时后过期，见 [GitHub 的签发说明][github-installation-token]。

盒内 agent 指定目标仓库与用途，主动调用凭据 socket 领取 App token，写入本次盒子运行的
专用临时 gh 登录目录；后续直接执行原生 gh/Git。到期后重新领取，缺少授权时另行申请。
短期登录不写入远端 URL、Git 配置或持久 HOME，重建后重新领取。客户端用法与限制见
[GitHub 凭据入口](../../boxes/github-credentials-guide.md)。

撤销只停止签发和续签，已经交给盒子的 App token 最多继续有效一小时（11/30）。运行中的策略
缩小后，新签发的 App token 按新范围给；旧 App token 等它自行过期。选择这个方案是因为实现简单，
不用在宿主上持久保存每枚 App token 并管理主动吊销。代价是旧 App token 在到期前仍可使用，不能承诺立即收回。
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
main、不合 PR”仍是行为规则，App token 在技术上有写权限；agent-policy 靠主机上的 activity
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

App token 只覆盖 App 已获授权的仓库，不能当成旧 `world` 档那样通用的用户凭据。GitHub 的
[fork 接口][github-forks]支持 App token，但要求 App 在来源账号有源仓库权限，在目标账号
能访问全部仓库；不能据此认为它能任意 fork 上游项目。

公开贡献用专用机器账号，自动 fork、开 issue、提 PR（11/30）。开 issue 不需要先 fork，
[issue 接口][github-issues]允许有读取权限的用户创建 issue，但凭据仍须能在该仓库操作，
给 App token 加 Issues 权限不能扩大安装范围。

自己的仓库继续用 App；对外贡献的机器账号只给 `public_repo` scope 的 classic PAT，
不给 `repo` 或 `workflow`，不给账号人的仓库写权限。GitHub 的 [scope 说明][github-scopes]
把 `public_repo` 限在公开仓库；私有仓库走上面的 App 授权路径。
[PAT 文档][github-pats]目前把向非成员的公开仓库贡献列为 fine-grained PAT 的限制，不能
直接认为换成 fine-grained 就能覆盖这些操作。

这条路径使用普通用户身份，agent 可通过常规 Git 和 gh 完成公开项目的 fork、推分支、提
PR、开 issue，无需每次由人 fork。只把人的 token 缩到 `public_repo` 仍会覆盖人有写权限的
公开仓库，并把操作记在人身上；独立账号才把这部分身份和人的批准分开。成本是人一次性
创建账号和 PAT，并管理到期、撤销；PAT 没有 App token 的每盒仓库限制和一小时自动过期，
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
能力。下面是设计候选，还没有取代上面每盒取得有写权限的 App token 和公开贡献 PAT 的方案。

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
App token 的一小时约定。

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
  该用途的 App token 不能 clone、push 或提策略 PR。issue 提交或关闭不改变授权；人在盒外批准
  策略 PR 后，主机才校验并生效。
- 同盒内访问个人账号和不同组织的已授权仓库，按目标选择正确安装，只能取得相应安装中
  盒子策略已授权仓库的 App token。新 session 沿用盒子授权，不能要求人逐 session 配置。
- 连续工作超过一小时，Git 和 gh 能续取 App token；同盒不同 session 都可用，其他盒子的 socket
  和获准仓库的 App token 拿不到。
- 合并默认策略与逐盒文件后开发仓库未授权或清单为空时拒绝签发用于开发仓库的 App token；缩小策略后新 App token 的范围正确，旧 App token 过期后不能再用，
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

## 审批通道和 sudo

以下是后续方案。[特权盒子初版](privileged-box-design.md)只用普通账号登录宿主。

12/01 人决定，排查网络等连续操作可以一次批准一段时间。人和 agent 共用审批服务，
目标机器上的 `sshd` 负责登录，`sudo` 负责授予管理员权限，无须另建通用代理。

临时命令直接使用目标机器的文件和工具。把程序和依赖打包进 Guix store，也不能证明
它来自获批的 PR，或保证它在不同机器上行为一致。因此临时命令不要求先提 PR 或打包。
人信任 agent 在授权范围内工作，执行后仍要检查结果。审批、签名和日志都不能保证命令正确。
长期保留的脚本、配置和权限变更仍走 PR。

### 各类请求的边界

| 请求 | 批准依据 | 执行方 |
|---|---|---|
| 增减盒子的挂载、网络、设备、凭据等授权 | 人批准的盒子策略 PR，经生效前检查 | 用户级 `box-manager` 应用生效的盒子策略 |
| [跨盒转交](privileged-box-design.md#怎样把任务交给另一个盒子) | 人在盒外确认（宿主 `paseo-host-v2` 插件 `pylon-approvals` 或宿主终端） | 宿主审批服务在目标盒创建一个可见主 agent |
| [建删、恢复盒子和从宿主本地导入仓库](#建盒子和删盒子) | 沿用宿主终端确认，不接入 Arbiter | 人或特权盒子在宿主运行盒子管理命令，删除其他盒子限人在宿主操作 |
| 在宿主或远端使用 sudo | 目标机器允许的 sudo 范围和有效的操作授权 | 目标机器的 sudo，agent 经 SSH 进入，人也可从本机终端进入 |

`box-manager` 保持普通用户服务，不代执行目标机器的 root 命令。SSH 目标、相应凭据和
网络放行仍由盒子策略管理，批准 sudo 不顺带增加这些权限。授权给某台机器上的 root，
意味着信任 agent 能管理那台机器；“用于网络排错”是工作约定，不是通用 root 权限能
强制的语义边界。

### 本机和远端使用同一条执行路径

```text
盒内 agent → SSH → 目标机器的普通登录账号 → sudo → root
                                            ↓
                                       共用审批后端
```

普通盒子可以登录获准的远端机器。只有[特权盒子](privileged-box-design.md#只让专用盒子连上宿主)
可以登录宿主。System Shepherd 常驻监听专用 Unix socket。特权盒子启动时取得挂载和临时身份，
停盒时断开 SSH 连接并清理本次密钥。无需映射宿主回环地址或放行网络端口。
SSH 登录本身不授予 root，sudo 继续检查目标机器的规则和操作授权。OpenSSH 的
[服务端文档][openssh-sshd]说明，命令由服务端通过登录用户的 shell 执行。

目标机器要能[核实登录身份](privileged-box-design.md#人怎么知道是谁在申请)。
如果多个盒子共用一个远端账号，必须说明目标机器靠什么区分它们。
账号、SSH 凭据与盒子怎样对应，要用原型验证。

### 跨机器配置与临时授权

- **静态配置由各主机的配置管理分发。** 配置允许使用 sudo 的账号和范围、审批接入、
  后端位置及信任密钥。Guix 主机共用一个服务定义，每台机器明确启用；其他系统按实际
  需要接入，不先建设跨发行版部署平台。共享实现和模板不等于所有主机自动共享授权。
- **临时授权由共用后端管理。** 人批准目标机器、可核实的登录身份、sudo 范围和期限，
  有效期内可重复使用。目标机的 sudo 审批接入核对授权，缺少授权时发起请求；手机批准
  不逐次重写 sudoers。具体 PAM 接入方式、后端通信和机器身份认证须通过原型验证。
- **目标机器决定是否放行。** 每次调用都要同时符合本机的 sudoers 规则和有效授权。
  来源不明、审批服务不可用、授权过期或被撤销时一律拒绝。
  [认证与缓存设置](privileged-box-design.md#怎样防止审批被绕过)必须保证这一步不会被跳过。
  到期只能阻止新的提权，不能停止已启动的 root 进程、收回已有权限或撤销系统改动。

先在一台测试机验证，再接其他机器。实际部署须由人在当前 session 明确要求。

### 共用审批与重复执行

跨盒转交与 `sudo` 按信任边界分开承接（12/31 定）：

- **跨盒转交**走宿主 `paseo-host-v2` 插件（`pylon-approvals`）与宿主 `pylon approvals serve`
  （见[跨盒转交审批指南](../../boxes/approvals-guide.md)）。普通盒子没有路径连接宿主
  `paseo-host-v2`，也不能冒充其他盒子的请求 socket；插件只读写专用 `decision.sock`，
  由宿主审批服务核实来源、去重并执行目标盒创建，批准一次只创建一个主 agent。改宿主配置或使用
  `sudo` 仍需相应批准。
- **宿主与远端 `sudo`** 保留给 [Arbiter 的展示、签名和回传机制](arbiter-handoff.md)
  （因 `privileged` 盒与宿主 `paseo-host-v2` 同账号，提权到 root 必须由 root 侧独立验签
  手机通行密钥；宿主 Paseo 插件仅预留外部链接入口，可在提醒卡片里一键打开 Arbiter 签名页）。
  sudo 请求写明目标机器、登录身份、授权范围和期限。人的通用 sudo 授权不自动成为盒子的授权。

Arbiter 请求放在静态页 URL 的 fragment 中。页面展示请求，人用通行密钥签署批准或拒绝，
由 Arbiter 专用 Firefox 扩展经 ntfy.sh 回传。pylon 用请求原文和[决定类型](arbiter-handoff.md#手机怎样发回决定)
重新计算 WebAuthn challenge，按 [W3C 步骤][webauthn-verification]检查 credential、
challenge、origin、RP ID 和用户在场、用户验证条件。每次请求只采纳有效期内第一份验签
通过的决定。拒绝结束等待，只有批准能授予权限。未签名、验签失败或请求标识不符的回复
一律忽略，截止时没有有效决定就记为超时。
页面显示与实际签名内容必须一致，审批页和登记公钥都要[防止盒子篡改](privileged-box-design.md#怎样防止审批被绕过)。

fragment 不随页面 HTTP 请求送到托管方，但页面脚本和承载链接的通知中转仍可读取；
它不是保密机制，见 [RFC 3986][uri-fragment]。沿用 uraj 11/16–11/17 的决定：请求内容
可明文经 ntfy.sh，不包含秘密。通知送达另行验证，不能把
盒内权限弹窗当作人的批准。部署前由人在目标机器的终端按现有方式授权。
部署后若另设物理控制台应急入口，须由人单独决定并留下审计记录，特权盒子的 SSH 会话不能使用。

临时需求可直接申请，不要求先登记长期能力。能力可保留在清单里，同时要求逐次批准
或仅允许临时授权；长期授权只覆盖已批准的范围和参数。通用 sudo 的操作授权明确表示
管理权限；若某项能力要求系统强制限制动作或参数，须使用能执行该限制的规则，不能
把授予通用 root 后的用途文字当作技术限制。常用命令由反思或人的反馈提出能力与授权
改进，经人批准后生效。

重复送达同一批准不能新增授权或延长有效期；已获授权内的多次独立 sudo 正常进行。
后端只处理批准与授权，不接管命令重试；SSH 断线后不能把重新执行当作天然无副作用。
请求的等待、取消、恢复、限额与优先级仍待原型细化，默认期限尚未确定。

### 审计与部署

人已接受保存结构化执行记录。第一版关联审批后端的请求与操作授权、目标机器和账号、
sudo 调用、任务结果。复用目标机器的 sudo 日志与 agent 任务记录，具体存储、保留和
关联格式在实现时确认；默认不保存完整环境或可能含秘密的输出。

记录用于追溯和排错，不证明全部动作安全、没有其他副作用或完整可重现。agent 获得
目标机器 root 后能影响该机器的本地记录，不能再把这些记录称为不受 agent 影响的证明。
后端的批准记录与目标端报告分别标明来源。

需要支持部署；实际目标、输入和权限在实现 v2 时按真实任务盘点，通过目标机器的
SSH＋sudo 路径完成已授权工作。Guix store 打包保留为独立实验，不作为 v2 当前实现或
验收的前置，也不要求普通临时命令证明源码与 binary 对应。

### 待定与验收提议

当前方案已定，账号与盒子的映射、PAM 接入和 sudo 缓存配合、规则部署方式、默认授权
期限及审计存储仍需实现时细化。原型和测试机尚未接入；已有手机实测仅为 uraj 11/17 的
[记录][sudo-tiers-progress]：Firefox 登记、批准与拒绝通过，ntfy 后台通知收不到。

后续 sudo 审批接入时，首个原型至少验证：

- 在一台测试机上[核实请求来源](privileged-box-design.md#人怎么知道是谁在申请)，确认人和 agent 不能互用授权。
- 复验特权盒子能登录宿主，普通盒子拿不到宿主登录 socket 和临时密钥，但仍能登录获准的远端。
  命令在目标机器执行，其他内网限制继续有效。
- 手机批准后，授权有效期内连续 sudo 无须反复确认；换目标、身份或超出实际授权范围
  时重新申请。禁用 sudo 时间戳缓存且不配置 `NOPASSWD` 后，每次提权仍核对有效授权，
  撤销或到期后下一次 sudo 必须失败；旧签名重放不能新建或延长授权。
- SSH 断线、后端或通知重启时不误发新授权，不自动重做已经执行的命令；已有 root
  进程和系统改动的处理范围如实说明，不把授权到期描述成完整回收 root。
- 用真实排错或部署任务核对工作是否顺畅，审批、调用与结果可关联；临时命令不以 PR
  和 store 打包为前置。长期配置变更仍能整理为 PR。
- 分别实测手机通知和手动打开链接。未部署规则的主机不会因共用后端自动取得新 sudo 权限。

## 建盒子和删盒子

授权声明式，生命周期命令式（uraj 11/15 定）：盒子策略写授权，建盒子、删盒子要显式
请求。策略文件的增删不等于建、删盒子；盒子里有未推送的提交、worktree 和 Podman 卷，
不能在读取策略目录、调整权限时顺手删除。盒子的名字和运行状态存在主机侧，不要求人给每个
Paseo workspace 提 PR。

每个盒子对应一件事，可以放多个仓库，不限一个 workshop（12/01）。已有盒子里新建
workspace 沿用本盒授权，由 agent 自己建，不再确认。旧请求中的 area、topic、space
属性不再使用。

宿主通过各盒专用的管理 socket 识别普通盒子，不信请求自报的名字。
[特权盒子](privileged-box-design.md#怎样把任务交给另一个盒子)能直接运行宿主命令，
也必须遵守下面的确认和删除规则，但操作系统无法强制它遵守。

### 新建

- 普通盒子里的 agent 可以请求新建盒子。人可直接在宿主操作，也可在宿主终端确认摘要后
  让特权盒子代办。建盒子本身不发手机审批。
  盒子里的 Paseo 权限框不能代替这个确认，原因见[权限边界](#权限边界)。
- 额外授权仍只走盒子策略 PR。创建确认只批准新建这件事，不能顺带批准请求中的挂载、
  设备或仓库写权限；管理服务只用已通过生效前检查的策略，没有策略文件就用默认授权。
  私有远端的 clone 要先取得相应读取授权；本地来源要单独列明源目录、所需 Git 数据和
  盒内目标，并由人确认。
- 批准后的流程按已定设计串起来：`box-manager` 起盒子，设置网络和挂载，按请求在盒内
  从远端 URL 或获准的本地来源 clone 仓库，起盒子 daemon，再向主机 daemon 登记 host。仓库也可以
  在盒子运行后加入；主机不在盒子仓库上运行 git，登记用盒子名作 `sourceKey`。

请求和确认摘要的内容还在讨论。建议请求带新盒子名、待加入的仓库列表和目的说明。
每项用 `source` 写远端 URL 或本地路径及起始引用；本地来源的 `target` 可省略，默认与来源同路径，路径支持
`~/...`。摘要展示展开后的来源与实际目标、当前生效策略及其提交号，本地来源另列
核对过的源目录及所需 Git 数据，把 agent 自述单列。请求标识、
有效期、待确认请求上限及失败后的重试和清理方式，实施前仍需定清。

### 删除和恢复

- agent 只能请求删除自己所在的盒子，删别的盒子只能由人在主机上做
  （uraj 11/15 定，11/16 起对象从 workspace 改为盒子）。普通盒子的删除目标由本盒管理 socket 确定。
- 删除前检查盒子内所有仓库及 worktree 的未推送提交、stash、未提交改动、未跟踪文件，
  以及非空 Podman 卷和运行中的 agent（uraj 11/15 定）。检查在盒子里做；检查干净时
  一次确认，有内容时列出后仍可由人确认删除。检查失败或结果不全不能显示成“干净”。
- 删除先停盒子、清理本盒服务转发，在主机 daemon 上注销 host，再把状态和盒子专属数据放进盒子回收站，
  保留一个月后才清除，期间可恢复（uraj 11/15 定）。保留范围须覆盖仓库、worktree、
  盒内家目录、`$PASEO_HOME` 和盒子内 Podman 的卷等持久数据；主机共享路径的原件不删。
- 恢复沿用原来的 `server-id` 和会话状态，按重建流程去掉旧 PID 锁，
  并重新登记；启动时仍按当前生效策略授权，不因恢复而重新获得已撤销的权限。
  恢复[特权盒子](privileged-box-design.md#只让专用盒子连上宿主)时还须核实原来的身份和用途。

一个月保留期是避免误删的缓冲，不替代删前检查。宿主 CLI 的[检查范围](../../boxes.md#删除和恢复)
随确认摘要显示。分支有远端 upstream 时只跟它比较，upstream 丢失则提示。
没有远端 upstream 的分支和 detached HEAD 对照所有本地远端跟踪引用，报告没有任何引用
覆盖的提交。没有配置远端的本地分支即使有残留的跟踪引用也会提示。

### 删除后的 app 记录

主机 daemon 的 host 登记和 app 自己保存的连接是两份状态。核对 Paseo v0.18.1 的
[发现代码][paseo-host-discovery]，它遍历发现结果新增或更新连接，没有随登记消失而清除
旧连接；app 另有[删除 host 和连接的操作][paseo-host-remove]。因此 `host rm` 后不能承诺
app 里的旧 host 自动消失，也不能把 app 仍保存的连接记录当成盒子仍在运行。

12/01 人决定：第一版在 app 手动清理已删除盒子的连接记录，验证可行后再考虑自动化。这样先复用
已有删除操作，不增加自动清理逻辑；桌面、手机的删除入口和恢复后的显示尚未实测，
第 3 步验证。以后若做自动清理，再验证不会误删独立的直连记录。

### 生命周期的待定项

- 创建请求和确认摘要采用哪些字段，失败后怎样重试和清理。A：采用上面的最小请求和
  摘要，让 agent 请求、人在主机确认，要实现请求标识、有效期和待确认队列；B：第一版
  只提供人的主机命令，agent 准备参数，少做请求队列，但每次要人操作。建议 A，沿用
  agent 代加的方向，具体字段和失败处理先定清。
- profile 和 Paseo 的升级、worktree 与 Podman 镜像和卷的空间回收，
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
- 普通盒子不能冒用别盒身份、申请删除别盒或借创建确认扩大授权。
  恢复同名旧普通盒子时，验证它拿不到宿主 SSH 授权。
- 删前检查覆盖多个仓库和 worktree；有未推送提交、stash、脏文件、非空卷、运行中 agent
  或检查失败时如实显示。测试使用专门的测试盒子和可丢弃数据。
- 删除后盒子停止、主机 host 注销、共享路径原件仍在；保留期内恢复仓库、worktree、卷和
  Paseo 身份，撤销过的授权不恢复。到期清理能处理 subordinate ID 所属文件，只清本盒数据。
- 桌面和手机上已删除盒子的连接记录能清理，恢复后没有重复 host；核对运行时实际采用的 Paseo 版本。

## 不用 Paseo 时怎么进盒子

盒子是带 shell 的开发机，Paseo daemon 只是其中一个服务（uraj 11/15 定）。分三层：
盒子本身负责生命周期和授权；独立入口负责进入；Paseo daemon 负责 app 和它托管的 agent。
提供在主机上进入已有盒子的入口，背后用 `podman exec`，可以开 shell 或直接运行某个
coding agent，不单独重做 v1 的启动体验。

Podman 的 [exec 文档][podman-exec]支持指定运行用户和盒内工作目录；入口要进入普通
agent 用户，沿用盒内家目录和本盒授权，不能默认进初始化用的 root 身份。不把主机的
Podman 管理 socket 交给盒子。盒内可执行文件和工作目录都由盒内解释，不要求主机上有
同一份 checkout。

这个入口不依赖 Paseo daemon 正常运行；退出 shell 不等于删除盒子。直接启动的 coding
agent 沿用 11/30 的取舍，不增加终端 hooks；Paseo 的状态和完成通知验收针对它直接托管
的 agent。第 3 步验证 daemon 停止时仍能进入，用户、HOME、工作目录和权限正确，退出再
进入后文件仍在。独立入口本身还没实现，v1 在 v2 稳定前照常可用。

[uraj-v2]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/README.md
[openssh-sshd]: https://man.openbsd.org/sshd
[sudo-tiers-progress]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261116-sudo-tiers/TODO.md
[approval-page]: https://github.com/wenxin-wang/arbiter
[webauthn-verification]: https://www.w3.org/TR/webauthn-3/#sctn-verifying-assertion
[uri-fragment]: https://www.rfc-editor.org/rfc/rfc3986#section-3.5
[guix-profiles]: https://guix.gnu.org/cookbook/en/guix-cookbook.pdf
[shepherd-manual]: https://www.gnu.org/software/shepherd/manual/shepherd.pdf
[box-prototype]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/box-prototype-design-20261115.md
[zombie-debug]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/pasta-zombie-debug-20261115.md
[network-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/box-network-measure-20261115.md
[grants-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/grants-measure-20261115.md
[devices-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/devices-measure-20261115.md
[guix-podman]: https://guix.gnu.org/manual/devel/en/html_node/Miscellaneous-Services.html
[podman-cgroupfs]: https://github.com/podman-container-tools/podman/discussions/21578
[route-design]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/paseo-route-design-20261115.md
[route-c-measure]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/projects/261115-contained-agent-v2/route-c-measure-20261115.md
[paseo-loopback-endpoint]: https://github.com/getpaseo/paseo/blob/v0.21.3/packages/server/src/server/loopback-agent-endpoint.ts
[paseo-mcp]: https://github.com/getpaseo/paseo/blob/v0.21.3/public-docs/mcp.md
[connected-hosts]: https://github.com/getpaseo/paseo/blob/v0.18.1/docs/connected-hosts.md
[paseo-host-discovery]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2613-L2661
[paseo-host-remove]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/app/src/runtime/host-runtime.ts#L2399-L2433
[podman-exec]: https://docs.podman.io/en/latest/markdown/podman-exec.1.html
[paseo-codex-provider]: https://github.com/getpaseo/paseo/blob/v0.18.1/packages/server/src/server/agent/providers/codex-app-server-agent.ts#L2829-L2851
[paseo-browser-routing]: https://github.com/getpaseo/paseo/blob/v0.21.3/packages/app/src/desktop/browser/proxy/internal/classify.ts#L167-L203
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
