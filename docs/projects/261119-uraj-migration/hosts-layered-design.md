# 面向多宿主与 foreign distro 的分层系统架构设计

关联项目：[uraj-migration](README.md)（[TODO](TODO.md)）；涉及领域：[hosts](../../hosts.md)、[secrets](../../secrets.md)、[boxes](../../boxes.md)、[guix-packages](../../guix-packages.md)、[skills](../../skills.md)。

本文基于 `uraj` `origin/main`（提交 `766b3df058936715c4e381682bed1dcfe2d5492a`）与 `pylon` 当前锁定 Guix 提交（`da9a874de3854c5511cf55de371bae2eb70f5d6e`）的源码核对，回答四个问题：

1. `pylon` 怎样划分 System、独立 Home、独立软件 profile 与运行时状态，使 `lappie`、`hypie`、`storie` 与 foreign distro 共用底座而不互相冲突；
2. 外部 Guix channel 与 channel lock 怎样分层，兼顾 `/gnu/store` 复用与第三方小 channel 波动隔离；
3. SOPS 加密的**宿主秘密**与私有仓库明文管理的**宿主隐私**怎样切分边界（含 `/gnu/store` 可见性与 `guix-publish`/盒子边界），并与公开仓库 `pylon` 对接；
4. `lappie` 怎样在功能不降级、补齐既有宿主机缺口的前提下，从 `uraj` 无损切换到 `pylon` 并具备完整可验证的回滚路径。

---

## 核心结论

1. **System 与 Home 解耦，正式安装态不再把 Guix Home 嵌入 System。**
   `lappie`、`hypie`、`storie` 与 foreign distro（如工作机 Ubuntu）统一通过独立的 `guix home reconfigure` 管理用户桌面与开发环境；Guix System 只负责内核、硬件 workaround、分区与挂载、系统级服务（NetworkManager、蓝牙、pcscd、PAM/keyring、polkit、rootless Podman 底座、strongSwan、autofs/NFS、SOPS 解密、`sysctl`）以及无桌面依赖的 System Shepherd 常驻服务。仅在桌面机型的 `TO_ISO=1` 活镜像路径按需内嵌最小图形救援 Home，避免安装态与活镜像互相拖累。
2. **丢弃 `uraj` v1 遗产，桌面 `paseo-desktop` 与盒子使用同源包，平滑收敛服务与文档命名。**
   不迁入 `contained-agent` v1、旧版 `uraj home llm` / `paseo` / `paseo-broker` / `contained-podman` 与 v1 GitHub PAT 体系。桌面端 `paseo-desktop` 直接使用 `pylon` 自身 `(pylon packages llm)` 维护的 `paseo`（当前 `0.23.0`），与 `box-host` / `box-guest` 同源构建。文档、术语表与命令中的 `contained-agent-v2` / `v2` 收敛到 `boxes`；线上 System Shepherd 服务 `paseo-host-v2` 按三阶段安全顺序（阶段 1 保留旧主名并追加新别名 `(provision '(paseo-host-v2 paseo-host))`，全宿主受控重启确认双名注册后再推进阶段 2 切换主名、阶段 3 删除旧别名）过渡到 `paseo-host`，避免在线 `reconfigure` 触发服务查找失败或端口冲突。
3. **剔除三个小众外部 channel，采用“同源基线双层 channel lock”。**
   将 `ghostty`（源自 `pantherx` 的 `.deb` 重打包定义）与 `scrcpy`（源自 `small-guix` 的 Meson 构建定义）迁入 `pylon` 自身包模块后，移除 `pantherx`、`small-guix`、`gocix` 三个 channel。保留 `env/guix/channels-lock.scm`（仅 `guix` + `nonguix`）供 `box-host`/`box-guest`/`box-harnesses`/`lark-cli` 使用；新增 `env/guix/channels-hosts-lock.scm`，与核心锁共享同一组 `guix` + `nonguix` 提交，并仅追加 `rosenthal`、`sops-guix`、`shikanox` 三个宿主/桌面必需 channel。Guix System 自身（`system/base.scm`）读取 `channels-hosts-lock.scm`。
4. **严格切分公开仓、私有仓明文隐私与 SOPS 密文，并诚实划定 `/gnu/store` 可见边界。**
   - 公开仓库 `pylon` 仅保留通用模块、公开模板、补丁和合成测试夹具（RFC 5737/2606 占位值），不含任何私人拓扑、个人密钥、真实密文或无分发许可的固件原件（`SSDT10.aml` 留在私有输入侧，公开仓仅维护补丁与 SHA-256 校验）。
   - 非凭证的**宿主隐私**以明文纯数据存放在独立**私有配置仓库**（Guile 通过 `read` 读取数据，不以 `root` 执行私有脚本），通过 `PYLON_PRIVATE_DIR` 显式传入并默认失败关闭（fail-closed，即缺少配置或校验不通过时直接中止，不静默回退占位值）。
   - 只有真正的凭据（密码、API token、私钥、以及知晓链接本身即可投递审批通知的 capability URL）才由 SOPS 加密，运行时由 `sops-guix` 解密至 `ramfs` `/run/secrets/`（`0400`），永不进入 `/gnu/store`。
   - **明确 `/gnu/store` 可见面**：进入 `/gnu/store` 的配置不仅本机普通用户可读，还会对只读挂载 `/gnu/store` 的盒子以及访问 `guix-publish` 的局域网客户端可见。因此须把“允许进本机 store 的低敏宿主参数”（如账号名、NAS 挂载地址）与“须对盒子和局域网保密的运行时配置”（如 VPN 服务器域名/身份、密码）区分处理，并在 `lappie` 等便携设备上默认关闭面向全网口的 `guix-publish`（可按需开启）。
5. **领域表新增 `secrets`（`explain`）与 `hosts`（`operate`），不抬高既有领域级别。**
   `secrets` 独立维护秘密/隐私边界、纯数据私有配置校验与 SOPS 接入，不依赖 `guix-packages`、`boxes` 或 `skills`；`hosts` 按 `operate` 维护多宿主系统与桌面 Home，依赖 `guix-packages`、`boxes`、`secrets`。

---

## 一、`uraj` 现状盘点与 `pylon` 目标架构对照

下表区分**已核实的 `uraj`（`766b3df`）现状**与 **`pylon` 拟议目标**，避免把现状和方案混为一谈。

### 1.1 `uraj`（`766b3df`）四类宿主现状（已核实）

| 维度 | `lappie`（`uraj` 现状） | `hypie`（`uraj` 现状） | `storie`（`uraj` 现状） | foreign distro（`uraj` 现状） |
|---|---|---|---|---|
| 底层 OS | Guix System（桌面笔记本） | Guix System（桌面 + 计算 GPU） | Guix System（无头 NAS） | Ubuntu 等发行版 + Ansible 主机层（`env/playbooks/foreign-desktop.yml`） |
| 硬件与内核 | ASUS Adol Book Air 14 SSDT10 initrd 覆盖（原件放 `vendor/`）、`amdgpu.dcdebugmask=0x410`、zswap(zstd)+休眠、背光调度、F11 摄像头通知 | Intel 核显桌面 + GTX 1080 闭源 580 计算驱动（非全局替换 Mesa）、MT7921U 模块、`it87` 风扇控制、zswap | `it87` + `drivetemp` 风扇控制、`host-macvlan` `host0`、多盘 ZFS | 发行版内核；可选宿主 NVIDIA 闭源驱动与企业 CA |
| 存储布局 | EFI + swap + Btrfs 6 子卷（`@root`/`@home`/`@var`/`@gnu`/`@data`/`@snapshots`） | EFI + swap + Btrfs 5 子卷（无 `@data`）+ 既有 ZFS `data` 池 | EFI + swap + Btrfs 6 子卷 + 既有 ZFS `core-data`/`media-data` 池 + NFSv4 导出 + scrub/snapshot 定时器 | 发行版文件系统 |
| Home 部署方式 | **嵌入式 Home**（`guix-home-with-environment-service-type`），另用 `OS_DEPLOY_TARGET=home` 变通 | **嵌入式 Home** | 主用户嵌入式 Home；非主用户独立 `guix home reconfigure` | **独立 Home**（`env/guix/os/home.scm`） |
| Agent 与盒子服务 | 混跑 v1（桌面 Home `contained-agent` / `paseo` / `paseo-broker` / `contained-podman`）+ `pylon` 宿主服务（`paseo-host-v2`、`pylon-host-ssh`、`pylon-agent-connect`、`pylon-boxes-autostart`、`pylon-auto-update`）；无 `pylon-approvals` | v1 桌面 + 系统级 `paseo` + Redroid/MAA 容器服务 | 主用户 v1 `paseo` + `paseo-relay` + Immich/new-api/OpenClaw/备用 MAA + 非主用户的 `pylon` 服务（`paseo-host-v2`、`pylon-boxes-autostart`、`pylon-agent-connect`） | 工作机关闭 v1 托管 Paseo（`%paseo-setup #f`），仍安装 v1 `contained-agent` |
| 活镜像（`TO_ISO=1`） | 嵌入完整桌面 Home，不含 VPN/NFS/盒子/SOPS | 嵌入完整桌面 Home + 导入 ZFS 池不挂载 + **含 `lappie` 的 VPN SOPS 密文**（靠管理员 GPG 卡临时解锁） | 嵌入无头 Home + 导入 ZFS 池不挂载，无 NFS/Docker/SOPS | 不适用 |
| 已知未入配置缺口 | `pylon-approvals` 仍在临时 `tmux`；桌面 `paseo` 与 `box-host` 版本割裂；`fs.inotify.max_user_instances` 沿用默认 `128`；approvals 默认 `host_label` 拼出 `lappie-lappie` | 待后续迁入 | 待后续迁入 | 待后续迁入 |

### 1.2 `pylon` 分层目标定位

- **本次落地（PR 1–3）**：建立面向四类形态的共享底座与 `secrets`/`hosts` 领域，完整落地 `lappie`（System + 独立桌面 Home + `TO_ISO=1` 活镜像），补齐全部四项缺口，清理 `contained-agent-v2` 命名，并确保独立桌面 Home 在 `guix-system` 与 `foreign` 两种目标下均通过求值校验。
- **后续铺路（已预留扩展点，不强塞进本次 PR）**：`hypie`（`btrfs-root-file-systems #:include-data? #f`、`mt7921u-linux-module`、`strongswan-services #:at-boot`、per-profile NVIDIA 变换）、`storie`（`server-base-os`、多用户 `pylon-host-services` 参数化、NFS/ZFS 模块化）、foreign distro（`<home-target>` 自动适配与 `local-ca-certs`、主机 playbook 后续迁入）。

---

## 二、四层架构设计与更新、回滚边界

沿用[Guix 环境组合](../../resources/guix-environment-composition.md)已验证的原则，把一台宿主的软件与配置划成四层，明确各层分别负责什么：

```mermaid
flowchart TD
    L1["Layer 1: System 层（Guix System / Foreign 由发行版+Ansible 承担）\n内核、initrd、硬件、Btrfs/ZFS、udev/hwdb、PAM、NetworkManager、\nrootless Podman 底座、VPN、autofs/NFS、sysctl、SOPS 解密、System Shepherd"]
    L2["Layer 2: 独立 Guix Home 层（Guix System 与 Foreign Distro 共用）\nShell/Dev 工具、Emacs、niri/noctalia/fcitx5/rime/ghostty/satty/firefox/feishu/\npaseo-desktop、dotfiles、会话级 Shepherd（随登录起停）"]
    L3["Layer 3: 独立软件 Profile 层（~/.local/state/pylon/profiles/*）\nbox-host、box-guest、box-harnesses、lark-cli（及未来独立 GPU/工具 profile）"]
    L4["Layer 4: 运行时状态、明文隐私与 SOPS 秘密层\n~/.local/state、~/.config、/var/lib、/run/pylon/<uid>、\nPYLON_PRIVATE_DIR（私有仓）、/run/secrets（SOPS ramfs 解密）"]

    L1 -->|"仅通过运行时路径调用（不 import Home/Profile 派生）"| L3
    L1 -->|"greetd 登录会话 source ~/.guix-home"| L2
    L1 -->|"运行时解密至 /run/secrets"| L4
    L2 -.->|"不依赖 /run/secrets"| L4
    L3 -->|"读写持久状态与运行时 socket"| L4
```

### 2.1 各层职责、更新与回滚周期

| 层级 | 部署入口 | 变更频率 | 更新影响面 | 回滚方式 | 解耦机制 |
|---|---|---|---|---|---|
| **System 层** | `guix time-machine -C env/guix/channels-hosts-lock.scm -- system reconfigure` | 低（内核、驱动、系统服务、VPN、挂载、sysctl） | 只重建 OS 与系统服务，不触碰也不覆盖用户 Home 或盒子 profile | `sudo guix system roll-back` 或 GRUB 历史 generation（注：不自动回滚运行中守护进程、独立 profile 或应用数据） | System Shepherd 只保存 `~/.local/state/pylon/profiles/box-host/bin/pylon` 运行时路径，不 import `box-host` 或 Home 派生 |
| **独立 Guix Home 层** | `guix time-machine -C env/guix/channels-hosts-lock.scm -- home reconfigure` | 中（dotfiles、Emacs、桌面应用、`paseo-desktop`） | 仅更新当前用户 `~/.guix-home`，无需 `sudo`，重启不会被系统覆盖 | `guix home roll-back`（首次从嵌入式 Home 切出前无独立历史代，见第九节回滚预案） | 脱离 `guix-home-service-type` 嵌入；不再需要 `OS_DEPLOY_TARGET=home` 与 `home-activation.py` 同步等待 |
| **独立软件 Profile 层** | `guix time-machine -C env/guix/channels-lock.scm -- package -p ... -m ...` | 高（harness 发版、`pylon`/`paseo` 迭代、`lark-cli` 升级） | 仅更新目标 profile，不影响 System、Home 或其他 profile | `guix package -p <profile> --roll-back` | 每组独立 manifest 与 GC root；热更新 profile（`box-harnesses`、`lark-cli`）切换后盒内新进程生效 |
| **运行时状态层** | 应用自身 / `pylon skills update` / SOPS 解密 | 持续 | 应用数据、登录态、会话、策略快照独立演进 | 各自备份或快照恢复 | 永不进入 `/gnu/store` |

### 2.2 为什么安装态不再把 Home 嵌入 System？

在 `uraj` 中，`lappie.scm` 通过 `guix-home-with-environment-service-type` 将完整桌面 Home 嵌入 OS，带来了四项实际负担（已核实于 `uraj/docs/guix/home-only-deploy-guide.md` 与 `src/guix/uraj/system/home.scm`）：

1. 改一行 dotfile 或升级飞书/Firefox 都要重新求值整套 OS；变通引入的 `OS_DEPLOY_TARGET=home` 仍要加载整个 System 定义，且下次重启时系统内嵌的旧 Home 激活会把独立部署的新 Home 覆盖回去。
2. 为了让 v1 Paseo 秘密先于 Home 激活，额外维护了 `home-activation.py`、`guix-home-with-environment-service-type`、`home-activation-dependency` 等胶水；丢弃 v1 后整套胶水不再需要。
3. `storie` 的多用户账号已经使用独立 Home，foreign distro 也只能独立运行 `guix home reconfigure`。
4. 全部改为独立 Home 后，Guix System 与 foreign distro 共用同一套 Home 入口和回滚方式。

**`paseo-desktop` 的归属**：桌面端 `paseo-desktop` 直接放入独立桌面 Home（引用 `(pylon packages llm) paseo`），与 `box-host` / `box-guest` 同源。在同一 `pylon` 提交与同一 `guix`+`nonguix` 锁基线下同步更新三者时，三处可共用同一 `/gnu/store` `paseo` 产物（若后续单独更新其中一处、或 foreign distro 启用了 NVIDIA grafting，则对应产物会随输入变化而不同，需按需同步更新）。由于 Home 已脱离 System，更新 `paseo-desktop` 无需重配 System，foreign distro 也能开箱即用。

**`TO_ISO=1` 活镜像策略**：安装态脱离嵌入 Home 后，活镜像的 `/home/<user>` 是空白 tmpfs，如果 VT1 仍启动 `tuigreet -> niri` 却没有 `~/.guix-home`，登录会直接失败。因此：
- **桌面机型（如 `lappie`）**：`TO_ISO=1` 时由 `to-iso` 仅在活镜像内嵌一个**最小图形救援 Home**（提供 `niri`、`noctalia-shell`、`ghostty`、`firefox`、`network-manager-applet`、`wl-clipboard`、`xwayland-satellite`，以及 `niri-greetd-user-session` 必需的 `bash` 登录环境、`dbus-run-session`、`shepherd-for-home`、启动会话 Shepherd 的精简 `niri/config.kdl` 和 `polkit-agent`），省略 Emacs、飞书、Rime、Satty、Wireshark、scrcpy 等日常重软件；传入 `ISO_CONSOLE=1` 可切为纯控制台 `agreety` 活镜像。
- **服务器机型（如 `storie`）**：`TO_ISO=1` 默认纯控制台活镜像。
- **构建机签名公钥**：沿用 `uraj` 的 `iso-services` 规则——仅在 `TO_ISO=1` 且构建机存在可读的 `/etc/guix/signing-key.pub` 时将其加入活镜像信任列表并启用 Avahi 自动发现，绝不在安装态 OS 中读取构建机公钥。

---

## 三、Guix System 与 Foreign Distro 的 10 类冲突及分层化解

通过显式 `<home-target>`（`(pylon home context)`）和层职责切分，提前化解 Guix System 与 foreign distro 在 Home、profile、服务和依赖上的 10 类冲突：

| 冲突点 | Guix System 行为 | Foreign Distro（如 Ubuntu）行为 | `pylon` 分层化解方案 |
|---|---|---|---|
| **1. 求值机环境污染** | 常在开发机交叉构建目标机（如 `guix deploy` 或构建 ISO），构建机 `/etc/os-release`、systemd、GPU 与目标机无关 | 在本机运行 `guix home reconfigure`，需感知本机发行版、systemd、企业 CA 与 NVIDIA 内核模块版本 | `guix-system-home-target` 零探测构建机文件系统；仅 `foreign-home-target` 读取本机环境。`env/guix/home/desktop.scm` 依据 `/run/current-system` 自动判定，并支持 `PYLON_HOME_TARGET=guix-system\|foreign` 显式覆盖 |
| **2. Secret Service / Keyring 与 SSH Agent** | System 配置 `gnome-keyring-service-type`（greetd PAM 解锁），Home 安装 `gnome-keyring` 并运行一次性 `gnome-keyring-secrets` | 发行版自带 `gnome-keyring` 与 PAM 解锁；Home 若再装会抢占 `org.freedesktop.secrets`。发行版 `gcr-ssh-agent` 会抢占 `SSH_AUTH_SOCK` | 仅在 `guix-system` 目标安装/初始化 `gnome-keyring`；两种目标均禁用 GNOME/GCR SSH agent（autostart `Hidden=true` + mask `gcr-ssh-agent.{socket,service}`），由 Home `gpg-agent` 提供 `SSH_AUTH_SOCK` 且保留 `ssh -A` 已有转发 |
| **3. GnuPG Agent 与 `pcscd`** | System 运行 `pcscd-service-type`；无 systemd 冲突 | 发行版通过 apt 提供 `pcscd`；`systemd --user` 的 `gpg-agent*.socket` 会抢占 `$XDG_RUNTIME_DIR/gnupg` | 保留带存在性检查的 `mask-host-gpg-agent-systemd-units`（仅在 `/usr/lib/systemd/user/gpg-agent.socket` 或 `/lib/systemd/user/gpg-agent.socket` 存在时写入 `/dev/null` 软链），Guix System 上自动跳过 |
| **4. `xdg-desktop-portal` 激活** | `dbus-run-session` 按 `.service` 文件按需激活；Home Shepherd 同时启动会竞争 `org.freedesktop.background.Monitor` 并撞 respawn 上限 | GDM 启动的 `niri-session` 不在 systemd graphical-session 中，D-Bus `SystemdService=` 激活必败并导致 GTK4/Chromium/飞书启动阻塞约 90 秒 | 由 `(home-target-systemd? target)` 自动切换：Guix System 走 D-Bus 激活，systemd foreign distro 由 Home Shepherd 托管 `xdg-desktop-portal{,-gnome,-gtk}` |
| **5. Noctalia 锁屏 PAM** | System 提供 setuid `/run/privileged/bin/unix_chkpwd`，Home 用原版 `noctalia-shell` | Guix `libpam` 忽略 Ubuntu `@include`，须通过 `patchelf --add-needed` 预加载宿主 multiarch PAM 闭包 | `noctalia-for-host` 仅在 `foreign?` 且 `/etc/os-release` 命中已知 Ubuntu 闭包且全部宿主库存在时打补丁，Guix System 永远选原版 |
| **6. Paseo 与盒子守护进程** | System Shepherd 托管 `paseo-host`、`pylon-host-ssh`、`pylon-approvals`、`pylon-agent-connect`、`pylon-boxes-autostart`、`pylon-auto-update`，使用 `/run/pylon/<uid>` | 工作机不接管宿主 Paseo daemon，由桌面客户端自行管理或连远端 | Home 层不声明任何 Paseo daemon 或盒子服务，仅安装 `paseo-desktop` 客户端，避免与工作机或宿主 System Shepherd 冲突 |
| **7. 音频栈（PipeWire / PulseAudio）** | Home Shepherd 运行 `home-pipewire-service-type`（含 BlueZ release 修复），System 提供 `rtkit` | Ubuntu `systemd --user` 可能已占 `pipewire-0` / `pulse/native` | 依赖 foreign distro 主机层 `niri-session` 包装脚本在启动 `niri --session` 前停止宿主 audio user units；Home 侧声明保持一致（迁入 foreign playbook 时补充实机验收） |
| **8. 企业 CA 证书与 Firefox NSS** | 仅使用标准 `nss-certs` | 受管工作机在 `/usr/local/share/ca-certificates` 下发企业根证书，Guix `git`/`curl` 与 Firefox 均默认不认 | 仅在 `foreign?` 且 `/usr/local/share/ca-certificates` 存在时启用 `local-ca-certs` 与 `firefox-local-ca-certs-service`，Guix System 永不读取构建机证书目录 |
| **9. NVIDIA 依赖替换（grafting）** | `hypie` 桌面跑 Intel 核显，System 装 `nvidia-service-type` 供计算，不全局替换 Mesa；单个 GPU 应用可走独立 profile 变换 | 带 NVIDIA 独显的 foreign 桌面机需要与宿主内核模块版本精确匹配的 `nvda` 通过 grafting（不重编上游包、直接替换其 store 依赖路径）覆盖 Mesa，并让宿主 EGL 目录排在前面防止宿主 GTK/Wayland 应用崩溃 | 将 NVIDIA 变换留在独立模块，按机型/profile 显式启用，不在公共桌面 Home 中无条件注入 |
| **10. Dotfiles 硬编码用户路径** | `uraj` 的 `niri/config.kdl` 与 `corplink.desktop` 硬编码 `/home/wenxin/...` | 不同机器或用户账号名可能不同 | `camera-privacy-notify`、`corplink` 改为经 `PATH` 调用，`screenshot.py`/`workspace-up.py` 经 `$HOME` 或生成的包装入口调用，`QT_PLUGIN_PATH` 改用 Home 环境变量服务设置（`$HOME/.guix-home/profile/lib/qt6/plugins`） |

---

## 四、外部 Guix Channel 盘点与 Channel Lock 分层论证

### 4.1 `uraj` 原 8 个外部 Channel 的实际依赖核查（已核实）

对照 `uraj` `766b3df` 全部 `.scm` 引用及 `pylon` 当前锁定 Guix 提交 `da9a874de`（及盒内 Guix `da72b1c`）的包源码：

| `uraj` 原 channel | `uraj` 实际引用点 | 在 `pylon` 中的去留与理由 |
|---|---|---|
| `guix` | 核心系统、Home 与全部基础包 | **保留**（核心基线） |
| `nonguix` | `linux`、`linux-firmware`、`microcode-initrd`、`firefox`、`nvidia`、`binary-build-system`、`chromium-binary-build-system` | **保留**（核心基线，与现有 `env/guix/channels-lock.scm` 对齐） |
| `rosenthal` | `%rosenthal-desktop-services/base`、`greetd-tuigreet-session`、`home-fcitx5-service-type`、以及 `hypie`/`storie` 的 `zfs-service-type` | **保留（仅宿主/桌面层）**：维护活跃，ZFS 与 fcitx5 复用价值高 |
| `sops-guix` | `sops-secrets-service-type`、`sops-secret`（仅 Guix System 宿主使用） | **保留（仅宿主层）**：Guix System 宿主 SOPS 解密核心 |
| `shikanox` | `satty`（桌面截图标注，含完整 Cargo 依赖表）及 `storie`/`hypie` 的新版 `docker` | **保留（仅宿主/桌面层）**：上游 Guix 仍未收录 `satty`，自维护两百余个 Rust crate 输入成本高 |
| `pantherx` | 仅用于 `ghostty`（`uraj/src/guix/uraj/packages/terminals.scm` 仅 32 行覆写来源，实际 `.deb` 重打包定义在 `pantherx` 上游 `px/packages/terminals.scm`，约 93 行）及已废弃的 v1 LLM 包 | **剔除**：将 `ghostty` 的 `binary-build-system` 定义直接迁入 `(pylon packages desktop)` |
| `small-guix` | 仅用于 `scrcpy`（上游 `small-guix/packages/scrcpy.scm` 约 108 行标准 Meson 构建定义，仅依赖上游 Guix 包与预构建 `scrcpy-server`） | **剔除**：将 `scrcpy` 直接迁入 `(pylon packages desktop)` |
| `gocix` | 仅因 `small-guix` 传递依赖而存在 | **剔除**：随 `small-guix` 一并移除 |

**基于锁定 Guix `da9a874de` 核实的包版本现状**：
- `shepherd` 仍指向 `0.10.5`（其 `reboot` 客户端不支持 `--kexec`），`shepherd-1.0` 仍存在且版本为 `1.0.9`。因此 `elogind-with-shepherd-kexec` **必须继续引用 `shepherd-1.0`**，不可改为 `shepherd`。
- `niri`（`26.04`）、`libinput-minimal`（`1.29.1`）、`pipewire`（`1.6.8`）、`ksshaskpass`（`6.5.5`）均未合入 `uraj` 所打的四项上游修复，迁入 `pylon` 时全部保留对应补丁。

### 4.2 全局统一 `channels-lock.scm` vs 分层 Channel Lock 的权衡

Profile 分层（划分求值、部署、激活与回滚单位）与 channel lock 文件数量是独立的：共用一份锁文件时，各 profile 依然可以独立更新与回滚。选择锁文件数量时的核心取舍是两件事：

- **同基线 store 复用**：`guix` 与 `nonguix` 决定 glibc、Python、Git、Podman、Mesa、Chromium、内核等基础闭包。若盒子与宿主长期停留在不同的 `guix` 提交上，同一台宿主会同时保留多套基础闭包，增加下载与磁盘占用，并增加挑选多组 Nonguix CI 配对提交的维护成本。
- **隔离第三方小 channel 波动面**：`box-host`、`box-guest`、`box-harnesses`、`lark-cli` 都不依赖 `rosenthal`、`sops-guix` 或 `shikanox`。若把这 3 个小 channel 合并进全局唯一锁，一旦新 `guix` 提交导致某个小 channel 模块求值报错，会连带阻塞盒子 profile 升级，同时扩大盒子构建的信任面（多 3 个外部仓库与签名密钥）和 inferior 求值开销。

| 方案 | store 复用 | 盒子构建抗波动性 | 信任面与维护成本 | 结论 |
|---|---|---|---|---|
| A. 全局单一 `channels-lock.scm`（5 channel） | 高（全部 profile 强制同基线） | 差：宿主小 channel 故障即阻塞盒子升级 | 盒子侧被迫信任 3 个不使用的 channel | 不推荐 |
| **B. 同源基线双层锁（推荐）**：`channels-lock.scm`（仅 `guix`+`nonguix`）+ `channels-hosts-lock.scm`（复用相同 `guix`+`nonguix` + `rosenthal`/`sops-guix`/`shikanox`） | **常态同基线共享**（单测校验两者 `guix`/`nonguix` 提交一致，允许显式注释标注临时分叉；实际产物复用仍取决于各 profile 是否同步更新及有无 grafting） | **高**：小 channel 暂不兼容新 Guix 时，可先推进核心锁供盒子使用，待小 channel 修复后再对齐宿主锁 | 盒子保持最小 2-channel 锁；宿主侧仅维护 1 份扩展锁 | **推荐采用** |
| C. System / Home / Box 各自完全独立锁 | 低：多套基础闭包长期并存 | 最高 | 维护多份 Nonguix 配对锁，收益低于成本 | 不推荐 |

**宿主系统默认 Guix 与 `trusted-channels.scm`**：
- `(pylon system base)` 的 `locked-channels` 读取 `env/guix/channels-hosts-lock.scm`（而非仅 2 个 channel 的 `channels-lock.scm`），确保宿主系统内置的 `guix` 与 `guix pull` 具备完整 5 个宿主/桌面 channel。
- 如需保留给用户侧参考的 `trusted-channels.scm`，同样移除 `pantherx`、`small-guix`、`gocix`，仅保留上述 5 个 channel 的 introduction 签名。

---

## 五、秘密（SOPS）与隐私（私有仓明文）的严格边界

`pylon` 是公开仓库。按“泄露后是否直接导致未授权访问”以及“在宿主机上是否允许进入 `/gnu/store`”严格切分资产。

### 5.1 三方资产与 `/gnu/store` 可见边界

| 资产类别 | 存放位置 | 是否加密 | 是否进入 `/gnu/store` | 可见范围与安全前提 |
|---|---|---|---|---|
| **公开能力、模板与补丁** | 公开仓 `pylon` | 否 | 是 | 全网公开；不含个人拓扑、凭据或无许可固件原件 |
| **宿主隐私（A 类：允许进本机 store 的构建期参数）** | 私有配置仓库 `privacy/`、`keys/` | **否（明文纯数据）** | **是**（仅在宿主本地构建时进入本机 store） | **本机普通用户、只读挂载 `/gnu/store` 的所有盒子，以及能访问本机 `guix-publish` 的局域网客户端均可能读到**。只放非凭据且允许同机盒子知晓的构建期参数（如账号名、NAS 挂载地址、信任的 substitute 公钥、SSH 公钥、显示器排布） |
| **宿主隐私（B 类：不进 `/gnu/store` 的运行时私有配置）** | 私有配置仓库 `privacy/`（或同步到宿主 `/etc/pylon-private/` `root:root 0600`） | **否（明文）** | **否** | 仅宿主 root 或指定运维账号可读，**盒子和 `guix-publish` 均不可见**。适用于不想暴露给盒内 agent 或局域网的非凭据隐私（例如 VPN 服务器域名/自定义端口/身份 ID） |
| **宿主秘密（secrets）** | 私有配置仓库 `secrets/`（同仓 `.sops.yaml`） | **是（SOPS 加密）** | **仅密文进 store，明文永不进 store** | 仅目标机运行时由 `sops-guix` 从 `/etc/ssh/ssh_host_ed25519_key` 派生 `/var/lib/sops/age/keys.txt`（`0400`），解密至 `ramfs` `/run/secrets/`（`0400`）。适用于所有密码、API token、私钥与 capability URL（知晓 URL 本身即可投递/访问的链接） |

> **对 `guix-publish` 的收口**：`uraj` 在共享 `base.scm` 中默认开启监听 `0.0.0.0:8080` 且启用 Avahi 广播的 `guix-publish`。便携笔记本（`lappie`）经常接入外部或不可信 Wi-Fi，在此场景下将含 A 类构建期隐私的本机 `/gnu/store` 向全网口发布并不合适。设计中将 `guix-publish` 改为**按宿主显式开关**（`#:publish?`，`lappie` 默认 `#f`，或在可信局域网按需开启；`storie` 等家庭内网机可显式设为 `#t`），并将此项列入需人最终拍板的清单。

### 5.2 `uraj/secrets/` 与隐性隐私资产全量分类（已核实）

| `uraj` 原路径/字段 | 类别 | `pylon` 去向与处理 |
|---|---|---|
| `secrets/hosts/{lappie,hypie}/strongswan.yaml` 中的 `secrets.eap-*.secret`（及凭据 `id`） | **宿主秘密** | 私有仓 SOPS 密文（解密至 `/run/secrets/strongswan/<name>`，`root:root 0400`） |
| `secrets/hosts/{lappie,hypie}/strongswan.yaml` 中的 `remote_addrs`、`local.id`、`local.eap_id`、`remote.id` 与模板自定义 `remote_port` | **宿主隐私（B 类，不进 store）** | 公开模板拆为仅含通用 IKEv2/EAP/MOBIKE/DPD 默认项的片段且加载在私有/密文之前（防止覆盖旧密文）；`remote_addrs`/`remote_port`/`local.id`/`local.eap_id`/`remote.id` 放运行时 `root:root 0600` 的私有 swanctl 片段（或过渡期继续由旧整段 SOPS 密文提供）。后续 `hypie` 的 `#:at-boot` DNS 等待从该运行时私有文件或密文读取 `remote_addrs` |
| `secrets/hosts/storie/immich.yaml`（`db-password`） | **宿主秘密** | 私有仓 `secrets/hosts/storie/immich.yaml`（SOPS） |
| `secrets/hosts/storie/openclaw.yaml`（`feishu-app-secret`、`new-api-token`、`gateway-token`） | **宿主秘密** | 私有仓 `secrets/hosts/storie/openclaw.yaml`（SOPS） |
| `secrets/hosts/storie/openclaw-identities.yaml`（`feishu-app-id`、`command-owners`） | **宿主隐私** | 移出 SOPS，改存私有仓明文 `privacy/hosts/storie.scm` |
| `secrets/shared/sudo-tiers.yaml`（`ntfy-topic`） | **宿主秘密（capability URL）** | 留待 Arbiter/sudo 接入时继续走私有仓 SOPS（知晓 topic 即可向手机伪造审批推送干扰） |
| `secrets/shared/github.yaml`（v1 三级 PAT） | **废弃** | 不迁入；`boxes` 已改用宿主 GitHub App 私钥 + 每盒短期 App token（待切换稳定不再回滚后人工吊销旧 PAT） |
| `secrets/hosts/*/contained-agent.yaml`、`paseo.yaml`、`paseo-config.yaml` | **废弃** | 不迁入；已被策略仓库 `boxes/<name>.toml` 与运行时目录替代 |
| `secrets/hosts/lappie/check.yaml` | **SOPS 解密验证夹具** | 迁至私有配置仓库 `secrets/hosts/lappie/check.yaml`，供管理员卡与主机 age 自检 |
| `.sops.yaml`、`secrets/keys/`、`env/guix/os/keys/{wenxin-ssh,lappie-signing-key,storie-signing-key}.pub` | **私有仓公钥与规则元数据** | 迁至私有配置仓库 `.sops.yaml` 与 `keys/`，公开仓不保留个人 GPG 指纹、主机清单与密钥 |
| `vendor/firmware/asus-adolbook-air14/acpi/SSDT10.aml` | **无分发许可的固件原件** | 不提交进公开 MIT 仓库 `pylon`；原件存放于 `$PYLON_PRIVATE_DIR/firmware/asus-adolbook-air14/SSDT10.aml`（构建前核对固定 SHA-256），公开仓仅保留补丁 `SSDT10.patch`、提取说明与合成测试夹具 |
| `src/guix/uraj/services/storie-mounts.scm`（NAS IP）、`env/guix/os/{storie,hypie}.scm` 与 `deploy/*.scm`（私网网段、域名、磁盘序列号、MAC、多用户 UID） | **宿主隐私（A 类）** | 移出公开代码，改为参数化模块 + 私有仓纯数据 `privacy/hosts/<host>.scm` |
| `env/dotfiles/desktop/apps/.local/bin/remote-maa`（默认私有域名及私网桥接地址）、`corplink.desktop`（硬编码用户目录）、`99-deprecated.sh`（个人 BBS 账号）、`niri/config.kdl`（个人显示器序列号） | **隐私/冗余** | `remote-maa` 改为从环境变量或 `~/.config/pylon/remote-maa.conf` 读取主机与目标地址（无私有默认值）；`corplink.desktop` 改为 `PATH` 解析；丢弃 `99-deprecated.sh`；`niri/config.kdl` 显示器段拆为可选私有/本机文件 |

### 5.3 公开仓 ↔ 私有仓 ↔ SOPS 接口契约

私有配置仓库目录约定：

```text
$PYLON_PRIVATE_DIR/
├── .sops.yaml
├── firmware/
│   └── asus-adolbook-air14/
│       └── SSDT10.aml                # 本地提取的原厂 ACPI 表（无公开分发许可）
├── keys/
│   ├── admin.asc
│   ├── ssh/admin.pub                 # 源自 uraj env/guix/os/keys/wenxin-ssh.pub
│   └── hosts/
│       ├── lappie.age.pub
│       ├── lappie-signing-key.pub
│       └── storie-signing-key.pub
├── privacy/
│   ├── hosts/
│   │   ├── lappie.scm                # 纯 S-expression 数据（非可执行代码！）
│   │   ├── hypie.scm
│   │   └── storie.scm
│   └── dotfiles/
│       └── niri/outputs.kdl          # 可选：个人显示器 EDID 排布
└── secrets/
    ├── hosts/
    │   ├── lappie/
    │   │   ├── check.yaml
    │   │   └── strongswan.yaml
    │   ├── hypie/strongswan.yaml
    │   └── storie/{immich,openclaw}.yaml
    └── shared/sudo-tiers.yaml
```

**加载与安全校验规则（`(pylon system private-config)`，归属 `secrets` `explain` 领域）**：

1. **纯数据解析，绝不以 root `eval`/`load` 私有文件**：`privacy/hosts/<host>.scm` 必须是一个纯 S-expression 关联列表（alist），加载器只使用 Guile `(read port)` 读取并递归校验全部字段类型（仅允许符号、字符串、整数、布尔、列表/点对），拒绝任意过程求值，杜绝因私有仓写权限扩大为 root 构建期任意代码执行。
2. **System 层默认失败关闭（fail-closed）**：求值 `env/guix/hosts/lappie.scm` 必须显式传入 `PYLON_PRIVATE_DIR`；目录缺失、文件缺失、结构不合法、或声明的公钥/固件/密文路径不存在时直接报错退出。仅当显式设置 `PYLON_ALLOW_EXAMPLE_PRIVATE=1`（公开 CI、盒内求值测试或 dry-run）时，才允许使用 `env/guix/hosts/fixtures/example-private/` 中的 RFC 5737/2606 合成夹具。
3. **防止将明文或部分明文文件误作 SOPS 密文输入**：由于 SOPS 支持部分字段加密且其 `sops:` 元数据自身也会出现 `ENC[`，仅检查文件级标记不足以阻止混有明文业务字段的文件经 `local-file` 进入 `/gnu/store`。加载器在导入前须解析 YAML 结构，要求存在顶层 `sops:` 元数据段，且**除顶层 `sops:` 段外文件内的每个业务叶节点均为 `ENC[...]` 密文**；任何非密文业务标量均直接拒绝导入，并配混合明密文的合成反例测试。
4. **独立 Home 层对 `PYLON_PRIVATE_DIR` 保持可选**：`env/guix/home/desktop.scm` 不依赖 SOPS 或主机系统隐私；若 `PYLON_PRIVATE_DIR` 已设置且存在 `privacy/dotfiles/niri/outputs.kdl` 则自动并入，未设置时静默跳过并保持外接显示器通用默认，方便 foreign distro 与无私人配置机器开箱执行 `guix home reconfigure`。

---

## 六、命名收敛与 `paseo-host-v2` 安全过渡方案

1. **文档、术语表、CLI 帮助与注释**：
   - 将 `docs/glossary.md`、`docs/boxes.md`、`docs/boxes/*.md`、`docs/skills.md`、`docs/guix-packages.md`、`docs/priorities.md`、`docs/resources/guix-environment-composition.md`、`bin/pylon`、`src/python/pylon/box/__init__.py`、`env/guix/manifests/box-{host,guest}.scm` 中的 `contained-agent-v2` / `v2` 统一收敛为 `boxes` / 盒子。
   - 历史项目目录 `docs/projects/261126-contained-agent-v2/` 及 `docs/archive/` 保持原路径与历史记录不变。
2. **线上 System Shepherd 服务名 `paseo-host-v2` → `paseo-host`（安全三阶段方案，已核实 Guix `da9a874de` 与 Shepherd `1.0.9` 源码）**：
   - **已核实的陷阱**：`gnu/services/shepherd.scm` 的 `shepherd-service-upgrade` 虽能匹配重叠 provision，但 `guix/scripts/system/reconfigure.scm:219–227` 计算待启动服务 `to-start` 时只比较**首项 provision（canonical name）**；同时 Shepherd `1.0.9` 的 `service.scm:1325–1346` 会把运行中服务的新定义暂存为 replacement，在旧服务停止前不注册新别名。因此如果首项直接改名 `(provision '(paseo-host paseo-host-v2))`，在线 `reconfigure` 会尝试启动尚不存在的 `'paseo-host` 并报错中断，或拉起重复实例争抢端口与锁；`pylon-boxes-autostart` 提前依赖 `'paseo-host` 也会失败。
   - **安全过渡方案（推荐）**：
     - **阶段 1（本次 PR 2/3）**：保留原主名在首位，声明 `(provision '(paseo-host-v2 paseo-host))`，依赖方 `pylon-boxes-autostart` 维持要求 `'paseo-host-v2`。在线 `reconfigure` 时 `reconfigure.scm` 识别旧主名已在运行，不尝试重复启动；用户在空闲窗口重启一次服务（或重启机器）后，双名称同时生效。
     - **阶段 2（`lappie` 与 `storie` 全部完成一次重启、确认 `paseo-host` 别名已注册后）**：将主名与依赖切到 `(provision '(paseo-host paseo-host-v2))` 和 `'paseo-host`。
     - **阶段 3**：再移除旧别名 `'paseo-host-v2`。
   - **备选方案（一步改名）**：在切换窗口前先人工 `sudo herd stop paseo-host-v2`，直接把服务定义命名为 `(provision '(paseo-host))`，随后 `reconfigure` 并启动（或直接重启）。代价是切换窗口内宿主 Paseo 短暂中断；好处是省去后续两轮清理 PR。两种方案在 PR 决策清单中一并交由人拍板，代码默认先采用零冲突的阶段 1 写法。

---

## 七、`lappie` 功能逐项核对与缺口补齐清单

逐项对照 `uraj/env/guix/os/lappie.scm` 及其传递依赖，标明每一项的迁入归属：

| 功能项 | `uraj` 原实现 | `pylon` 新位置与状态 | 说明 |
|---|---|---|---|
| 引导与内核参数 | GRUB EFI (`/boot/efi`)、`resume=swap`、`zswap.enabled=1`、`zswap.max_pool_percent=20`、`amdgpu.dcdebugmask=0x410` | `env/guix/hosts/lappie.scm` + `(pylon hardware asus)` — **保留** | 参数一致 |
| ASUS SSDT10 ACPI initrd hack + microcode + zstd zswap initrd | `(uraj hardware asus)` + `(uraj packages asus)` + `(uraj system initrd)` | `(pylon hardware asus)` + `(pylon packages asus)` + `(pylon system initrd)` — **保留并修复许可边界** | 公开仓只维护 `SSDT10.patch` 与校验；无许可原件 `SSDT10.aml` 留在私有仓输入，公开测试用合成 `.dsl` |
| Btrfs 6 子卷 + NVMe swap + `/tmp` tmpfs | `(uraj system storage)` + `(uraj system base)` | `(pylon system storage)` + `(pylon system base)` — **保留** | `btrfs-root-file-systems` 支持 `#:include-data?` 供 `hypie` 复用 |
| Rootless Podman 系统底座 + 根挂载递归共享 | `rootless-podman-service-type`（`podman #f`、subuid/subgid、cgroup v2 委派 `cgroups2-fs-owner`）+ `%shared-mounts-service`（`MS_REC \| MS_SHARED`）+ `/run/privileged/bin` 优先 `PATH` | `(pylon system base)` + `(pylon services boxes)` — **保留** | 保障嵌套 Podman 与 autofs/NFS 传播 |
| SSH（端口 23333）+ `guix-deploy` + rsyslog + `log-readers` + crate mirrors + substitute 信任 | `(uraj system base)` + `services/{rsyslog,logs,guix-mirrors}.scm` | `(pylon system base)` + `services/{rsyslog,logs,guix-mirrors}.scm` — **保留** | SSH 暂保持 `uraj` 既有配置（是否关闭密码认证交人拍板）；`guix-publish` 改为按宿主开关（`lappie` 默认 `#f`）；系统内置 `guix` 读取 `channels-hosts-lock.scm` |
| 键位重映射 hwdb（CapsLock/Shift/Ctrl 轮换） | `env/desktop/61-keyboard-local.hwdb` + `(uraj hardware keyboard)` | `env/desktop/61-keyboard-local.hwdb` + `(pylon hardware keyboard)` — **保留** | 与后续 foreign distro playbook 共用 |
| `greetd` + `tuigreet` + `elogind-with-shepherd-kexec` + 无 ModemManager | `(uraj system desktop)` + `(uraj packages elogind)` | `(pylon system desktop)` + `(pylon packages elogind)` — **保留** | 继续使用 `shepherd-1.0`（`1.0.9`），确保 `reboot --kexec` 有效 |
| 蓝牙 GATT Release + 背光日夜调度 + rtkit + pcscd + gnome-keyring PAM + NM netdev polkit + `unix_chkpwd` + `wireless-regdb-signed` | `(uraj system desktop)` + `(uraj services desktop)` + `(uraj packages wireless)` | `(pylon system desktop)` + `(pylon services desktop)` + `(pylon packages wireless)` — **保留** | 行为一致 |
| niri 桌面（libinput Lua 插件 + SHM + `focus-on-xdg-activate`）+ noctalia + satty + xwayland-satellite(:1) + PipeWire(BlueZ 修复) + polkit-agent + kdeconnect + F11 摄像头通知 | `(uraj home niri)` + `(uraj home basic-desktop)` + `(uraj home camera)` + `packages/{libinput,audio,window-managers}` | 独立桌面 Home `(pylon home niri)` + `(pylon home desktop)` + `(pylon home camera)` — **保留并去硬编码路径** | 显示器序列号拆为可选私有文件 |
| 输入法 fcitx5（`--replace`）+ Rime 雾凇拼音 + 缓存失效自动重启 | `(uraj home basic-desktop)` + `packages/{input-methods,rime}` | `(pylon home desktop)` + `packages/{input-methods,rime}` — **保留** | 状态戳目录迁至 `~/.cache/pylon/` |
| 常用桌面与开发软件（Firefox、飞书、Ghostty、Wireshark、ksshaskpass-qtkeychain、scrcpy、adb、gpg-agent、gh、uv、podman、ansible、CLI 工具集） | `(uraj home basic-{sys,dev,desktop})` + `packages/{feishu,terminals,ssh,android}` | `(pylon home base)` + `(pylon home dev)` + `(pylon home desktop)` + `(pylon packages desktop)` — **保留** | 剔除 `pantherx`/`small-guix`/`gocix`；`remote-maa` 去掉私有默认域名与桥接地址；`corplink.desktop` 去掉硬编码用户目录 |
| Emacs（`emacs-pgtk`、`pdf-tools`、23 个 tree-sitter 语法包、lsp-booster/clang/ruff/graphviz/imagemagick/poppler + `minimal-emacs.d` 叠加） | `(uraj home emacs)` + `env/emacs/` | `(pylon home emacs)` + `env/emacs/` — **保留** | 行为一致 |
| strongSwan 按需 VPN（`fwd2home`） | `(uraj services strongswan)` + SOPS | `(pylon services strongswan)` + 运行时私有配置 + SOPS 密码 — **升级保留** | 拆分隐私与秘密，兼容旧整段 SOPS 过渡；保留 `eap-*` 独立凭据 `id` |
| storie NFSv4 autofs 按需挂载 | `(uraj services storie-mounts)` | `(pylon services nfs-mounts)` — **升级保留** | 私有 IP 与共享列表迁入私有仓 |
| `TO_ISO=1` 活镜像 | `(uraj system iso)` | `(pylon system iso)` — **升级保留** | 内嵌最小图形救援 Home（含会话 Shepherd 与 Polkit，可选 `ISO_CONSOLE=1`） |
| 宿主 `pylon` 服务（`paseo-host-v2`/`paseo-host`、`pylon-host-ssh`、`pylon-agent-connect`、`pylon-boxes-autostart`、`pylon-auto-update`） | `(uraj services pylon)` + 子模块 | `(pylon services boxes)` — **升级保留** | 移除子模块绕道与对嵌入式 `guix-home-wenxin` 的依赖；`pylon-boxes-autostart` 保留 `cgroups2-fs-owner` 依赖 |
| **【新增补齐 1】`pylon-approvals` System Shepherd 接入** | 临时 `tmux` 试跑 | `(pylon services boxes)` 封装 `(pylon services approvals)` — **新增** | 包裹 `ensure-pylon-runtime-gexp` 确保 `/run/pylon/<uid>` 就绪后再启动，消除开机竞态 |
| **【新增补齐 2】桌面 `paseo-desktop` 同源新版** | `uraj` 旧版 `paseo` | `(pylon home desktop)` 直接使用 `(pylon packages llm) paseo` — **升级替代** | 与 `box-host`/`box-guest` 同源构建 |
| **【新增补齐 3】持久化 `fs.inotify.max_user_instances`** | 默认 `128`，多盒子撞上限 | `(pylon system base)` 经 `sysctl-service-type` 设为 `1024` — **新增** | 由一次性 Shepherd `sysctl` 服务从 store 配置加载 |
| **【新增补齐 4】修正 approvals 默认 `host_label` 重复后缀** | `lappie` + `-lappie` 拼出 `lappie-lappie` | `src/python/pylon/approvals/host.py` 去掉 `paseo.label_suffix` 拼接并同步更新 `docs/boxes/approvals-guide.md` — **修复** | 未配置 `[approvals].host_label` 时默认取 `socket.gethostname()` |
| **【明确丢弃】v1 agent 遗产** | `contained-agent` v1、`uraj home llm` / `paseo` / `paseo-broker`、`contained-podman`、v1 GitHub PAT、v1 `uraj-*` 包装脚本、`99-deprecated.sh` | **不迁入** | 由 `boxes` 全面替代 |

### 7.1 建议人确认的可选裁剪项

1. **宿主桌面 Home 是否仍需安装原 `uraj home llm` 里的 CLI 与浏览器工具？**
   原 `uraj home llm` 的 `llm-agent-packages` 包含 `claude-code`、`codex`、`opencode-bin`、`pi-coding-agent`、`qoder-cli`、`agent-browser`、`browser-profile`（不含 `agy`）。迁入 `pylon` 后，日常编码在盒子内经 `box-harnesses` 与 `box-guest` 运行。本次默认**不**把这组包重复装进宿主桌面 Home，避免宿主和盒内环境混淆；若人仍习惯在宿主终端直接调用其中部分工具，可按需选择保留或单独建可选 profile。
2. **是否保留类似 `uraj-system-reconfigure` / `uraj-home-reconfigure` 的快捷包装脚本？**
   本次默认在操作指南中提供显式 `guix time-machine` 命令，不在 dotfiles 中硬编码 `~/src/pylon`；若人希望保留快捷入口，可在后续小 PR 中做成统一的 `pylon` 子命令。

---

## 八、领域表调整与级别传播分析

拟在根目录 [README.md](../../../README.md#areas) 新增两个领域：

1. **`secrets`（`explain`）**：负责公开仓、私有仓明文隐私与 SOPS 密文边界、纯数据私有配置校验，以及 Guix System 主机基于 SSH host key 派生的 SOPS age 身份与 `/run/secrets/` 最小权限解密。**无向下业务领域实现依赖**，不抬升 `guix-packages`、`boxes` 或 `skills` 的级别；后续保持全部安全校验代码留在 `secrets` 领域内维护，不挪入 `operate` 共享模块。
2. **`hosts`（`operate`）**：负责多宿主 Guix System 分层配置（`lappie` 及后续 `hypie`/`storie`）、活镜像构建与共享独立桌面 Home / foreign distro 适配，依赖 `guix-packages`、`boxes`、`secrets`。

---

## 九、`lappie` 从 `uraj` 无损切换到 `pylon` 的步骤与回滚方案

> **提示**：本节为交付给人审阅的切换预案，PR 阶段严禁执行任何真机部署或重启服务。

### 9.1 第一阶段：基线记录、私有仓准备与预演（零侵入，不动任何运行中服务）

1. **记录并保护回滚基线**：
   - 记录 `guix system list-generations`、`guix home list-generations` 以及当前实际生效的 Home store 路径 `readlink -f ~/.guix-home`（**关键**：从嵌入式 Home 首次切向独立 Home 时，`guix home list-generations` 可能为空或指向旧测试代，必须记下当前 `~/.guix-home` 指向的 store 路径作为兜底恢复点）。
   - 记录 `readlink -f ~/.local/state/pylon/profiles/box-host` 与当前 `paseo-host-v2` 已安装的 `pylon-approvals` 插件路径。
   - 记录 `pylon box list` 与 `sudo herd status`。
2. **建立私有配置仓库**（如 `~/src/pylon-private`）：
   - 迁入 `.sops.yaml`、`keys/admin.asc`、`keys/ssh/admin.pub`（源自 `uraj/env/guix/os/keys/wenxin-ssh.pub`）、`keys/hosts/{lappie.age.pub,lappie-signing-key.pub,storie-signing-key.pub}`、`firmware/asus-adolbook-air14/SSDT10.aml`、`secrets/hosts/lappie/{check,strongswan}.yaml`（过渡期若沿用原 `strongswan.yaml`，须先核对旧密文是否已包含自定义 `remote_port`；若旧密文省略了原公共模板提供的端口，须同时在宿主 `root:root 0600` 的运行时私有 swanctl 片段中补齐 `remote_port`）。
   - 按 `env/guix/hosts/fixtures/example-private/privacy/hosts/lappie.scm` 结构编写纯数据明文 `privacy/hosts/lappie.scm` 与可选 `privacy/dotfiles/niri/outputs.kdl`。
3. **只读预演（dry-run）**：
   ```sh
   export PYLON_PRIVATE_DIR="$HOME/src/pylon-private"
   guix time-machine -C env/guix/channels-hosts-lock.scm -- \
     system build --dry-run -L src/guix -L src/guile env/guix/hosts/lappie.scm
   guix time-machine -C env/guix/channels-hosts-lock.scm -- \
     home build --dry-run -L src/guix -L src/guile env/guix/home/desktop.scm
   ```
   仅在两条预演均通过后，再进入切换窗口。

### 9.2 第二阶段：切换窗口执行顺序

1. **升级 `box-host` profile 与审批插件**（确保先有新版 `pylon approvals serve` 且确认 `host_label` 修正已生效）：
   - 构建新版 `~/.local/state/pylon/profiles/box-host`，运行 `pylon paseo-host check --json` 获取新的 `approvals_plugin_dir`。
   - 按[跨盒转交审批指南](../../boxes/approvals-guide.md)更新宿主 Paseo 的 `pylon-approvals` 插件路径。
2. **停掉 v1 遗留与临时审批进程**：
   - 确认 v1 `paseo`（`127.0.0.1:6767`）已无进行中任务后，停掉用户 Shepherd 中的旧 `paseo` / `paseo-broker` / `contained-podman`。
   - 停止临时 `tmux` 中试跑的 `pylon approvals serve`（仅在紧邻 System 切换前停止，最小化审批中断窗口）。
3. **切换独立桌面 Home（无需 `sudo`）**：
   ```sh
   PYLON_PRIVATE_DIR="$HOME/src/pylon-private" \
     guix time-machine -C env/guix/channels-hosts-lock.scm -- \
     home reconfigure -L src/guix -L src/guile env/guix/home/desktop.scm
   ```
   核对 `~/.guix-home/profile/bin/paseo-desktop` 版本、dotfiles（niri、noctalia、fcitx5、ghostty、emacs）无断链，且 `~/.local/bin/contained-agent` 已不再被链接。
4. **切换 System（使用 `umask 022` 与独立 root 缓存）**：
   ```sh
   umask 022
   sudo env XDG_CACHE_HOME=/root/.cache PYLON_PRIVATE_DIR="$HOME/src/pylon-private" \
     guix time-machine -C env/guix/channels-hosts-lock.scm -- \
     system reconfigure -L src/guix -L src/guile env/guix/hosts/lappie.scm
   ```
   阶段 1 定义保留 `paseo-host-v2` 为主名并追加 `paseo-host` 别名，因此 `reconfigure` 不会拉起冲突双实例；同时新接入的 `pylon-approvals` 随激活启动，`sysctl` 生效 `fs.inotify.max_user_instances = 1024`。
5. **切换后核验与受控重启**：
   - 核对 `sysctl fs.inotify.max_user_instances` 输出 `1024`、`sudo herd status pylon-approvals` 运行中、日志 `host_label` 为 `lappie`。
   - 核对 `sudo herd status autofs`、`/core-data`、`/media-data` 与 `sudo herd start vpn-fwd2home && sudo herd stop vpn-fwd2home`。
   - 在盒子空闲窗口重启一次机器（或按顺序受控重启 `paseo-host-v2`），验证冷启动、双名注册与 `/run/secrets/` 清理（注：`sops-guix` 在线 `reconfigure` 不主动删除已移除声明的旧 `/run/secrets/` 文件，重启会清空 `ramfs` 中的 v1 残留）。
6. **确认不再需要回滚后再退役旧凭据**：
   - 稳定运行确认无须回退到 `uraj` 后，再在 GitHub 吊销原 v1 `secrets/shared/github.yaml` 的三级 PAT。

### 9.3 回滚方案

- **仅 Home 异常**：首次从嵌入式 Home 切向独立 Home 时，由于 `guix home` 独立 profile 历史可能为空或残留旧测试代（`guix home roll-back` 按独立 profile 历史回退，不能保证回到切换前实际生效的嵌入式 Home），**统一以 9.1 记录的实际基线路径 `<old-home-store-path>/activate` 作为首次迁移的恢复入口**（或在配合回滚旧 `uraj` System 时由其嵌入式 Home 恢复）。仅在明确核对 `guix home list-generations` 上一代与 `<old-home-store-path>` 完全一致（以及完成本次迁移后的后续日常独立 Home 迭代）时，才直接使用 `guix home roll-back`。
- **审批服务接管失败**：`sudo herd stop pylon-approvals`；若涉及插件版本不兼容，用 `guix package -p ~/.local/state/pylon/profiles/box-host --roll-back` 回滚 `box-host`，按原插件路径重新 `paseo plugin install`，并按需临时在宿主终端运行 `pylon approvals serve`。
- **System 异常**：执行 `sudo guix system roll-back` 或从 GRUB 选择上一代 `uraj` generation。注意：`guix system roll-back` 只切换系统 generation 与激活脚本，**不会自动回滚运行中守护进程、独立 `box-host` profile 或应用状态**，且回到旧 `uraj` System 后其嵌入式 Home 激活会再次覆盖 `~/.guix-home`（如仍需保留新 Home，需在重启后重新部署或按基线显式切回）。

---

## 参考

- [Guix 环境组合](../../resources/guix-environment-composition.md)
- [Guix System and Shepherd pitfalls](../../../llm-wiki/guix-pitfalls.md)
- [Guix profiles and service deployment](../../../llm-wiki/guix-profiles-and-services.md)
- [Channel 查询与替代品就绪检查](../../../llm-wiki/guix-substitute-readiness.md)
