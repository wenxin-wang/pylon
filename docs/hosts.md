# hosts

领域：hosts（[领域表](../README.md#areas)）。

负责多宿主 Guix System 分层配置（首批落地 `lappie`，为 `hypie`、`storie` 铺路）、硬件匹配活镜像（`TO_ISO=1`），以及 Guix System 与 foreign distro 共用的独立桌面 Guix Home 环境。

级别：能管（operate）。人需要知道系统层与 Home 层分别碰哪些主机状态、服务、权限和网络，升级或切换出错会影响什么，以及怎样停用和回滚。

## 维护标准

| 对象 | 标准 |
|---|---|
| 分层边界 | System 层与独立 Guix Home 层各自独立求值、更新与回滚；安装态 System 不嵌入 Home；宿主常驻盒子服务由 System Shepherd 通过运行时路径调用 `box-host` profile，不与 Home 或 System 耦合派生 |
| 宿主功能完整性 | `lappie` 覆盖引导与 ASUS ACPI/amdgpu workaround、Btrfs/swap/休眠/zswap、rootless Podman 底座、键位重映射、桌面登录与会话管理、音视频/蓝牙/背光/摄像头隐私、keyring/pcscd/polkit、strongSwan VPN、autofs NFS 挂载、`fs.inotify.max_user_instances` 持久化、以及全部 `pylon` 宿主服务（含 `pylon-approvals`） |
| 跨形态兼容 | 独立桌面 Home 通过显式 `<home-target>` 区分 Guix System 与 foreign distro，Guix System 求值不读取构建机环境，foreign distro 自动处理宿主 PAM、portal、keyring、systemd `gpg-agent` 屏蔽与企业 CA |
| 活镜像（`TO_ISO=1`） | 桌面机型活镜像保留硬件适配（initrd/固件/驱动）并按需内嵌最小图形救援 Home（可选纯控制台 `ISO_CONSOLE=1`），不携带宿主 SOPS 密文或 NFS/盒子常驻服务 |
| 频道基线与可验证性 | 宿主扩展锁与核心锁保持同一 `guix`/`nonguix` 提交基线；支持通过合成夹具在无私有仓环境下完成求值与 dry-run 校验 |

## 与其他领域的分工

- [guix-packages](guix-packages.md)维护软件包定义、`env/guix/channels-lock.scm` 与上游补丁；`hosts` 维护宿主扩展 channel lock、系统/Home 组合模块及桌面 dotfiles。
- [boxes](boxes.md)维护盒子运行时、`pylon` 命令行与各独立盒子 profile；`hosts` 负责通过 System Shepherd 在宿主上开机拉起 `paseo-host`（过渡期主名 `paseo-host-v2`）、`pylon-host-ssh`、`pylon-approvals`、`pylon-agent-connect`、`pylon-boxes-autostart` 和 `pylon-auto-update`。
- [secrets](secrets.md)维护公开仓、私有仓明文隐私与 SOPS 密文的边界及纯数据加载校验；`hosts` 消费私有配置仓库提供的非秘密宿主参数与 SOPS 密文声明。

## 实现位置与设计

- 架构与切换预案：[分层系统架构设计](projects/261119-uraj-migration/hosts-layered-design.md)
- 规划中的实现路径（随 [uraj-migration](projects/261119-uraj-migration/TODO.md) 子步 3b/3c 落地，合入前 `main` 上尚未存在）：
  - System 共享层与硬件：`src/guix/pylon/system/`、`src/guix/pylon/hardware/`、`src/guix/pylon/services/`
  - 独立 Home 层与 dotfiles：`src/guix/pylon/home/`、`env/dotfiles/`、`env/emacs/`、`env/desktop/`、`env/strongswan/`
  - 宿主与 Home 入口：`env/guix/hosts/lappie.scm`、`env/guix/home/desktop.scm`、`env/guix/channels-hosts-lock.scm`

## 影响范围

- **权限与主机改动。** `guix system reconfigure` 以 `root` 运行，会写入 `/boot/efi`、`/etc`、`/run/privileged/bin`、udev/hwdb、PAM、Polkit、sysctl、Shepherd 服务与系统 profile；必须使用 `umask 022` 与独立 root 缓存（`XDG_CACHE_HOME=/root/.cache`），避免破坏 `/etc/hosts` 与 `/etc/ssh/authorized_keys.d` 权限。`guix home reconfigure` 仅以普通用户写入本用户 `~/.guix-home`、受管 dotfiles 软链、块模板与 `~/.config/emacs/` 软链，不触碰系统目录。**agent 严禁在未经本次会话明确许可的情况下执行任何真机部署或重启服务。**
- **网络与外部访问。** 宿主 System 层配置 SSH（端口 23333，禁用 root 登录，默认沿用 Guix 既有认证策略；是否收紧为仅公钥认证待人拍板；含 `guix-deploy` 受限部署入口）、按宿主开关的 `guix-publish`（TCP 8080 + Avahi 局域网广播；`lappie` 等便携设备默认关闭以避免向不可信网络暴露本机 `/gnu/store`）、strongSwan 按需 VPN（激活时经 `openresolv -x` 接管系统 DNS，断开时恢复）及 autofs 按需 NFSv4.2 挂载（目标地址来自私有仓，默认闲置 300 秒自动卸载）。
- **秘密与隐私。** 宿主 System 配置通过 `PYLON_PRIVATE_DIR` 读取私有配置仓库（默认 fail-closed）；独立桌面 Home 对 `PYLON_PRIVATE_DIR` 保持可选。SOPS 解密边界与 `/gnu/store` 对盒子及局域网的可见面见[secrets 影响范围](secrets.md#影响范围)。`guix-deploy` 的 sudoers 白名单允许以 root 执行 Guix/Guile 解释器，本质上等同可信管理员权限，不能交给不可信主体。
- **数据与状态。** System 与 Home 切换不删除或回滚 `/home`、`/data`、`~/.local/state/pylon/`、Emacs `straight` 缓存或 Rime 用户词典；Rime 仅在数据或补丁变化时清理编译产物 `build/` 并按需重启 `fcitx5`。
- **失败影响。** 错误的 initrd、内核参数或文件系统声明会导致无法启动；错误的 PAM/greetd 配置会阻断图形或本地登录；错误的 `niri` 或 Home 配置会导致桌面会话无法拉起（仍可切 VT2-6 控制台登录排障）。
- **停止与回滚。**
  - 单个系统服务停用：`sudo herd stop <service>`（例如 `vpn-fwd2home`、`autofs`、`paseo-host-v2`/`paseo-host`、`pylon-approvals`、`pylon-auto-update`）。
  - System 回滚：`sudo guix system roll-back` 或重启在 GRUB 菜单选择上一代 generation。注意：System 回滚只切换系统 generation 与激活脚本，不会自动回滚运行中守护进程、独立 `box-host` profile 或应用状态；若从旧 `uraj` 嵌入式 Home 切出后再回滚到旧 System，旧 System 激活会再次覆盖 `~/.guix-home`。
  - Home 回滚：日常独立 Home 迭代使用 `guix home roll-back`；首次从旧嵌入式 Home 切出时因独立 profile 历史可能为空或残留旧测试代，统一执行切换前记录的实际基线 `<old-home-store-path>/activate`（见[切换与回滚预案](projects/261119-uraj-migration/hosts-layered-design.md#93-回滚方案)）。

## 项目

- [uraj-migration](projects/261119-uraj-migration/README.md)：将 `lappie` 及后续宿主按分层架构迁入 `pylon`。
