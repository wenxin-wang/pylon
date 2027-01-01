# `lappie` 分层宿主配置与切换指南

领域：[hosts](../hosts.md)。相关秘密与隐私边界见 [secrets](../secrets.md) 与[私有配置和 SOPS 指南](../secrets/sops-and-privacy-guide.md)。完整设计背景见[分层系统架构设计](../projects/261119-uraj-migration/hosts-layered-design.md)。

本指南说明如何在本地求值、构建、从 `uraj` 无损切换到 `pylon` 分层配置，以及出现异常时如何回滚。**本指南中的部署和重启命令须由人在真机空闲窗口执行，agent 不得自行运行。**

---

## 一、入口与四层职责

| 层次 | 入口文件 | 负责内容 | 更新命令（真机由人执行） |
|---|---|---|---|
| System 层 | `env/guix/hosts/lappie.scm` | 内核、ASUS SSDT10 initrd、Btrfs 6 子卷、`sysctl`（`fs.inotify.max_user_instances=1024`）、SSH、greetd、autofs NFS、strongSwan VPN、SOPS 与 System Shepherd 盒子服务 | `sudo env PYLON_PRIVATE_DIR=/path/to/private-repo XDG_CACHE_HOME=/root/.cache sh -c 'umask 022 && exec guix time-machine -C env/guix/channels-hosts-lock.scm -- system reconfigure -L src/guix -L src/guile env/guix/hosts/lappie.scm'` |
| 独立 Home 层 | `env/guix/home/desktop.scm` | niri、noctalia、fcitx5 + rime-ice、Ghostty、Firefox、Feishu、Emacs、`paseo-desktop`、PipeWire、GNOME Keyring、dotfiles | `PYLON_PRIVATE_DIR=/path/to/private-repo guix time-machine -C env/guix/channels-hosts-lock.scm -- home reconfigure -L src/guix -L src/guile env/guix/home/desktop.scm` |
| 独立软件 profile | `env/guix/manifests/box-{host,guest}.scm` 等 | `pylon` 盒子宿主与盒内运行时，按 `env/guix/channels-lock.scm` 独立升级 | 见 [boxes 指南](../boxes.md) |
| 活镜像（救援盘） | `TO_ISO=1 env/guix/hosts/lappie.scm` | 继承 `desktop-os` 的硬件与系统服务、剔除宿主专属服务（VPN/NFS/盒子/SOPS），并内嵌最小图形救援 Home（niri + Ghostty + Firefox + NetworkManager；传 `ISO_CONSOLE=1` 则为纯控制台） | `TO_ISO=1 PYLON_PRIVATE_DIR=/path/to/private-repo guix time-machine -C env/guix/channels-hosts-lock.scm -- system image -t iso9660 -L src/guix -L src/guile env/guix/hosts/lappie.scm` |

> **为什么 System 命令要显式设置 `umask 022` 与 `XDG_CACHE_HOME=/root/.cache`？**
> 使用 `sudo -E` 继承普通用户 `umask` 或用户缓存目录时，系统激活脚本可能以收紧权限写入 `/etc/hosts`、`/etc/ssh/authorized_keys.d` 或在普通用户 `~/.cache/guile` 下留下 root 属主文件，导致后续登录或普通用户求值失败。

---

## 二、预演与离线验证（不改动真机）

使用私有配置仓预演构建（只生成构建结果，不切换系统或 Home）：

```sh
export PYLON_PRIVATE_DIR=/path/to/private-repo
guix time-machine -C env/guix/channels-hosts-lock.scm -- system build \
  -L src/guix -L src/guile env/guix/hosts/lappie.scm

guix time-machine -C env/guix/channels-hosts-lock.scm -- home build \
  -L src/guix -L src/guile env/guix/home/desktop.scm
```

在无私有仓的公开 CI 或盒内测试时，可用 RFC 5737/2606 合成夹具求值校验（真实宿主部署严禁设置 `PYLON_ALLOW_EXAMPLE_PRIVATE=1`）：

```sh
PYLON_ALLOW_EXAMPLE_PRIVATE=1 guix system build --dry-run \
  -L src/guix -L src/guile env/guix/hosts/lappie.scm
```

---

## 三、从 `uraj` 首次无损切换步骤

1. **记录回滚基线**：在任何切换前记录当前嵌入式 Home 实际指向的 store 路径，以及当前 `box-host` generation 与已安装的 `pylon-approvals` 插件路径（首次迁移前 `guix home list-generations` 可能为空或指向旧测试代，不作为唯一恢复基线）：
   ```sh
   readlink -f ~/.guix-home | tee ~/.local/state/pylon/pre-migration-home-store-path
   readlink -f ~/.local/state/pylon/profiles/box-host | tee ~/.local/state/pylon/pre-migration-box-host-path
   ```
2. **准备私有配置（全声明式，无需手工建运行时私有目录）**：
   - 按[私有配置和 SOPS 指南](../secrets/sops-and-privacy-guide.md)在私有仓准备 `privacy/hosts/lappie.scm`（含 VPN 拓扑字段 `remote-addrs`、`remote-port`、`local-id`、`local-eap-id`、`remote-id` 与 NFS 配置）、`privacy/keys/` 下的 SSH 与 substitute 公钥、`privacy/firmware/asus-adolbook-air14/SSDT10.aml`、可选 `privacy/dotfiles/niri/outputs.kdl`，以及 `secrets/hosts/lappie/strongswan.yaml`（SOPS 仅存 `secrets.eap-*` 密码段）。
   - **首次迁移保留现有 NFS 挂载根目录**：先在原机检查现有共享符号链接指向（`readlink /core-data /media-data`），在 `privacy/hosts/lappie.scm` 的 `nfs` 段显式填写与原机一致的 `mount-root`（例如沿用旧 `uraj` 的 `/mnt/storie`），这样激活脚本可直接接管而不中断共享访问；若后续有意更换 `mount-root`，则需同时在 `nfs` 段显式声明 `legacy-mount-roots` 列表（例如 `(legacy-mount-roots . ("/mnt/storie"))`），以便安全迁移旧符号链接且仍拒绝覆盖无关路径。
3. **升级 `box-host` 与审批插件（切 System 之前）**：
   - 按 [boxes 指南](../boxes.md)先构建并切换 `box-host` profile，确保 `resolve_host_label` 修复已生效。
   - 运行 `pylon paseo-host check --json` 获取新的 `approvals_plugin_dir`，在空闲窗口按[跨盒转交审批指南](../boxes/approvals-guide.md#3-在宿主-paseo-host-启用插件并收紧访问控制)重新安装 `pylon-approvals` 插件（避免旧插件与新版审批协议或 `gc` 失配）。
4. **预构建与停旧服务（首次一步改名 `paseo-host` 必做）**：
   - 先运行上节的 `system build` 与 `home build`，确认全部构建成功且没有缺少私有文件。
   - 在盒子空闲窗口手工停止旧 `uraj` 的宿主 Paseo 服务：`sudo herd stop paseo-host-v2`（因为 `pylon` 将该服务一步改名为 `paseo-host`，先停旧服务可避免 `reconfigure` 期间新旧实例冲突）。
   - 确认 `uraj` 旧 v1 `paseo`（`127.0.0.1:6767`）已无进行中任务，停止用户 Shepherd 中遗留的旧服务：`herd stop paseo`、`herd stop paseo-broker`、`herd stop contained-podman`（若存在）。
   - 退出临时 `tmux` 里运行的 `pylon approvals serve`。
5. **先切独立 Home，再切 System**：
   - 先执行 `guix home reconfigure` 建立独立 Home 第 1 代；再以 `umask 022` 和 `XDG_CACHE_HOME=/root/.cache` 执行 `guix system reconfigure` 切换 System，由新服务 `paseo-host` 直接接管（或 `reconfigure` 后重启整机）。
   - **避免在切换前运行 `guix gc`**：保留旧系统、旧嵌入式 Home 与旧 `box-host` 的 store 路径直至新配置稳定。
6. **切换后核对**：
   - `sysctl fs.inotify.max_user_instances` 应为 `1024`。
   - `sudo herd status` 确认 `paseo-host`、`pylon-approvals`、`pylon-host-ssh`、`pylon-agent-connect`、`pylon-boxes-autostart`、`pylon-auto-update` 正常，且 `/var/log/pylon/paseo-host.log` 写入正常。
   - 核对 `which paseo-desktop` 来自新独立 Home profile（与 `box-host` 同版本），并测试按需拉起 `sudo herd start vpn-<name>` 与访问 `/core-data`、`/media-data`。

---

## 四、回滚步骤

- **仅回滚独立 Home（首次从嵌入式 Home 迁出后）**：统一使用切换前记录的 `<old-home-store-path>/activate` 恢复原嵌入式 Home（不要盲目执行 `guix home roll-back`，因为独立 Home 历史可能为空或指向旧测试代）：
  ```sh
  "$(cat ~/.local/state/pylon/pre-migration-home-store-path)/activate"
  ```
  仅在日常独立 Home 多次迭代后（或核对 `guix home list-generations` 上一代确为基线时），才直接使用 `guix home roll-back`。
- **回滚审批接管**：若 `pylon-approvals` 服务或插件异常，先 `sudo herd stop pylon-approvals`，需要时切回记录的旧 `box-host` generation 并按[审批指南](../boxes/approvals-guide.md)重装旧插件路径；恢复前可临时回退到手动终端命令 `pylon approvals list` / `show` / `approve`。
- **回滚 System**：执行 `sudo guix system roll-back`，或重启在 GRUB 菜单选择上一代 generation。注意：System 回滚只切回系统 generation 与激活脚本，不会自动重启仍在运行的守护进程或回滚独立 `box-host` profile；若回滚回旧 `uraj` 嵌入式 Home 的 System，其激活脚本会再次覆盖 `~/.guix-home`。
- **单项止损**：无需整机回滚时，可直接停止单个服务，例如 `sudo herd stop pylon-approvals`、`sudo herd stop vpn-<name>`、`sudo herd stop autofs` 或 `sudo herd stop pylon-auto-update`。
