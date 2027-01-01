# SOPS 秘密与私有配置边界指南

领域：[secrets](../secrets.md)。

本指南说明如何在公开仓库 `pylon` 与独立私有配置仓库之间切分**秘密（secrets）**与**隐私（privacy）**，以及 `(pylon system private-config)` 与 `(pylon system secrets)` 强制执行的安全检查。

---

## 一、三类信息的存放与可见面

| 类别 | 包含内容 | 存放位置与加密 | 构建期是否进 `/gnu/store` | 可见主体 |
|---|---|---|---|---|
| **秘密（secrets）** | VPN 凭据、服务密码、API 令牌、私钥 | 私有仓 `secrets/**/*.yaml`，**SOPS + age 加密** | 仅密文经 `local-file` 进入；开机解密到 `ramfs` `/run/secrets`（`0400`） | 仅本机 root（或显式授权的单一服务用户） |
| **A 类构建期隐私** | 主用户名/UID、SSH 公钥、substitute 公钥、内网 NAS 地址、私人显示器序列号与布局、无再分发许可的 `SSDT10.aml` 固件原件 | 私有仓 `privacy/`，**明文** | **是**（参与构建本机系统/Home） | 本机所有用户、只读挂载 `/gnu/store` 的盒子、以及启用 `guix-publish` 时的局域网客户端（因此 `lappie` 默认 `#:publish? #f`） |
| **B 类运行时私有配置** | VPN 服务器地址（`remote_addrs`）、非标准端口（`remote_port`）、VPN 身份 ID（`local.id`/`local.eap_id`/`remote.id`） | 本机 `/etc/pylon-private/strongswan/<name>.conf`（`root:root 0600`），私有仓仅存模板/备份 | **否** | 仅本机 root 与 `charon`/`swanctl` |

---

## 二、私有配置仓库目录约定（`$PYLON_PRIVATE_DIR`）

在公开仓库之外维护独立私有 Git 仓库，构建 System 时通过环境变量 `PYLON_PRIVATE_DIR` 传入绝对路径（结构示例见合成夹具 [example-private](../../env/guix/hosts/fixtures/example-private/)）：

```text
$PYLON_PRIVATE_DIR/
├── .sops.yaml                                    # age 公钥收件人规则（按宿主隔离）
├── privacy/
│   ├── hosts/
│   │   └── lappie.scm                            # 纯 S-expression alist，仅数据不求值
│   ├── keys/
│   │   ├── main-ssh.pub                          # 主用户与 guix-deploy 公钥
│   │   └── substitute-signing-key.pub            # 内网 substitute 公钥
│   ├── firmware/
│   │   └── asus-adolbook-air14/SSDT10.aml        # 原机固件表，由公开仓 SHA-256 校验后打补丁
│   └── dotfiles/
│       └── niri/outputs.kdl                      # 可选：个人显示器序列号与排列（供独立 Home 合并）
└── secrets/
    └── hosts/
        └── lappie/strongswan.yaml                # SOPS 密文，解密后为合法 swanctl secrets 配置片段
```

### `privacy/hosts/lappie.scm` 纯数据格式

`(pylon system private-config)` 仅使用 Guile `(read port)` 读取单一纯数据 alist（文件大小上限 1 MiB、递归深度上限 64、禁止重复键），绝不以 root 调用 `eval` 或 `load`，且强制检查路径不得通过 `..` 或符号链接逃出 `$PYLON_PRIVATE_DIR`。字段说明：

- `user`：`((name . "<user>") (comment . "...") (uid . 1000))`（`uid` 须为正整数，同时用于 `<user-account>` 与 `pylon` 宿主服务）
- `ssh-public-key`：相对 `$PYLON_PRIVATE_DIR` 的 SSH 公钥路径
- `asus-ssdt10-aml`：相对 `$PYLON_PRIVATE_DIR` 的 `SSDT10.aml` 路径（可选配 64 位十六进制 `asus-ssdt10-sha256`；合成测试夹具改用 `asus-ssdt10-dsl`）
- `substitute-keys`：相对路径列表，空列表写为 `()`（纯数据，不带引号 `'`）
- `publish?`：布尔值 `#t`/`#f`，是否开启 `guix-publish`（`lappie` 默认 `#f`）
- `nfs`：可选 `((server . "<ipv4-or-host>") (mount-root . "/mnt/nas") (legacy-mount-roots . ()) (shares . ("core-data" "media-data")))`。首次从既有宿主切换时，应先用 `readlink /core-data` 核对原挂载根目录并在 `mount-root` 中显式沿用（或填写 `legacy-mount-roots` 允许平滑迁移），否则保护逻辑会拒绝替换指向未知前缀的既有符号链接。
- `vpn`：可选连接列表，每项含 `name`、`sops-file`（相对路径）、`sops-key`（YAML 键路径列表）
- `vpn-private-config-dir`：B 类运行时配置目录，默认 `"/etc/pylon-private/strongswan"`
- `pylon`：可选 `listen`、`auto-update?`、`approvals?`、`approvals-boxes`、`agent-connect-boxes`、`box-groups`

### B 类运行时 strongSwan 文件与 SOPS 凭据片段

`swanctl.conf` 按**公共模板 → B 类运行时私有配置 → SOPS 解密凭据**顺序 `include`，后加载的同名项覆盖前项默认值。

1. **B 类运行时拓扑**（在目标宿主上由管理员写入 `/etc/pylon-private/strongswan/<name>.conf`，父目录 `root:root 0700`、文件 `root:root 0600`）：
   ```ini
   connections {
     <name> {
       remote_addrs = <vpn-server-host-or-ip>
       remote_port = <vpn-port>
       local {
         id = <local-ike-id>
         eap_id = <eap-username>
       }
       remote {
         id = <remote-cert-id>
       }
     }
   }
   ```
   启动 `vpn-<name>` 前，Shepherd 会对 `swanctl.conf` 实际 `include` 的**全部** B 类运行时私有文件及其父目录逐一校验（非符号链接、归属 `root:root` 且满足权限要求），避免多连接配置下加载未经校验的其他连接文件。

2. **SOPS 密文内容**（`sops-guix` 解密后直接由 `swanctl.conf` `include`，因此叶值必须是合法的 `swanctl` `secrets` 片段，而非裸密码字符串；加密前示例如下）：
   ```yaml
   strongswan:
     <name>: |
       secrets {
         eap-<name> {
           id = <eap-username>
           secret = "<vpn-password>"
         }
       }
   ```
   用 `sops -e` 加密后存入 `$PYLON_PRIVATE_DIR/secrets/hosts/lappie/strongswan.yaml`。

---

## 三、构建期反误放与密钥派生

1. **System 失败关闭**：未设置 `PYLON_PRIVATE_DIR` 时求值 `env/guix/hosts/lappie.scm` 立即报错退出；仅显式设置 `PYLON_ALLOW_EXAMPLE_PRIVATE=1` 时才使用公开合成夹具。`TO_ISO=1` 活镜像求值不会读取任何 VPN SOPS 密文。
2. **SOPS 逐叶密文校验与不可变快照绑定（受支持的输入契约）**：`validated-sops-secret` 调用 `read-verified-sops-yaml` 单次读取并校验文件，随后将**通过校验的同一份字节内容**绑定为不可变 `plain-file`（而非按路径延迟读取的 `local-file`），避免校验与导入之间发生文件替换。校验器仅接受**单文档块风格 YAML**（不支持多文档 `---`/`...`、裸 CR / 非标准行分隔符、或行内流式集合），强制检查：
   - 顶层未加引号的 `sops:` 元数据段必须恰好出现一次，其直接子键属于已知 SOPS 元数据白名单且子缩进一致；
   - 至少包含一个非 `sops` 业务叶字段；
   - 除 `sops:` 元数据段外，文件内**每个业务叶值**必须整串匹配严格的 SOPS `ENC[AES256_GCM,data:...,iv:...,tag:...,type:...]` 密文格式，直接拒绝纯明文、空值、拼接明密文与混合明密文；
   - 校验失败或私有配置语法/类型错误时，仅输出文件路径、行号或键路径与错误类别，**绝不输出被拒绝的原始文本行或私有字段值**。
3. **宿主 age 密钥派生与轮换**：`host-sops-services` 将 `/var/lib/sops` 与 `/var/lib/sops/age` 收紧为 `root:root 0700`，开机由 `/etc/ssh/ssh_host_ed25519_key` 通过 `ssh-to-age` 派生 `/var/lib/sops/age/keys.txt`（`0400`）。轮换某台宿主密钥或增删收件人时，除更新 `.sops.yaml` 外，还必须对已有密文执行 `sops updatekeys` 重新加密并替换部署。
4. **独立 Home 可选隐私**：`env/guix/home/desktop.scm` 不依赖 SOPS 或主机系统隐私；未设置 `PYLON_PRIVATE_DIR` 或缺少 `privacy/dotfiles/niri/outputs.kdl` 时正常求值，仅在文件存在时将其追加进生成的 `niri/config.kdl`。
