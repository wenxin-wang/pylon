# SOPS 秘密与私有配置边界指南

领域：[secrets](../secrets.md)。

本指南说明如何在公开仓库 `pylon` 与独立私有配置仓库之间切分**秘密（secrets）**与**隐私（privacy）**，以及 `(pylon system private-config)` 与 `(pylon system secrets)` 强制执行的安全检查。

---

## 一、两类私有信息的存放与可见面

| 类别 | 包含内容 | 存放位置与加密 | 构建期是否进 `/gnu/store` | 可见主体 |
|---|---|---|---|---|
| **秘密（secrets）** | 真正的凭据：VPN 密码、服务密码、API 令牌、私钥、capability URL | 私有仓 `secrets/**/*.yaml`，**SOPS + age 加密** | 仅密文经不可变 `plain-file` 进入；开机解密到 `ramfs` `/run/secrets`（`0400`） | 仅本机 root（或显式授权的单一服务用户） |
| **隐私（privacy）** | 非凭据的个人与主机拓扑：主用户名/UID、VPN 服务器地址/端口/身份 ID、内网 NAS 地址、SSH 公钥、substitute 公钥、私人显示器排布、无分发许可的 `SSDT10.aml` 固件原件 | 私有仓 `privacy/`，**明文纯数据** | **是**（声明式参与构建本机系统/Home） | 本机用户与只读挂载 `/gnu/store` 的盒子（盒内 agent 看到非凭据拓扑没有关系）；`lappie` 默认 `#:publish? #f`，避免在外部公共 Wi-Fi 对外广播 |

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
- `vpn`：可选连接列表，每项为纯数据关联列表，含 `name`、`remote-addrs`、`remote-port`（可选，1–65535 整数）、`local-id`、`local-eap-id`、`remote-id`、`at-boot?`（可选布尔，默认 `#f`）、`sops-file`（相对路径）、`sops-key`（非空安全 YAML 键路径列表）
- `pylon`：可选 `listen`、`auto-update?`、`approvals?`、`approvals-boxes`、`agent-connect-boxes`、`box-groups`

### 声明式 strongSwan 拓扑与 SOPS 凭据片段

`swanctl.conf` 按**公共模板 → 声明式私有拓扑 → SOPS 解密凭据**顺序 `include`，装机和修改 VPN 拓扑只需一次 `guix system reconfigure`（运行中的 VPN 连接不会被 `reconfigure` 自动重启，新拓扑在下次启动或重连时生效），无需在宿主机手工维护额外配置文件。

1. **声明式拓扑**（直接写在 `$PYLON_PRIVATE_DIR/privacy/hosts/lappie.scm` 的 `vpn` 列表中，由 `(pylon services strongswan)` 生成并 `include`；开启 `at-boot?` 时，Shepherd 启动前也会直接读取声明的 `remote-addrs` 等待 DNS 解析）：
   ```scheme
   (vpn . (((name . "fwd2home")
            (remote-addrs . "vpn.example.com")
            (remote-port . 4500)
            (local-id . "user@example.com")
            (local-eap-id . "user")
            (remote-id . "vpn.example.com")
            (sops-file . "secrets/hosts/lappie/strongswan.yaml")
            (sops-key . ("strongswan" "fwd2home")))))
   ```

2. **SOPS 密文内容**（`sops-guix` 解密后直接由 `swanctl.conf` `include`，因此叶值必须是合法的 `swanctl` `secrets` 片段，而非裸密码字符串；加密前示例如下）：
   ```yaml
   strongswan:
     fwd2home: |
       secrets {
         eap-fwd2home {
           id = user
           secret = "<vpn-password>"
         }
       }
   ```
   用 `sops -e` 加密后存入 `$PYLON_PRIVATE_DIR/secrets/hosts/lappie/strongswan.yaml`。

---

## 三、构建期防呆守卫与密钥派生

1. **System 失败关闭**：未设置 `PYLON_PRIVATE_DIR` 时求值 `env/guix/hosts/lappie.scm` 立即报错退出；仅显式设置 `PYLON_ALLOW_EXAMPLE_PRIVATE=1` 时才使用公开合成夹具。`TO_ISO=1` 活镜像求值不会读取任何 VPN SOPS 密文。
2. **轻量防手滑 SOPS 守卫与不可变快照绑定**：私有配置仓库由人自己维护，实际风险是“忘记运行 `sops -e` 或只加密了一半就跑 `reconfigure`，把明文密码导入 `/gnu/store`”。`validated-sops-secret` 调用 `read-verified-sops-yaml` 单次读取文件并直接绑定为不可变 `plain-file`（同时校验 `sops-key` 为非空安全路径片段，防推导到 `/run/secrets/` 根目录），用几十行直观逻辑确认：
   - 存在顶层 `sops:` 元数据块；
   - 非 `sops:` 区域至少有一个 `ENC[...]` 密文值；
   - 非 `sops:` 区域不存在明显的未加密标量值（含序列项与多行块标量）；
   - 校验失败或私有配置语法/类型错误时，仅输出文件路径、行号或键路径与错误类别，不回显原始文本行或私有字段值。
   该守卫明确定位为**防手滑防呆护栏**，而非对抗恶意输入的完整 YAML 解析器。
3. **宿主 age 密钥派生与轮换**：`host-sops-services` 将 `/var/lib/sops` 与 `/var/lib/sops/age` 收紧为 `root:root 0700`，开机由 `/etc/ssh/ssh_host_ed25519_key` 通过 `ssh-to-age` 派生 `/var/lib/sops/age/keys.txt`（`0400`）。轮换某台宿主密钥或增删收件人时，除更新 `.sops.yaml` 外，还必须对已有密文执行 `sops updatekeys` 重新加密并替换部署。
4. **独立 Home 可选隐私**：`env/guix/home/desktop.scm` 不依赖 SOPS 或主机系统隐私；未设置 `PYLON_PRIVATE_DIR` 或缺少 `privacy/dotfiles/niri/outputs.kdl` 时正常求值，仅在文件存在时将其追加进生成的 `niri/config.kdl`。
