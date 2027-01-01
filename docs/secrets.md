# secrets

领域：secrets（[领域表](../README.md#areas)）。

负责公开仓库 `pylon`、独立私有配置仓库（明文隐私）与 SOPS 密文（真正秘密）三者之间的安全边界，以及 Guix System 主机的 SOPS age 身份派生与运行时最小权限解密。

级别：能讲（explain）。人必须理解哪些信息属于“秘密”、哪些属于“隐私”、哪些文件可以进入本机 `/gnu/store`（从而对本机盒子与 `guix-publish` 可见）、哪些绝不能进入 store，以及私钥泄露或配置缺失时的故障与恢复边界。

## 核心边界与设计原则

| 类别 | 判定标准 | 存放位置 | 是否加密 | 是否进入 `/gnu/store` 与实际可见面 |
|---|---|---|---|---|
| **公开配置** | 不含个人拓扑、凭据或无许可固件原件，可公开复用 | 公开仓 `pylon` | 否 | 是；全网公开 |
| **宿主隐私（A 类：构建期参数）** | 非凭据、且允许本机普通用户与盒内 agent 知晓的宿主构建参数（如账号名、NAS 挂载地址、信任公钥、显示器排布） | 私有配置仓库 `privacy/`、`keys/` | **否（明文纯数据）** | **是**（本地构建时进入本机 store）；本机普通用户、只读挂载 `/gnu/store` 的盒子、以及可访问本机 `guix-publish` 的局域网客户端均可能读取 |
| **宿主隐私（B 类：运行时私有配置）** | 非凭据、但不希望暴露给盒内 agent 或局域网的个人拓扑（如 VPN 服务器域名、自定义端口与身份 ID） | 私有配置仓库 `privacy/`（或宿主 `root:root 0600` 运行时目录） | **否（明文）** | **否**；仅运行时由目标服务以最小权限读取 |
| **宿主秘密（secrets）** | 真正的凭据：密码、API token、私钥、以及知晓链接本身即可投递/访问的私有 capability URL | 私有配置仓库 `secrets/`（同仓 `.sops.yaml`） | **是（SOPS）** | **仅密文进 store，明文永不进 store**；仅在目标机运行时由 `sops-guix` 解密到 `ramfs` `/run/secrets/`（`0400`） |

## 维护标准

| 对象 | 标准 |
|---|---|
| 公开仓清洁度 | `pylon` 中不包含任何明文秘密、SOPS 真实密文、个人 GPG 指纹、主机 age 公钥、内网 IP/私有域名、磁盘或显示器序列号，以及无公开分发许可的固件原件；测试与 dry-run 仅使用 RFC 5737/2606 合成夹具 |
| 纯数据 Fail-closed 私有加载 | 私有配置加载器仅用 Guile `read` 读取纯数据关联列表（不以 `root` 执行任意私有脚本），要求正式部署显式传入 `PYLON_PRIVATE_DIR` 并校验全部字段类型与文件存在性；默认失败关闭（fail-closed），仅在显式设置 `PYLON_ALLOW_EXAMPLE_PRIVATE=1` 时允许使用合成夹具；同时逐字段校验 SOPS 输入的每个非 `sops` 业务叶值均为 `ENC[...]` 密文，拒绝纯明文或混合明密文文件进入 `/gnu/store` |
| SOPS 主机身份与最小权限 | 主机基于 `/etc/ssh/ssh_host_ed25519_key` 在运行时派生 age 私钥至 `/var/lib/sops/age/keys.txt`（父目录 `0700`、密钥文件 `0400`，均为 `root:root`），构建阶段永不读取目标机私钥；每份密文仅向必需的主机与管理员加密子钥授权；消费服务按最小权限指定 `user`/`group`/`permissions`（如 VPN 密文强制 `root:root 0400`） |
| Live ISO 隔离 | 桌面/服务器 `TO_ISO=1` 活镜像默认不声明宿主 SOPS 密文，也不挂载宿主私钥；需要临时解锁（如安装期连 VPN）时走独立人工 GPG 卡流程 |

## 实现位置与设计

- 架构设计与边界论证：[分层系统架构设计](projects/261119-uraj-migration/hosts-layered-design.md#五秘密sops与隐私私有仓明文的严格边界)
- 规划中的实现路径（随 [uraj-migration](projects/261119-uraj-migration/TODO.md) 子步 3c 落地，合入前 `main` 上尚未存在）：
  - 主机 SOPS 接入模块：`src/guix/pylon/system/secrets.scm`
  - 纯数据私有配置加载与校验模块：`src/guix/pylon/system/private-config.scm`（全部安全校验保留在 `secrets` 领域维护）
  - 公开合成测试夹具：`env/guix/hosts/fixtures/example-private/`

## 影响范围

- **权限与写入。** `host-sops-services` 在系统激活期创建并加固 `/var/lib/sops` 与 `/var/lib/sops/age`（`root:root 0700`），运行时由 `sops-secrets-host-key` 从 `/etc/ssh/ssh_host_ed25519_key` 派生 `/var/lib/sops/age/keys.txt`（`0400`），再由 `sops-secrets` 将声明的密文解密到 `ramfs` `/run/secrets/`。私有配置加载器仅在 Guile 求值期只读读取 `PYLON_PRIVATE_DIR`，不修改私有仓库文件，也不求值任意代码。
- **数据与秘密边界。** OpenSSH 主机 Ed25519 私钥等同于该主机全部 SOPS 密文的解密密钥；必须严格保护 `/etc/ssh/ssh_host_ed25519_key` 与 `/var/lib/sops/age/keys.txt`。SOPS 的权限粒度是**文件**：能解密某文件的主机可读其中全部键，因此不同主机专属秘密必须分文件，共享文件须为每个具体用途单独列明主机 recipients。进入 `/gnu/store` 的 A 类构建期隐私会被本机其他用户、只读挂载 `/gnu/store` 的盒子以及开启 `guix-publish` 时的局域网客户端看到，禁止把任何凭据或需对盒子隐藏的配置放进 A 类隐私。
- **公开仓与构建日志风险。** 面向公开仓的 PR 须通过隐私扫描检查；Guix 报错信息与日志只输出路径和结构错误，不打印秘密内容。
- **失败影响。** `PYLON_PRIVATE_DIR` 缺失或配置格式错误会在求值阶段阻断构建，不改动线上系统。若运行时主机 age 密钥丢失或既有密文元数据未包含该主机公钥（注：仅修改 `.sops.yaml` 不会更新已有密文，须执行 `sops updatekeys`），相关 `sops-secret-*` 服务失败并阻塞依赖它的服务（如 VPN），但不破坏 SSH 登录或系统引导。
- **停止、残留与撤销。** 停止对应消费服务并移除 `/run/secrets/<path>` 即可撤除运行时明文；从系统声明中移除旧密文后，在线 `reconfigure` 不会自动删除旧 `/run/secrets/` 文件，须人工删除或重启清空 `ramfs`。若主机 SSH 私钥或管理员卡疑似泄露，移除 recipient 无法撤销其对旧 Git 历史密文的解密能力，必须同时轮换所有受影响业务凭据、更换密钥并重新加密 SOPS 数据密钥。
- **恢复。** `/var/lib/sops/age/keys.txt` 丢失但 `/etc/ssh/ssh_host_ed25519_key` 未变时，运行 `sudo herd start sops-secrets-host-key` 即可无损重新派生。若更换了 SSH 主机密钥，须提取新 age 公钥更新私有仓 `.sops.yaml`，并对每个受影响密文执行 `sops updatekeys`。

## 项目

- [uraj-migration](projects/261119-uraj-migration/README.md)：宿主秘密与隐私边界拆分及迁入。
