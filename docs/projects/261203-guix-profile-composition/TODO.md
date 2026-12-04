# guix-profile-composition 进度

状态：进行中。
目标用户已独立登录，人已报告客户端可用；真实编辑、命令执行和 Paseo 重启后的
原会话续写通过。实测补齐 Codex 的 `bubblewrap` 依赖，默认 workspace sandbox
执行通过；继续验证独立维护，并按人要求加入可选浏览器环境。

当前结果：[新用户的裸运行 agent 环境](README.md#近期新用户的裸运行-agent-环境)。

1. ~~定义首例与部署边界。~~ 文档完成，通用设计见 [profile-design](profile-design.md)，
   首例见 [codex-paseo-design](codex-paseo-design.md)；
   初版 PR [#54](https://github.com/wenxin-wang/pylon/pull/54)。已核对 Guix/Shepherd 文档和
   uraj `1e434fd433fb872225f2d20cca9df174ff278d77` 的包与服务实现：Codex、Paseo 有包
   定义，原 Paseo 服务绑定 Home、broker 和容器，不能直接复用为本例。System Shepherd
   可指定用户、工作目录和环境变量；只引用启动路径能否满足实机运行尚未验证。
   12/03 人确认首例采用独立于 System 的精简 Home，分开通用与首例设计，并列出
   待验证的辅助工具候选；不再把“无需该用户自己的 Home reconfigure”作为验收条件，
   修订见 PR [#65](https://github.com/wenxin-wang/pylon/pull/65)。
2. ~~制作最小 Home。~~ PR [#67](https://github.com/wenxin-wang/pylon/pull/67)，原型放在
   [项目工作目录](../../../exp/261203-guix-profile-composition/)，用固定 uraj 提交的
   三个包模块和八个 channel 构建；六个用户包之外，给 Paseo 继承包补上提供 `ps` 的
   `procps` 传播依赖。临时 HOME 中验证了 CLI 版本、Code Mode helper、环境与证书
   路径、Git 初始化、缺失 Home 失败、Codex provider 可用且解析到所选代际、terminal
   worker 启动、可写配置保留及 SIGTERM 正常退出。未复制登录或个人配置；关闭语音
   模型下载。复现见[原型用法](prototype-guide.md)，证据与限制见
   [构建检查记录](home-prototype-measure-20261203.md)。channel 集合尚未裁剪，也未
   从空缓存重建全部依赖。12/04 人要求正式维护首例所需包，现行用法改为下一步的
   pylon 自有模块，初版记录保留为当时证据。
3. ~~迁入并登记 Guix 包维护。~~ PR [#67](https://github.com/wenxin-wang/pylon/pull/67)。
   Codex、Paseo 和 Chromium wrapper helper 来自公开 uraj
   `1e434fd433fb872225f2d20cca9df174ff278d77`，迁入 `src/guix/pylon/packages/`；
   迁移与验证见 [包模块检查记录](pylon-packages-measure-20261204.md)。Codex 在 pylon
   直接固定发行包与 Code Mode helper，Paseo 自身声明 `procps` 传播依赖；只需
   `env/guix/channels-lock.scm` 的 Guix、Nonguix 两个 channel。
   Home 直接 import `(pylon packages llm)`，验证脚本不再接收 uraj checkout 或导出
   uraj 模块。构建与原有临时 HOME 检查通过。12/04 人确认
   [guix-packages / operate](../../guix-packages.md)，影响范围限于包的获取、构建、更新
   与重建旧版本；主机部署和服务接入继续在本项目验证。
   同日按人要求更新 channel 锁文件与 Paseo：采用 guix-pull-ready 返回并与 Nonguix CI
   核对的 Guix `75f5915`、Nonguix `c34986e`，Paseo 更新到 0.19.1；Toys 暂未搜到
   Paseo，继续维护本地包。独立包构建、Home 构建及原有运行检查全部通过，见
   [更新检查记录](paseo-update-measure-20261204.md)。这仍是部署前的构建与运行验证，
   不代表已完成第 6 步的实机更新与回滚。
   同日继续按人要求将 Codex 与匹配 helper 更新到 0.174.0，并移除 Paseo 配置模板和
   入口的首次复制逻辑；测试脚本自己准备临时配置。入口只保留新版 Codex 必需的空
   `CODEX_HOME` 目录准备，不创建 Paseo 配置。构建、无配置写入检查和原有运行检查
   通过，见 [Codex 更新检查记录](codex-update-measure-20261204.md)。
   同日按人确认，将 `util-linux` 与 `procps` 一起声明为传播依赖，删除
   `patch-sandbox-probe`，不再逐处改写上游命令调用；运行时启用所选 profile 的 PATH。
   包独立构建与临时 HOME 检查通过，新增检查确认 `ps`、`unshare`、`findmnt` 均从
   本代际 profile 解析并成功执行；构建产物保留上游 `unshare`、`findmnt` 调用。
   Codex provider、terminal worker、配置保留及 SIGTERM 退出检查继续通过；GUI
   sandbox 的实际行为仍未验证。复现见[原型用法](prototype-guide.md)。
4. ~~跑通目标用户。~~ 在部署侧准备普通账号和专属 HOME，独立部署该 Home，手动启动 Paseo，
   单独完成配对和 Codex 登录，取得真实 session 与重启后状态保留的证据。公开记录
   只写可复用结论，不带入主机配置或身份材料。
   部署前步骤已整理为[目标用户部署与验收](target-user-guide.md)。12/04 复核 #67
   合入提交 `635c218` 已包含 Codex 与 helper 0.174.0，无需重复升级；官方发行说明
   还列出了 sandbox 路径检查、恢复会话权限和 `codex exec` 审批策略修复，见
   [官方 changelog](https://learn.chatgpt.com/docs/changelog)。
   在未修改包与 Home 输入的情况下重跑锁定原型检查，报告为 `passed`，Home 为
   `/gnu/store/5cbsqm4vznchvyn6nsl68w6qvnc44s74-home`；确认 CLI 为 Codex 0.174.0、
   Paseo 0.19.1，provider、运行依赖、配置保留和 SIGTERM 退出检查继续通过。
   指南命令已对照锁定 Guix Home 及已构建软件的 `--help`，见 PR
   [#70](https://github.com/wenxin-wang/pylon/pull/70)。
   同日目标账号和 SSH 就绪后，以普通用户从 `635c218` 和同一锁文件完成独立
   `home build`、`home reconfigure`；Home 为第 1 代，与上述本机产物路径一致，
   两个 CLI 版本也一致。首次 channel 获取的 Git 索引耗时较长，复用本机已有的
   公开源码 Git 缓存后继续执行；Guix、Nonguix 的提交签名校验正常通过，未关闭认证。
   channel 环境准备好后，Home 构建（含已配置 substitutes 的查询与下载）109 秒，
   激活 6 秒；计时使用已有缓存和 substitutes，首次 channel 环境准备另计。
   手动启动前登记运行代际的额外 GC root；daemon 使用独立 loopback 监听，Codex
   provider 解析到所选 Home 的程序，`ps`、`unshare`、`findmnt` 均从该 profile
   解析并成功执行。部署侧单独准备可变应用配置，启动前后配置字节一致；状态目录
   权限为 0700、配置为 0600。一个使用独立客户端状态的 CLI 通过指定的 TLS relay
   读到了该 daemon。既有用户的 Paseo PID、启动时间与监听仍在；目标主机的操作
   只涉及该用户的 Home。端点、身份、配对材料和完整日志只留在部署侧。
   同日人完成目标用户独立登录并报告客户端可用。通过 Paseo CLI 在专用空 Git 仓库
   创建真实 Codex session，写入 `hello-pylon` 加换行，实际执行 `cat`、
   `git status --short` 和 `codex --version`；核对文件字节和工具退出码。Paseo 重启后
   在原 session 追加 `continued`，文件、登录和会话保留。
   首次命令因缺少 `bubblewrap` 经单次审批在 sandbox 外执行，不能据此断言默认
   sandbox 可用。已把 `bubblewrap` 声明为 Codex 的传播依赖，锁定 Home 构建及
   原型运行检查通过，新增 `bwrap` 路径和版本检查；产物为
   `/gnu/store/gsw6im9cf5hw2gfg5p0kxi0fhjbqvr5m-home`。以目标用户激活后，先给独立
   验收 turn 显式选择新 profile PATH，成功在默认 workspace sandbox 写入并读取
   `sandbox.txt`、执行 `bwrap --version`，没有审批或提权。等其他 session 空闲后
   完整停止并通过新入口启动 Paseo；provider 指向新代际，身份、配置和登录文件的
   SHA-256 一致，原会话再次在默认 sandbox 读取验收文件并执行 `bwrap --version`。
   完整工具记录和身份材料仅留部署侧，见 PR [#70](https://github.com/wenxin-wang/pylon/pull/70)。
5. 验证宿主接入：优先试 System Shepherd 以目标用户执行稳定启动路径，不引用
   Home 或软件的派生；验证无登录启动、停止和 Home 尚未部署时的错误。若不方便，
   说明原因并交付手动路径。只用一个 Shepherd 管理 Paseo，记录是否触发了无关包
   求值或其他用户 Home 的激活。
6. 验证独立维护并收尾：更新、回滚该用户自己的 Home，显式切换服务，确认进程代际的
   GC 保留、状态不被回滚及现有服务不受影响；验证无需 system 或其他用户环境的
   reconfigure，分别记录操作范围和耗时，不预设加速幅度。
   对照近期验收汇总证据，把可复用约定交给 v2；其他服务的推广另定阶段。

目标 Home、真实 Codex 操作和重启后续接已通过；图形客户端可用由人报告，未自动化
操作图形客户端。宿主自动启动和完整更新回滚仍待处理，近期结果尚未达到。
