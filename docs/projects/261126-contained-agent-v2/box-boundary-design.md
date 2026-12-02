# 盒子边界清单

这份清单把 v1 负责的环境隔离逐项对应到 v2，供实现和讨论使用。**v1 行为已对照公开
源码核对，未重新启动 v1 容器实测；v2 的建议不算人的决定。** 已定部分只引用
[盒子设计](box-design.md)，项目进度和验收证据见 [TODO](TODO.md)。

v1 来源固定为 uraj `1e434fd433fb872225f2d20cca9df174ff278d77`，核对通用 launcher 和
公开的 agent specs；某台机器、某个项目的附加挂载与凭据不由这份公共清单推断。

## 文件系统与运行时

| 对象 | v1 已核对的行为 | v2 的处理与边界 |
|---|---|---|
| 软件与系统文件 | `guix shell --container`，只读挂完整 `/gnu/store`，工具来自 profile 与获准 manifest；[`run-agent-container`][v1-launch] | **已定：** Guix rootfs、只读 store 和盒内 profile；主机 daemon 可用，接受下载绕过盒子网络限制的代价。`/etc/passwd`、`/etc/subuid` 等须归盒内 root，见[盒子怎么起](box-design.md#盒子怎么起) |
| 仓库和 Git 数据 | 工作树与宿主公共 Git 目录可写，`config`、hooks 和 worktree 管理文件叠加只读；[`git-mounts`][v1-git] | **已定：** clone 出独立仓库，盒内 `.git` 可写，主机不在其上运行 Git；不搬 v1 那套共享 Git 目录的保护挂载，见[文件怎么进盒子](box-design.md#文件怎么进盒子) |
| HOME | 主目录由容器构造；部分 agent 目录用临时 overlay，退出丢失，其中特定路径写回宿主；[spec 说明][v1-spec-guide] | **已定：** 合成 HOME 沿用宿主路径；Codex 信任须跨重建保留。**建议：** 使用每盒独立、持久的数据，见[HOME 的持久化](#home-的持久化) |
| 主机参考目录 | 公共只读清单含 `~/src`、`~/.llm-wiki`、`~/.gitconfig.local`，存在才挂；[公共 specs][v1-common] | **已定：** HOME 只放声明过的东西，主机目录走共享路径授权。目录只读仍可泄露内容；不由“路径相同”自动继承 v1 公共清单 |
| 全局偏好和 skills | 只读挂 `~/.agents`、`~/.local/share/agent-policies`；Codex、Pi 又对 skills 加临时 overlay；[公共 specs][v1-common]、[Codex/Pi specs][v1-codex] | **已定：** 继续分发获准偏好和 skills，主机保留生效策略检出；具体进盒方式需确认，见[全局指令的提供方式](#全局指令的提供方式) |
| 旧全局记忆 | `~/.llm-memory` 实际用 `share`，是可写挂载；注释却写只读，不能只按注释判断；[公共 specs][v1-common] | **建议：** 不把这条旧挂载默认搬进 v2。[reflection](../261122-reflection/reflection-design.md)已采用偏好、文档和 wiki 保存结论；确有共享数据需求再列授权 |
| session 笔记 | 公共 specs 未列 `~/.local/state/agents/`；项目附加挂载另算；[公共 specs][v1-common] | **已定：** 此宿主目录可读写挂入，见[项目要求](README.md#目标)。它是共享数据，重建保留；删除盒子不能删除宿主原件，也不能把它宣称为每盒私有状态 |
| Paseo 状态与附件 | 公共清单只读挂主机 `~/.cache/paseo-tmp`、`~/.paseo/uploads`，其他 Paseo 状态不提供；[公共 specs][v1-common] | **已定：** 每盒独立 daemon 与 `$PASEO_HOME`，保留会话、worktree、`server-id`，只给本盒 socket。**建议：** 附件使用本盒目录，实际验证 connected hosts 的图片和文件路径；不直接把主机所有附件搬进来 |
| Guix 缓存与 roots | `(guix-daemon)` 开 `--nesting`，用项目缓存覆盖主机缓存，并可写挂宿主用户的 `profiles`、`inferiors`；[`guix-daemon-options`][v1-guix] | **已定：** 盒内可用主机 daemon。**待原型确定：** 每盒缓存和 profile/GC root 的落点；同盒缓存复用见[现有待定](README.md#待定)。只挂 socket 不代表客户端能枚举主机 roots，查询可参考[真实构建记录](store-artifact-measure-20261202.md) |
| 浏览器登录和任务数据 | 非 Podman remote 路径只读挂已发布快照，任务副本在临时 HOME；remote 路径不挂快照与 GPU；[浏览器说明][v1-browser]、[`browser-options`][v1-browser-code] | **已定：** render nodes 默认提供。**待确认：** 登录快照是否进入第一版、给哪些盒子、任务副本何时清理，见[浏览器登录](#浏览器登录) |
| Podman、设备与运行时 socket | v1 可接独立的项目 Podman runtime，只给内层 socket，不给主机通用 Podman socket；[`podman-remote`][v1-podman] | **已定：** Podman 直接在盒内，默认 `/dev/fuse` 和 GPU render nodes，其余设备按盒授权；不迁 broker 与旧 remote 包装，见[设备](box-design.md#设备)和[权限边界](box-design.md#权限边界) |

“只读 socket 挂载”仍允许连接、请求服务。例如 v1 的 SSH socket 还支持删除已加载的
key，不是只签名接口；见 [SSH 说明][v1-ssh]。因此 socket 的实际能力必须按其服务核对，
不能用文件系统的只读标志描述成只读权限。

## 各 agent 的配置和状态

以下是 v1 写回宿主的实际边界，不是 v2 应照搬的路径清单。根据
[agent specs][v1-spec-guide]与对应源码核对：

| Agent | 会话内可写、退出丢失 | 直接持久到宿主的部分 |
|---|---|---|
| Claude Code | `~/.claude` 中未单列持久的配置、plugins、skills；`~/.claude.json` 从宿主复制后丢弃 | projects、sessions、session-env、file-history、paste-cache、todos、plans、tasks、history；[Claude spec][v1-common] |
| Codex | `~/.codex` 的配置、信任、rules、plugins、`session_index.jsonl`；`~/.agents/skills` | contained-sqlite、sqlite、sessions、archived_sessions、thread-writer-locks、log、history，以及启动前已存在的 auth；[`codex-spec`][v1-codex] |
| OpenCode | `~/.config/opencode` 的改动 | `~/.local/share/opencode`、`~/.local/state/opencode`，包含其认证和会话；[OpenCode spec][v1-common] |
| Pi | `~/.pi/agent` 和 skills 中未单列持久的部分 | sessions 与 settings；[`pi-spec`][v1-codex] |

v2 已定同盒 agent 彼此不设防；若采用每盒 HOME，配置和数据库也应视为同盒共享数据。
不要继续套用 v1 的逐 session 临时配置，然后只保留聊天记录，否则 Codex 信任仍会丢失。
SQLite 要保留整个数据库目录及其 WAL、SHM、journal，避免把单个数据库文件独立挂载，
见 [v1 挂载约束][v1-container]；这仍需在真实盒子中验证并发与重建。

第一版的真实 agent 验收已要求 Claude Code 和 Codex；OpenCode、Pi 的盘点保留作参考，
不据此扩大[近期验收范围](README.md#近期验收提议)。

## 凭据和环境

| 对象 | v1 已核对的行为 | v2 已定边界或待定项 |
|---|---|---|
| GitHub / Git HTTPS | 中央配置可把 token 文件单独只读挂入，helper 清空继承的凭据助手，gh 按当前仓库选 token；[凭据说明][v1-project] | **已定：** 自有仓库用 App、私钥留宿主，每盒 socket 按当前策略签发和续签；公开贡献用机器账号 PAT。旧 public/personal/world 档不搬。具体哪些盒子可取公开贡献 PAT 仍需确认 |
| SSH | 宿主专用 ssh-agent 持 key，盒内拿 socket、known_hosts 和 client config；key 可用 `ssh-add -h` 限制目标；[SSH 说明][v1-ssh] | **已定：** 目标与网络能力走盒子策略，进入目标后走当地 sudo。**待确认：** 如何提供每盒 SSH 登录能力和更新主机信任，见[SSH 凭据](#ssh-凭据) |
| Provider key 和其他环境秘密 | 公共 specs 保留 `PASEO_.*`，各 agent 保留 `OPENAI_.*`、`ANTHROPIC_.*` 等前缀；中央 `(env ...)` 还能按文件注入；[公共 specs][v1-common]、[凭据说明][v1-project] | **已有要求：** 只提供获准秘密，区分 agent 自用和脚本额度 key；具体机制尚未定。不把宿主环境整体复制进去，也不沿用宽前缀就声称完成隔离；测试须同时检查子进程环境和可读的配置文件 |
| Git 配置与 direnv | 生成会话自己的 `~/.gitconfig`，写 push/LFS/hooks 配置；复制获准 `.envrc` 的 direnv 记录，退出丢弃；[启动代码][v1-bootstrap] | **已定：** Git 在盒内独立仓库运行，manifest 在盒内加载不必申请。**待原型明确：** 盒内 Git 身份、配置初始化和 direnv 的本地使用方式；不再把项目 manifest 交主机求值 |
| 主机管理权限 | 通用挂载拒绝主机服务、秘密和私人运行目录；[`%denied`][v1-denied] | **已定：** 主机服务管理走目标机 SSH＋sudo。不给盒子挂整个主机 `/run/user`、服务管理 socket 或秘密目录作为替代；已有[审批方案](box-design.md#审批通道和-sudo)不变 |

这里区分“数据可以不可以进入盒子”和“进入后由哪些同用户进程可读”。去掉一个环境
变量，不等于子进程不能从配置或认证文件取得同一个秘密；也不能把同盒内不设防描述成
coding agent 与它运行的任意脚本已经相互隔离。额度 key 的方案继续在[项目要求](README.md#目标)
下讨论，不借这次盘点新增凭据服务或权限。

## 需要确认的处理方式

### HOME 的持久化

- A：每盒独立的持久 HOME，同盒 session 共用；配置、信任、插件和状态跨重建保留，
  盒子专属数据随回收站恢复。需要明确首次初始化哪些配置和登录凭据可从宿主带入。
- B：继续逐 session overlay，只持久选定子目录和信任字段；隔开临时配置，但要维护
  各工具不断变化的文件清单，同盒缓存与设置复用也更复杂。
- **建议 A。** 与长期盒子和同盒不设防一致，直接解决信任丢失。具体磁盘路径与首次导入
  另定；不等于把宿主 HOME 或所有认证文件直接共享给盒子。

### 全局指令的提供方式

- A：只提供获准偏好、skills 及它们实际需要的文件；解析现有链接，保留工具使用的路径，
  由盒外更新。需要补分发和链接完整性检查。
- B：照 v1 把 skill 来源的整份只读检出挂进来；链接易解析，但盒子还会读到无关策略与
  Git 历史，不能当成“只给了 skills”。
- **建议 A。** 保留现有来源校验与更新流程，给盒内的内容另列清单；若涉及
  [skills 领域](../../skills.md)的实现或影响范围改变，先按该领域的确认要求处理。

### SSH 凭据

- A：沿用专用 ssh-agent 的做法，按盒提供获准身份和主机信任资料，私钥留宿主；需要
  处理 key 解锁、刷新和 socket 重建。原生 ssh-agent 还允许管理 key，不能称为只签名代理。
- B：给盒子独立的登录凭据，由盒内 SSH 直接使用；接入简单，但凭据可被盒内程序复制，
  有效期和撤销由实际凭据决定。
- **建议先验证 A。** v1 已有实现可对照，仍需确定每盒身份和授权粒度；不用人的通用
  ssh-agent 自动替代。目标机 sudo 的管理授权与 SSH 登录授权仍分别检查。

公开贡献 PAT 建议仅向明确需要上游贡献的盒子提供，其他盒子仍只拿各自获准的 App
令牌；这项建议不改变已接受的 PAT 范围和残留权限风险，具体启用清单仍由人决定。

### 浏览器登录

- A：沿用“人发布快照，获准盒子只读取得快照，再复制任务 profile”的方式；需要核对
  发布更新、任务目录保留和回收，快照中的 cookie 对盒内程序可读。
- B：第一阶段只验未登录的浏览器任务，登录能力另接；少一项初始化，但不能覆盖需要
  账号的实际任务。
- **建议按近期真实任务选择。** 任务确需登录时先用 A，不把人的活跃浏览器 identity
  直接共享进去；未确定真实任务前不把浏览器登录写成第一版已具备的能力。

## 接入原型要验证的行为

以下是由边界清单推导的验证建议，随人确认的近期范围选用；没有新增已批准的验收标准。

- 新建、重建、回收站恢复后，HOME 的路径、用户和权限正确，Codex 信任和完整数据库
  目录仍在；同盒第二个 session 可正常使用，宿主原配置没有被改写。
- 盒内全局偏好和 skills 的链接能解析、更新能到达；其余宿主 HOME、其他盒子专属数据、
  不在授权中的源检出与附件不可见。显式共享的 session 笔记另验跨重建保留。
- GitHub helper/gh 真正续签，SSH 只提供获准身份与目标，换机器或端口后的信任更新有
  明确流程；不把启动成功当成撤销与隔离已经通过。
- Guix 包安装、profile/GC root、嵌套 Podman 和 GPU 按已有设计实测；缓存用两个不同
  worktree 的真实构建测复用、并发和失败恢复，不凭目录相同推断有效。
- 从桌面与手机经 connected hosts 上传图片和文件、查看实际结果；服务访问继续满足
  既有局域网验收。浏览器若接登录，另验任务副本不写回已发布快照。

这些检查补充[第 3 步已有验收](box-design.md#实测和第-3-步的验收)，不替代近期范围的
确认，也不授权修改主机配置、部署或重启服务。

## 参考

以下均为公开源码和文档的固定提交，不包含机器实际凭据或本地策略内容。

[v1-launch]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L1153-L1275
[v1-git]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L171-L220
[v1-common]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guix/uraj/home/llm.scm#L104-L152
[v1-codex]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L995-L1046
[v1-guix]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L712-L759
[v1-browser-code]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L376-L422
[v1-podman]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L316-L374
[v1-bootstrap]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L1276-L1354
[v1-denied]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guile/uraj/bin/contained-agent.scm#L224-L238
[v1-spec-guide]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/agent-specs-guide.md
[v1-container]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/container-guide.md
[v1-project]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/project-config-guide.md#credentials
[v1-ssh]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/ssh-agent-guide.md
[v1-browser]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/docs/contained-agent/browser-guide.md
