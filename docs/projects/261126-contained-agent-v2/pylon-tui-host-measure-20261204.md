# pylon 首次信任、索引与 TUI 恢复

日期：2026-12-04。关联[家目录初始化](home-init-design.md#真实首次使用的下一轮)，
进度见 [TODO](TODO.md)。

## 结论

人报告已完成 pylon 的项目路径确认、`/hooks` 审阅、新会话只读任务及
`resume --last`。agent 核对三个 rootless Podman entry：均使用 pasta、退出 0、清理
通过，命令日志定位到的三个临时运行目录均已删除。

持久 HOME 中保存了两个仓库的项目信任和 pylon 索引 hook 的 `trusted_hash`。pylon
的新会话在用户任务之前收到一条包含 19 页索引的 developer 消息；本地日志同时有
`hook/started`、`hook/completed`。只读任务留下模型回复和 `task_complete`。
之后另一代 rootfs 中的 TUI 发出 `thread/resume`，恢复相同 thread ID 和历史记录。
本次恢复后没有发送新的用户 turn，尚不能据此确认恢复时新生成的索引已交给模型。

命令沙箱仍有实际故障：工具 PATH 已有原生 `bwrap`，但首次只读工具调用返回
`bwrap: Can't mount proc on /proc: Operation not permitted`。会话随后经人的额外审批
读取指定文件。因此，模型任务完成和持久状态验证通过，不能算作 Podman 内命令沙箱
可用的证据；不能把此前 bwrap 后端的 63 项通过结果记成主机 Podman 结果。

## 主机与持久状态证据

STATE 为 `out/box-first-use-device`，原生 Codex 为 0.163.0。交互 I/O 沿用人的终端，
没有复制进入口日志。首次信任操作由人完成，agent 没有代写信任配置。

| entry | 操作与证据 | 退出与清理 |
|---|---|---|
| `entry-71wj2ggh` | pylon 首次项目与 hook 审阅；随后用户配置中保存路径信任和精确 hook 信任 | 退出 0，清理通过，`/tmp/pylon-box-gqt_tq2d` 已删除 |
| `entry-2u1uxbp3` | pylon 新会话、索引注入、真实只读模型 turn；工具沙箱失败后额外审批 | 退出 0，清理通过，`/tmp/pylon-box-yf7fv66d` 已删除 |
| `entry-5yvovywl` | pylon TUI 恢复同一会话；本地日志有 `thread/resume` 和历史重建 | 退出 0，清理通过，`/tmp/pylon-box-yri0chdo` 已删除 |

pylon thread ID 为 `01a24055-4dd9-7e51-b93e-b44ea2009621`，会话任务完成于
09:14:50 UTC，恢复记录为 09:33:18 UTC。同一 rollout 在恢复时追加了该 thread 的
`thread_settings_applied`。入口、rollout 和 SQLite 日志的时间相符；没有把原始会话或
日志数据库加入 git。

盒内 pylon clone 仍是初始化时的已提交快照，其 README 只有 skills 领域，索引为
19 页。agent 另跑该 clone 的真实索引脚本，页数仍为 19；它不是宿主新 checkout 的
20 页索引。会话回复对索引分类数的概括有误，验收以实际注入的 developer 消息为据。

agent 随后在同一 HOME、新建的离线 bwrap rootfs 中检查状态：

- `entry-e11r6lhp` 退出 0、stderr 为空、清理通过；汇总在
  `out/first-use-pylon-state/`。
- `login status` 仍报告 ChatGPT 登录，两个项目均受信任，pylon hook 信任仍在。
- 两份 session 各保留一个 `task_complete`；pylon session 保留启动时的索引消息。
- 两个 clone 的 `git status --porcelain` 均为空，检查前后的用户配置摘要相同。
- 只核对 `auth.json` 存在且模式为 `0600`，没有读取其内容。状态检查不访问网络，
  不验证 token 刷新。

## `/proc` 故障的本地对照

agent 用合成 HOME、空专用 SSH agent 和原生 Codex/bubblewrap，在离线 namespace
中对照外层 `/proc` 的三种挂载方式；不使用真实认证或模型。完整命令、stdout、stderr
及清理报告留在 `out/first-use-proc-mount-reproduction-v2/`。

| 外层 `/proc` | Codex `read-only` | Codex `workspace-write` |
|---|---|---|
| 普通 procfs，没有子挂载 | 退出 0，stderr 为空 | 退出 0，stderr 为空 |
| `/proc/sys` 另作只读 bind | 退出 1，同一 proc 挂载错误 | 退出 1，同一 proc 挂载错误 |
| `/proc/keys` 被 `/dev/null` 覆盖 | 退出 1，同一 proc 挂载错误 | 退出 1，同一 proc 挂载错误 |

六次对照后，临时运行目录和合成 HOME 均已删除。最初一轮漏建合成 `.codex`，只得到
配置目录缺失错误，未作为上表证据；完整输出保存在不带 `-v2` 的同名输出目录。

Podman 文档列明默认屏蔽或只读的 `/proc` 子路径，与本地触发条件相符；主机失败时的
实际挂载表尚未采集，外层子挂载是当前有实验证据支持的原因判断。文档也提供
`unmask=/proc/*`，但它会改变外层容器的 `/proc` 访问边界，本轮没有采用，也没有
关闭命令沙箱、增加 capability 或改为 privileged。

## 下一项

先修复现有外层边界下的命令沙箱兼容性，再跑新版 63 项主机 Podman 检查和真实工具
turn。sketchpad 的 TUI resume、恢复后新 turn 的索引、真实自动压缩，以及独立
`check-network` 的主机 pasta 报告仍未补齐。正式配置与凭据分发继续按项目待办接入。

## 参考

- [OpenAI Docs：Hooks](https://learn.chatgpt.com/docs/hooks)：项目与精确 hook 定义的
  信任，以及 `SessionStart` 的索引上下文。
- [OpenAI Docs：CLI reference](https://learn.chatgpt.com/docs/cli/reference)：
  `resume --last` 从当前工作目录选择最近会话。
- [Podman run：security options](https://docs.podman.io/en/latest/markdown/podman-run.1.html#security-opt-option)：
  默认屏蔽、只读路径及 `unmask` 的范围。
