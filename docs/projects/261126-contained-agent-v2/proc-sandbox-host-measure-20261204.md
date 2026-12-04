# Codex 命令沙箱主机回归

结论：人用 Codex 0.174.0 跑完新版 rootless Podman 的 63 项检查，并恢复 pylon 的
同一真实会话。恢复后的新 turn 收到 llm-wiki 索引，沙箱内的只读工具调用直接成功，
没有额外审批；退出和清理通过。此前 0.163.0 的 proc 挂载故障在这次主机使用中消除。
版本对照及本地隔离检查见[兼容性实测](proc-sandbox-measure-20261204.md)，进度与
下一项见 [TODO](TODO.md)。

## 63 项主机检查

人按兼容性记录提供的命令在普通主机终端运行。输出保存在
`out/first-use-0174-podman-host/`；agent 随后核对文件，未重新运行主机任务：

| 对象 | 核对结果 |
|---|---|
| `report.json` | `backend = podman`、`status = passed`，63 项全部为真 |
| `first.stdout` | 第一代的 20 项盒内检查通过，包括真实命令沙箱搜索及 HOME 写入拒绝 |
| `rebuilt.stdout` | 重建后的 21 项盒内检查通过，包括同组命令沙箱正反例与持久数据 |
| 两代 stderr | 均为空 |
| 清理 | 总报告的两代 runtime 清理、最终合成状态删除均通过；`fixture/` 已不存在 |

本轮报告、恢复后索引与工具调用的定点核对汇总保存在
`out/first-use-0174-host-evidence/report.json`，不含原始会话正文或认证内容。

其余检查包括两个仓库副本独立、宿主来源未改、指令只读与导出范围、合成认证和用户
配置跨重建、真实 Codex 的 skills/hook 发现，以及重复初始化拒绝。测试没有使用真实
认证或模型，不把这 63 项写成真实模型调用的证据。

## 真实会话恢复与工具调用

STATE 为 `out/box-first-use-device`。本次是 `entry-j94rx57g`，报告确认 Podman
6.1.4、rootless、pasta 网络，entry 退出 0、清理通过；定点检查
`/tmp/pylon-box-5dicka2j` 已删除。沿用原来的外层容器参数及持久 HOME。

人提供的会话标识为 `01a24055-4dd9-7e51-b93e-b44ea2009621`，工作目录仍为
`/home/wenxin/src/pylon`。agent 对照同一 rollout 与只读打开的本地日志数据库：

- 13:45:59 UTC 应用了该 thread 的恢复设置，本地日志记录 `thread/resume`。
  本次日志明确记录 `codex-tui` 的 `client_version = 0.174.0`。rollout 开头的
  `session_meta.cli_version = 0.163.0` 是最初创建版本，不用于判断本次客户端版本。
- 13:46:19 UTC 开始新 turn，权限仍为 `on-request`、`workspace-write`，网络受限。
  没有切换为 bypass，也没有给工具调用传入提权参数。
- 13:46:20 UTC、执行工具前，新追加的 developer 消息包含 `llm-wiki index: 19 pages`。
  它在恢复后的新 turn 中实际出现，不只是旧历史里原有的索引。
- 13:46:23 UTC 的工具执行 `cat README.md .codex/config.toml`，返回退出码 0，
  输出确实包含两个文件的内容。本次 turn 只有这一次工具调用，没有先失败再审批重试。
- 13:46:30 UTC 记录 `task_complete`。回复确认直接成功，并把此前误报的 agents
  分类数修正为 12；实际注入的分类数相加为 19。

盒内 pylon 仍是初始化时的旧快照，README 只有 skills 领域，索引为 19 页；本轮没有
更新该 clone，所以不拿当前 worktree 的索引页数判断失败。

agent 另核对两个 clone 的 `git status --porcelain` 均为空；两个项目信任与一项 hook
信任仍在，`auth.json` 的权限为 `0600`。仅检查认证文件的元数据，没有读取其内容，
没有再启动登录或模型会话，也没有改写信任配置。

## 验收边界与下一项

这次补齐了 63 项主机 Podman 回归、pylon 同会话恢复后新 turn 的索引注入，以及真实
沙箱工具调用。39 项 PID、网络与写入限制的详细回归仍是此前本地 namespace 证据，
未将它记为主机上的完整边界审计。

sketchpad 的 TUI resume、真实自动压缩后索引、独立 `check-network` 入口的主机报告，
以及 token 刷新仍未验证。后续按[初始化设计](home-init-design.md#真实首次使用的下一轮)
接着补；正式配置、凭据分发、嵌套 Podman 和网络限制仍按项目范围推进。
