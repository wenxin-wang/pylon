# agent 策略快照主机实测（2026-12-05）

结论：人在普通主机终端运行固定清单快照原型，rootless Podman 的 **58 项检查全部
通过**。运行中发布、显式刷新发现、本盒 skill 与 ELF 跨重建保留，以及失败恢复和
清理均通过；三次运行退出 0，合成 HOME 已删除。

本记录补充[此前离线实测](agent-policy-snapshots-measure-20261204.md)的主机证据，
不改写旧记录。入口与限制见[固定清单快照原型](home-init-design.md#固定清单快照原型)，
进度与下一项只记在 [TODO](TODO.md)。

## 输入与执行

人按本轮提供的命令执行，并报告“Passed 58”。agent 随后只读核对同一工作区的输出，
没有重新运行主机任务。核对前工作树位于 `447671adcbb8c7cf11592e7bafa6a72ffc8bd16e`，
工作区干净；相关原型与 [#75](https://github.com/wenxin-wang/pylon/pull/75) 合入版本
`ce3cb3d0300fa7907d36de3ac115fdec51038302` 一致。

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/snapshot_selftest.py \
    --backend podman \
    --codex /gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex \
    --output out/agent-policy-snapshots-host-20261205
```

本次使用新建格式 5 的 agent policy 布局。仓库、偏好、获准 skill 与 HOME 都是合成
输入，模型配置指向不可用的本地 fixture 端点，没有真实登录或模型调用。三次进入
各用独立 rootfs、Podman storage/runroot 和空的专用 SSH agent，网络均为 `none`。
入口会检查 Podman 的 `host.security.rootless`，非 rootless 时拒绝运行。

## 核对结果

输出位于 `out/agent-policy-snapshots-host-20261205/`：

| 文件或检查 | 核对结果 |
|---|---|
| `report.json` | `status=passed`、`backend=podman`、`layout=agent-policy`、Codex 0.174.0；58 项 `passed` 均为 true |
| `live.stdout` | 17 项盒内检查，与总报告的 `live:` 项逐项一致 |
| `rebuilt.stdout` | 11 项盒内检查，与总报告的 `rebuilt:` 项逐项一致 |
| `other.stdout` | 9 项盒内检查，与总报告的 `other:` 项逐项一致 |
| 三份 `codex-*/rpc.jsonl` | `live` 的同一进程三次调用 `skills/list(forceReload=true)`；`rebuilt`、`other` 各调用一次 |
| stderr | 三份 worker stderr、三份 Codex stderr，以及初始化、更新、清理 CLI 的 stderr 均为 0 字节 |
| `runtime-reports.json` | 三次均为 Podman、网络 `none`、`exit_code=0`、`cleanup.status=passed` |
| 最终状态 | 删除断言通过；`fixture/`、`other/`、`legacy/` 均不存在，也没有 `failure.log` |

总报告的 SHA-256 为
`94b6d99861e37a7b356cdabdfb305853d14d63aac649a28a1e7122b7a7875c6e`。
逐次运行目录随合成状态删除；临时运行环境的清理结论来自留存 runtime 报告与
自检断言，最终合成状态另经定点检查确认不存在。

检查覆盖稳定只读挂载下的完整版本发布、manifest 摘要、内部链接与排除文件、外链和
断链拒绝、本地入口冲突、发布锁报忙、替换 `current` 前的异常恢复、成功重试，以及
停入口后清理旧版本和模拟遗留。原有版本在入口运行时仍可读，本地 skill、配置及
PATH 中的 Guix ELF 跨 rootfs 重建保留；另一 HOME 没有这些本地数据。

## 验收边界

本轮补齐固定导出清单、新快照布局的主机 Podman 验证。旧格式兼容和普通初始化的
证据仍是此前四组共 244 项离线 bwrap 检查，本轮没有把它们全部在主机复跑。

skill 发现使用显式刷新；没有验证 TUI/Paseo 自动刷新、模型实际调用 skill、
Claude Code 加载、任意外部 binary 或真实软件安装。异常发生在 `current` 替换前，
遗留目录由测试构造，没有模拟真实断电。

导出项增撤、来源批准、撤权、同盒多 session、正式服务与凭据接入仍未验证。
这次结果不完成正式 agent 策略分发，也不改变现有领域责任或授权范围。
