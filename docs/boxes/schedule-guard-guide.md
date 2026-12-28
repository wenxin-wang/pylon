# 未完成定时任务自动取消归档

领域：[boxes](../boxes.md)。

Paseo 的定时任务默认开启完成后自动归档（`archiveOnFinish: true`）。无论任务在执行中途失败，
还是虽然正常结束却没有达成目标（例如微信通知被拒发），工作区都会在任务结束时被归档，
不会留在活动列表里。

`pylon schedule-guard` 在启用 Paseo 的盒子里提供本地状态记录和常驻恢复服务
`pylon schedule-guard serve`。定时任务在开始时主动登记本次运行，只在确认目标完成后标记完成。
服务定期检查尚未标记完成的记录；一旦该次运行不再处于执行中且已被 Paseo 自动归档，
服务会取消该工作区的归档并尝试给工作区标题加上状态前缀，让它重新出现在 Paseo 活动列表中。

## 工作方式

1. 定时任务在会话开始、执行易失败步骤之前登记本次运行。可选 `--note` 写明简短用途
   （单行可打印文字，最多 80 字，不放凭据或私密链接）。

   ```sh
   pylon schedule-guard register --note '每日调研'
   ```

2. 任务确认核心目标全部完成后，标记完成。该次运行在结束后保持默认自动归档。

   ```sh
   pylon schedule-guard done
   ```

3. 如果任务明确检测到关键步骤失败且无法恢复，可以在结束前标记失败并写明原因；
   即使直接中止而没有调用 `done` 或 `fail`，已登记的运行同样会在结束后被恢复。

   ```sh
   pylon schedule-guard fail --note '微信通知发送失败'
   ```

4. `pylon schedule-guard serve` 默认每 60 秒检查一次本盒状态库
   `~/.local/state/pylon/schedule-guard/runs.sqlite3`。没有待处理记录时不会连接 Paseo。
   检查到待处理运行已结束且属于自动归档后，服务调用 Paseo 取消归档，并尝试给工作区标题
   加上 `【未完成】`、`【未完成·备注】`、`【失败】` 或 `【失败·备注】` 前缀。
   如果标题更新失败，工作区仍保留已恢复状态，状态详情中会注明“标题未更新”，不会重复触发恢复。

使用包含 `schedule-guard` skill 的新版 `box-guest` profile 建盒或启动后，新会话可以按需加载该
skill（升级顺序见[盒子指南](../boxes.md#用法与接入)）；在需要失败保留的定时任务提示词里明确要求
agent 使用 `schedule-guard` skill 登记和更新状态即可，不必把命令细节抄进每条提示词。

## 查看与手动检查

可以在盒内查看登记记录或立刻执行一次检查：

```sh
pylon schedule-guard status
pylon schedule-guard sweep
```

`status` 默认优先列出待处理记录（`open`、`failed`、`restoring`），再按更新时间倒序显示，
合计最多 20 条；加 `--all` 按更新时间倒序查看全部保留记录。已结束状态（`done`、`restored`、
`already_open`、`dropped`）默认保留 90 天，在后续检查时自动清理过期记录。

## 限制与安全边界

- **只限本地目录的自动归档定时任务。** `register`、`done` 和 `fail` 从当前会话的
  `PASEO_AGENT_ID` 和 `PASEO_WORKSPACE_ID` 读取身份，只接受运行中的 `new-agent`、
  本地目录（`isolation = "local"`）且开启 `archiveOnFinish` 的定时任务。
  普通会话、已结束的运行和 Git worktree 定时任务会被拒绝，服务也不会自动重建 worktree。
- **每次运行最多恢复一次。** 发送恢复请求前，服务先将记录持久化为 `restoring` 并记下当前
  归档时间戳。如果确认丢失后工作区已被人重新归档（归档时间戳已变化），后续检查会将其标为
  `dropped` 而不再次恢复；确认恢复成功后记录标为 `restored`，后续人工再归档不会被弹回。
- **自动归档判定与已知边界。** 常规运行在 Paseo 的 `finally` 块中先归档再写入 `endedAt`，
  服务要求归档时间满足 `startedAt <= archivedAt <= endedAt`；仅对 Paseo 因 daemon 重启
  中断而标记失败的运行（`Daemon restarted...`）放宽至 `endedAt` 后 60 秒内。
  Paseo 0.21.3 不提供归档原因，因此无法区分任务仍在执行中时的人工归档。
  如果工作区已经未归档，记录会标为 `already_open`；原目录消失、原任务被删除、
  归档时间超出上述区间或 Paseo 身份变化时，记录会标为 `dropped` 并跳过恢复。
  恢复过程只取消工作区归档（Paseo 会同时恢复所属项目及同次归档的会话）并尝试更新标题，
  不向会话发送提示词，也不重跑定时任务。
- **失败隔离与瞬时重试。** 单个工作区的恢复请求被 Paseo 拒绝时，只延后该条记录并继续处理
  后续待处理记录，不会阻塞其他任务。若 Paseo 连接断开或超时，待处理记录保留原状态，
  等下一轮检查重试。
- **升级、回滚与启停。** 更新宿主的 `box-host` 和盒内 `box-guest` profile 后，已运行的盒子须等空闲后
  重建（`pylon box rebuild <name>`），容器启动脚本才会随 Paseo 自动拉起 `pylon schedule-guard serve`。
  若盒子使用缺少 `pylon` 或不含 `schedule-guard` 的旧版 `box-guest` profile（例如回滚时），
  `pylon box start` 会在标准错误输出告警并跳过守卫（`schedule_guard=False`），不阻止 Paseo 启动。
  服务随本盒容器一起起停，不开放网络端口，也不访问宿主或其他盒子。
  从某条定时任务的提示词中移除登记步骤会阻止后续运行登记；已在运行中登记的本次运行，
  在结束前调用 `pylon schedule-guard done` 可取消本次自动恢复。
  如需清空整盒的历史与待处理记录，请先停盒再删除盒内的 `~/.local/state/pylon/schedule-guard/runs.sqlite3`
  （此操作会影响该盒内所有任务的守卫记录）。
