# 未完成定时任务自动取消归档

领域：[boxes](../boxes.md)。

Paseo 的定时任务默认开启完成后自动归档（`archiveOnFinish: true`）。无论任务在执行中途失败，
还是虽然正常结束却没有达成目标（例如微信通知被拒发），工作区都会在任务结束时被归档，
不会留在活动列表里。

`pylon schedule-guard` 在每个启用 Paseo 的盒子里提供本地状态记录和常驻恢复服务
`pylon schedule-guard serve`。定时任务在开始时主动登记本次运行，只在确认目标完成后标记完成。
服务定期检查尚未标记完成的记录；一旦该次运行不再处于执行中且已被 Paseo 自动归档，
服务会取消该工作区的归档并加上状态前缀，让它重新出现在 Paseo 活动列表中。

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
   检查到待处理运行已结束且属于自动归档后，服务调用 Paseo 取消归档，并把工作区标题
   加上 `【未完成】`、`【失败】` 或 `【失败·备注】` 前缀。

如果已安装全局 skill `schedule-guard`，在定时任务提示词里要求 agent 使用该 skill
登记和更新状态即可，不必把命令细节抄进每条提示词。

## 查看与手动检查

可以在盒内查看最近 20 条记录（加 `--all` 查看全部保留记录），或立刻执行一次检查：

```sh
pylon schedule-guard status
pylon schedule-guard sweep
```

已结束状态（`done`、`restored`、`already_open`、`dropped`）默认保留 90 天，
在后续检查时自动清理过期记录。

## 限制与安全边界

- **只限本地目录的自动归档定时任务。** `register`、`done` 和 `fail` 从当前会话的
  `PASEO_AGENT_ID` 和 `PASEO_WORKSPACE_ID` 读取身份，只接受运行中的 `new-agent`、
  本地目录（`isolation = "local"`）且开启 `archiveOnFinish` 的定时任务。
  普通会话、已结束的运行和 Git worktree 定时任务会被拒绝，服务也不会自动重建 worktree。
- **每次运行最多恢复一次。** 服务在确认取消归档后立即把记录标为 `restored`。
  人看完后手动再次归档，服务不会在下一轮检查中把它重新打开。
- **不覆盖后续手动归档，也不触发模型。** 如果工作区已经处于未归档状态，记录会标为
  `already_open`；如果归档时间晚于运行结束超过 60 秒（视为人工再次归档）、原目录消失、
  原任务被删除或 Paseo 身份变化，记录会标为 `dropped` 并跳过恢复。
  恢复过程只取消归档和更新工作区标题，不向会话发送提示词，也不重跑定时任务。
- **瞬时连接失败会重试。** 如果检查时 Paseo 正在重启或连接中断，待处理记录会保留原状态，
  等下一轮检查继续处理，不会误丢。
- **升级与启停。** 更新宿主的 `box-host` 和盒内 `box-guest` profile 后，已运行的盒子须等空闲后
  重建（`pylon box rebuild <name>`），容器启动脚本才会随 Paseo 自动拉起 `pylon schedule-guard serve`。
  服务随本盒容器一起起停，不开放网络端口，也不访问宿主或其他盒子。停用某个任务的自动恢复，
  只需从其提示词中移除登记步骤；若需要立即清理状态，可在盒内删除 `~/.local/state/pylon/schedule-guard/runs.sqlite3`。
