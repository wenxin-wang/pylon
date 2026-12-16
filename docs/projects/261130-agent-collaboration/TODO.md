# agent-collaboration 进度

状态：等人：[确认设计细节与第 2 步试用任务、判断标准](README.md#待定)。

当前结果：[近期（整理提议）](README.md#近期整理提议)，验收标准待人确认。

当前：第 1 步（设计稿已完成，待人确认后进入第 2 步）。

1. 定流程（已完成设计稿与第 1 轮审阅修订）：形成[协作设计](collaboration-design.md)，明确
   执行者（`executor`）与审阅者（`reviewer`）两角色、`$XDG_CONFIG_HOME/agent-collaboration/models.toml`
   中的 `[aliases]` 与按主机可配置模型映射（支持 `harness` / `provider_model_id` /
   `effort` 覆盖）、委派交接单、最多两级委派及 `paseo` CLI 接口；12/16 已实测
   `paseo run --provider codex --model gpt-6.3-astra` 链路并完成 1 轮 `xhigh` 审阅修订。
   待人确认 Claude 系列默认 `effort`、试用落地形态及近期验收标准后进入下一步。
2. 试用：人选一个真实任务，事先定判断效果的标准；按[协作设计](collaboration-design.md)
   试一次，记录发现、遗漏、耗时与成本，以及主 agent 能否解释关键设计。观察新起审阅者时
   重复构建的开销，与 v2 的
   [构建缓存复用讨论](../261126-contained-agent-v2/README.md#待定)对照。
3. 收尾：根据试用结果，与人决定哪些约定值得写进 workshop skill；整理产物并归档。
