# agent-policy 进度

状态：挂起：第 2 步跟 contained-agent-v2 一起做，见 [contained-agent-v2](../261126-contained-agent-v2/README.md)。

当前结果：[近期（整理提议）](README.md#近期整理提议)，验收标准待人确认。

当前：第 2 步。

1. ~~偏好~~ 已完成：私有仓库里放 `preferences.md`（agent-policy PR #1）；skills 模块同步它并链接到各工具的全局说明文件（pylon PR #5）。
2. 权限策略：跟 contained-agent-v2 一起做。定按什么分和格式，agent 用 GitHub App 身份，
   同步时校验批准，策略内容迁进来。盒内 agent 不另行 clone 策略仓库，缺权限时提 issue，
   人在盒外改策略并批准；验证无代码权限时仍能申请，issue 本身不使策略生效。
