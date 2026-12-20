# agent-policy 进度

状态：已归档（2026-12-19）。偏好分发和授权申请已落地。原[验收提议](README.md#预期结果)
中，盒内查看授权只做到按目标确认，是否需要完整清单交给 v2 讨论。

1. **偏好与全局 skill。** #5 接入全局偏好链接，#125 让已运行的盒子也能收到更新。
   [skills](../../../skills.md#与-boxes-的分工)继续维护来源批准、格式检查和共用快照。
2. **权限策略。** #82、#88 接入来源批准与盒子策略格式检查，#89 接入 GitHub App 凭据。
   [boxes](../../../boxes.md)负责执行授权。
   - [实机验收](../../../projects/261126-contained-agent-v2/TODO.md#已完成box-初版最小闭环)
     （#108）中，盒内对目标仓库的请求先被拒绝，随后用仅有 Issues 写权限的凭据提交申请。
     人在盒外合并策略 PR、安装 App，宿主更新后，盒内无需重启就能推送并创建 PR。
   - issue 本身不改变授权。[凭据测试](../../../../test/python/pylon/credentials/test_credentials.py)
     覆盖开发授权为空时仍能申请，[来源检查测试](../../../../test/python/pylon/policy/test_source_approval.py)
     覆盖未获批准和格式错误的候选版本不能替换已接受的版本。
   - [按仓库领取凭据](../../../boxes/github-credentials-guide.md#盒内调用)不能列出全部授权。
     授权清单和已有 CI 的秘密隔离见 [v2 待定项](../../../projects/261126-contained-agent-v2/README.md#待定)。
