# 提示缓存进度

状态：进行中。

当前结果：[近期](README.md#近期)。

[PR #158](https://github.com/wenxin-wang/pylon/pull/158) 核对了[原有顺序](loading-design.md#离线核对)
和[托管 Codex 首请求](loading-design.md#托管-codex-的首请求命中)。[隔离试验](loading-design.md#隔离试验)
验证了两端能用同一份仓库规则在首请求交付全文。OpenCode 可以保留全局偏好的位置，
Codex 恢复会话会累加旧副本。建议继续测试，暂不推广。

1. 用真实模型验证[共用入口规则](loading-design.md#两端共用的入口规则)。检查有全文时是否重读、
   预览和恢复提醒能否触发重读、处理器缺失时是否改读文件、入口不可用时是否停止，以及冲突时仓库规则是否优先。
   换版后检查压缩摘要是否携带旧版，两版并存时是否采用新版。
2. [按工作树分组](loading-design.md#怎样验证收益)比较读完入口时的累计未命中量和请求次数，
   另测 OpenCode + DeepSeek 的首请求命中。Codex 不要求改变顺序。
3. 结合规则行为、真实命中和维护成本，决定[是否推广](README.md#待定)。
