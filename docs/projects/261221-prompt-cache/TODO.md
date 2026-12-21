# 提示缓存进度

状态：进行中。

当前结果：[近期](README.md#近期)。

当前：[两种客户端的插入位置](loading-design.md#离线核对)已核对。
[托管 Codex 的五次首请求](loading-design.md#托管-codex-的首请求命中)中，提前加入固定指令
没有增加命中量。[PR #158](https://github.com/wenxin-wang/pylon/pull/158) 记录了结果和
[共用入口规则](loading-design.md#两端共用的入口规则)。两端实际能否少读一次文件仍待验证。

1. 在隔离仓库用同一份 `AGENTS.md` 检查两端的完整入口、缺失、截断、更新、压缩恢复、
   仓库规则优先和非 workshop 行为。
2. 按工作树分组比较读完入口时的累计未命中量和请求次数，另测 OpenCode + DeepSeek 的首请求命中。
3. 结合规则行为、真实命中和维护成本，决定[是否推广](README.md#待定)。
