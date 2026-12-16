# 优先顺序

范围：整个 workshop。

人已确定 contained-agent-v2 是当前首要项目：v1 的不便影响日常使用，也阻塞后续想做的事。
目前只确定这一项优先；其他预期结果尚未排出完整顺序。

## 当前推进

1. **[contained-agent-v2：日常可用的盒子](projects/261126-contained-agent-v2/README.md#近期结果)。**
   解决 v1 的使用不便，让 agent 能以 Bot 身份审查 PR，新 Workspace 的 GitHub 权限也能
   顺畅配置和使用。近期范围与验收标准的提议见项目 README，进度见
   [TODO](projects/261126-contained-agent-v2/TODO.md)。身份与权限涉及的
   [agent-policy 第 2 步](projects/261120-agent-policy/TODO.md)随 v2 一起推进。

v2 的部署接入复用[环境组合约定](resources/guix-environment-composition.md)，
不等 uraj 整体迁移，也不把其他系统服务的全面改组提前到 v2 之前。

## 待安排的预期结果

- **Paseo Workspace 展示。** 人希望能按主题看工作和完成提示；目前按路径聚类，提示
  分散，也看不出主题。希望同一件事涉及的 Workspace 和完成提示能一起查看，便于判断
  哪件事完成、哪件事需要人处理。项目归属、主题的定义和验收标准尚待讨论；还需核对它
  依赖 v2 的哪项具体能力、哪些部分能独立推进，再定开工顺序。
- 其他开放项目的下一份预期结果，在继续推进时补齐；其现有状态见
  [项目索引](projects/README.md)链接的各 `TODO.md`。

## 已有的暂缓安排

- [uraj-migration](projects/261119-uraj-migration/TODO.md)：整仓迁移继续暂缓；先推进 v2，
  其余模块的去向、领域级别和顺序以后再定。
- [跨主机的服务归属](resources/guix-environment-composition.md#跨主机的服务归属)：
  非桌面常驻用户服务统一由 System Shepherd 以目标用户运行，使用独立于 elogind 的
  `/run` 目录。Guix Home 的用户 Shepherd 只管桌面会话服务。v2 先接入，其他服务的
  全面迁移继续暂缓。
- [agent-policy 的权限策略](projects/261120-agent-policy/TODO.md)：与 v2 一起做，
  不给 v1 另加一套策略来源。

## 时间窗口

[reflection 第 4 步](projects/261122-reflection/TODO.md)已有会话记录保留期限的约束：
v2 在 12/24 前做不完，就先手动跑第二轮。选择下一步时一并检查这个窗口，具体进度和
起读时间仍以该项目 TODO 为准。
