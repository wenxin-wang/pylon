# 优先顺序

范围：整个 workshop。

人已确定日常盒子（[boxes](boxes.md)）与 `lappie` 分层宿主配置迁入（[uraj-migration](projects/261119-uraj-migration/README.md)）是当前并行推进的重点。其他预期结果尚未排出完整顺序。

## 当前推进

1. **[boxes：日常可用的盒子](projects/261126-contained-agent-v2/README.md#近期结果)。**
   解决 v1 的使用不便，让 agent 能以 Bot 身份审查 PR，新 Workspace 的 GitHub 权限、跨盒转交审批与消息接入也能顺畅配置和使用。近期范围与验收标准的提议见项目 README，进度见
   [TODO](projects/261126-contained-agent-v2/TODO.md)。
2. **[uraj-migration：`lappie` 宿主配置分层迁入](projects/261119-uraj-migration/README.md#近期)。**
   人已解除 `lappie` 宿主配置迁入的暂缓限制：基于[环境组合约定](resources/guix-environment-composition.md)建立面向 `lappie` / `hypie` / `storie` 与 foreign distro 的 System / 独立 Home / 独立 profile 分层架构、SOPS 秘密与私有仓明文隐私边界，并先在 `lappie` 完成可审阅、可求值、可无损切换的正式落地，同时顺手清理 `contained-agent-v2` 过渡命名。设计与进度见 [分层系统架构设计](projects/261119-uraj-migration/hosts-layered-design.md) 与 [TODO](projects/261119-uraj-migration/TODO.md)。

## 待安排的预期结果

- **Paseo Workspace 展示。** 人希望能按主题看工作和完成提示；目前按路径聚类，提示
  分散，也看不出主题。希望同一件事涉及的 Workspace 和完成提示能一起查看，便于判断
  哪件事完成、哪件事需要人处理。项目归属、主题的定义和验收标准尚待讨论；还需核对它
  依赖盒子的哪项具体能力、哪些部分能独立推进，再定开工顺序。
- **`hypie` 与 `storie` 宿主迁入及 foreign distro 落地。** 依托本次建立的分层底座按机器逐台推进。
- 其他开放项目的下一份预期结果，在继续推进时补齐；其现有状态见
  [项目索引](projects/README.md)链接的各 `TODO.md`。

## 已有的暂缓安排

- [私有仓库的代码托管平台选型](projects/261220-forge-selection/README.md#近期)优先级较低。
  现有盒子可以继续使用 GitHub，先解决日常盒子与 `lappie` 迁入，再全面比较其他平台。
- [跨主机的服务归属](resources/guix-environment-composition.md#跨主机的服务归属)：
  非桌面常驻用户服务统一由 System Shepherd 以目标用户运行，使用独立于 elogind 的
  `/run` 目录。Guix Home 的用户 Shepherd 只管桌面会话服务。`lappie` 宿主服务随本次迁入正式接入，其余主机在各自迁入时按同一规则收口。

## 时间窗口

[reflection 第 4 步](projects/261122-reflection/TODO.md)已有会话记录保留期限的约束，
具体进度和起读时间以该项目 TODO 为准。
