# uraj-migration 进度

状态：挂起：整体迁移边界仍待确定；v2 和 profile 环境组合在各自项目推进。

当前：第 1 步。

1. 定迁移边界、领域和级别：明确实际选中的模块及维护责任；其余模块去向和顺序继续讨论。
   12/03 将可复用部署方式独立为
   [guix-profile-composition](../261203-guix-profile-composition/README.md)，首例及证据见其
   [TODO](../261203-guix-profile-composition/TODO.md)；PR [#54](https://github.com/wenxin-wang/pylon/pull/54)。
   12/04 人要求从该首例开始迁入需要的 Guix 包代码；首批为 Codex、Paseo 与
   Chromium wrapper helper，来源是 uraj `1e434fd433fb872225f2d20cca9df174ff278d77`。
   迁入位置为 `src/guix/pylon/packages/`，不保留对 uraj 模块的求值依赖；验证与后续
   部署进度统一见环境组合项目 TODO。人已确认领域为
   [guix-packages](../../guix-packages.md)，级别 operate，影响范围限于包的获取、构建、
   更新与重建旧版本；主机部署与服务接入仍单独推进。
   按人要求，迁入代码的 MIT 许可声明使用通用文件名
   [license-mit.txt](../../../src/guix/pylon/packages/license-mit.txt)，保留版权和许可原文；
   代码头只注明版权与许可，旧仓库和源提交统一在本迁移记录中保留。
2. 迁第一个模块：contained-agent-v2，作为单独的项目做，见 [contained-agent-v2](../261126-contained-agent-v2/README.md)。
