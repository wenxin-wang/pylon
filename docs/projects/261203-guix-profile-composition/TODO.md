# guix-profile-composition 进度

状态：进行中：已确定精简 Home 首例，下一步检查包依赖并制作最小 Home 声明。

当前结果：[新用户的裸运行 agent 环境](README.md#近期新用户的裸运行-agent-环境)。

1. ~~定义首例与部署边界。~~ 文档完成，通用设计见 [profile-design](profile-design.md)，
   首例见 [codex-paseo-design](codex-paseo-design.md)；
   初版 PR [#54](https://github.com/wenxin-wang/pylon/pull/54)。已核对 Guix/Shepherd 文档和
   uraj `1e434fd433fb872225f2d20cca9df174ff278d77` 的包与服务实现：Codex、Paseo 有包
   定义，原 Paseo 服务绑定 Home、broker 和容器，不能直接复用为本例。System Shepherd
   可指定用户、工作目录和环境变量；只引用启动路径能否满足实机运行尚未验证。
   12/03 人确认首例采用独立于 System 的精简 Home，分开通用与首例设计，并列出
   待验证的辅助工具候选；不再把“无需该用户自己的 Home reconfigure”作为验收条件。
2. 制作最小 Home：检查固定 uraj 包模块带入的 channel 与构建依赖，核对首例包清单
   中的候选工具，确定必要的包和来源提交，产出 Home 声明、channel 锁定及必要的
   前台启动入口。先构建、再在临时 HOME 验证版本、依赖路径和 Codex 的发现方式，
   不带入个人配置或凭据。
3. 跑通目标用户：在部署侧准备普通账号和专属 HOME，独立部署该 Home，手动启动 Paseo，
   单独完成配对和 Codex 登录，取得真实 session 与重启后状态保留的证据。公开记录
   只写可复用结论，不带入主机配置或身份材料。
4. 验证宿主接入：优先试 System Shepherd 以目标用户执行稳定启动路径，不引用
   Home 或软件的派生；验证无登录启动、停止和 Home 尚未部署时的错误。若不方便，
   说明原因并交付手动路径。只用一个 Shepherd 管理 Paseo，记录是否触发了无关包
   求值或其他用户 Home 的激活。
5. 验证独立维护并收尾：更新、回滚该用户自己的 Home，显式切换服务，确认进程代际的
   GC 保留、状态不被回滚及现有服务不受影响；验证无需 system 或其他用户环境的
   reconfigure，分别记录操作范围和耗时，不预设加速幅度。
   对照近期验收汇总证据，把可复用约定交给 v2；其他服务的推广另定阶段。

目前的证据只有文档与源码核对，尚未构建本例、创建用户、部署该 Home、连接客户端
或部署服务；近期结果尚未达到。
