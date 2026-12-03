# profile 环境组合设计

这是首例的设计建议。人的已定范围见 [README](README.md#决定)，实测与完成情况
只记在 [TODO](TODO.md)。下面的路径和命令是接口示意，尚无对应的可安装实现。

## 各层负责什么

| 部分 | 负责的内容 | 更新入口 |
|---|---|---|
| profile | Codex CLI、Paseo、实际需要的辅助程序、证书和启动入口；固定 channel 与本地包定义版本 | 单独安装 manifest，生成 profile 代际 |
| 程序启动入口 | 准备这一服务自己的运行环境，指定本 profile 的 Codex，前台执行 Paseo | 随 profile 更新，下次显式启动时采用 |
| 可变状态 | 目标用户自己的 Paseo 身份、配置、会话、Codex 登录与工作目录 | 运行时由该用户维护，不进入 store |
| 宿主配置 | 账号、HOME、主机权限，以及可选的服务起停和开机启动 | 由 uraj 的 System 配置维护 |

manifest 之外还要锁定 channel 和包定义来源；仅写包名不能固定版本。profile 共享
store，不是权限隔离。这个首例直接使用普通用户的权限，容器和 broker 都不在启动链上。
后续 v2 仍保留自己的盒子边界，不能由本例推导出取消 v2 的隔离。

## 首例的启动接口

建议一份 profile 放在用户自有的固定位置，例如
`<home>/.local/share/guix-profiles/agent/agent`；安装操作以该用户身份执行。
profile 中提供 `bin/start-paseo` 作为前台入口，手动执行和 Shepherd 执行同一个程序。
该入口不再自行 daemonize，让调用方能跟踪退出状态、停止服务和收集日志。

启动时固定本次采用的 profile 代际，并明确 `HOME`、工作目录、`PATH`、证书与必要的
搜索路径，不依赖登录 shell 先 source 哪份配置，也不全局加载其他 profile。Paseo 的
Codex provider 要解析到本 profile 的真实 Codex CLI；不沿用原有的沙箱 launcher。
具体实现需核对固定版本 Paseo 的 provider 配置与发现规则。

HOME 初始没有个人配置不等于运行后为空。初始化只创建程序需要的专属目录；账号、
SSH key、API 凭据、配对身份和可变配置不打进 profile，不覆盖其他用户的配置。
Paseo 的监听、端口、认证和连接方式由部署侧明确，避免与已有 daemon 冲突；
实际连接成功才算首例可用。

## 宿主怎样启动

建议先把手动路径跑通，再加一个很薄的 System Shepherd 服务：

```text
System Shepherd
  └─ 以配置中的普通用户、HOME 和工作目录运行
       └─ <profile>/bin/start-paseo
            └─ Paseo → 本 profile 的 Codex CLI
```

Shepherd 官方的 `make-forkexec-constructor` 支持指定用户、组、工作目录和环境变量，
因此这条路径在接口上可行。宿主服务只保存账号、运行时路径和起停规则，不 import
环境的包定义，不把 profile 的派生嵌进 `operating-system` 或 `home-environment`。
软件更新沿独立 profile 入口完成；System reconfigure 也不负责补装这份 profile。

创建用户和添加自动启动服务仍要变更一次宿主配置。后续只要账号和启动接口不变，
更新软件不应要求重新配置 System/Home。profile 不存在或配置不完整时，要给出明确
错误，不能退回其他用户或系统 PATH 里的 Paseo。服务用独立名称和日志位置，不能
替换现有 Paseo 服务。具体启动依赖和路径可用时机在主机上验证。

这不要求宿主 Guix 配置通过 channel 依赖 pylon。独立安装环境仍需选择固定的软件
来源和版本；版本管理没有消失，只是不必与宿主的 System/Home 版本一起升级。
这里核对的是机制，尚未证明 uraj 接入的实际成本；若需要原有 Home、broker 或其他
无关组件才跑得通，首例先保持手动启动。

## 更新、回滚与回收

建议依次完成：安装新代际并检查入口，显式停止旧服务，启动新服务并验证客户端连接。
安装失败不切换服务；启动失败时，先停止失败进程，切回已知可用代际再启动。
profile 更新和回滚不会自动替换运行中的进程，也不会回滚 HOME 里的应用数据；遇到
应用数据格式升级，需要另做兼容检查或备份。

profile 的受管理代际作为 GC root 保留；服务停止前，不能删除它使用的代际。
启动时解析到 store 路径仍不足以自动保住整个运行闭包。首例先显式保留代际，不做
自动清理；验证用旧代际运行、更新 profile、保留 root 和停止后的回收顺序。

独立入口有望减少一次操作的求值、profile 生成和激活范围，但不会让包本身构建更快。
比较相同变更下原先 reconfigure 和独立 profile 更新各自处理了什么、耗时多少，
区分缓存和下载因素后再谈速度。只改目录名、仍由 System/Home 构建整个环境，不能
达到拆开更新范围的目的。

## 首例之后

先记录服务启动所需的输入、状态目录和宿主条件，再用同一边界接 contained-agent-v2。
其他系统服务若需要 `/etc`、设备、特权 helper、内核模块或系统服务扩展，仍归宿主
配置；不能把已有 Guix service type 直接装进 profile 就认为它已生效。

是否需要共享的安装工具、System/Home 接入模块或新的维护领域，等首例暴露出重复
工作后再定。NVIDIA 用户态变换可按 manifest 限定范围，内核驱动仍是宿主责任；
不作为首例必须验证的内容。

## 参考

- [Guix Cookbook：多 profile、manifest 和独立代际](https://guix.gnu.org/cookbook/en/guix-cookbook.pdf)。
- [Shepherd Manual：Service De- and Constructors](https://www.gnu.org/software/shepherd/manual/shepherd.pdf)。
- [Guix Reference Manual：System、Home 与服务扩展](https://guix.gnu.org/manual/devel/en/guix.pdf)。
- [Guix profiles and service deployment](../../../llm-wiki/guix-profiles-and-services.md)：agent 查阅的外部知识。
