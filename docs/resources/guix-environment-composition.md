# Guix 环境组合

本文回答怎样划分软件更新范围、接入服务，以及保留进程使用的 profile/Home generation 和应用数据。
包的构建与更新由 [guix-packages](../guix-packages.md)维护；用户部署和宿主接入
由使用方负责。精简 Home 的实际操作见[用法指南](../guix-packages/paseo-home-guide.md)，
首例验收证据见[归档项目 TODO](../archive/projects/261203-guix-profile-composition/TODO.md#首例验收汇总)。

## 各层负责什么

| 部分 | 负责的内容 |
|---|---|
| 包定义 | 程序及其内部运行依赖，包括共享库、解释器和包内 helper |
| 软件 profile | 选择向环境提供哪些程序、证书和开发工具；固定 channel 与包定义版本 |
| 用户环境 | 按需用 Guix Home 管理软件 profile、环境变量和非秘密配置 |
| 程序启动入口 | 选择本次使用的 profile/Home generation，明确运行环境并前台执行程序 |
| 服务管理 | 启停、退出状态、日志与自动启动；由选定的 Shepherd 管理 |
| 可变状态 | 应用数据、会话和身份材料；留在运行用户或服务自有的状态目录 |
| 宿主配置 | 账号、目录权限、网络、设备、特权 helper、内核模块和系统服务扩展 |

向环境提供的工具和包内部依赖分开声明。程序自身需要的依赖由包定义携带，不要求把
整个依赖闭包逐项加入用户包清单。profile 提供软件与搜索路径；权限与隔离由宿主和
具体运行边界提供。[盒子设计](../projects/261126-contained-agent-v2/box-design.md#包和用户服务的部署)
保留自己的容器和授权设计。

## 按更新范围选择部署单位

| 方式 | 适用情形 | 更新范围 |
|---|---|---|
| Home 嵌入 System | 需要系统与用户环境一起部署 | system reconfigure 同时处理所嵌入的 Home |
| 独立 Guix Home | 管理一个用户的软件、环境和配置 | home reconfigure 处理该用户的 Home |
| Home 外的独立 profile | 某组软件需要自己的版本、更新与回滚周期 | guix package 只处理指定 profile |

Guix Home 自身包含软件 profile；使用 Home 不要求嵌入 System。要切开更新范围，
首先移除不需要的构建和激活依赖，再按实际需要细分 profile。只改目录名、仍由同一
System/Home 声明构建全部软件，不会切开依赖图。

独立 Home 用 `guix home reconfigure` 部署，不通过 `guix-home-service-type` 把该
Home 声明嵌入宿主。只有一组应用、没有其他配置负担的新用户，可以先用精简 Home；
以后需要更细的升级周期，再把对应软件移到独立 profile。同一 HOME 的受管配置
保持一份声明，不叠加多份相互覆盖的 Home。

宿主可以只保存运行时的入口路径，不 import 环境的包或 Home 声明。此时软件来源
仍要锁定，只是不必随宿主 System 一起升级；宿主也不负责补装这份独立环境。

## 启动和服务管理

启动入口明确运行用户、`HOME`、工作目录、程序路径、必要的搜索路径与证书。
多个 profile 按服务分别选用，不把所有 profile 全局 source 到一个环境后依赖 PATH
顺序碰运气。程序已有合适的前台命令时直接使用；需要准备环境时再增加薄入口，
手动与自动启动复用同一条执行路径。

Guix Home 可以生成用户 Shepherd 服务，默认随首次登录启动用户 Shepherd。
不登录也要运行的服务，可以由 System Shepherd 以目标普通用户执行入口；
`make-forkexec-constructor` 支持指定用户、组、目录和环境变量。账号、入口和启动
依赖仍需宿主接入，同一服务只选一个管理者，避免重复启动。

裸 profile 安装不加载或启动服务；Home 激活可以启动尚未运行的已声明用户服务，
并更新服务定义。运行中服务怎样切换版本遵循其管理者的规则，不能把所有部署入口
都理解成“只换软件、不碰服务”。需要保持长任务连续的用例明确安排切换时间。

未安装环境或配置不完整时给出明确错误，不回退到其他用户或系统 PATH 中的程序。
开机接入是否方便、目录何时可用和进程停止方式，在具体用例中验证。

## 更新、回滚与回收

固定 channel、包定义来源以及 manifest 或 Home 声明；仅写包名不能固定版本。
更新与回滚沿所选部署单位进行，服务需要切换时再显式起停并验证。
profile/Home 的 generation 切换不回滚应用数据；数据格式升级需要另做兼容检查或备份。
登录凭据和配对身份保留在运行时目录，不进入 store。

分别记录 profile/Home 当前选中的 generation 与服务进程实际使用的 generation。
例如，profile 已指向第 13 个 generation，服务仍可能运行第 12 个 generation 的程序；
这两项记录都引用 profile/Home 的 generation。

显式切换服务时，先暂停接收新任务，核对全部 session 已空闲或关闭且没有后台工作，
再由唯一的服务管理者停止进程。启用自动重启的服务不能只停应用，否则管理者会重新
拉起旧环境。确认进程及其子进程退出后，再切换 generation、启动并等待应用就绪，核对实际
worker 的软件路径、连接、provider、身份、登录和原会话。不能仅凭 Home/profile
链接改变或启动命令成功就记录切换完成。

进程使用的 profile/Home generation 必须继续有 GC root 保留。启动时解析出 store
路径不等于已保护整个依赖闭包，服务停止前不删除它使用的 generation。具体用例在启用
自动清理前验证 generation 保留与回收顺序。

验收按实际更新范围判断：独立用户环境的更新无需重新配置 System 或其他用户环境，
允许更新它自己的 Home；需要细分的独立 profile 则验证不涉及无关 Home 和 profile。
分别记录求值、构建和激活范围及耗时，不预设加速幅度。相同 store 产物本来就会复用，
拆分不会让包本身构建更快。

## 推广边界

先用首例确认上述边界，再按实际需求接入其他服务。需要 `/etc`、设备、特权 helper
或内核支持的部分继续由宿主配置提供；把程序装进 profile 不会应用 Guix 的服务扩展。
共享安装工具、接入模块和维护领域，等出现重复工作后再确定。

### 跨主机的服务归属

交互主机与无桌面的主机按同一规则选择管理者。独立于桌面会话的常驻用户服务由
System Shepherd 以目标普通用户运行，开机准备用户专属的 `/run` 目录，避开 elogind 在
注销时清理的 `/run/user/<uid>`。Guix Home 的用户 Shepherd 只管依赖桌面会话、随会话
起停的服务。同一服务只交给一个管理者。

例如，[盒子的宿主启动入口](../boxes.md#无桌面登录时启动)使用 `/run/pylon/<uid>`，
System Shepherd 通过 `(pylon services boxes)` 统一管理常驻的宿主 Paseo（过渡期主名 `paseo-host-v2`，带别名 `paseo-host`）、`pylon-approvals`、`pylon-agent-connect`、`pylon-host-ssh`、`pylon-auto-update` 和一次性的 `pylon-boxes-autostart`。
[独立服务账号示例](../guix-packages/system-start-guide.md)使用不同的账号和软件组合。

## 参考

- [Guix Cookbook：多 profile、manifest 和独立 generation](https://guix.gnu.org/cookbook/en/guix-cookbook.pdf)。
- [Guix Reference Manual：Home、System 与服务扩展](https://guix.gnu.org/manual/devel/en/guix.pdf)。
- [Shepherd Manual：Service De- and Constructors](https://www.gnu.org/software/shepherd/manual/shepherd.pdf)。
- [Guix profiles and service deployment](../../llm-wiki/guix-profiles-and-services.md)：agent 查阅的外部知识。
