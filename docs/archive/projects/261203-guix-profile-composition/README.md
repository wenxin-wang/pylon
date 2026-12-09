# guix-profile-composition

验收与收尾见 [TODO](TODO.md#首例验收汇总)。日常构建、部署与维护使用
[guix-packages 指南](../../../guix-packages.md#home-示例与运行检查)，组合约定保留在
[Guix 环境组合](../../../resources/guix-environment-composition.md)，v2 接入见
[部署设计](../../../projects/261126-contained-agent-v2/box-design.md#从首例复用的约定)。

## 目标

建立基于 Guix profile 的环境组合方式，让 contained-agent-v2 和以后的其他系统服务
可以复用：按实际更新范围选择独立 Guix Home 或独立 profile，宿主按需提供账号、
权限和服务启动入口。

## 预期结果

### 近期：新用户的裸运行 agent 环境

在一台由 uraj 管理的 Guix System 主机上，新建普通用户，从没有个人配置的 HOME
开始，独立部署精简 Guix Home，由它的软件 profile 提供 Codex CLI 和 Paseo，
不将该 Home 嵌入 System。两者直接以该用户运行，不经过 contained-agent、Guix
应用容器或 Paseo broker。这里的“裸运行”指没有额外容器封装，
不要求关闭 Codex 自身的权限检查。

验收标准：

- 从固定的 channel 提交、包定义和 Home 声明部署环境，能够查出软件版本和 Home 代际。
  不依赖已有用户的 Home、dotfiles 或全局 shell 环境。
- 通过显式入口手动启动 Paseo，连接客户端并创建一个 Codex session，完成一次真实的
  文件编辑和命令执行；重启 Paseo 后，身份、配置和会话状态仍在该用户自己的 HOME。
  登录或凭据由该用户单独配置，不复制现有用户的身份。
- 单独更新、回滚该用户的 Home，并显式切换服务版本；允许执行该用户自己的 Home
  reconfigure，不要求 system reconfigure 或其他用户环境的 reconfigure，
  不改动现有用户的 agent 服务和状态。
- 判断 uraj 能否只按用户名和启动路径接入自动启动；方便则验证无需登录的启动，
  否则保留可复现的手动启动和停止方式，并记录不接入的具体原因。自动启动不阻塞
  这个用例可用。

范围：先跑通这一份精简 Home 和一个服务，得到可用于下一种服务的组合约定；
不先造通用服务管理器，不要求 contained-agent-v2 已实现，不在本阶段迁移全部
System/Home、桌面环境或验证 NVIDIA transformation。

依赖：主机能使用 Guix daemon；部署侧能创建普通账号和专属 HOME；Codex、Paseo
及其运行依赖有可构建的固定版本。首例包定义与必要构建 helper 由 pylon 维护，
通过本地模块路径使用；不以 pylon 成为 Guix channel 为前提。

## 背景

[v2 部署设计](../../../projects/261126-contained-agent-v2/box-design.md#包和用户服务的部署)已经
区分软件 profile、用户服务和宿主条件。这一问题还适用于其他服务，放在独立项目里
验证。通用设计允许 Home 管理的软件 profile 和 Home 外的独立 profile，按实际
更新范围选择；v2 保留自己的部署形态、隔离要求和接入需求。

[uraj-migration](../../../projects/261119-uraj-migration/README.md)原先按模块迁入 pylon 组织工作。
本项目先验证独立更新的路径：宿主仍由 uraj 管理，新增用户环境用独立 Home 部署；
宿主配置无需 import pylon 的包或 Home 定义，也能调用环境的启动入口。
公开部分只记录可复用约定，具体
主机、账号映射、网络和凭据配置留在部署侧。

首例所需的 Codex、Paseo 包定义及必要 helper 迁入 pylon 的
`src/guix/pylon/packages/`，由 [guix-packages](../../../guix-packages.md) 领域按 operate
级别维护，负责包的获取、构建、更新与重建旧版本。Home 声明和检查脚本的当前
位置见下方使用入口；账号、凭据和宿主服务仍由使用方管理。pylon 是否进一步收窄定位、uraj
其余模块的最终去向，不由这个首例替人决定。

## 后续边界

跨主机的服务归属与桌面会话取舍继续留待以后讨论，当前问题保留在
[环境组合资源](../../../resources/guix-environment-composition.md#跨主机的服务归属)。
其他服务的推广随实际使用方确定；本项目不把独立服务账号的 System Shepherd
方案推广为 v2 或交互主机的方案。

## 决定

- 12/03：环境组合独立成项目，供 contained-agent-v2 和未来其他系统服务复用。
- 12/03：首例用独立于 System 的精简 Guix Home，从新普通用户的干净 HOME 开始，
  提供裸运行的 Codex CLI 和 Paseo；uraj 接自动启动方便就接，否则先手动拉起。
- 12/03：通用组合设计与首例设计分开；首例允许更新自己的 Home，不要求额外拆出
  应用 profile。以后确有单独更新与回滚需求时，再拆独立 profile。
- 12/03：软件独立部署不要求宿主配置依赖 pylon；宿主继续负责账号和权限等系统条件。
- 12/04：从首例开始在 pylon 维护所需 Guix 包定义和构建 helper，不再 import uraj
  的 LLM 包模块，登记为 [guix-packages](../../../guix-packages.md)（operate）；包维护
  的影响范围限于获取、构建、更新与重建旧版本，来源和验证记录留在项目 TODO。
- 12/04：本轮先移除 Paseo 配置模板和启动时初始化配置的逻辑，配置管理另行设计；
  临时检查使用测试脚本自己准备的配置。
- 12/04：目标用户连接可用后，先继续真实 session 验收，再加入 agent-browser 浏览器工作流。
- 12/04：首例的独立服务账号不会用于交互主机，人授权以 System Shepherd 接入开机启动；
  软件仍通过独立 Home 管理。跨主机统一服务归属和桌面会话的取舍留待以后讨论。

## 文档

- [TODO](TODO.md)：进度和验收证据。
- [Guix 环境组合](../../../resources/guix-environment-composition.md)：通用组合边界和部署单位的选择。
- [codex-paseo-design](codex-paseo-design.md)：精简 Home 首例的软件、启动与验证方案。
- [Home 构建检查](../../../guix-packages/home-check-guide.md)：构建并在临时 HOME 检查原型，不激活用户环境。
- [目标用户指南](../../../guix-packages/paseo-home-guide.md)：目标用户的部署、真实 session、重启与后续更新回滚验收步骤。
- [system-start-guide](../../../guix-packages/system-start-guide.md)：独立服务账号由系统 Shepherd 接管启动与维护。
- [browser-guide](../../../guix-packages/browser-guide.md)：可选浏览器 Home、独立任务、登录快照和 dashboard。

## 使用入口

仍在使用的示例和检查已迁出项目工作目录；工作目录内没有其他需要保留的文件。
收尾前的完整实验输入保留在
[`a1b5995` 的工作目录](https://github.com/wenxin-wang/pylon/tree/a1b5995e9ddebb803c30a0994370a5ba4c85fe83/exp/261203-guix-profile-composition)；
重现它时检出该提交，按当时的原型指南执行。更早的版本按相应记录和 PR 检出当时提交，
历史记录里的命令保留原路径。

| 内容 | 当前路径 |
|---|---|
| 精简 Home / 浏览器 Home | [paseo.scm](../../../../env/guix/home/paseo.scm) / [paseo-browser.scm](../../../../env/guix/home/paseo-browser.scm) |
| 运行入口 | [paseo_home.py](../../../../src/python/pylon/agent/paseo_home.py) |
| GC root 登记 | [register-root.scm](../../../../src/guix/pylon/register-root.scm) |
| Home / 浏览器检查 | [check_paseo_home.py](../../../../test/python/pylon/agent/check_paseo_home.py) / [check_browser_home.py](../../../../test/python/pylon/skill/check_browser_home.py) |

本次路径整理不激活 Home，也不改动已部署的启动脚本、服务或应用状态。
