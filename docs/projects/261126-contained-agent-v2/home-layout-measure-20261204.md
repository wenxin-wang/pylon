# 同盒多仓库布局实测（2026-12-04）

结论：按人提出的“开发 sketchpad 系统配置，同时修改 pylon”替换初始化例子，临时
入口支持多个本地仓库，沿用宿主的绝对路径。离线 namespace 下 **59 项检查通过**，
Codex 旧原型的 **52 项回归及清理通过**。本轮尚未验证主机 Podman 或真实跨仓库任务。

设计与运行命令见[家目录初始化](home-init-design.md)，进度见 [TODO](TODO.md)。
此前单仓库入口的 [41 项主机实测](home-init-host-measure-20261204.md)保留不改，不能
作为本轮多仓库变更的主机证据。

## 输入与方法

- 在人的 HOME 下创建专用临时 sketchpad 测试仓库，仅有合成的 `settings.scm`、一个
  提交和 `example.invalid` 远端；再制造宿主未提交和未跟踪文件作为反例。
- pylon 从当前 session 的本地已提交检出 clone，用它的真实 wiki 和项目配置验证既有
  指令发现流程。两个来源均只读使用，不访问真实 sketchpad，也不执行系统配置。
- 两个 clone 在合成 HOME 中分别落到与来源相同的绝对路径。第一次默认从 sketchpad
  启动，第二次用 `--directory` 选择 pylon；每次进入新建 rootfs，HOME 保留。
- 沿用原生 Codex 0.163.0、bubblewrap 0.13.0 和既有 HOME/SSH 挂载构造。网络关闭，
  认证仅为合成 key；没有模型 turn、真实 provider 登录或人的信任操作。

执行：

```sh
python3 exp/261126-contained-agent-v2/selftest.py \
  --backend bwrap \
  --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
  --output out/home-init-sketchpad-pylon
```

报告为 `passed`、59 项，保存在 `out/home-init-sketchpad-pylon/report.json`；两阶段
stdout/stderr 同目录保留。两代运行环境清理通过，合成 HOME 和临时来源已删除。
另用 CLI 实际重复传入两次 `--repository`，显式选择第二个仓库运行 `--version`，
确认初始化、参数转发和运行环境清理通过。

## 已验证

| 行为 | 结果 |
|---|---|
| 多仓库与启动位置 | 两个目标沿用宿主路径，均有独立 `.git`，没有借用来源对象库的 alternates；默认选第一个仓库，显式目录能选第二个 |
| clone 内容 | sketchpad 只带已提交配置，未带宿主脏文件和未跟踪文件 |
| 修改与重建 | 盒内修改 sketchpad 配置和 pylon 工作文件，替换 rootfs 后均保留；宿主两份来源保持原样 |
| `origin` | 保留来源的远端 URL；来源没有 `origin`、使用本地路径或 `file://` 时，目标移除临时本地 `origin`，避免同路径下指回自身 |
| 输入错误与失败清理 | 拒绝重复、嵌套、工具配置冲突及 HOME 外的目标；第二个来源不存在时清理整个初始化半成品；启动目录必须位于选定仓库内 |
| 原有初始化行为 | 选定指令导出、只读挂载、宿主环境过滤、Codex skills 发现、合成认证与配置跨重建、共享笔记及不代写信任继续通过 |

共享的 Codex 实验 client 增加可选项目路径，旧调用保持原默认值。原有跨重建实验在
`out/home-init-multi-codex-regression/report.json` 的 52 项断言与清理仍全部通过。

## 待验证

按[临时入口](home-init-design.md#临时入口)中的 selftest 命令，在普通主机终端使用新的
输出目录复跑 Podman；新版应有 59 项检查。主机 TUI、真实登录和首次信任继续按原计划
接入。Paseo 多仓库 worktree 的关联及真实跨仓库开发仍待后续实现与验证。
