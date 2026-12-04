# 同盒多仓库主机实测（2026-12-04）

结论：人在普通主机终端运行新版多仓库初始化自检，rootless Podman 的 **59 项检查全部
通过**。两阶段分别从 sketchpad 和 pylon 启动，盒内修改跨 rootfs 重建保留，宿主来源
保持原样。两代运行环境与最终合成状态的清理通过。

设计与使用命令见[家目录初始化](home-init-design.md)，进度见 [TODO](TODO.md)，
本轮对应 [#68](https://github.com/wenxin-wang/pylon/pull/68) 的多仓库版本。
[namespace 实测](home-layout-measure-20261204.md)与
[此前单仓库的主机实测](home-init-host-measure-20261204.md)保留不改；本记录补充新版
多仓库入口的主机证据。

## 输入与执行

核对时检出为 pylon `dc9ab25f58a84844496e0c4864cf557a55bea916`，工作树干净。
人提供实际命令及“passed 59 checks”的结果：

```sh
guix shell podman openssh python coreutils git -- \
  python3 exp/261126-contained-agent-v2/selftest.py \
    --backend podman \
    --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
    --output out/home-init-podman-host
```

sketchpad 为专用临时合成仓库，pylon 来自本地已提交检出；不读取真实 sketchpad 或
执行系统配置。两份独立 clone 在合成 HOME 中沿用来源的绝对路径，两次进入各用新的
rootfs、Podman storage/runroot 和空的专用 SSH agent，网络为 `none`。
原生 Codex 0.163.0 只保存合成认证、列 skills 和 hooks，没有模型 turn 或远端认证。

## 核对结果

agent 在同一工作区直接核对留存文件：

| 文件或检查 | 结果 |
|---|---|
| `out/home-init-podman-host/report.json` | `status=passed`、`backend=podman`，59 项 `passed` 均为 true |
| `first.stdout` | 18 项盒内断言，与总报告对应项逐项一致 |
| `rebuilt.stdout` | 19 项盒内断言，与总报告对应项逐项一致 |
| `first.stderr`、`rebuilt.stderr` | 均为 0 字节 |
| 两代运行环境清理 | 总报告的 `both disposable runtimes finish cleanup` 通过 |
| 最终合成状态 | 最终删除断言通过；`fixture`、`rejected`、`rejected-paths`、`partial`、`local-origin` 均不存在 |
| 失败记录 | 没有 `failure.log`；输出目录只留总报告和两阶段 stdout/stderr |

多仓库断言覆盖相同绝对路径、独立 Git 目录、无 alternates、默认与显式启动位置、只带
已提交内容、两仓库修改跨重建且不改宿主来源、远端 `origin` 保留和本地 `origin` 移除，
以及目标冲突拒绝和第二个 clone 失败时的整体清理。原有指令导出与只读挂载、宿主环境
过滤、真实 Codex skills 发现、共享笔记、合成认证与配置保留、不代写信任也继续通过。

本次沿用上轮的输出路径；该目录当前对应 59 项多仓库报告，上轮 41 项的结论见旧记录。
逐次运行日志随合成状态清理；清理结论来自总报告断言和已核对的代码路径。

## 尚未验证

本轮完成新版多仓库入口的离线主机验证。真实 provider 登录、主机交互 TUI、人的首次
项目与 hook 信任、pasta 的 DNS/TLS 和自动压缩仍待接入。Paseo 多仓库 worktree 关联、
真实跨仓库开发、正式授权与指令分发、真实 SSH 目标、嵌套 Podman 和完整网络规则仍待
后续验证；同用户脚本可读文件认证的问题也没有改变。
