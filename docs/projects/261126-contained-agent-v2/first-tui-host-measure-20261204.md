# 首次 TUI、持久信任与命令沙箱工具

日期：2026-12-04。关联[家目录初始化](home-init-design.md#真实首次使用的下一轮)，
进度见 [TODO](TODO.md)。

## 结论

人报告已完成同盒第一个仓库的 TUI 只读任务。对应 rootless Podman entry 退出 0、
pasta 运行清理通过，命令日志定位到的临时运行目录已删除。Codex 0.163.0 留下真实
CLI session、模型回复和 `task_complete` 事件；用户配置中保存了该项目路径的
`trust_level = "trusted"`。这次已走通真实模型 turn，尚未完成 pylon 的路径与 hook
首次信任或 TUI resume。

这次会话同时暴露了工具缺失：原入口的 PATH 没有 `bwrap`，Codex 自己的命令沙箱
启动失败；会话随后通过额外审批执行只读检查，也遇到了缺少 `rg` 和 `find`。
原生程序没有随包携带可回退的 bubblewrap，TUI 能启动不足以证明命令沙箱可用。

入口现把调用环境中已安装的原生 `bwrap`、`rg`、`find` 所在 store 目录加入盒内
PATH，所选路径写入 `entry_tools`。没有导入宿主整个 PATH 或改变 Codex 权限设置。
Guix shell 示例补齐这三项工具；原型仍只做实验工具接入，不接正式 profile 分发。

## 证据

- 主机 TUI 报告：`out/box-first-use-device/runs/entry-53d_6uar/report.json`，
  `backend = podman`、`network = pasta`、`exit_code = 0`、`cleanup.status = passed`。
  交互 I/O 没有复制到 entry 日志，任务完成另由人的报告和 HOME 内的 Codex rollout
  核对。没有把 rollout 内容或认证文件加入 git。
- 新 rootfs 状态检查：同一 STATE 的 `runs/entry-35nj4lnc/report.json`，后端为离线
  bwrap，退出 0、清理通过。`login status` 仍显示 ChatGPT 登录；首个项目的信任和
  一份 session 留存，两个 clone 的 `git status --porcelain` 均为空。pylon 的项目与
  hook 尚未信任。汇总在 `out/first-use-sketchpad-state/`；没有读取 `auth.json`。
- 故障复现：`out/first-use-sandbox-baseline/without-tools.stdout` 保存了真实
  `codex sandbox` 的缺少 bubblewrap 错误；补工具目录后的 `with-tools.stdout`
  显示只读命令退出 0，尝试写入 `.codex` 被只读文件系统拒绝。使用合成 HOME，未调用
  模型；合成状态已删除。
- 修正后回归：`out/first-use-native-tools-regression/report.json` 的 63 项离线
  namespace 检查通过。原 59 项之外，两代 rootfs 各新增“真实 Codex 沙箱运行
  `rg`/`find`”和“只读沙箱拒绝 HOME 写入”两项；两代 stderr 为空、运行清理通过，
  最终合成状态已删除。没有通过关闭沙箱绕过缺工具问题。

复跑修正后的检查：

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/selftest.py \
    --backend podman \
    --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
    --output out/home-init-native-tools-host
```

使用新的输出目录。63 项新版检查和嵌套命令沙箱尚待主机 Podman 实测，不能用 bwrap
结果代替。当前 agent 环境仍没有 `/sys/fs/cgroup`。

## 下一项

人在 pylon TUI 确认项目路径，通过 `/hooks` 审阅索引 hook，然后退出并新开同目录
session，检查索引上下文和只读模型任务；再用同一目录的 `resume --last` 核对恢复。
这些步骤仍由人决定首次信任，不通过配置接口代写。自动压缩、token 刷新和正式凭据
分发仍未验证。
