# 家目录初始化主机实测（2026-12-04）

结论：人在普通主机终端运行初始化入口的离线自检，rootless Podman 的 **41 项检查全部
通过**。两代运行环境的清理检查通过，最终合成测试状态已删除。此前 agent 容器的 cgroup
预检失败没有在本轮主机执行中重现。

设计与使用命令见[家目录初始化](home-init-design.md)，进度见 [TODO](TODO.md)，
本轮对应 [#68](https://github.com/wenxin-wang/pylon/pull/68)。
[先前的 namespace 实测](home-init-measure-20261204.md)保留不改，其中的 TUI 检查和
Podman 预检失败只描述当时的环境；本记录补充新的主机证据。

## 输入与执行

代码为 pylon `4212858565dbe286f8110ac62506d1b6326f17a3`。人执行前一轮提供的命令：

```sh
guix shell podman openssh python coreutils git -- \
  python3 exp/261126-contained-agent-v2/selftest.py \
    --backend podman \
    --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
    --output out/home-init-podman-host
```

入口使用独立临时 rootfs、Podman storage/runroot、空的专用 SSH agent 和选定指令快照。
两次进入使用同一份合成 HOME，各自的网络为 `none`。原生 Codex 的登录保存和状态检查
只使用合成 key；app-server 只列 skills、hooks，没有模型 turn 或远端认证。

## 核对结果

agent 在同一工作区直接核对：

| 文件或检查 | 结果 |
|---|---|
| `out/home-init-podman-host/report.json` | `status=passed`、`backend=podman`，41 项 `passed` 均为 true |
| `first.stdout` | 14 项盒内断言，与总报告的对应项逐项一致 |
| `rebuilt.stdout` | 15 项盒内断言，与总报告的对应项逐项一致 |
| `first.stderr`、`rebuilt.stderr` | 均为 0 字节 |
| 两代运行环境的清理 | 总报告的 `both disposable runtimes finish cleanup` 通过 |
| 最终合成状态 | `fixture` 与失败初始化的 `rejected` 均不存在，报告中的最终删除检查通过 |
| 失败记录 | 输出目录没有 `failure.log` |

盒内断言覆盖只读指令、内部链接、未选材料不可见、宿主 key/代理变量不继承、原路径
运行 workshop 索引、真实 Codex 发现选定 skills、盒外快照更新可见、合成文件认证和配置
在新 rootfs 中保留、共享笔记保留，以及初始化和发现过程没有代写项目/hook 信任。
外层同时检查五类不允许的配置 seed、越界链接失败清理、重复初始化拒绝与配置完整性。

原始逐次运行日志随合成 `fixture` 清理，留存证据为总报告和两阶段 stdout/stderr；
rootless 预检与两次运行环境清理的结论对应已核对的代码路径和总报告断言。

## 尚未验证

本轮完成的是临时初始化入口的离线主机验证。没有验证主机上的交互 TUI、真实 provider
登录、人的首次项目信任与 hook 信任、pasta 的 DNS/TLS 或自动压缩。下一轮先明确真实
认证方式，再按[首次使用流程](home-init-design.md#真实首次使用的下一轮)接入。

同用户脚本仍可读取本盒文件认证；agent 自用 key 与脚本额度 key 的隔离要求没有因此
完成。正式来源批准与指令分发、多 session 并发、Paseo、嵌套 Podman、真实 SSH 目标和
完整网络规则继续按原计划验证。
