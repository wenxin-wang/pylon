# 家目录初始化实测（2026-12-04）

结论：临时入口从明确输入建立持久 HOME，离线 namespace 下 **41 项检查通过**。
真实 Codex 能发现只读快照中的选定 skills，合成文件认证与配置修改在新 rootfs 中仍可用；
初始化未写项目或 hook 信任。前台 TUI 已到达登录选择界面，但没有完成真实登录或人的
首次信任。主机 Podman 的新入口仍待验证。

设计、使用命令和后续流程见[家目录初始化](home-init-design.md)，进度只记在
[TODO](TODO.md)。以下记录的是当次证据，不是正式盒子部署或全部边界的验收。

## 输入与方法

- 仓库基线：pylon `0be8b16595416d502b08579177af742c228a60c0`（#66 已合入）。
- Codex：Guix store 的原生 0.163.0；namespace 工具 bubblewrap 0.13.0；
  OpenSSH 10.5p1。复用既有 HOME/SSH 实验的 rootfs、挂载与清理构造。
- 项目：从本地已提交 pylon clone；全局输入只选择 workshop skill 和生成的
  `approved-fixture` skill、偏好。使用内部链接、外部链接和未选定文件作反例。
- 认证：只使用明显的合成 API key 字符串，交原生 `codex login --with-api-key`
  从 stdin 写入临时 HOME。没有读取或复制宿主 auth、真实 key、私人 Git 配置或策略检出。
- 原生 app-server 仅用于列 skills 和 hooks，没有启动模型 turn；network namespace
  关闭外部网络。登录命令能保存合成 key 不说明任何真实 provider 接受了认证。

执行：

```sh
python3 exp/261126-contained-agent-v2/selftest.py \
  --backend bwrap \
  --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
  --output out/home-init-release
```

当次报告在 `out/home-init-release/report.json`，为 `passed`，共 41 项。
每阶段保留 stdout/stderr，失败时另存完整 traceback；两代检查都完成了临时运行环境
清理，最终合成 HOME 也已删除。交互入口则按设计保留人的测试 HOME。

## 已实测

| 行为 | 观察到的证据 |
|---|---|
| 明确选定的导出 | 内部文件链接在盒内可读，未选文件和 `.git` 不进入快照；外部链接导致初始化失败，半成品移除 |
| 不带入信任与内联凭据 | 含项目 trust、hook hash、内联 token、URL 凭据或 keyring 存储的五种 seed 均被拒绝 |
| 只读指令和环境 | 盒内改偏好收到 `EROFS`；两工具偏好入口相同；宿主注入的 provider/GitHub key 与代理变量在盒内不存在 |
| 实际工具路径 | 原样路径下运行 workshop 索引脚本成功；真实 Codex 的 `skills/list` 发现两项选定 user skills |
| 后续更新可达 | 盒外修改导出的偏好和 skill 描述，下一次进入及真实 `skills/list` 收到新内容；未调用宿主 skills 安装器 |
| 持久状态与临时状态 | 两次进入各自的新 rootfs 不保留旧 `/tmp`；原生 `login status` 在重建后仍成功，session 写入的配置注释仍在 |
| 认证的实际可读范围 | 同用户 Python 可读取合成 `auth.json`；去掉环境变量没有隔离同盒脚本与 agent 自用凭据 |
| 信任未被代做 | 初始化及两轮原生配置发现之后都没有 `trust_level` 或 `trusted_hash`；项目 hook 没被加载 |
| 共享数据与重复初始化 | 显式共享的笔记在两轮与清理后仍存在；再次 init 报错，已有配置的 hash 不变 |

这些检查没有测试真实模型请求中的偏好内容或首次信任后的 hook；后者已有 #66 的
固定模型实验，真人流程继续按初始化设计进行。

## TUI 和回归

在另一个无认证测试 HOME 中，通过实际终端运行前台 Codex。原先不带 `--no-daemon`
时退出 1，报 `this CLI has no complete local package`，并提示用 `--no-daemon`。
临时入口固定加入该参数后，原生 0.163.0 展示 ChatGPT、Device Code、API key 的登录
选择界面；未选择凭据，用 Ctrl-C 退出，退出码 0，运行环境清理通过，HOME 中无 auth
或信任。另验 `enter -- login --help` 退出 0，确认参数转发可达 login 子命令。
记录在 `out/home-init-terminal/runs/entry-*/report.json`。

挂载构造提取为既有 `Probe.box_command`，旧 worker 继续使用相同默认值。回归结果：

- `out/home-init-parent-final/`：3 项本地回归、21 项 HOME/SSH namespace 检查与清理通过。
- `out/home-init-codex-final/report.json`：既有真实 Codex 固定模型实验的 52 项断言和
  清理通过，配置、精确 hook 信任、SQLite、session 和索引上下文的旧行为保留。

## 主机与剩余限制

新入口也尝试了 Podman 6.1.4，但当前 agent 容器的 `podman info` 在启动盒子前退出 1：
`Error determining cgroups mode`。完整日志在 `out/home-init-podman-preflight/`；
这不是新的主机 Podman 实测，不能沿用 #66 的通过状态算本轮通过。

主机离线复测命令已放在[入口说明](home-init-design.md#临时入口)。它不需要真实登录；
通过后再选真实认证方式、验证 pasta 的 DNS/TLS、人的首次信任和真实小任务。
自动压缩、秘密额度隔离、指令分发的来源检查与事务、真实 SSH 目标、多 session 并发、
Paseo、嵌套 Podman 和 v2 网络规则均未由这次实验完成。
