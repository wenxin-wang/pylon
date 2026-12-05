# Codex 命令沙箱的 proc 挂载兼容性

结论：临时入口此前传入的 Codex 0.163.0 在 `/proc` 子挂载下失败；改用仓库已经提供的
0.174.0，同组命令正常完成，PID 隔离、写入拒绝和网络拒绝仍通过。外层 Podman
参数不变，未修改真实登录与信任状态。当前证据来自离线 bwrap namespace，主机
Podman 和真实模型工具调用仍待复跑，进度见 [TODO](TODO.md)。

## 版本与边界

两者都是原生 Guix store ELF，使用相同的 bubblewrap 0.13.0、合成 HOME 和离线环境。
0.174.0 已由[环境组合项目](../../archive/projects/261203-guix-profile-composition/codex-update-measure-20261204.md)
构建，本轮只改变临时入口 `--codex` 的路径，不新增软件依赖或部署用户环境。

[此前主机记录](pylon-tui-host-measure-20261204.md)保留 0.163.0 的 TUI 成功、工具沙箱
失败及额外审批经过。本轮用同一原生 `sandbox` 命令对比两个版本：

| 外层挂载布局 | 0.163.0 `read-only` / `workspace-write` | 0.174.0 `read-only` / `workspace-write` |
|---|---|---|
| 普通 `/proc` | 此前对照均成功 | 均成功 |
| `/proc/sys` 只读 bind | 均报 `Can't mount proc on /proc` | 均成功 |
| `/proc/keys` 被 `/dev/null` 覆盖 | 此前对照均报同一错误 | 均成功 |

本轮四次版本对照（两版本、两策略，均有 `/proc/sys` 子挂载）的完整输出位于
`out/first-use-proc-current-codex/`；此前六次对照见旧记录。以上结论是实际执行结果，
未从程序内的选项名称推断具体修复机制，也未声称任意新版本都兼容。

## 回归证据

新增[可复跑检查](../../../exp/261126-contained-agent-v2/proc_selftest.py)：

```sh
box_test_codex=/gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex
python3 exp/261126-contained-agent-v2/proc_selftest.py \
  --codex "$box_test_codex" --output out/first-use-proc-0174-final
```

39 项全部通过，覆盖三种布局、两种策略：

- 实际命令退出 0、stderr 为空；内层 PID namespace 与外层不同。
- 两种策略均拒绝打开 workspace 外的 HOME 文件写入，也拒绝写入 proc 的系统配置。
- `read-only` 拒绝 workspace 写入；`workspace-write` 允许创建、读取和删除测试文件。
- 两种策略均拒绝创建 IPv4 TCP socket，`/proc/keys` 的空设备覆盖在内层仍保留。
- HOME 测试文件内容不变，临时 HOME、rootfs 和专用 SSH agent 均清理完成。

完整命令和每条 stdout/stderr 保存在同名输出目录；没有真实认证或模型请求。
传入 0.163.0 再跑，普通布局的两种策略通过，在只读 `/proc/sys` 布局的第一条命令
重现原错误，检查按预期退出 1；13 条报告中保留失败项，清理通过。失败完整输出位于
`out/first-use-proc-0163-regression/`。

原有 `selftest.py --backend bwrap` 使用 0.174.0 跑完 63 项，报告位于
`out/first-use-0174-regression/`，两代 stderr 均为空。它覆盖多仓库、配置与合成认证
跨重建、真实 Codex skills/hook 发现和命令沙箱的搜索与写入拒绝；最终合成状态已删除。
本轮没有对 `out/box-first-use-device` 执行入口或读取认证文件。

## 主机下一轮

当前 agent 环境没有 `/sys/fs/cgroup`，不能在这里验证主机 rootless Podman。请在普通
主机终端、此 worktree 根目录运行；输出目录须为新目录：

```sh
box_test_codex=/gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/selftest.py \
    --backend podman --codex "$box_test_codex" \
    --output out/first-use-0174-podman-host
```

查看 `out/first-use-0174-podman-host/report.json` 的 `status` 与 `checks`；失败时保留
`failure.log`、`first.stderr` 或 `rebuilt.stderr`，entry 的清理报告在输出的
`fixture/runs/` 下。成功检查会删除其合成 fixture。

通过后，沿用已经登录的 HOME 进入 pylon；这里只换程序，不重新初始化：

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use-device enter --backend podman --network \
    --codex "$box_test_codex" --directory "$HOME/src/pylon" -- resume --last
```

在恢复会话里完成一个新的只读 turn：读取 `README.md` 和 `.codex/config.toml`，
报告实际收到的索引，并核对工具是否直接成功。记录 session 标识、entry 退出和清理，
如仍有沙箱错误就保留该错误，不把经额外审批完成的任务计为沙箱通过。
其他验收（sketchpad resume、真实自动压缩、token 刷新及网络检查主机报告）继续按
[初始化设计](home-init-design.md#真实首次使用的下一轮)和 TODO 分别补齐。

## 参考

- [OpenAI Docs：Agent approvals & security](https://learn.chatgpt.com/docs/agent-approvals-security)：
  Linux 命令沙箱使用 bwrap 与 seccomp，容器能否运行它取决于实际边界；版本兼容性
  以本轮原生程序实测为据。
- [Podman run：security options](https://docs.podman.io/en/latest/markdown/podman-run.1.html#security-opt-option)：
  默认 `/proc` 只读或屏蔽路径。本轮只在局部测试复现两种子挂载，没有改 Podman 参数。
