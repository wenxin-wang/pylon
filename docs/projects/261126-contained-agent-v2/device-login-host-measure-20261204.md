# 盒内设备码登录与登录状态保留

日期：2026-12-04。关联[家目录初始化](home-init-design.md#真实首次使用的下一轮)，
进度见 [TODO](TODO.md)。

## 结论

人报告已在主机终端完成 ChatGPT 设备码登录。agent 核对对应的 rootless Podman entry：
退出码 0、网络为 pasta、清理报告通过；从该次命令日志定位的临时运行目录已不存在。
交互输出沿用终端，没有被入口复制到日志，因此浏览器操作成功以人的报告为依据。

agent 随后用同一个持久 HOME、新建的离线 bwrap rootfs 执行真实 Codex 的
`login status`：退出 0，输出显示 ChatGPT 已登录，运行清理通过。它验证了登录状态能够
被另一代 rootfs 读取，不是远端 token 有效性、刷新或模型推理的证据。

## 输入与检查

- 临时入口：`exp/261126-contained-agent-v2/home_init.py`，Codex 0.163.0。
- STATE：`out/box-first-use-device`，沿用同盒 sketchpad 与 pylon 的独立 clone、获准
  workshop skill。初始化未导入宿主认证、provider 配置、项目或 hook 信任。
- 主机报告：`STATE/runs/entry-d8c05v9_/report.json`。`status = exited`、
  `exit_code = 0`、`network = pasta`、`cleanup.status = passed`。命令日志里的
  Podman storage root 定位到一个 `/tmp/pylon-box-*` 目录，定点检查确认其已删除。
- 新 rootfs 报告：`STATE/runs/entry-pcltnj4c/report.json`，后端为 bwrap，网络关闭，
  退出 0、清理通过。状态输出和独立检查报告保存在 `out/first-use-device-status/`。
- 只检查了盒内 `auth.json` 的存在和模式 `0600`，未读取或输出其内容。原始状态目录
  和输出留在本地，不加入 git。

主机登录命令：

```sh
guix shell podman openssh python coreutils git -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use-device enter \
    --backend podman --network \
    --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
    -- login --device-auth
```

登录状态检查使用同一入口，把后端换为 `bwrap`、移除 `--network`，末尾换为
`-- login status`。这次只读取登录状态，没有启用网络或调用模型。

## 下一项

认证服务的真实登录路径已走通。新增 `check-network` 的主机 pasta 报告和模型端网络
仍待单独验证；人的项目与 hook 首次信任、两个仓库的真实模型 turn、TUI session 恢复和
自动压缩仍待补齐。下一步由人在 TUI 审阅 sketchpad 和 pylon 的路径信任，另在 pylon
的 `/hooks` 审阅索引 hook；不通过配置接口代写。
