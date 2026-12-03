# Codex 跨重建主机实测

## 结论与范围

**已实测：** 人在普通主机终端运行 #66 的 Codex 原型，rootless Podman 的 52 项断言和
最终清理全部通过。真实 Codex 客户端的配置、项目与精确 hook 的信任、SQLite 数据及
session 跨 rootfs 删除与重建保留；新 session、手动压缩后和恢复旧 session 的请求都收到
新生成的 wiki 索引。

这补齐了[先前 namespace 实测](codex-home-measure-20261203.md)所缺的主机 Podman
证据。模型端仍为本地固定回复；远端模型推理、摘要质量、登录凭据、TUI 人工信任操作、
自动压缩、数据库并发和 Paseo 接入不在本次验证内。正式初始化和部署尚未接入。

## 输入与执行

- 运行代码：`e2fefb102c54d11fb6ec752503693ee17954c4f0`，
  [#66](https://github.com/wenxin-wang/pylon/pull/66)。
- 软件：Codex CLI 0.163.0、Podman 6.1.4；`podman info` 确认 rootless，存储驱动为
  `vfs`。沿用独立的临时存储、HOME 和 rootfs，不使用人的现有 Podman 容器。
- pylon 项目配置与 workshop 索引脚本的 hash 均与先前实测相同；真实客户端连接盒内
  回环测试端点，不导入宿主 Codex 配置或 auth。

人运行的命令：

```sh
guix shell podman openssh python coreutils git -- \
  python3 exp/codex-home_20261203/run.py \
    --backend podman \
    --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
    --output out/codex-home-podman-host
```

agent 直接读取同工作区的报告与协议日志核对，没有让人逐个复制日志。

## 核对结果

| 对象 | 已核对的证据 |
|---|---|
| 整体结果 | `report.json` 的 `status`、`checks_status`、`cleanup.status` 都是 `passed`，52 项断言全部为真；没有非零退出的已完成命令 |
| 信任前后的请求 | 首阶段 5 次请求中，项目未信任、只信任项目的前两次没有索引标记；精确 hook 信任后出现标记；压缩后的下一 turn 出现新标记并移除旧标记 |
| 重建与恢复 | 重建阶段 3 次请求分别覆盖新 session 索引、恢复原 session 后的新索引、hook 改动后不再执行；用户配置字节及 hook hash 跨重建一致 |
| hook 执行 | 首阶段和重建阶段各有 2 条成功的 `hook/completed`，均来自项目配置，输出为含 20 篇页面的实际索引 |
| 数据库与另盒 | 6 个真实 Codex SQLite 数据库的完整性检查通过，原 thread 仍在；另盒的 1 次请求没有索引，也不能恢复 A 的原 session |
| 本地模型端点 | 共 9 次请求，全部到 `/v1/responses`，均没有 Authorization 头；固定回复没有索引标记 |
| 删除与清理 | 命令 `008` 在映射内删除第一代 rootfs；最终 `013` 删除实验容器、`014` 在映射内删除临时数据，均退出 0；Podman 退出后重建的调用人所有的锁目录由普通用户最终删除 |

`cleanup-residuals.jsonl` 记录的是最后一次普通用户删除之前的存储锁目录清单，不是清理
结束后的遗留目录。最终 `cleanup.status: passed`，没有 `failure.log` 或
`cleanup-failure.log`。

完整输出保留在 `out/codex-home-podman-host/`，未入 git：`report.json` 为总报告，
`commands.jsonl` 和编号输出为运行及清理记录，`box-*-codex/<阶段>/` 中的
`rpc.jsonl`、`requests.jsonl`、`checks.json`、`stderr.log` 为真实客户端与测试端点证据。

## 接入边界

本次证明已保存的配置和两层信任能在 rootless Podman 盒子重建后继续被真实 Codex
识别。信任只对新建的受控测试副本通过配置接口写入，不授权生产入口自动信任任意项目
或改动后的 hook。下一步仍需细化首次配置、获准全局指令与凭据投放，再接真实登录和
人的首次信任流程；项目完整边界与当前进度见 [TODO](TODO.md)。
