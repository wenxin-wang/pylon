# 固定清单指令快照实测（2026-12-04）

结论：在离线 bwrap 中，固定清单的完整快照发布与盒内可写 skills 原型 **58 项检查通过**，
原有初始化 **63 项回归通过**。运行中的盒内进程能看到稳定挂载内 `current` 的切换；
同一个 Codex app-server 显式刷新后能发现更新与本地新增 skill。该 skill 引用的本地 ELF
通过 PATH 执行成功，重建 rootfs 后仍可用。本轮没有进行模型调用或主机部署。

设计和手工入口见[固定清单快照原型](home-init-design.md#固定清单快照原型)，进度与
下一项只记在 [TODO](TODO.md)。代码仍在
[`exp/261126-contained-agent-v2/`](../../../exp/261126-contained-agent-v2/)，不是正式盒子管理服务。

## 输入与复跑

- 基线：#74 的 `661e41e325877ec7e12affd8805f65689fd71439`，叠加本轮原型。
- Codex：现有 Guix 原生 0.174.0；Python 3.12.12，复用已有 bwrap 的离线 rootfs 与清理。
- 新原型的来源、仓库、偏好与 HOME 均临时生成；旧初始化回归仍选用公开的 workshop
  skill 和 pylon。两组都没有复制宿主认证或读取私有来源。
- 本地依赖：复制现有 Guix `printf` 的 ELF 到盒内 `~/.local/bin/fixture-printf`，仍引用
  已挂载 store 内的 loader 和库；它不代表其他发行版提供的 binary 可直接运行。

在仓库根目录执行；每轮输出目录须不存在：

```sh
box_test_codex=/gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex

python3 exp/261126-contained-agent-v2/snapshot_selftest.py \
  --backend bwrap --codex "$box_test_codex" \
  --output out/instruction-snapshots-final

python3 exp/261126-contained-agent-v2/selftest.py \
  --backend bwrap --codex "$box_test_codex" \
  --output out/instruction-snapshots-legacy
```

当次新原型报告为 `out/instruction-snapshots-final/report.json`，58 项全部通过；
旧入口报告为 `out/instruction-snapshots-legacy/report.json`，63 项全部通过。
新原型另保留 CLI 与 worker stdout/stderr、三轮 `codex-*/rpc.jsonl` 及 stderr、
`runtime-reports.json`；成功后删除三份合成 HOME 与临时运行环境。失败时保留报告、
完整 traceback 和测试状态。最初检查脚本缺少 fixture provider 的 name，Codex 启动失败；
补上合成 provider 配置后通过，首轮输出保存在 `out/instruction-snapshots-first/`。

## 已取得的证据

| 场景 | 实际观察 |
|---|---|
| 稳定挂载发布 | 在同一盒内 worker 和 Codex 进程运行期间，经 CLI 发布第二版；偏好、skill 描述和 manifest 都读取到新版本，旧版本仍可读 |
| 本盒安装 | worker 在可写目录创建 skill，并给另一工具建链接；同一个 Codex 显式 `forceReload` 后列出它；其依赖 ELF 用原有进程的 PATH 执行成功 |
| 更新与重建 | 新快照不覆盖本地 skill 和 session 配置；新 rootfs 中再次发现 skill、执行 ELF；另一合成 HOME 中没有这些本地数据 |
| 文件检查 | manifest 的文件摘要与实际导出吻合；内部链接可读，`.git` 未导出；外链、断链及指向排除文件的链接均拒绝发布，未留 staging |
| 失败与冲突 | 替换 `current` 前注入异常，旧版本继续被选中，临时链接移除；发布锁占用、本地替换管理链接、改变导出清单和旧格式更新均报错 |
| 重试与回收 | 恢复冲突入口后成功重试，保留本地 skill 与配置；运行中的入口拒绝清理，退出后只留当前版本，并删除模拟中断留下的 staging 和临时选择链接 |
| 只读与清理 | 盒内写偏好或获准 skill 均收到 `EROFS`；三个运行环境的 cleanup 都为 passed，成功后合成 HOME 删除 |

注入异常验证的是 `current` 替换之前的失败；遗留目录由测试构造，未模拟真实断电。
发布锁是报忙退出，不能将其写成两个发布者都自动等待并完成。复制来源仍可变，manifest
只记录实际复制内容及调用者填写的 revision，不证明来源批准或复制过程取得一致提交。

## 限制与主机复跑

导出清单固定：本轮验证内容更新，未实现新增或撤销 skill。保留旧快照会继续暴露旧内容，
不能用于声称授权已撤销；正式撤权仍须处理各版本残留与已打开文件。旧 HOME 没有迁移。
清理只检查实验入口锁，调用者要确保没有脱离入口的后台读取者。

这轮没有覆盖 TUI/Paseo 自动刷新、模型读取 skill 后实际调用依赖、Claude Code 加载、
任意外部 binary 的兼容性、真实 Guix 安装、来源批准、同盒多 session 或权限隔离。
另一 HOME 不含本地数据只是持久化布局的局部证据。

主机 rootless Podman 尚未复跑。可在普通主机终端使用新的输出目录执行以下命令；
脚本仅使用合成输入、独立临时 storage/runroot，并清理自己的运行环境：

```sh
guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/snapshot_selftest.py \
    --backend podman --codex "$box_test_codex" \
    --output out/instruction-snapshots-host
```

原型、正式来源批准和管理服务的接入分开推进，本记录不授权主机配置变更或部署。
