# agent 策略快照实测（2026-12-04）

结论：离线 bwrap 下，使用 agent policy 路径的新快照布局 **58 项检查通过**，普通初始化
**64 项通过**；旧格式 3、2 的相同两组检查分别 **58、64 项通过**，共 244 项。
新建状态的目录、挂载、锁和暂存前缀均使用 agent policy；旧状态沿用原路径，运行中发布、
重建保留、登录和用户配置、失败恢复及停入口清理均通过。本轮没有进行模型调用或主机部署。

入口与限制见[固定清单快照原型](home-init-design.md#固定清单快照原型)，进度与下一项
只记在 [TODO](TODO.md)。代码位于
[`exp/261126-contained-agent-v2/`](../../../exp/261126-contained-agent-v2/)，不是正式盒子管理服务。

## 输入与复跑

- 基线：已合入 #74 的 `a47d21cbe8761283f3a658a890a088198ac720ba`；本轮从 #75 的
  `47ed0256e8eac415b0885d1978c2c1e99290f96a` 加入路径改名与格式兼容处理后复跑。
- Codex：现有 Guix 原生 0.174.0；Python 3.12.12，复用已有 bwrap 的离线 rootfs 与清理。
- 快照的来源、仓库、偏好与 HOME 均临时生成；普通初始化检查选用公开的 workshop
  skill 和 pylon。没有复制宿主认证或读取私有来源。
- 新建普通布局为格式 4，快照布局为格式 5。`--legacy-layout` 在合成状态中独立重建旧格式
  2、3 的目录、锁和 HOME 链接，未调用生产路径解析器来生成旧路径，也未改动真实 HOME。
- 本地依赖：复制现有 Guix `printf` 的 ELF 到盒内 `~/.local/bin/fixture-printf`，仍引用
  已挂载 store 内的 loader 和库；它不代表其他发行版提供的 binary 可直接运行。

在仓库根目录执行；每轮输出目录须不存在：

```sh
box_test_codex=/gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex

python3 exp/261126-contained-agent-v2/snapshot_selftest.py \
  --backend bwrap --codex "$box_test_codex" \
  --output out/agent-policy-paths-snapshots

python3 exp/261126-contained-agent-v2/selftest.py \
  --backend bwrap --codex "$box_test_codex" \
  --output out/agent-policy-paths-home

python3 exp/261126-contained-agent-v2/snapshot_selftest.py \
  --legacy-layout --backend bwrap --codex "$box_test_codex" \
  --output out/agent-policy-paths-legacy-snapshots

python3 exp/261126-contained-agent-v2/selftest.py \
  --legacy-layout --backend bwrap --codex "$box_test_codex" \
  --output out/agent-policy-paths-legacy-home
```

每组的 `report.json` 保存检查清单，四组全部通过。快照组另保留 CLI 与 worker stdout/stderr、
三轮 `codex-*/rpc.jsonl` 及 stderr、`runtime-reports.json`；普通组保留两代 worker 输出和
运行报告。成功后删除合成 HOME 与临时运行环境；失败时保留报告、完整 traceback 和测试状态。
四组均从合成输入开始，不将新建路径检查代替旧布局兼容性检查。

## 已取得的证据

| 场景 | 实际观察 |
|---|---|
| 新建路径 | 普通和快照初始化分别生成格式 4、5；HOME 偏好入口指向 `/run/box-agent-policy`，导出目录为 `STATE/agent-policy`；发布与清理使用新锁及暂存前缀 |
| 旧布局兼容 | 旧格式 2 中的文件认证与用户配置跨 rootfs 重建保留；旧格式 3 可发布、重试和清理；HOME 管理链接仍指向旧挂载，不发生隐式迁移 |
| 稳定挂载发布 | 在同一盒内 worker 和 Codex 进程运行期间，经 CLI 发布第二版；偏好、skill 描述和 manifest 都读取到新版本，旧版本仍可读 |
| 本盒安装 | worker 在可写目录创建 skill，并给另一工具建链接；同一个 Codex 显式 `forceReload` 后列出它；其依赖 ELF 用原有进程的 PATH 执行成功 |
| 更新与重建 | 新快照不覆盖本地 skill 和 session 配置；新 rootfs 中再次发现 skill、执行 ELF；另一合成 HOME 中没有这些本地数据 |
| 文件检查 | manifest 的文件摘要与实际导出吻合；内部链接可读，`.git` 未导出；外链、断链及指向排除文件的链接均拒绝发布，未留 staging |
| 失败与冲突 | 替换 `current` 前注入异常，旧版本继续被选中，临时链接移除；发布锁占用、本地替换管理链接、改变导出清单和普通布局更新均报错 |
| 重试与回收 | 恢复冲突入口后成功重试，保留本地 skill 与配置；运行中的入口拒绝清理，退出后只留当前版本，并删除模拟中断留下的 staging 和临时选择链接 |
| 只读与清理 | 盒内写偏好或获准 skill 均收到 `EROFS`；各运行环境的 cleanup 都为 passed，成功后合成 HOME 删除 |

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
    --output out/agent-policy-snapshots-host
```

原型、正式来源批准和管理服务的接入分开推进，本记录不授权主机配置变更或部署。
