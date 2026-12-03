# Codex 配置、信任和 session 跨重建实测

## 结论与范围

**已实测：** Codex CLI 0.163.0 在 agent 容器内的 bubblewrap 独立 mount/PID namespace
中通过 52 项断言，最终清理通过。保留整个 HOME、删除旧 rootfs 后，新 Codex session
能沿用项目和 hook 的信任，旧 session 可恢复；启动、手动压缩后和恢复后的模型请求都
收到实际执行 hook 生成的 llm-wiki 索引。另一个 HOME 不继承信任，也不能恢复原 session。

这里运行的是真实 `codex app-server`，由本地 Responses 测试端点返回固定文本。
**没有测试远端模型推理、摘要质量、登录凭据、TUI 中的人工操作、自动压缩或 Paseo 接入。**
rootless Podman 后端在当前 agent 容器内的 `info` 阶段报
`Error determining cgroups mode`，没有创建盒子；新实验的主机 Podman 验证仍待运行。
[#63](https://github.com/wenxin-wang/pylon/pull/63) 的
[HOME 与 SSH 主机实测](home-ssh-box-host-measure-20261203.md)覆盖同一套 rootfs、挂载和
清理实现，不能替代本次 Codex 主机验收。

## 输入与方法

脚本：[run.py](../../../exp/codex-home_20261203/run.py)及盒内
[session.py](../../../exp/codex-home_20261203/session.py)。它复用 #63 的盒子与清理，
给原 worker 增加可选命令超时，以容纳真实 Codex 进程。

| 输入 | 实际处理 |
|---|---|
| 软件 | Codex CLI 0.163.0、bubblewrap 0.13.0，均使用 `/gnu/store` 中的原生程序；拒绝把宿主 Codex 包装脚本作为 `--codex` 输入 |
| HOME | 两盒各有独立的空 HOME，挂到当前普通用户原有 HOME 的绝对路径；只保留 A 的 HOME 来重建 A，根文件系统和 `/tmp` 重新创建 |
| 项目 | 临时 Git 仓库，复制 pylon 的 `.codex/config.toml` 和 19 篇 wiki 页面，再加一篇带随机标记的测试页；未改原工作树 |
| hook 脚本 | 复制已安装 workshop 的索引脚本到临时 HOME 中 hook 声明的位置，不挂宿主 HOME、策略检出或其他 skills |
| Codex 配置 | 临时 HOME 中只配置名为 `fixture` 的本地 provider 和测试模型 `pylon-fixture`；关闭 analytics、feedback；不复制 auth 或宿主 Codex 配置 |
| 信任 | 由真实 app-server 的 `config/value/write` 写入临时 HOME；`hooks/list` 返回 hook key、当前 hash 及信任状态。不使用 hook trust bypass |
| 模型端点 | 盒内 Python 标准库 HTTP 服务监听临时回环端口，保存请求并返回固定 SSE 回复；9 次请求都到 `/v1/responses`，没有 Authorization 头 |

本次 pylon 配置的 SHA-256 为
`eb6cab321c97dad12e0aaffcb49df6c50a2b5eac6ee77f5b978012bfb1da0a85`，
workshop 索引脚本为
`d70a85132fde0e4f4130da8f782435bbb2862fafc27cd270d8b59ccea128be42`。
报告会保留输入 hash，便于重跑时确认版本。

## 观测

| 场景 | 证据与结果 |
|---|---|
| 项目未信任 | `hooks/list` 返回空列表；真实 turn 发出的 developer 上下文没有测试页标记 |
| 只信任项目 | Codex 加载项目配置，hook 状态为 `untrusted`；新 session 的请求仍不含标记 |
| 信任精确 hook | app-server 保存 `hooks.state.<key>.trusted_hash`，`hooks/list` 变为 `trusted`；新 session 的 `hook/completed` 及请求的 developer 上下文都含索引和标记 |
| 手动压缩 | 改测试页标记后调用 `thread/compact/start`；Codex 完成真实客户端压缩流程，下一 turn 的 developer 上下文含新索引，原标记消失。固定模型回复不包含这些标记 |
| 删除 rootfs 后重建 | 新进程读取到逐字节相同的用户配置和相同 hook hash，未重复写信任；新 session ID 不同，首个请求仍收到索引；上一代 `/tmp` 标记消失 |
| 恢复旧 session | `thread/resume` 从持久 HOME 恢复原 ID；恢复后的请求收到另一份新标记索引 |
| 实际 SQLite 数据 | `goals_1.sqlite`、`logs_2.sqlite`、`memories_1.sqlite`、`queue_1.sqlite`、`state_5.sqlite`、`thread_history_1.sqlite` 的 `PRAGMA integrity_check` 都返回 `ok`；`threads` 表仍有原 ID |
| hook 改动 | 只在临时项目的命令末尾加无效果的 `:`, hash 随之改变，状态为 `modified`；再开 session 不执行该 hook，请求没有新标记 |
| 独立的另一个盒子 | 无项目和 hook 信任，首个请求不含索引；用 A 的 ID 请求恢复得到 `no rollout found for thread id ...` |

52 项断言包含上述场景中每个 turn 的完成状态、模型配置和上下文检查，不代表 52 个
独立功能。整个数据库目录保留，没有逐文件拼装合成 Codex 状态。

## 复跑与日志

agent 已运行的命令：

```sh
python3 exp/codex-home_20261203/run.py \
  --backend bwrap \
  --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
  --output out/codex-home-pylon-wiki
```

报告为 `out/codex-home-pylon-wiki/report.json`，结果是 `status: passed`、52 项断言及
`cleanup.status: passed`。`box-*-codex/<阶段>/rpc.jsonl` 保存双方协议消息，
`requests.jsonl` 保存本地模型端点收到的请求，`checks.json` 和 `stderr.log` 保留检查和
完整诊断。原有 HOME/SSH 的 3 项回归及 21 项 namespace 检查也通过，日志在
`out/codex-home-parent-regression/`。所有运行输出均未入 git。

**下一步由人在普通主机终端运行这一条；不需要再运行 bwrap：**

```sh
guix shell podman openssh python coreutils git -- \
  python3 exp/codex-home_20261203/run.py \
    --backend podman \
    --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
    --output out/codex-home-podman-host
```

输出目录须不存在。`--codex` 固定本次原生程序，避免选中人的包装脚本；重跑其他版本
应明确换成该版本的原生 store 路径。`--index-script` 可指定获准 workshop 索引脚本。
OpenSSH 是复用原型初始化所需，本实验不生成密钥、不启动 ssh-agent 或 sshd。
失败后由 agent 直接读取同工作区日志；若清理失败，报告给出遗留目录，可用重复的
`--cleanup-previous /tmp/pylon-box-实际目录名` 显式恢复。

## 接入时的含义

保留整个 HOME 足以保住本次 Codex 版本写出的配置、信任和 session 数据；生产初始化
仍需明确配置来源、凭据投放及人首次信任项目与 hook 的流程。实验中的自动信任只针对
新建的受控测试副本，不意味着正式入口可以自动批准任意项目或改动后的 hook。

本次同一盒子的 session 顺序运行，未验证数据库并发或同盒缓存复用，也未改变 skills
领域的安装方式。正式验收仍需新实验的主机 Podman 结果和真实使用接入。

## 参考

- [OpenAI Docs：Hooks](https://learn.chatgpt.com/docs/hooks)：项目和 hook 的两层信任、
  `SessionStart` 上下文，以及压缩后的触发行为。
- [OpenAI Docs：App Server](https://learn.chatgpt.com/docs/app-server)：配置写入、启动、
  恢复和压缩协议。参数另以本机 0.163.0 的 `generate-json-schema --experimental` 核对。
