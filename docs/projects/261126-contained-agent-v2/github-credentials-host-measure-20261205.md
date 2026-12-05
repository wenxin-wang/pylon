# GitHub 显式目标凭据主机实测（2026-12-05）

结论：人在普通主机终端运行凭据原型，rootless Podman 的 **77 项检查全部通过**。
合成策略下的授权、自动领取与续期、撤销、并发和失败行为通过；原生 gh 与 Git 能经
本盒 socket 取得凭据，HOME 跨 rootfs 重建保留，三次容器运行退出 0，最终清理通过。

本记录补充[离线实测](github-credentials-measure-20261205.md)的主机证据，不改写旧记录。
用法与限制见[显式目标取凭据原型](home-init-design.md#显式目标取凭据原型)，
进度与下一项只记在 [TODO](TODO.md)。

## 输入与执行

人报告 `{"status": "passed", "checks": 77}` 后，agent 只读核对同一工作树的输出，
没有重新运行主机测试。核对前工作树干净，HEAD 为
`38084fb97ae1609eb754348fff4cf019169c74f4`，即
[#79](https://github.com/wenxin-wang/pylon/pull/79) 合入版本。
从含该版本的仓库根目录执行：

```sh
guix shell podman openssh python coreutils git gh bubblewrap -- \
  python3 exp/261126-contained-agent-v2/credential_selftest.py \
    --backend podman --output out/github-credentials-host-20261205
```

输出目录必须是新目录。环境为 Podman 6.1.4、gh 2.102.0、Git 2.55.0、Python 3.12.12；
Podman 版本来自留存的 `info` 输出，其余版本由报告中的可执行文件另行核对。

策略、token、两个 App 安装和 HOME 均为合成输入，签发端点是宿主本地 HTTP 服务。
容器网络为 `none`，只挂本盒 socket 父目录，客户端经 Unix socket 请求宿主服务。
测试没有读取真实 App 私钥或调用 GitHub。

## 核对结果

输出位于 `out/github-credentials-host-20261205/`：

| 文件或检查 | 核对结果 |
|---|---|
| `report.json` | `status=passed`、`backend=podman`，77 项 `passed` 均为 true |
| `runtime/001.stdout` | Podman `host.security.rootless=true` |
| `runtime/002.stdout` | A 的第一代 rootfs，6 项盒内检查通过 |
| `runtime/003.stdout` | A 的第二代 rootfs，7 项通过，包含同盒 HOME 标记保留 |
| `runtime/004.stdout` | B 的第一代 rootfs，6 项通过 |
| 盒内结果与总报告 | 19 项检查逐项一致；A 两代 token 摘要一致，B 的摘要不同 |
| `runtime/commands.jsonl` | 6 条命令均退出 0，包含 Podman 检查、三次容器运行和两条清理命令；对应 stderr 均为 0 字节 |
| `runtime/report.json` | 三次运行均退出 0，与总报告一致；`cleanup.status=passed` |
| 最终状态 | 临时运行目录、合成凭据目录及 socket 删除断言通过；留存路径定点核对不存在，无 `failure.log` |

总报告的 SHA-256 为
`77ea3c2763f9557a530fd92b2351e0e893428a1b1db3cc6f5aab5ab3311c9645`。
Podman 退出时重建的锁目录按既有清理流程删除；`cleanup-residuals.jsonl` 保存删除前的
9 项清单，清单对应目录最终不存在。报告保留了 17 次合成签发请求的目标与权限；
合成 token 未写入测试 HOME 或留存报告的断言通过。

检查覆盖未知目标与歧义来源拒绝、每盒授权和独立的权限申请用途、缓存命中前检查授权、
到期前重取、模拟两天后仍可领取、八个并发请求只签发一次、签发期间撤销、签发失败无
回退，以及子进程失败保持退出码且不重放。三次容器运行中，原生 gh 的 `auth token`
读到本次 `GH_TOKEN`，Git 的 `credential fill` 取得同一目标凭据；其他盒子的仓库
在 gh 启动前拒绝，宿主凭据目录不可见。

## 验收边界

本轮补齐合成凭据原型的主机 Podman 验证。模拟推进时钟证明的是自动续期逻辑，没有
真实等待一小时或两天；`auth token` 和 `credential fill` 证明客户端接线，不证明远端
权限充分。没有真实 App 安装、JWT 签名、GitHub API、HTTPS clone/fetch/push、PR 或
review，也没有公开贡献 PAT 或跨仓库 fork/PR。

来源批准检查、正式策略加载、真实到期续签与撤销后的拒绝领取均未验证；已交付 token
不主动吊销的既有取舍不变。长时间单次 gh 调用尚不支持透明续签。并发证据来自八个
客户端请求，不是两个真实 agent session；本轮未重跑 SSH、Codex 或旧 HOME 套件。
没有新增正式领域、部署服务或扩大真实凭据授权。
