# 登录前网络检查的本地实测

日期：2026-12-04。关联[家目录初始化](home-init-design.md#登录前的网络检查)，
进度见 [TODO](TODO.md)。本记录只保留 agent 环境的本地检查，不是主机 pasta、真实登录
或人的首次信任的验收记录。

## 结论

已实测：临时入口新增 `check-network --url HTTPS_URL`，复用与交互入口相同的
Podman pasta、合成 HOME 和只读 CA 挂载。隔离 Python 的 worker 分别报告名称解析、
TCP 和 TLS 完成情况，检查证书链和主机名，不读取认证文件、不发送 HTTP 或模型请求。
主机入口对 worker 加 40 秒上限，结果与清理状态保存在本次 entry 的报告。

15 项本地 TLS/参数检查、2 项入口超时检查，以及原有 59 项离线 namespace 回归通过。
本环境没有 Podman 可执行程序和 `/sys/fs/cgroup`，未执行新的主机 pasta 检查。
原有 59 项 Podman 的证据仍以 [#68 的主机记录](home-layout-host-measure-20261204.md)为准。

## 输入与方法

- worker：[check_network.py](../../../exp/261126-contained-agent-v2/check_network.py)。
  `check-network` 用原生 Python 的 `-I -c` 执行固定源码，不把待测 URL 当代码。
  URL 仅选择主机和端口；用户信息、query、fragment、HTTP 和无效端口在启动前拒绝。
- [本地 TLS 检查](../../../exp/261126-contained-agent-v2/network_selftest.py)用已安装
  OpenSSL 3.5.7 生成临时自签名证书和 key，服务器只监听回环。证书和 key 在测试结束
  后随临时目录删除，不进入仓库。worker 作为独立 Python 进程执行。
- timeout 检查沿用 `enter` 的 bwrap 后端，在一次性 HOME 中执行休眠 Python，以
  0.1 秒上限触发超时；报告记为 `timed_out`，随后报告清理成功。交互入口未设置此上限。
- 离线回归继续使用真实 Codex 0.163.0 与合成认证，不导入宿主登录。

## 结果

| 检查 | 结果 |
|---|---|
| 获准临时 CA 与正确主机名 | `dns`、`tcp`、`tls` 全为 true，退出 0 |
| 错误主机名、未信任 CA | TLS 均失败，异常类为 `SSLCertVerificationError`，退出 1 |
| TLS 后的应用数据 | 成功握手的本地服务器未收到应用数据 |
| TCP 拒绝 | 不报告 TCP 或 TLS 成功，退出 1 |
| URL 校验 | HTTP、用户信息、query、fragment、超范围端口和端口 0 均在打开 STATE 前拒绝 |
| 超时 | 报告超时与清理成功；未写登录或 TUI 输出 |
| 原有离线回归 | 两仓库、Codex 发现、合成认证持久化与清理等 59 项全部通过 |

原始本地输出分别在 `out/first-use-network-tls-final/`、`out/first-use-timeout/` 和
`out/first-use-network-final/`，均不加入 git。TLS 测试最初的服务器没有处理客户端在
握手后直接关闭时的 `BrokenPipeError`，提前关闭了监听端口；完整失败输出另保留在
`out/first-use-network-tls-debug/`。修正测试服务器的关闭处理后，15 项通过。

## 复跑

在已有 OpenSSL 的环境中，显式指定其可执行文件；此工具只用于生成测试证书：

```sh
python3 exp/261126-contained-agent-v2/network_selftest.py \
  --openssl /gnu/store/6ayqy32psbfa0nh3l596myd7fccxrkkw-openssl-3.5.7/bin/openssl \
  --output out/network-tls-repeat

python3 exp/261126-contained-agent-v2/selftest.py \
  --backend bwrap \
  --codex /gnu/store/vhjy7nhr00h8pvkmixyfizdss0rf9w8h-codex-0.163.0/bin/codex \
  --output out/network-home-repeat
```

主机 pasta 的命令见[初始化设计](home-init-design.md#登录前的网络检查)。TLS 成功不能
说明服务已接受认证或模型请求；本轮已选 ChatGPT 设备码，真实登录、TUI 信任、新开和
resume 的证据分别补齐。
