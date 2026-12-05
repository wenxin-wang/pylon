# GitHub 显式目标凭据实测

## 结论与范围

已验证：显式提供仓库与用途后，实验服务能按每盒授权提供合成 token；缓存命中前
检查授权，到期前自动重取，失败不换身份或回退旧 token。原生 gh 和 Git 能使用所得
凭据，不需要解析 gh 子命令。共 77 项断言通过，三次离线 namespace 运行退出 0，
临时运行目录、socket 与合成 HOME 的最终清理通过。

这是合成策略、本地 HTTP 签发端点与真实客户端的接线测试，不是正式 GitHub 接入。
人的仓库授权持续到撤销；模拟时钟推进两天后仍可领取新 token，验证的是这两种期限
分开处理，没有真实运行两天。设计与用法见
[显式目标取凭据原型](home-init-design.md#显式目标取凭据原型)，进度见 [TODO](TODO.md)。

## 方法与证据

实现与检查均在[项目工作目录](../../../exp/261126-contained-agent-v2/)：
`github_credentials.py`、`github_credential_client.py`、`credential_selftest.py` 和
`check_credentials.py`。实验注入当前生效的合成策略，宿主来源标识对应两个模拟安装。
签发请求经真实本地 HTTP，显式携带仓库与权限；没有 App 私钥、JWT 或真实 GitHub 请求。

运行命令：

```sh
python3 exp/261126-contained-agent-v2/credential_selftest.py \
  --backend bwrap --output out/github-credentials-20261205-verified
```

环境：Python 3.12.12、Git 2.55.0；gh 来自已安装的 `gh-git-credential-2.83.2`
store 产物。报告记录实际可执行文件路径；gh 的版本输出为空，不用它证明包版本。
原始报告保留在 git 外，`report.json` 的 SHA-256 为
`e15496973717ea1e872f27d68c01db651a04dae39405a5f6700d9c42c62cd716`。

| 检查 | 实测结果 |
|---|---|
| 目标与范围 | 大小写和 `.git` 归一化；不同仓库选择不同安装；签发只带目标仓库和明确权限 |
| 授权与错误输入 | 空开发授权、其他盒子仓库、未知主机、坏路径、来源歧义、自报盒子或来源均拒绝；权限申请保持 Issues 独立范围 |
| 缓存与续期 | 有效 token 复用；剩余不足五分钟重取；模拟两天后继续取用；八个并发请求只签发一次 |
| 撤销与失败 | 缓存命中也核授权；来源或权限变化不沿用旧缓存；签发期间撤销阻止交付；签发端点失败、坏期限和非法 token 内容均拒绝 |
| 原生 gh | `auth token --hostname github.com` 实际读到本次 `GH_TOKEN`；原参数原样传递，继承的其他 GitHub token 环境变量被移除 |
| 原生 Git | `credential fill` 通过 helper 按路径选择同一凭据；`reject` 清缓存；缺路径或其他主机返回 `quit=true`；未知 helper 操作静默忽略 |
| 写操作失败 | 测试子进程留下执行计数后退出 37，入口保持退出码，执行计数为一次；授权拒绝和服务不可达不启动子进程 |
| namespace 与重建 | A 的两代 rootfs 与 B 各只挂自己的 socket 目录；不能读取宿主凭据目录或取得对方范围；原生客户端均能使用本盒凭据，A 的 HOME 标记跨重建保留 |
| 清理与记录 | 三次盒内运行退出 0；运行环境、socket 和合成状态删除；测试 HOME 和保留报告未发现合成 token |

## 未覆盖与下一项

- 没有真实 App 安装、JWT 签名、GitHub API、HTTPS clone/fetch/push、PR 或 review。
  `gh auth token` 和 `git credential fill` 证明客户端能取得凭据，不证明远端权限充分。
- 策略由测试程序直接提供，没有来源批准检查；实验路由不是正式盒子策略格式。
  来源撤销停止新领取，已经交出的 token 不在本实验中主动吊销。
- 盒内可以直接使用拿到的 token；`GH_REPO` 只是默认目标，原生 gh 显式参数可以选择
  其他目标。单个安装令牌不能跨安装使用，公开贡献 PAT 和跨仓库 fork/PR 仍未接入。
- 没有透明更新已运行进程的 token，也没有真实等待一小时以上验续签；长时间的单次
  gh 调用失败仍需报告，不能盲目重放写操作。
- namespace 复用现有 HOME/SSH 挂载工具，但本轮没有 SSH 认证或两个真实 agent session
  并发。并发证据是八个同时请求本盒接口的客户端；本轮也未重跑旧 HOME/Codex 套件。
- 主机 rootless Podman 待复跑；当前会话没有 Podman。宿主可沿用已安装工具运行：

  ```sh
  guix shell podman openssh python coreutils git gh bubblewrap -- \
    python3 exp/261126-contained-agent-v2/credential_selftest.py \
      --backend podman --output out/github-credentials-host-20261205
  ```

  该命令只启动一次性合成测试容器，不部署正式服务；输出目录必须是新目录。

## 文档核对

- [GitHub 安装令牌](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-an-installation-access-token-for-a-github-app)：一小时到期，仓库和权限要显式缩小。
- [gh 环境变量](https://cli.github.com/manual/gh_help_environment)：`GH_TOKEN`、`GH_HOST` 与 `GH_REPO` 的用途。
- [Git helper 协议](https://git-scm.com/docs/gitcredentials)与[凭据属性](https://git-scm.com/docs/git-credential)：helper 操作、停止继续取凭据和到期时间。
