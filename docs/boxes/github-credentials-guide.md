# GitHub 凭据入口

领域： [boxes](../boxes.md)。

`pylon-github-credentials` 提供宿主上的前台凭据服务，以及盒内的原生 gh 调用入口和
Git HTTPS helper。它解决盒子使用独立 Bot 身份、按当前授权领取凭据的问题。
宿主用 OpenSSL 签名，向 GitHub 领取 installation access token（下文简称 App token）；
盒子通过自己的 Unix socket 取用，私钥留在宿主。

服务每次取用都读取宿主已接受的来源提交，检查该盒子的 `github.repositories`。
缓存命中也检查授权，接近到期时重新签发；签发期间撤销授权则不交付 token。
格式与更新入口见 [skills](../skills.md#用法)，字段见
[盒子策略首版格式](../projects/261126-contained-agent-v2/box-policy-design.md)。

当前入口可前台运行，每个进程使用一个 App、服务一个盒子；同一 App 可按目标仓库找到
个人账号或组织下的安装。盒子管理、自动启动、SOPS 投放与正式全局 agent 策略分发仍待
接入，首例使用既有临时 HOME 入口。真实 GitHub 与主机验收进度见
[项目 TODO](../projects/261126-contained-agent-v2/TODO.md)。

## 宿主输入

- Linux、Python 3.11 及以上、Git、OpenSSL；客户端另需原生 gh。
- 一个已创建并安装到目标仓库的 GitHub App。开发用途沿用 Contents 和 Pull requests
  写权限；签发请求明确限制到一个获准仓库及这两项权限，返回范围不符就拒绝。
  GitHub 将 App 的操作记在 App 身上；安装与 token 范围见
  [安装认证](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/authenticating-as-a-github-app-installation)
  与[签发接口](https://docs.github.com/en/rest/apps/apps#create-an-installation-access-token-for-an-app)。
- App ID 与宿主上的已解锁 PEM 私钥。私钥须是服务用户所有的普通文件，不向组或其他
  用户开放（例如 `0400` 或 `0600`），最终路径不能是符号链接。OpenSSL 通过文件描述符读取；命令参数、环境和
  日志不携带私钥内容。正式投放沿用宿主 SOPS；本命令只读取人安排的文件，不创建或搬运私钥。
- 宿主已接受的来源副本，默认位于 `~/.local/share/agent-policies/`。每次请求检查分支为
  `main`、origin 符合配置且无本地修改，再从固定提交读取本盒文件；来源缺失、损坏、
  格式错误或多个来源声明同盒时拒绝。另一盒子文件的字段错误不作为本盒字段错误处理。
  服务不 fetch、不推进来源版本，也不自行建立新的信任起点。

宿主自己的来源批准与初始版本仍按 [skills 的恢复规则](../skills.md#来源批准与恢复)处理。
新授权应由人在盒外批准策略 PR，再经 `pylon-skills update` 生效；手动编辑受管副本会
使本入口拒绝签发。Git 的 commit author/committer 不用于证明来源获准。

## 前台运行与停止

以下路径、App ID 和盒子名是待替换的输入，接入实际宿主前先确认目标、授权范围与私钥路径。
`bot-review` 对应来源中的 `boxes/bot-review.toml`。socket 目录只放本盒的凭据 socket，
不得与私钥、其他盒子的 socket 或受管来源共用。

```sh
credential_socket_dir="$HOME/.local/state/pylon/box-credentials/bot-review"
install -d -m 0700 "$credential_socket_dir"
guix shell python openssl git -- \
  bin/pylon-github-credentials --socket "$credential_socket_dir/credentials.sock" serve \
    --box bot-review --app-id APP_ID --private-key /absolute/path/to/app.pem
```

程序先检查私钥和来源，再创建 `0600` socket；已有同名路径会拒绝，不能覆盖仍在运行的服务。
启动不预先签发 App token。按 Ctrl-C 或发 SIGTERM 会停止监听、等待已有请求结束并删除
自己创建的 socket；目录保留。SIGKILL 或掉电可能留下 socket 文件，确认旧进程已经退出后
再由人删除该文件并重启，不自动删除未知路径。

停止服务或缩小授权都会阻止后续取用；已经交给盒子的 App token 按原期限失效，最多约一小时。
不主动吊销已发 token，不因服务停止就宣称旧 token 已撤销。

## 盒内调用

盒内客户端默认连接 `/run/box-credentials/credentials.sock`。宿主必须只把本盒的 socket
目录只读挂入这个位置，不能把宿主私钥或其他盒子的凭据目录挂入。

先读选定 PR，再在实际审阅后发送一次 review；仓库、PR 编号和正文文件由本次任务明确选择：

```sh
pylon-github-credentials run --repository OWNER/REPO -- \
  gh pr view PR_NUMBER --repo OWNER/REPO
pylon-github-credentials run --repository OWNER/REPO -- \
  gh pr review PR_NUMBER --repo OWNER/REPO --comment --body-file /tmp/review.md
```

入口只在子进程环境设置本次 App token，清除继承的其他 GitHub token 变量；不解析 gh
子命令，原参数原样交给原生 gh，不保存登录或 token。`GH_REPO` 只是默认目标，实际权限
由 GitHub 上的 token 范围限制。review 命令选项见 [gh 官方用法](https://cli.github.com/manual/gh_pr_review)。

Git HTTPS 可逐次显式启用 helper，不写入持久配置：

```sh
git -c credential.helper= \
  -c 'credential.helper=!pylon-github-credentials git' \
  -c credential.useHttpPath=true fetch origin
```

Git 须提供完整仓库路径。取凭据失败时 helper 返回 `quit=true`，停止后续 helper 和交互回退。
未授权、服务不可达、GitHub 故障或签发返回范围不符都会报错停止，不改用其他身份；失败的
写操作不自动重放。下一次调用可重新取用，已经运行的单次 gh 进程不会透明更换 token。

可选 `serve --permission-issue OWNER/REPO` 把权限申请配置为独立用途，客户端用
`run --purpose permission-issue` 领取仅含 Issues 写权限的 token。它不依赖开发仓库清单，
但 App 须另有该仓库的安装与 Issues 写权限；没有配置该用途就拒绝，不自动扩权。
PAT 与多个 App 的路由尚未接入。

## 接现有临时 HOME

`home_init.py enter` 可显式挂入本盒 socket 和只读客户端代码，并把原生 gh 加入 PATH；
不修改已有 HOME 的 Git 配置或 Codex 权限。省略参数则沿用原来的无 GitHub 凭据入口。

```sh
python3 exp/261126-contained-agent-v2/home_init.py --state /path/to/existing-state enter \
  --backend podman --network --codex /gnu/store/...-codex-VERSION/bin/codex \
  --github-credentials "$credential_socket_dir" \
  --gh /gnu/store/...-gh-VERSION/bin/gh -- resume --last
```

`--gh` 要求原生 ELF；宿主的身份包装脚本不能带入盒子。Podman 与网络仍按
[首次使用入口](../projects/261126-contained-agent-v2/home-init-design.md#临时入口)的范围使用，
这条临时路径尚无 v2 的完整目的地址限制，也不启动正式盒子管理服务。

本地实测 Codex 0.174.0 的网络关闭命令沙箱会拒绝创建 Unix socket。真实 GitHub 操作还需
联网，应沿用 session 的网络审批流程，获准后再执行命令；本入口不自动修改持久权限。
离线回归在外层仍不联网的条件下，临时开启内层测试命令的网络权限，已验证取用可行。
权限与命令沙箱的一般规则见 [OpenAI Docs](https://learn.chatgpt.com/docs/permissions)。

## 验证与故障

本地测试只生成临时 RSA 密钥和测试 token，HTTP 请求只发到本地测试服务，不使用真实 App：

```sh
guix shell python openssl git gh bubblewrap -- env \
  PYLON_TEST_NAMESPACE=1 PYTHONPATH=src/python \
  python3 -m unittest discover -s test/python/pylon
```

若 PATH 中仍有包装程序，可用 `PYLON_TEST_OPENSSL`、`PYLON_TEST_GH` 指定测试工具路径。
签名按 [GitHub 的 App 身份声明要求](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-a-json-web-token-jwt-for-a-github-app)
使用 RSA-SHA256，签名命令见 [OpenSSL dgst](https://docs.openssl.org/3.0/man1/openssl-dgst/)。
测试时钟推进证明到期重取逻辑，不代表已经取得真实运行超过一小时的证据。

常见错误：`invalid_policy` 先检查来源版本、分支、origin 和文件格式；`unsafe_private_key`
检查文件归属与权限；`app_signing_failed` 检查 PEM 和 OpenSSL；`github_api_401`、`403`、
`404`、`422` 检查 App ID、系统时钟、安装、仓库和权限。错误不回显 GitHub 响应正文或凭据。
配置或授权故障应报告给人，不通过扩大 App 安装、改用个人 token 或跳过来源检查恢复。
