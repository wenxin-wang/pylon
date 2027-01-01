# GitHub 凭据入口

领域： [boxes](../boxes.md)。

`pylon github-credentials` 提供宿主上的前台凭据服务，以及盒内的显式领取入口。
agent 领取短期登录后直接执行原生 gh 和 Git，不需要逐命令经过 pylon。
宿主用 OpenSSL 签名，向 GitHub 领取 installation access token（下文简称 App token）；
盒子通过自己的 Unix socket 取用，私钥留在宿主。

服务每次领取都重读宿主配置、已接受的策略仓库和本地盒子策略，把可选的 `boxes/_default.toml` 与本盒文件的
`github.repositories` 和 `github.permissions` 合并后检查授权，再签发新 App token。签发期间
即使只撤销一项权限，服务也不会交付这次签发的凭据。
清空或删除逐盒文件不会撤销默认策略里的仓库或额外权限，须修改或删除默认策略。宿主不另存
token 缓存。
格式与更新入口见 [skills](../skills.md#用法)，字段见
[盒子策略首版格式](../projects/261126-contained-agent-v2/box-policy-design.md)。

当前入口可前台运行，也可在 `~/.config/pylon/host.toml` 配置 `[github_app]` 后由
`pylon box start/stop` 按盒自动启停。每个进程使用一个 App、服务一个盒子；同一 App
可按目标仓库找到个人账号或组织下的安装。宿主私钥的 SOPS 投放仍待接入，当前读取人安排
的本地 PEM 文件。真实 GitHub 与主机验收进度见
[项目 TODO](../projects/261126-contained-agent-v2/TODO.md)。

## 宿主输入

- Linux、Python 3.11 及以上、Git、OpenSSL；客户端另需原生 gh。
- 一个已创建并安装到目标仓库的 GitHub App。开发用途默认有 Contents 和 Pull requests
  写权限。每次只为一个获准仓库请求该用途的权限。除了 GitHub 可附带的 `metadata: read`，
  返回的权限须与请求完全一致，否则拒绝交付。
  GitHub 将 App 的操作记在 App 身上；安装与 token 范围见
  [安装认证](https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/authenticating-as-a-github-app-installation)
  与[签发接口](https://docs.github.com/en/rest/apps/apps#create-an-installation-access-token-for-an-app)。
- App ID 与宿主上的已解锁 PEM 私钥。私钥须是服务用户所有的普通文件，不向组或其他
  用户开放（例如 `0400` 或 `0600`），最终路径不能是符号链接。OpenSSL 通过文件描述符读取；命令参数、环境和
  日志不携带私钥内容。正式投放沿用宿主 SOPS；本命令只读取人安排的文件，不创建或搬运私钥。
- `serve --host-config` 默认读取 `$XDG_CONFIG_HOME/pylon/host.toml`（通常是
  `~/.config/pylon/host.toml`）。服务按[来源配置](../skills.md#配置来源)选择 `role = "policy"`
  的仓库，并读取配置文件旁的 `boxes/`。只有 `skills` 来源或显式配置零个 Git 来源时，
  只从本地盒子策略读取仓库授权。签发凭据仍需要 App。
- 已配置的策略仓库副本默认位于 `~/.local/share/agent-policies/`。每次请求检查分支为
  `main`、origin 符合配置且无本地修改，再从固定提交读取本盒文件及可选的 `_default.toml`
  并合并。已配置的策略仓库缺失、损坏，或与本地文件重复声明本盒或默认策略时，服务拒绝签发。默认策略本身有错会
  影响所有盒子。逐盒文件有错或与默认策略冲突时，凭据服务只拒绝该盒的请求。
  服务不 fetch、不推进来源版本，也不自行建立新的信任起点。

宿主自己的来源批准与初始版本仍按 [skills 的恢复规则](../skills.md#来源批准与恢复)处理。
仓库中的新授权应由人在盒外批准策略 PR，再经 `pylon skills update` 生效；手动编辑受管副本会
使本入口拒绝签发。Git 的 commit author/committer 不用于证明来源获准。
本地授权由人在宿主直接维护，下次领取时生效。删除本地授权不会使已交付的凭据立即失效。

## 按仓库读取检查结果和提交状态

首次使用 `network`、`ssh.host` 或 `github.permissions` 前，先升级所有共用策略的宿主，
重启正在运行的 `pylon-auto-update`、`pylon-agent-connect`（`pylon agent-connect serve`）
和受影响盒子的 GitHub 凭据服务。微信接入服务每次检查授权时也会读取盒子策略，旧版会拒绝未知字段。
在 `boxes/_default.toml` 中加入新字段会影响所有继承默认策略的盒子。

以下示例给一个开发仓库追加两项只读权限。只需其中一项时，删掉另一项即可。
如果仓库已列在 `boxes/_default.toml` 中，逐盒文件保留 `version` 和 `[github.permissions]`，
不要重复列出仓库。默认策略中已有的权限也不能重复声明。

```toml
version = 1

[github]
repositories = ["example-owner/example-repo"]

[github.permissions]
"example-owner/example-repo" = { checks = "read", statuses = "read" }
```

目标仓库对应的 GitHub App 安装也须获准使用相应权限。`checks` 对应 `Checks: Read-only`，
`statuses` 对应 `Commit statuses: Read-only`。请求超出安装授权时，GitHub 的
[签发接口](https://docs.github.com/en/rest/apps/apps#create-an-installation-access-token-for-an-app)
会拒绝请求（例如返回 HTTP 422，`github_api_422`）。策略同步后重新领取，已有登录的权限不会自动改变。

## 前台运行与停止

以下路径、App ID 和盒子名是待替换的输入，接入实际宿主前先确认目标、授权范围与私钥路径。
以下以 `system-dev` 为例，对应来源中的 `boxes/system-dev.toml`。socket 目录只放本盒的凭据 socket，
不得与私钥、其他盒子的 socket 或受管来源共用。

```sh
credential_socket_dir="$HOME/.local/state/pylon/box-credentials/system-dev"
install -d -m 0700 "$credential_socket_dir"
guix shell python openssl git -- \
  bin/pylon github-credentials --socket "$credential_socket_dir/credentials.sock" serve \
    --box system-dev --app-id APP_ID --private-key /absolute/path/to/app.pem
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

盒子入口指定专用 `GH_CONFIG_DIR`。临时 HOME 入口使用 `/tmp/pylon-gh`，位于本次盒子
运行的临时文件系统；容器重建后重新领取。领取一次后，后续独立执行的原生 gh 可复用：

```sh
pylon github-credentials acquire --repository OWNER/REPO
gh pr view PR_NUMBER --repo OWNER/REPO
gh pr review PR_NUMBER --repo OWNER/REPO --comment --body-file /tmp/review.md
```

盒内的共用快照只分发偏好、全局 skills 和配套文件，不含盒子策略。上述命令只为指定
仓库和用途领取凭据，不能列出本盒的全部授权。

agent 平常直接使用 gh。没有登录或 token 失效时主动领取；已授权仓库不需要人再次批准。
只有缺少仓库或操作授权时才申请新增权限，人的策略批准与宿主来源更新完成后再领取。
GitHub 403、404 也可能来自仓库规则、App 权限或其他原因，不能据此自动扩大授权。

`acquire` 在显式 `GH_CONFIG_DIR` 内原子替换受管的 `hosts.yml`，只暂存 token 和受管标记，
并在 `config.yml` 不存在时写入 `version: "1"`（防止 `gh` 首次运行时触发多账号迁移、访问
`api.github.com` 并将 `hosts.yml` 改写为非 JSON YAML；若已有被 `gh` 迁移过的单宿主受管
`hosts.yml` 也可安全替换）；领取结果显示目标、用途和到期时间。目录为 `0700`、文件为 `0600`。程序不输出 token，不改默认 gh 登录目录，
拒绝覆盖其他登录、链接文件和不安全权限；未设置专用目录也拒绝。该配置使用 JSON，
原生 gh 按 YAML 读取其中的 `oauth_token`。同盒程序可读取临时登录；不提供同盒程序之间
的秘密隔离。若环境已有 `GH_TOKEN` 等覆盖登录的变量，先报告冲突，不静默换身份。
gh 的配置位置和环境变量优先级见 [官方说明](https://cli.github.com/manual/gh_help_environment)。

当前每盒运行期间共用一份生效登录，只覆盖一次领取指定的仓库和用途。切换目标或领取
权限申请用途会替换这份登录，返回原任务时须重新领取；不同目标的并发任务需要协调领取
顺序，本入口不自动按命令切换身份。已有进程继续使用其读到的 token，不能透明更新。

Git HTTPS 复用 gh 自带的 helper，在盒内设置一次，然后直接运行 Git：

```sh
gh auth setup-git --hostname github.com
git fetch origin
```

这一步只写本盒 Git 配置，不复制宿主配置；不把 token 写进远端 URL 或 Git 配置。
注意 `gh auth setup-git` 会把当前 `gh` 的绝对 `/gnu/store/...` 路径写入 `~/.gitconfig`；
升级 `box-guest` profile 并回收旧 generation 后，如出现 helper 路径失效，重新执行
`gh auth setup-git --hostname github.com` 或改为按 `PATH` 查找（`!gh auth git-credential`）即可。
原生 helper 的行为见 [gh 官方说明](https://cli.github.com/manual/gh_auth_setup-git)。

要启用权限申请通道，须在接收申请的仓库 `OWNER/REPO` 安装 App 并授予 Issues 写权限。
由 `pylon box` 自动启停服务时，在宿主 `~/.config/pylon/host.toml` 的 `[github_app]` 下设置
`permission_issue = "OWNER/REPO"`。前台运行时，给 `serve` 加上 `--permission-issue OWNER/REPO`。

开发仓库清单为空也可领取申请用的 token。该 token 仅授 `issues: write`，不提供 `contents` 或
`pull_requests` 权限。因为原生 `gh issue create` 会经 GraphQL 查询 `repository.defaultBranchRef`
（需要 `contents: read`）而被拒，创建申请 issue 应直接走 REST API：

```sh
pylon github-credentials acquire --repository OWNER/REPO --purpose permission-issue
gh api --method POST repos/OWNER/REPO/issues -f title='...' -F body=@/tmp/permission-request.md
```

申请通道未配置时报告所需授权，由人处理；不能自行安装 App 或改盒子策略。issue 的创建和
关闭不改变授权。PAT 与多个 App 的路由尚未接入。

领取被拒绝或上游失败时清除上次受管登录，报告错误并停止本次领取，不改用其他身份。
领取期间按 Ctrl-C（SIGINT）也会清除上次受管登录，报告 `acquisition_cancelled` 并以状态 130 退出；
正常停止 `serve` 仍以状态 0 退出。
若沙箱拒绝清理文件，会报告 `login_cleanup_failed`，旧登录可能仍在，须停止操作并处理
文件权限。已经交给进程的 token 仍按原期限失效；失败的写操作先核对实际结果，不自动重放。

## 接现有临时 HOME

`home_init.py enter` 可显式挂入本盒 socket 和只读客户端代码，并把原生 gh 加入 PATH；
入口只增加临时 `GH_CONFIG_DIR`，不修改已有 HOME 的 Git 配置或 Codex 权限；
盒内需要 Git 时再执行上述 `gh auth setup-git`。省略参数则沿用原来的无 GitHub 凭据入口。

```sh
python3 exp/261126-contained-agent-v2/home_init.py --state /path/to/existing-state enter \
  --backend podman --network --codex /gnu/store/...-codex-VERSION/bin/codex \
  --github-credentials "$credential_socket_dir" \
  --gh /gnu/store/...-gh-VERSION/bin/gh -- resume --last
```

`--gh` 要求原生 ELF；宿主的身份包装脚本不能带入盒子。Podman 与网络仍按
[首次使用入口](../projects/261126-contained-agent-v2/home-init-design.md#临时入口)的范围使用，
这条临时路径尚无正式盒子的完整目的地址限制，也不启动正式盒子管理服务。

本地实测 Codex 0.174.0 的网络关闭命令沙箱会拒绝创建 Unix socket。真实 GitHub 操作还需
联网，应沿用 session 的网络审批流程，获准后再执行命令；本入口不自动修改持久权限。
离线回归在外层仍不联网的条件下，临时开启内层领取命令的网络权限，已验证领取可行；
后续只读命令沙箱可直接运行原生 gh 读取已有登录。真实 GitHub 请求仍需联网。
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
`missing_gh_config_dir` 检查盒子入口；`unmanaged_gh_login` 不覆盖其他登录；
`github_token_environment_present` 检查覆盖变量的来源，不打印其值；`login_cleanup_failed`
表示上次登录未能清理，应停止操作。配置或授权故障不通过扩大 App 安装、改用个人 token
或跳过来源检查恢复。
