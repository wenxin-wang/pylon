# 第 5 步交接：无人登录时能否用 GitHub App 更新策略

只用现有 GitHub App 签发的短期只读 token，宿主能否拉取
`agent-policy` 的 `main` 并通过[来源批准](../../skills.md#来源批准与恢复)？
进度见 [TODO 第 5 项](TODO.md)。12/18 宿主隔离验证已通过五步检查，结果见 TODO；
凭据方案与正式接入尚未选定。

## 验证结果

12/18 在宿主按下面的步骤完成隔离验证，五步全部通过：

- 排除个人凭据和桌面会话总线后，`git ls-remote` 因缺少认证失败，不是 DNS 或 TLS 错误。
- App 签发成功，`AppIssuer` 确认返回的只有 `wenxin-wang/agent-policy` 单仓库、只读
  `Contents` 和默认只读 `Metadata`，并有约一小时有效期。
- 用临时 Git 配置和 `GH_TOKEN` 通过 `gh auth git-credential` 克隆 `main` 成功。
- 从 activity 找到以所拉提交结束的变更，`source_approval.check(remote, before, after)`
  通过。
- `DELETE /installation/token` 返回 HTTP 204，临时目录已删除；秘密没有写入命令行、
  URL、文件或日志，也没有附接口原文。

后续仍需决定是否让宿主自动更新统一使用 App 身份，并验证无人登录时的完整更新、过期
后重新签发和失败重试。

## 为什么先试 App

在宿主上，`pylon auto-update once` 已用桌面会话的 keyring 完成过一次同步。
模拟系统服务环境时，Git 无法用个人 `gh` 登录拉取私有来源。改由 Guix Home 在桌面
登录后启动更新可以复用 keyring，但长期无人登录的宿主可能收不到撤权变更，继续按
旧策略签发凭据。先试用 App，让 System Shepherd 在开机后就能更新，同时保留个人
keyring 登录，无须再保存一份个人 token。

GitHub 支持将 [installation token 限到单个仓库和权限][scope]。
[HTTPS Git][git] 和 [repository activity][activity] 都支持 App 身份读取，
`Contents: read` 即可。现有 App 能向策略仓库提 issue，只能证明该用途可用。
还要实测它在目标宿主上的安装范围、Git 凭据助手和来源批准。

## 在宿主上验证

由能读取宿主 `[github_app]` 的用户执行。开始前确认人已授权本次签发和撤销测试
token。不要把私钥带进盒子，不改 App 安装、盒子授权、登录或服务配置，不重启服务。

1. **排除个人凭据。** 在权限为 `0700` 的临时目录中运行独立 Python 进程。给 Git 和
   `gh` 空的临时 `HOME` 和 `GH_CONFIG_DIR`，只带入所需工具路径和 CA 证书，禁用交互
   和系统 Git 配置。不要继承桌面总线、个人 token 或凭据助手。用
   [`skills.SOURCES`](../../../src/python/pylon/policy/skills.py) 中的 HTTPS 地址，
   运行 `git ls-remote`，确认因缺少认证而失败。若能读取，先排查凭据来源。
   DNS 或 TLS 错误不能作为认证失败的证据。
2. **签发并核对范围。** 将宿主配置路径和原家目录传给
   [`read_host_config`](../../../src/python/pylon/box/config.py)，取 `.github_app`。复用
   [`AppSigner` 和 `AppIssuer`](../../../src/python/pylon/credentials/app.py)，向
   [`Route`](../../../src/python/pylon/credentials/broker.py) 传入目标 `OWNER/REPO`、
   仅供本次测试的用途、字符串形式的 App ID 和 `(("contents", "read"),)`。
   核对仅返回该仓库、只读 Contents 和默认只读 Metadata，并有有效期。权限不足或范围
   不符就停止，报告缺口。不要借用盒子的开发或提 issue 凭据。
3. **拉取真实提交。** 只在隔离进程中通过 `GH_TOKEN` 供 `gh` 使用。在临时 Git 配置中
   为 GitHub 指定 `gh auth git-credential`，用 `git clone --no-checkout --branch main`
   拉取仓库，记下 `git rev-parse HEAD` 返回的完整提交号 `after`。不在命令行、URL、
   文件或日志中写入秘密。
4. **验证谁批准了变更。** 从 `main` 的 activity 里找到以该 `after` 结束的变更，
   取它的 `before`，用第 1 步的 HTTPS 地址作为 `remote`，调用
   [`source_approval.check(remote, before, after)`][check]。两个提交号相同时代码
   会跳过 API，因此必须选有变化的记录。批量推送时，`HEAD^` 可能不是推送前的版本。
   App 只负责读取，仍须由仓库主人以 `User` 身份操作且记录连续。只拿到 HTTP 200
   不能算通过。记录缺失或操作者不符时保留拒绝结果。
5. **清理并回报。** 签发后用 `finally` 确保失败也会清理。用本次 token 调用
   [`DELETE /installation/token`][revoke]，核对 HTTP 204，删除临时目录。现有
   `GitHubAPI` 要求返回 JSON，撤销应单独处理空响应。若撤销未确认，向人报告有效期。
   只回报各步结果、脱敏错误和清理状态，不附接口原文。

这轮不运行会改动正式检出和分发链接的更新命令。通过后再决定是否接入
[`pylon auto-update`](../../skills.md#定时更新)，另验无人登录时的完整更新、过期后
重新签发和失败重试。保持宿主更新凭据与盒子可领取的凭据分离。

[scope]: https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/generating-an-installation-access-token-for-a-github-app
[git]: https://docs.github.com/en/apps/creating-github-apps/authenticating-with-a-github-app/authenticating-as-a-github-app-installation
[activity]: https://docs.github.com/en/rest/repos/repos#list-repository-activities
[check]: ../../../src/python/pylon/policy/source_approval.py
[revoke]: https://docs.github.com/en/rest/apps/installations#revoke-an-installation-access-token
