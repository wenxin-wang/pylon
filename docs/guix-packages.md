# guix-packages

领域：guix-packages（[领域表](../README.md#areas)）。

维护 Pylon 使用的 Guix 包定义及必要构建 helper。维护标准：固定软件版本、来源哈希
和 Guix/Nonguix channel 提交；包可独立构建，更新附相应运行检查与限制。软件包
自身需要的运行依赖由包定义携带，使用方选择软件与需要的工具。

范围是 `src/guix/pylon/packages/` 的包与 helper、随 `pylon` 包交付的盒内 skills
（`src/python/pylon/skill/` 下的 `pylon-box`、`github-credentials`、`agent-connect`、
`schedule-guard`）、随浏览器包交付的 `src/python/pylon/skill/browser_profile.py` 及盒内
`agent-browser` skill（`src/python/pylon/skill/agent-browser/SKILL.md`），以及
`env/guix/channels-lock.scm` 的构建环境。包运行时的账号、凭据、联网、服务和应用状态由使用方负责；下方的 Home
示例和指南说明这些包的使用方式，实际 System/Home 部署与服务接入仍由使用方管理。

级别：能管（operate）。本领域维护包的获取、构建、更新、重建旧版本及附带的浏览器
运行工具；部署选择和凭据仍由使用方管理。

## 构建与使用

在 Pylon 根目录运行：

```sh
guix time-machine -C env/guix/channels-lock.scm -- build -L src/guix \
  -e '(@ (pylon packages llm) antigravity-cli)' \
  -e '(@ (pylon packages llm) claude-code)' \
  -e '(@ (pylon packages llm) codex)' \
  -e '(@ (pylon packages llm) opencode)' \
  -e '(@ (pylon packages llm) paseo)' \
  -e '(@ (pylon packages llm) qoder-cli)'
```

这条命令构建六个包，返回 store 路径。Home 或盒子 manifest 用 `(pylon packages llm)` 选择
`antigravity-cli`、`claude-code`、`codex`、`opencode`、`paseo`、`qoder-cli`，求值时加 `-L src/guix`。当前只支持 x86_64-linux，
Pylon 尚未声明为供其他 channel 自动加载的正式 Guix channel。

Google Antigravity CLI（1.5.30）安装 `agy`，修补 ELF interpreter 并通过包装脚本禁用内置自动更新
（`AGY_CLI_DISABLE_AUTO_UPDATE=true`）；更新时按官方安装脚本核对 Linux amd64 发行清单与 SHA512，
同步版本、URL 中的构建编号和 Guix SHA256。Claude Code（2.1.348）、OpenCode（2.5.1）与 Qoder CLI（1.1.113）
固定官方单文件 Linux 二进制，只修补 ELF interpreter，不导出 `LD_LIBRARY_PATH`（Claude Code 入口额外禁用自动更新与安装检查；
Qoder CLI 更新时按官方 `channels/manifest.json` 核对 Linux amd64 发行包与 SHA256）；Codex 固定官方静态发行包与
匹配的 Code Mode helper，并传播 Linux workspace sandbox 需要通过 PATH 调用的 `bubblewrap`；Paseo
重打包官方 deb。
Nonguix 提供 Chromium 二进制构建系统，Pylon helper 保留同目录动态库的查找路径，
避免把包内部的 `LD_LIBRARY_PATH`、PATH 前缀传给 agent 子进程。Paseo 通过传播依赖
提供运行命令：`procps` 提供 terminal worker 使用的 `ps`，`util-linux` 提供桌面
sandbox probe 使用的 `unshare`、`findmnt`；不逐处改写上游脚本的命令调用。运行时
需将所选 profile 的 `bin` 加入 PATH，Home 入口会明确设置；直接执行 store 中的
Paseo 入口仍需调用者准备 PATH。新增命令依赖按包声明。

### pylon 策略更新

从终端直接运行打包的 `pylon` 时，`skills` 和 `auto-update` 会把构建时指定的
OpenSSL、Git 和 GitHub CLI 的 `bin` 目录放在原有 `PATH` 前面。其他子命令沿用
调用者的 `PATH`。源码入口的要求见 [skills](skills.md#更新策略用的-github-身份)。

`pylon` 包同时把 `src/python/pylon/skill/` 下的 `pylon-box`、`github-credentials`、
`agent-connect` 和 `schedule-guard` 安装到 `share/pylon/skills/`，供 [boxes](boxes.md#用法与接入)
在建盒和启动时仅链接到盒内，与随 `pylon` 交付的盒内命令保持同版本。

以下命令只检查启动脚本与盒内配套 skill 目录，不会拉取策略或申请凭据。查看两次输出中的 `export PATH`，
确认三个目录都来自 Guix store，确认四个 `SKILL.md` 与 `pylon-box/references/privileged.md`
都已装入，且不包含 `agent-browser`。

```sh
out=$(guix time-machine -C env/guix/channels-lock.scm -- build -L src/guix \
  -e '(@ (pylon packages pylon) pylon)') &&
  env -i HOME="$HOME" SHELLOPTS=xtrace "$out/bin/pylon" skills update --help &&
  env -i HOME="$HOME" SHELLOPTS=xtrace "$out/bin/pylon" auto-update once --help &&
  ls "$out"/share/pylon/skills/*/SKILL.md \
     "$out/share/pylon/skills/pylon-box/references/privileged.md" &&
  test ! -e "$out/share/pylon/skills/agent-browser"
```

### 微信扫码

宿主首次绑定或换绑微信时，`pylon agent-connect login` 需要在 PATH 里找到
[cc-connect](https://github.com/chenhg5/cc-connect) 1.5.5。已有这个版本可直接使用。
也可以在宿主的交互终端从仓库根目录构建，确认版本后仅在本次终端中加入 PATH。

```sh
out=$(guix time-machine -C env/guix/channels-lock.scm -- build -L src/guix \
  -e '(@ (pylon packages llm) cc-connect)') &&
  "$out/bin/cc-connect" --version &&
  export PATH="$out/bin:$PATH"
```

按[微信指南](boxes/agent-connect-guide.md#启用一个盒子)扫码。包只安装静态可执行文件。
宿主收件服务和盒内程序都不需要安装它。更新时核对[发行页](https://github.com/chenhg5/cc-connect/releases)
的 `checksums.txt` 和 Linux amd64 压缩包的 SHA-256，同步版本与 Guix 哈希。
还要验证登录命令能显示二维码，生成的配置能让 pylon 识别唯一的绑定者。

### 飞书与浏览器

`(pylon packages lark)` 提供 `lark-cli` 1.0.101，固定官方 Linux amd64 静态发行包，
从同版本 Git 标签安装 `lark-doc`、`lark-base`、`lark-sheets`、`lark-wiki`、
`lark-im`、`lark-event` 和 `lark-shared`。入口默认关闭 CLI 和 skill 更新提醒。独立构建：

```sh
guix time-machine -C env/guix/channels-lock.scm -- build -L src/guix \
  -e '(@ (pylon packages lark) lark-cli)'
```

升级时同步核对发行包与检出的哈希、七个 skill 目录的内容差异及 `lark-cli --version`。
独立 profile、盒内链接和沙箱写入路径见 [lark-cli 指南](guix-packages/lark-cli-guide.md)。

可选浏览器包位于 `(pylon packages browser)`：`agent-browser` 固定上游 0.45.0
静态发行包和对应 skills；`browser-profile` 包含本仓库维护的
`src/python/pylon/skill/browser_profile.py`、私有 Cage/Wayland 显示入口、字体配置，以及供
[boxes](boxes.md#用法与接入) 仅在盒内链接的 `share/browser-profile/skills/agent-browser/SKILL.md`
（独立 Home 仍沿用 `env/guix/home/agent-browser/SKILL.md`）。
Chromium 156.0.8078.47、Cage 0.3.1、Mesa 26.2.6 和字体版本随同一 channel
锁文件固定。独立构建：

```sh
guix time-machine -C env/guix/channels-lock.scm -- build -L src/guix \
  -e '(@ (pylon packages browser) agent-browser)' \
  -e '(@ (pylon packages browser) browser-profile)'
```

包本身不启动浏览器或发布登录。可选 Home、登录快照和 dashboard 的运行步骤见
[浏览器用法](guix-packages/browser-guide.md)。

## Home 示例与运行检查

| 用途 | 入口 |
|---|---|
| 固定输入、服务接入、更新回滚和 GC 保留的边界 | [Guix 环境组合](resources/guix-environment-composition.md) |
| 精简 Home 的包运行检查 | [构建检查指南](guix-packages/home-check-guide.md) |
| 新用户部署、真实 session、更新和回滚 | [Paseo Home 指南](guix-packages/paseo-home-guide.md) |
| 独立服务账号的宿主接入与维护 | [系统启动指南](guix-packages/system-start-guide.md) |
| 可选浏览器、登录快照与 dashboard | [浏览器指南](guix-packages/browser-guide.md) |

示例位于 `env/guix/home/`，Home 运行入口位于 `src/python/pylon/box/paseo_home.py`，
GC root 登记入口位于 `src/guix/pylon/register-root.scm`；检查脚本在
`test/python/pylon/box/check_paseo_home.py` 与
`test/python/pylon/skill/check_browser_home.py`。示例不含账号、
应用凭据或宿主服务声明，运行时只选择本用户的 Home，不是 v2 的部署实现。

## 更新与检查

改动包版本时同步所有来源哈希；Codex 主程序和 Code Mode helper 一起更新。
更换 Guix/Nonguix 提交时更新锁文件，并在锁定环境重新构建、运行使用方检查。
Paseo 更新需覆盖 CLI、provider 发现、terminal worker 以及 agent 工具注入与实际调用（含 Claude Code 等 provider 的 MCP 最低版本门槛）；桌面 GUI 的验证单独记录。
浏览器更新需保留 `agent-browser skills get core` 的版本配套、dashboard 清理启动
默认值的修复，以及实际页面、截图、WebGL、dashboard 画面流和任务清理检查；
仅有 HTTP 成功或 session 列表不能证明 dashboard 能显示页面。

可用 [guix-pull-ready](https://github.com/whhone/guix-pull-ready) 选择 Guix/Nonguix
配对候选，再用完整 Home 或 manifest 查看构建计划并实际构建。它会跳过 CI 未收录的
本地包，不能据此认为 Codex、Paseo 或全部依赖已有 substitutes。

更新 PR 写明软件版本、channel 提交、实际通过的检查及未覆盖的用法。首个使用方的
运行检查与证据见 [guix-profile-composition 的 TODO](archive/projects/261203-guix-profile-composition/TODO.md)。

## 影响范围

- **权限与写入。** Guile 模块以调用者身份求值，实际构建由已有 Guix daemon 处理，
  需要当前用户能访问 daemon。daemon 管理 store 和构建目录，调用者会更新自己的
  Guix channel/编译缓存；命令本身不需要 sudo。当前包定义与 helper 只生成软件产物，
  没有账号创建、Home 激活或宿主配置写入入口。随包安装的 `browser-profile`
  在被调用时以当前用户运行浏览器、管理任务和登录快照；不会在构建时启动它们。
- **数据与秘密。** 包输入是公开源代码或发行包、哈希与构建声明；store 内容可被本机
  其他用户读取，凭据和个人配置不能作为输入。Guix 保存构建日志，项目检查脚本另将
  日志与结果留在指定输出目录；使用方运行软件时产生的身份和应用数据由使用方管理。
- **cc-connect。** 构建不绑定账号，也不启动服务。扫码时它以宿主普通用户身份联网，
  将微信凭据写入私有配置目录。停用和解除绑定见[微信指南](boxes/agent-connect-guide.md#停止恢复和撤权)。
- **浏览器运行。** `browser-profile` 默认写 `~/.local/state/agent-browser`，任务副本
  可能包含登录 cookies，普通用户进程之间没有额外隔离；`finish` 关闭浏览器并删除
  该任务，快照不随任务变更。人执行 `login`/`publish` 管理持久身份。浏览器可联网，
  私有显示按可用设备使用 GPU 或软件渲染；dashboard 按需监听 loopback，不能公开
  代理。停止 dashboard 不停止任务浏览器。具体操作与清理见上面的浏览器用法。
- **构建下载。** Guix 获取锁定的 Guix/Nonguix Git 提交、官方发行包及 daemon 已配置
  的 substitutes。这里记录的是下载来源、认证和内容校验，不涉及主机网络配置、
  端口监听或服务联网规则。下载失败时保留错误，恢复网络后重试同一锁定命令；版本或
  哈希不符时先核对所选发行包，再审阅定义修改，保持来源与校验一致。
- **构建失败与旧版本。** 构建命令失败不会切换已部署的 Home 或运行中的服务。
  停止本次操作可中断构建命令；修正构建定义后重试。需要旧软件时，从之前审核通过的
  Pylon 提交及其锁文件重新构建。已部署环境的版本切换、进程代际保留和应用数据恢复
  按使用方的规则处理。
- **回收。** 构建结果占用共享 store 空间，检查脚本可另建 GC root。使用方负责保留
  仍在使用的代际，并在释放相应 root 前确认进程已停止使用它；本领域不自动执行
  全局 GC。

## 项目

- [agent-connect](projects/261216-agent-connect/README.md)：使用 cc-connect 扫码绑定个人微信。
- [guix-profile-composition](archive/projects/261203-guix-profile-composition/README.md)：首例的
  归档设计与验收；当前示例和操作指南见上方入口。
- [contained-agent-v2](projects/261126-contained-agent-v2/README.md)：按自己的 profile、服务
  与隔离设计复用组合约定。
- [uraj-migration](projects/261119-uraj-migration/README.md)：包与 helper 的来源和迁移边界。

## References

- [Channel 查询与替代品就绪检查](../llm-wiki/guix-substitute-readiness.md)
