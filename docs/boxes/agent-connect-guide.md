# 从微信接着聊 Paseo 的工作

领域：[boxes](../boxes.md)。

人可以让一个 Paseo 会话把摘要发到个人微信。长按通知或之后的回答，选“引用”再输入问题。
回答会带上自称和问题的前 40 个字。没有引用时不调用模型，发“收到”只更新回复凭据。
Paseo 的普通问答、工具输出和审批都留在 Paseo。

普通会话单独归档后，只要工作区仍在活动列表、原目录还在，引用旧通知或回答就会
重新打开原会话。即使同一工作区里另开了会话，追问也只送到发通知的那个会话。
如果归档了整个普通工作区，需要先在 Paseo 手动恢复才能继续追问。
归档前已经通过工作区检查的追问仍可能执行，工作区会保持归档。

## 启用一个盒子

1. 先更新宿主 `box-host` 和盒内 `box-guest` profile。共用策略的所有宿主、常驻更新进程
   和受影响的 GitHub 凭据服务都要先能读懂 `[agent_connect]`，否则可能拒绝同步或签发凭据。
   切换 profile 后，常驻进程仍需单独重启才能使用新版。
   仅扫码时宿主需在 `PATH` 提供 [cc-connect 1.5.5](../guix-packages.md#微信扫码)。
   它只负责生成绑定配置。一个账号只运行一个收件程序，已有绑定重新扫码可能失效。
2. 在[盒子策略](../projects/261126-contained-agent-v2/box-policy-design.md)的
   `boxes/research.toml` 中加入下面的表，按既有流程批准和同步。
   权限对整个盒子生效，详见[影响范围](../boxes.md#影响范围)。

   ```toml
   [agent_connect]
   weixin = true
   ```

3. 在宿主受信任的交互终端执行以下命令。扫码只需一次，使用新的专用目录。
   不要把这个目录挂进盒子、提交到仓库或复制到公共日志。

   ```sh
   config="$HOME/.config/pylon/agent-connect/config.toml"
   pylon agent-connect login --config "$config"
   ```

4. 在宿主[接入 System Shepherd](#接入-system-shepherd)，确认收件程序在运行。
   给机器人发“收到”，供主动通知使用。收件程序可以在盒子之前启动。

5. 用更新过的盒内 profile 启动该盒子和 Paseo。已运行的盒子需等任务空闲后重建，
   才能挂载专用目录和启动盒内的 `pylon agent-connect listen`。未授权的盒子不挂载。
   在盒内任意项目的 Paseo 会话里，请 agent “发一条测试通知到微信”。
   使用包含 `agent-connect` skill 的新版 `box-guest` profile 建盒或启动后，新会话可以按需加载 `agent-connect`。
   能看到 skill 不代表本盒有发送权限。没有该 skill 时，也可以让 agent 执行以下命令。

   ```sh
   pylon agent-connect send --name '工具动态' <<'NOTICE'
   今天有两项更新值得看。
   NOTICE
   ```

   命令从当前会话取得身份。只有微信返回了可用的服务端消息 ID 并记下对应关系后才报告成功。
   手机可见性仍需人确认。若无法确认发送结果，先查看手机，避免重复通知。
   工具将每条通知限制在 3800 字以内，含自称和日期。追问的回答过长时会提示去 Paseo
   查看全文。这个长度沿用 cc-connect 的保守取值，微信仍可能拒绝发送。

## 接入 System Shepherd

只在负责这次绑定的宿主上启用。将仓库的 `src/guix` 加到 Guile 模块搜索路径，
在 Guix System 配置里引用[服务定义](../../src/guix/pylon/services/agent-connect.scm)，
将下例的 `agent-connect` 加入系统的 `services`。系统变更由人在盒外批准。

```scheme
(use-modules (gnu services) (gnu services shepherd) (pylon services agent-connect))

(define agent-connect
  (simple-service 'pylon-agent-connect shepherd-root-service-type
    (list (pylon-agent-connect-shepherd-service
           "alice" 1000 "users" "/home/alice" '("research")))))
```

- 前四项对应管理盒子的普通用户名、UID、主组和家目录。每次启动都核对账号，进程只用主组。
  沿用 V2 开机准备的[运行目录](../boxes.md#运行目录与-generation) `/run/pylon/<uid>`，
  以该用户的 `~/.local/state/pylon/profiles/box-host` 提供 pylon、Git 和 HTTPS 证书。
  登录配置和状态留在 `~/.config/pylon/agent-connect/`，不要在系统配置里写入凭据。
- 最后一项列出要监听的盒名，例如 `'("research" "news")`。同一进程为每个盒子监听一个
  socket，只有逐盒策略也允许时才能收发。清单至少有一个[有效盒名](../boxes.md#用法与接入)，不能重复。
- 修改清单后，更新 Guix System 配置并应用，再由管理员执行 `herd restart pylon-agent-connect`。
  运行中的服务会沿用旧清单直到重启。用 `herd status pylon-agent-connect` 核对命令中的
  `--box` 参数与新清单一致。
- 服务随系统启动，退出后由 Shepherd 尝试重新拉起。它与 `paseo-host-v2`、盒子自动启动
  各自独立。管理员用 `herd status pylon-agent-connect` 查看进程和近期日志。
  确认手机收到测试通知后，引用它追问，再到 Paseo 核对原会话。
- 只做前台测试时，在同一宿主用户和运行目录下执行
  `pylon agent-connect serve --config "$config" --box research`。启用系统服务前先退出前台进程。

## 每日调研

在 Paseo 用 Schedule 每次新建会话，选择持久的项目目录并保留自动归档。
把发送要求写进任务说明，例如“每天调研工具动态，完成后把摘要发到我的微信”。
只要求每日调研时，agent 不会默认发微信。运行期间发送会把本次工作区
命名为“自称 · 北京日期”，通知也会带上日期。人追问后可在 Paseo 活动列表里继续工作。
不想接着聊时可重新归档。每次调研的上下文独立，跨天资料另存到项目文件。

没有微信也能在原盒内找回。第一条只查成功记录，同日多次时用完整的 `--run` ID 选择。
第二条会尝试取消归档，不发新问题。

```sh
pylon agent-connect revisit '每日调研' 2026-12-19
pylon agent-connect revisit '每日调研' 2026-12-19 --restore
```

这里用定时任务全名或 ID 查询。工作区标题里的自称可以和任务名不同。
如果希望微信发送失败或调研中途出错时自动把会话留回 Paseo 活动列表，可以在任务里配合
[schedule-guard](schedule-guard-guide.md)：开头登记运行，确认 `pylon agent-connect send`
成功后再标记完成，失败时跳过 `done` 或标记 `fail`。
定时任务需要重建 worktree、目录消失、运行记录过期、
人后来又归档或需要审批时，请在 Paseo 处理。定时任务尚在执行时最多等 90 秒，
投递后最多等 10 分钟。超时不会取消 Paseo 的工作。

## 停止、恢复和撤权

- 管理员用 `herd stop pylon-agent-connect` 暂停收发，用 `herd start pylon-agent-connect` 恢复。
  要跨开机停用，从系统配置移除服务。切换宿主 profile 后，用 `herd restart pylon-agent-connect`
  切换收件程序，盒内进程会自动重连。短期反复退出时 Shepherd 会停用服务，检查账号、profile、
  运行目录、绑定文件权限和重复进程，修复后用 `herd enable pylon-agent-connect` 启用，再用 `herd start` 启动。
- 宿主配置目录的 `weixin.sqlite3` 保存收件进度、回复凭据、发件对应关系和待处理问题。
  同一目录只允许一个收件程序。换绑前先停服务并移走整个旧目录，重新扫码，旧消息不能跨绑定使用。
- 盒内 `~/.local/state/agent-connect/routes.sqlite3` 随本盒 HOME 保留。丢失任一端的
  数据库会使旧引用失效。重新创建的同名盒子不会继承旧盒子的消息。
- 收件失败会从上次进度重试。处理中的追问若遇到进程退出，重启时会提示核对，
  不会自动再执行。微信明确拒绝时，宿主报告错误码。若推送受限，先检查绑定，
  给机器人发“收到”，再检查下一条通知。无回复时的发送窗口和额度仍待长期试用验证。
- 已处理问题的正文及对应回复凭据从收件表清除。消息 ID 和路由记录长期保留，
  状态库会随使用增长。停止服务后移走状态库会同时失去旧引用、去重记录和收件进度。
- 从生效策略移除授权后，宿主对新投递和发件的检查会拒绝访问。要移除挂载及盒内接收进程，
  须停盒并按新策略重建。从宿主监听清单移除该盒再重启服务，只会停止对该盒的监听。
  若移除最后一个盒子，停用并从系统配置移除整个服务。
  已交给 Paseo 的工作可在原会话查看或取消。要让登录凭据失效，还需在微信端解除绑定。
