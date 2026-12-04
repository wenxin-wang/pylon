# 首次使用后续主机实测

结论：人用 Codex 0.174.0 补齐独立网络检查、sketchpad 原会话恢复，以及 pylon
真实自动压缩后的索引注入与工具调用。四次 rootless Podman entry 均退出 0、清理
通过。此前[首次信任与恢复](pylon-tui-host-measure-20261204.md)和
[命令沙箱回归](proc-sandbox-host-measure-20261204.md)的后续三项已完成；进度与下一项
见 [TODO](TODO.md)。本轮由人在普通主机终端运行，agent 随后只读核对报告、rollout
和日志数据库，没有重新启动主机任务或模型会话。

## 主机运行与清理

沿用 `out/box-first-use-device` 的持久 HOME、两个独立 clone、已由人确认的项目与
hook 信任。外层挂载、pasta 网络和命令沙箱权限沿用原入口。

| entry | 操作与实测结果 | 退出与清理 |
|---|---|---|
| `entry-w3z888xc` | `auth.openai.com:443` 的 DNS、TCP、TLS 均成功，协议 TLSv1.3 | 退出 0、清理通过；`/tmp/pylon-box-mnyzxws4` 已删除 |
| `entry-7tmzvnz3` | `chatgpt.com:443` 的 DNS、TCP、TLS 均成功，协议 TLSv1.3 | 退出 0、清理通过；`/tmp/pylon-box-d9a7uip8` 已删除 |
| `entry-jc1asf98` | sketchpad TUI 恢复原 thread，完成新只读 turn | 退出 0、清理通过；`/tmp/pylon-box-snkspg61` 已删除 |
| `entry-d0n6p5di` | pylon TUI 恢复原 thread，自动压缩后注入索引并完成新只读 turn | 退出 0、清理通过；`/tmp/pylon-box-18bzznry` 已删除 |

网络结果在对应 `runs/entry-*/report.json` 的 `network_check` 中；这两次独立检查
没有发送 HTTP、登录或模型请求。TUI I/O 留在人的终端，未复制进入口日志。

## sketchpad 恢复

thread 为 `01a23fcf-2d0a-7d22-b41f-8523202f3d57`，工作目录仍是
`/home/wenxin/src/sketchpad`。以下时间均为 2026-12-04 UTC：

- 14:14:59：本地日志记录 `thread/resume`，客户端为 `codex-tui` 0.174.0。
- 14:15:01：恢复后收到新的只读提示；权限为 `on-request`、`workspace-write`，
  命令网络受限。
- 14:15:06：模型先概括原任务，再通过现有沙箱执行 `pwd && cat README.md AGENTS.md`。
  工具成功返回当前路径及两份文件，没有额外审批或失败重试。
- 14:15:10：记录 `task_complete`。回复正确指出这个旧快照尚无代码模块，不能把找不到
  系统配置的结果写成已完成系统配置接入。

运行前保存的 rollout 前缀长度与 SHA-256 在运行后仍匹配，新增 turn 追加在原历史之后。
文件开头的 `session_meta.cli_version = 0.163.0` 是最初创建版本，本次客户端版本以
恢复日志为据。

## pylon 自动压缩与索引

thread 为 `01a24055-4dd9-7e51-b93e-b44ea2009621`，工作目录仍是
`/home/wenxin/src/pylon`。仅本次 CLI 启动传入
`-c model_auto_compact_token_limit=24000`，让原有真实会话上下文触发自动压缩；没有
执行 `/compact` 或发送手动压缩请求，没有修改用户配置或项目 hook。

| 时间（UTC） | 核对的实际事件 |
|---|---|
| 14:15:21 | `thread/resume` 使用 `codex-tui` 0.174.0；开始新的用户 turn |
| 14:15:22 | 本地日志明确出现 `run_auto_compact{reason=ContextLimit phase=PreTurn}` |
| 14:15:29.818 | 原 rollout 新增一条 `compacted` 记录 |
| 14:15:29.876、14:15:29.915 | 其后新追加两条 developer 消息，均含完整的 19 页 llm-wiki 索引；同期有两组 `hook/started` 与 `hook/completed` |
| 14:15:33 | 压缩后的模型回复正确列出 19 页、六个分类及 `agent-hooks`、`para` 两个条目 |
| 14:15:34 | 现有沙箱执行 `cat README.md .codex/config.toml`，直接退出 0，没有额外审批或失败重试 |
| 14:15:41 | 记录 `task_complete` |

两条新索引消息与选定 workshop skill 在盒内 pylon 快照生成的索引逐字匹配（仅归一化
宿主检查时不同的绝对路径）。它们是压缩后新追加的消息，不只是旧历史或压缩记录里
保留的索引。该 clone 仍是旧快照，页数 19、领域表只有 skills；没有用当前 worktree
的页数或领域表判断失败。

模型最后表示自己不能确定压缩是否发生；验收依据是上面的自动压缩日志、`compacted`
事件和随后实际注入的上下文。后续采样日志也确认临时阈值为 24000。
本次覆盖新 turn 开始时的 `PreTurn` 自动压缩，没有覆盖默认阈值下自然累积到上限，
或同一 turn 的工具轮次之间触发压缩。

## 持久状态与证据位置

两个 clone 的 `git status --porcelain` 仍为空。用户 `config.toml` 的 SHA-256 与
运行前一致，两个项目信任及 hook 信任未改；没有把临时压缩阈值写入持久配置。
认证文件只检查模式仍为 `0600`，未读取其内容。

原始 entry 报告留在 `out/box-first-use-device/runs/`，rollout 与日志数据库留在该
STATE 的 `.codex/`。运行前基线为 `out/first-use-followup-baseline.json`，定点核对
汇总为 `out/first-use-followup-evidence/report.json`；它们均不加入 git。

## 复跑与验收边界

在普通主机终端、pylon 仓库根目录，沿用已经完成登录和首次信任的 STATE：

```sh
box_test_codex=/gnu/store/y0zkj0y2qq81w38x34j87a7jybm1fjk3-codex-0.174.0/bin/codex

for box_endpoint in https://auth.openai.com https://chatgpt.com; do
  guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
    python3 exp/261126-contained-agent-v2/home_init.py \
      --state out/box-first-use-device check-network \
      --codex "$box_test_codex" --url "$box_endpoint"
done

guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use-device enter --backend podman --network \
    --directory "$HOME/src/sketchpad" --codex "$box_test_codex" -- \
    resume 01a23fcf-2d0a-7d22-b41f-8523202f3d57 \
    '只读恢复原任务，在现有沙箱读取 README.md 和 AGENTS.md；不修改文件或申请额外权限。'

guix shell podman openssh python coreutils git bubblewrap ripgrep findutils -- \
  python3 exp/261126-contained-agent-v2/home_init.py \
    --state out/box-first-use-device enter --backend podman --network \
    --directory "$HOME/src/pylon" --codex "$box_test_codex" -- \
    resume -c model_auto_compact_token_limit=24000 \
    01a24055-4dd9-7e51-b93e-b44ea2009621 \
    '报告实际收到的索引，在现有沙箱读取 README.md 与 .codex/config.toml；不手动压缩，不修改文件或申请额外权限。'
```

TUI 回复完成后正常退出，再核对本次 entry 的清理与新追加的 rollout。复跑前重新取
基线，按实际 HOME、thread 和上下文大小选择路径与临时阈值；本轮已压缩的会话不保证
仍能用相同阈值再次触发。网络成功与真实模型 turn 分别验收。

正式入口、凭据投放、token 刷新、嵌套 Podman、目的地址限制及真实构建缓存仍按项目
待办推进；本轮不据此把第 2 步或整个 v2 标作完成，也没有部署或起停宿主服务。

## 参考

- [OpenAI Docs：Hooks](https://learn.chatgpt.com/docs/hooks)：压缩后 `SessionStart`
  的上下文注入规则。
- [OpenAI Docs：Configuration Reference](https://learn.chatgpt.com/docs/config-file/config-reference)：
  `model_auto_compact_token_limit` 的含义；本机 0.174.0 的行为以本轮实测为据。
