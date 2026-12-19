领域：[guix-packages](../guix-packages.md)、[boxes](../boxes.md)。

# lark-cli 与配套 skill

[contained-agent-v2 盒子](../boxes.md#用法与接入)的 `box-guest.scm` 已包含 `lark-cli`。
建盒和启动时自动链接七个 skill。已有盒子更新 `box-guest` profile 后，停下再启动
或重建盒子，再开新的 agent 会话。盒内无需执行下面的宿主安装步骤。

宿主独立 profile 是日常工作迁入 v2 盒子前的临时用法。它独立于
`uraj-home-reconfigure`，以后 Guix 配置迁到 `pylon` 或 `sketchpad` 时也可沿用。
程序和 skill 取自[同一上游版本](https://github.com/larksuite/cli/releases)，
入口默认关闭程序和 skill 的更新提醒。更新时审阅包定义及 skill 变化，重新构建 profile。

安装 skill 和查阅说明不会申请授权或启动监听。其他未安装的上游 skill 也可用
`lark-cli skills read <skill>` 查看内置说明。
内置说明不含完整的脚本和配套资源。`lark-sheets` 的可选辅助脚本需要 `python3`，
其中 `lark_sheets_df.py` 还需要 `pandas`。`lark-cli` 包不附带这两项依赖，
v2 盒子的 `box-guest.scm` 已提供 `python3`。

## 检索消息和查看事件权限

- 按 `lark-im` 检索消息时，先确认人允许查询哪些会话。
  `lark-cli im +messages-search --as user` 以个人身份查询，只加 `--query` 会跨会话搜索，
  包括群聊。指定会话时加 `--chat-id` 限定范围，只查单聊时加 `--chat-type p2p`。再用
  `lark-cli im +messages-mget --as user` 加 `--message-ids` 回读命中的消息。
  部分示例用管道调用外部 `jq` 处理结果，盒内也可用 `python3` 读取 JSON。
- 按 `lark-event` 查看事件要求。运行 `lark-cli event schema im.message.receive_v1 --json`
  可离线查看身份、权限和后台须订阅的事件。该事件使用机器人身份，接收发给机器人的
  单聊消息需要 `im:message.p2p_msg:readonly`。查询说明不能确认应用已经获权。
- 遇到权限错误，按 `lark-shared` 核对当前身份和错误中的 `missing_scopes`。
  机器人缺权限要检查应用后台，用户身份还需检查个人授权。

## 在宿主构建和使用

在 Pylon 根目录执行：

```sh
profile="$HOME/.local/state/pylon/profiles/lark-cli"
mkdir -p "$(dirname "$profile")"
guix time-machine -C env/guix/channels-lock.scm -- package -L src/guix \
  -p "$profile" -m env/guix/manifests/lark-cli.scm
```

在需要运行 CLI 的 shell 或启动 agent 的环境中加入 profile。独立 profile 带有
`nss-certs`，未指定 HTTPS 证书包时可用它生成的 CA 文件：

```sh
profile="$HOME/.local/state/pylon/profiles/lark-cli"
export PATH="$profile/bin:$PATH"
export SSL_CERT_FILE="${SSL_CERT_FILE:-$profile/etc/ssl/certs/ca-certificates.crt}"
lark-cli --version
```

## 在宿主链接或移除 skill

链接指向稳定的 profile 路径，更新或回滚后跟随当前代际。遇到同名文件或链接时
`ln -sT` 会报错，保留原件。安装后新开 agent session。

```sh
profile="$HOME/.local/state/pylon/profiles/lark-cli"
for dir in "$HOME/.agents/skills" "$HOME/.claude/skills" "$HOME/.qoder/skills"; do
  mkdir -p "$dir"
  for name in lark-doc lark-base lark-sheets lark-wiki lark-im lark-event lark-shared; do
    ln -sT "$profile/share/lark-cli/skills/$name" "$dir/$name"
  done
done
```

迁入盒子后，从宿主启动环境撤掉上面的 PATH 和证书设置。以下命令只移除仍指向该
profile 的链接，保留另行改过的链接和登录数据：

```sh
profile="$HOME/.local/state/pylon/profiles/lark-cli"
for dir in "$HOME/.agents/skills" "$HOME/.claude/skills" "$HOME/.qoder/skills"; do
  for name in lark-doc lark-base lark-sheets lark-wiki lark-im lark-event lark-shared; do
    if [ "$(readlink "$dir/$name")" = "$profile/share/lark-cli/skills/$name" ]; then
      unlink "$dir/$name"
    fi
  done
done
```

## 沙箱写入路径

Linux 上的配置和 token 刷新锁写入 `~/.lark-cli`，可用 `LARKSUITE_CLI_CONFIG_DIR` 指定目录。
加密 token、本地密钥和密钥存储锁默认保存在 `~/.local/share/lark-cli`。
`LARKSUITE_CLI_DATA_DIR` 必须是有效的绝对路径，CLI 使用该目录下的 `lark-cli/`；
路径无效时会退回默认目录。沙箱需要允许相应目录写入，
包括刷新 token 和取得锁。保护这两个目录，勿放进仓库、Guix store 或公开日志。
盒内使用自己的 HOME，登录状态由使用者单独管理。
