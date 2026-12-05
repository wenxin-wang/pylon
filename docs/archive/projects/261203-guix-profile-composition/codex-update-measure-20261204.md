# Codex 更新与 Paseo 配置初始化移除检查

结论：Codex 与 Code Mode helper 从 0.163.0 同步更新到 0.174.0；Home 不再提供
Paseo 配置模板，入口不生成或改写 Paseo 配置。包构建与临时 HOME 检查通过，
未部署目标用户。配置管理按人的要求留待重新设计，进度见 [TODO](TODO.md)。

## 来源与改动

使用检查时的[官方最新稳定发行 0.174.0](https://github.com/openai/codex/releases/tag/rust-v0.174.0)，
发布时间为 12/04 02:05 UTC。两个 musl 归档的下载哈希均与 GitHub release asset digest
一致，归档内仍分别为单个可执行文件：

| 归档 | SHA-256 |
|---|---|
| `codex-x86_64-unknown-linux-musl.tar.gz` | `f724403204e9c42ce4d4f7d4a3de15b1d7aadb267cd0dd86e1f8d6e6da54aca1` |
| `codex-code-mode-host-x86_64-unknown-linux-musl.tar.gz` | `9cdd310f36f72e7cab61856a9e21820512235bd41923eab1f86cf73623d11e74` |

Paseo 保持 0.19.1，channel 锁文件不变。删除原型的 `paseo-config.json` 及其 Home
安装声明，移除入口的首次复制和 Paseo 目录创建；只保留环境选择、显式启动参数及
Codex 空状态目录准备。听写、relay 等实际配置采用用户配置或应用默认值。

首次检查暴露了 Codex 的要求：显式设置的 `CODEX_HOME` 不存在时，`--version` 会
警告，app-server 会退出并报错。入口因此保留启动 Codex/Paseo 前创建空 `.codex`
目录的步骤，不写应用配置；修正后 provider 检查通过。首次失败的完整日志保留在
本轮临时输出中。测试所需的语音关闭设置及自定义 worktree 设置由测试脚本在临时
HOME 写入，不再作为用户 Home 或启动入口的功能。

## 验证

执行：

```sh
python3 exp/261203-guix-profile-composition/run.py \
  --time-machine --output /tmp/pylon-codex-0174-ready
```

报告为 `passed`，Home 为 `/gnu/store/xjrga4rkbvilj6xnlz1m12wfh19r6v1x-home`。
CLI 分别输出 `codex-cli 0.174.0`、`0.19.1`；匹配的 Code Mode helper 存在。

- 在没有 Paseo 配置的 HOME 中调用 shell 和 Paseo `--version`，未创建 Paseo
  目录或配置；Home 中不存在旧模板。已有配置经过入口调用后内容逐字节不变。
- 调用者环境不可用时，程序和证书仍来自指定代际；Git 初始化、缺少 Home 失败通过。
- daemon 可连接，Codex provider 可用，诊断解析到本代际的 Codex；terminal worker
  启动，测试脚本提供的自定义配置保留，SIGTERM 退出码为 0。
- 没有配对、Codex 登录或后台语音模型下载。独立包构建也返回两个 store 产物，
  不需要读取 Home 或实验 helper。

成功检查的环境准备、Home 构建及 GC root 登记耗时 9.29 秒，总计 23.41 秒；复用了
首次检查的包产物和已有依赖，不作为全新构建耗时或性能对比。

限制：只验证 x86_64-linux；未激活 Home，未验证 GUI、真实 agent turn、Code Mode
真实任务、配对或服务接入。无测试配置时的完整 daemon 启动未验证；本轮没有决定
正式部署的 relay、语音及其他应用配置。
