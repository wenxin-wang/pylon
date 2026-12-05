# 精简 Home 构建与临时 HOME 检查

结论：固定版本的精简 Guix Home 可以构建，并在没有个人配置或登录的临时 HOME 中
运行 Paseo、发现 Codex 和启动 terminal worker。这个检查不包含 Home 激活或目标主机
部署；项目的当前验收范围见 [TODO](TODO.md)。

## 输入与方法

- 实现：[项目原型工作目录](../../../../env/guix/home/)，
  复现步骤见[原型用法](../../../guix-packages/home-check-guide.md)。
- 包模块：公开 [uraj `1e434fd`](https://github.com/wenxin-wang/uraj/tree/1e434fd433fb872225f2d20cca9df174ff278d77)
  的 `llm.scm`、`chromium-binary.scm` 和 `utils/file/path.scm`，用 `git show` 导出，
  不读取部署配置或身份材料。锁文件与该提交的 `channels-lock.scm` 内容一致；
  当前 Guix 的八个 channel 名称与提交也逐一匹配。
- 平台：x86_64-linux，共用已有 Guix store。先执行 `guix home build`，登记独立 GC
  root，再把临时 HOME 的 `.guix-home` 链接到产物，不执行激活脚本。
- 用户包：Codex CLI 0.163.0、Paseo 0.15.4、Bash、Coreutils、Git、`nss-certs`。
  原型继承 Paseo 并增加 `procps` 的传播依赖；薄入口自身的 Python 和 Guile 由其
  store 闭包携带，不加入用户工具清单。
- 产物：`/gnu/store/x29mzal98ha3grbhnwycb38ykh84byh0-home`。运行输出保留各输入的
  SHA-256、完整命令日志和检查报告；临时 HOME 含新生成的应用身份，不公开原始目录。

## 实测结果

| 检查 | 结果 |
|---|---|
| 调用者 PATH、Codex/Paseo/XDG 状态路径均设为不可用值 | 入口仍只选择所解析 Home 代际的 `profile/bin`，状态归当前 HOME |
| CLI 版本与内部 helper | 输出 `codex-cli 0.163.0`、`0.15.4`；Codex 可执行文件旁有 Code Mode helper |
| 证书 | profile 中存在 CA bundle，入口显式提供 SSL、Git、Node 的证书路径 |
| 基础命令 | 在临时 HOME 用所选 Bash 与 Git 创建仓库 |
| 缺失环境 | 没有 `.guix-home` 时非零退出并给出缺失路径，没有 PATH 回退 |
| Paseo 启动 | 在私有 Unix socket 上可连接；Codex provider 状态为 `available`，terminal worker 启动 |
| Codex 发现 | provider diagnostic 的 PATH、shell 和 resolved path 都指向本次 Home 代际，版本正确 |
| 可写配置 | 首次从模板生成普通配置文件；额外写入的 worktree 配置在后续调用和 daemon 启动后保留 |
| 退出 | 向测试进程组发送 SIGTERM 后 CLI 正常退出，状态码 0，日志记录终端关闭 |
| 登录与额外下载 | 未配对、未登录、没有 Codex `auth.json`；关闭听写和语音模式后无后台语音模型下载 |

最终检查报告为 `passed`。最后一轮已缓存构建与登记 GC root 耗时 2.22 秒，
全部检查耗时 16.99 秒；这些只描述这轮操作，不代表空缓存构建时间，也不构成与
原有 System/Home 的性能比较。

## 暴露的依赖与配置

初次使用仅含六个用户包的 Home 时，daemon 可以启动，但 terminal worker 报
`spawn ps ENOENT`，终端不可用。给 Paseo 继承包补充 `procps` 传播依赖后，
日志出现 `Launched terminal worker`，可连接状态不再报告终端故障。
这属于 Paseo 包缺少的运行依赖；原型没有照搬旧 Home 的整份进程工具列表。

Paseo 默认听写会尝试下载语音模型，和本例的 Codex 使用无关。非秘密模板关闭听写、
语音模式和 relay，首次复制到可写配置，后续保留应用配置。私有 Unix socket 只用于
本轮检查，目标用户的监听地址、认证与配对仍由部署侧确定。

## 限制

这轮复用了已有 channel 环境与 store，没有在另一台机器重新获取全部 channel 或从
空缓存重建全部依赖；`--time-machine` 获取路径尚未单独跑过。没有验证 HTTPS 请求、
SSH 或 Code Mode 的真实任务。临时 HOME 的测试链接没有执行真正的 Home 激活，
也没有验证目标用户权限、客户端配对、真实 agent turn、重启后会话、无登录启动、
Home 更新与回滚、运行代际的长期 GC 保留或其他现有服务的实机状态。

## 参考

- [uraj 固定包定义](https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guix/uraj/packages/llm.scm)。
- [Paseo v0.15.4：Codex 发现](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/agent/providers/codex-app-server-agent.ts)。
- [Paseo v0.15.4：听写默认与语音开关](https://github.com/getpaseo/paseo/blob/v0.15.4/packages/server/src/server/speech/speech-config-resolver.ts)。
