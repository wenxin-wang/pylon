# Paseo 与 channel 锁文件更新检查

结论：Paseo 从 0.15.4 更新到 0.19.1，Guix/Nonguix 换用经过配对查询的较新提交。
包独立构建、精简 Home 构建与临时 HOME 检查通过。没有激活或部署目标用户环境。
当前进度仍见 [TODO](TODO.md)。

## 版本与来源

- Paseo 采用检查时的[最新稳定版 0.19.1](https://github.com/getpaseo/paseo/releases/tag/v0.19.1)，
  发布于 12/03。官方 `Paseo-0.19.1-amd64.deb` 的 SHA-256 为
  `37240e78f15aa8dca01ad75763c3210a10c3538b3b94adf0ffe3a12a0cc9d29b`；
  下载后的值与 GitHub release asset digest 一致。Guix base32 为
  `16yjr462m8g3zzqav51vid9w640a471n6myp3ahdra2sy5w0w91p`。
- 检查 deb 内的原生模块与 CLI 布局，现有 wrapper-plan 中的文件仍存在；本轮无需改
  ELF/helper 修正或新增运行依赖。Codex 保持 0.163.0 及匹配的 Code Mode helper。
- Guix 从 `a22ac73` 更新至 `75f5915409a6343ce3d0803d2d469fe3b7aad2ff`；Nonguix
  从 `47c20df` 更新至 `c34986e6b23c50844cf7153596322a1e89714640`。
  两个旧提交均为新提交的祖先；新 Guix 提交为 12/03，新 Nonguix 提交为 12/01。
  旧 Guix 镜像获取时报新提交不存在，改用官方 Codeberg 仓库，保留两个 channel 的
  introduction 与签名指纹；Guix time-machine 的认证通过。

## 查询与选择

[Toys 的 Paseo 查询](https://toys.whereis.social/api/packages?search=paseo&page=1&limit=20)
返回 `[]`，同一接口查询 `hello`、`codex` 可返回包。只说明当前索引未找到 Paseo，
不据此断言所有公开 channel 都没有定义；本例继续使用 Pylon 自有包。

向 [guix-pull-ready](https://github.com/whhone/guix-pull-ready) 查询 x86_64-linux、
`additional_channels=nonguix`，包列表为
`bash,coreutils,git,nss-certs,procps,util-linux,python,paseo,codex`。
返回上述提交，Guix evaluation 为 2224728，Nonguix evaluation 为 14166；两个提交
与 [Nonguix CI 的 checkouts](https://cuirass.nonguix.org/eval/14166) 一致。
返回文件明确标记 `Skipped local: paseo codex`，因此仍需实际构建本例的完整 Home。

## 构建与运行

在 Pylon 根目录执行：

```sh
python3 exp/261203-guix-profile-composition/run.py \
  --time-machine --output /tmp/pylon-paseo-019-official
```

报告为 `passed`，Home 产物为
`/gnu/store/yg9v82sy151vmkzxa2iqnx5km6x4cwwz-home`，Paseo 产物为
`/gnu/store/s782ian49j7myqang55svx2j6pc4zpxn-paseo-0.19.1`。
报告中的两个 channel 提交与锁文件完全一致，全部检查通过：

- CLI 输出 `codex-cli 0.163.0`、`0.19.1`，Code Mode helper 存在。
- 调用者 PATH 与应用目录不可用时仍选择本 Home 的程序、证书与状态路径；
  Git 初始化成功，缺少 Home 时明确失败。
- 私有 Unix socket 上 daemon 可连接，Codex provider 为 `available`，诊断中的
  resolved path 指向此次 Home 代际；terminal worker 启动。
- 已有可写配置保留，SIGTERM 退出码为 0；没有配对、Codex 登录或后台语音模型下载。

另用[领域入口的独立构建命令](../../../guix-packages.md#构建与使用)选出两个包，均返回
store 路径，不读取实验目录。构建后执行[原型用法的完整 Home dry-run](../../../guix-packages/home-check-guide.md#构建并检查)，
成功且没有待构建输出；这是缓存已热的结果，不能当作全部软件有 substitutes 的证据。
实际 Home 构建日志记录了 110 个 substitute 下载，以及 Paseo 和 Home 等本地产物构建。

成功这轮准备锁定 Guix、构建与登记 GC root 共 700.47 秒，含运行检查共 714.24 秒。
这包含首次获取官方 Guix 仓库历史；上游 deb 已提前下载并校验，其他既有 store 内容
也有复用。这不是从空缓存重建的耗时，不用于更新前后的性能比较。

## 限制

只验证 x86_64-linux。未测试 Paseo GUI、目标账号的 Home 激活、真实 agent turn、
配对、开机启动、更新与回滚，也没有验证实际 HTTPS/SSH 或 Code Mode 真实任务。
此次更新验证构建和启动兼容性，未改变项目的目标用户部署验收范围。
