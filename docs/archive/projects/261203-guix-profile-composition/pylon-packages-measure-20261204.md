# Pylon 包模块迁移与检查

结论：首例所需 Codex、Paseo 包定义与 Chromium wrapper helper 已迁入 pylon，
可以用只含 Guix、Nonguix 的锁定环境构建。Home 构建与临时 HOME 检查通过，
不再要求 uraj clone 或 import uraj 模块。当前维护登记与后续验收见 [TODO](TODO.md)。

## 来源与改动

- [包模块](../../../../src/guix/pylon/packages/llm.scm)及
  [wrapper helper](../../../../src/guix/pylon/packages/chromium-binary.scm)迁自公开
  [uraj `1e434fd`](https://github.com/wenxin-wang/uraj/tree/1e434fd433fb872225f2d20cca9df174ff278d77)。
  保留来源、版权和 MIT 许可说明，只迁首例使用的两个包和必要 helper。
- Codex 在本仓库直接声明版本 0.163.0、官方 musl 发行包及匹配 Code Mode helper 的
  哈希，使用 copy-build-system 安装两个静态程序，不继承 PantherX 的包。
  主程序版本和哈希另与 PantherX
  [`bc770b7`](https://codeberg.org/gofranz/panther/src/commit/bc770b7db89c75137e100dd5a588a875366225d8/px/packages/tools.scm)
  的公开定义核对，包定义本身由 pylon 维护。
- Paseo 保持 0.15.4，继续重打包官方 deb；沿用必要的 ELF 与 wrapper 修正，把 `procps`
  传播依赖放进包定义。Home 直接选择 `paseo`，不再声明修补用的继承包。
- [锁文件](../../../../env/guix/channels-lock.scm)只含 Guix `a22ac73`、Nonguix
  `47c20df`。移除原实验锁文件；不需要 PantherX、Shikanox 或其他旧 channel。
- 验证脚本直接加载 `src/guix`，记录本仓库构建输入的 SHA-256；删去
  `--uraj-source`、导出旧模块和旧 repo 路径的逻辑。包模块及锁文件不引用 `exp/`。

## 实测

从 pylon 根目录执行：

```sh
python3 exp/261203-guix-profile-composition/run.py \
  --time-machine --output /tmp/pylon-local-home-check
```

Guix time-machine 实际生成并使用两个 channel 的环境，输出与锁文件一致。此环境
构建了本仓库包定义及 Home，产物为
`/gnu/store/ih36q8vnnm1mg66zhr2gjyqhk19jsv19-home`，报告为 `passed`。

检查通过：

- CLI 输出 `codex-cli 0.163.0`、`0.15.4`；存在匹配的 Code Mode helper。
- 调用者 PATH 和应用目录不可用时，入口仍明确选择本 Home 的程序和证书路径；
  临时 HOME 中 Git 初始化成功，缺少 Home 时明确失败。
- 私有 Unix socket 上 daemon 可连接，Codex provider 为 `available`。诊断中的 PATH、
  shell 和 Codex resolved path 均指向此次 Home 代际，模型列表可读取。
- terminal worker 启动；已有可写配置保留；SIGTERM 正常退出，状态码 0。
- 未配对或登录、没有 Codex `auth.json`，没有后台语音模型下载。

另直接执行 `guix time-machine -C env/guix/channels-lock.scm -- build -L src/guix`，
分别用 `-e '(@ (pylon packages llm) codex)'` 和
`-e '(@ (pylon packages llm) paseo)'` 选包，两个包均成功返回 store 产物；
这条使用路径不读取 Home 原型或实验 helper。

本轮 channel 环境准备、包与 Home 构建、GC root 登记耗时 85.41 秒，连同运行检查共
99.25 秒。复用了既有 store，只表示本轮操作时间，不用于评价迁移前后的性能。

## 限制

尚未执行 Home 激活或目标账号部署，没有真实 agent turn、客户端配对、开机启动、
更新与回滚的实机证据。只验证 x86_64-linux；Paseo GUI、SSH、实际 HTTPS 请求和
Code Mode 真实任务也未验证。上游程序版本未在这次迁移中更新。
