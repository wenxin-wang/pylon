# store 产物原型核对（2026-12-01）

## 问题与范围

验证 agent 能否把一段命令的代码、解释器、模块、外部工具和数据准备好，让执行方使用
同一个 store 入口，不依赖 agent 的可写开发环境。人同意先用无副作用程序做最小原型。
实现位于 [`exp/store-artifact_20261201/`](../../../exp/store-artifact_20261201/)，
只读自带数据并输出 JSON。需要已有的 Git、Python 和 Guix，不新增模块或部署服务。

## 原型怎样连接代码与产物

- `run.py` 从指定 Git 提交导出固定的四个输入文件，不复制工作树；记录每个文件的
  SHA-256，生成含提交号的 `provenance.json`。
- `task.scm` 用 `local-file` 导入这些输入，用 `computed-file` 生成任务入口。入口的
  shebang 指向 Guix 的 Python，并使用 `-I`；模块和数据装在产物里，`cat` 使用确定的
  coreutils store 路径。Guile 只用于 Guix 构建定义，任务与检查逻辑用 Python。
- 检查脚本记录实际 Guix 程序、版本、channels 及其 hash、派生路径和产物路径；准备验证
  同一提交在不同目录得到相同派生，改动数据后派生不同。这里比较派生，不声称已做产物
  重构建的逐字节复现检查。
- 产物与派生分别用 `guix build --root` 保留；检查脚本查询登记的 GC roots 和运行时
  依赖闭包。产物建好后删除导出的源码目录，从空目录用空环境执行，再用假的 `PATH`、
  `PYTHONPATH`、`PYTHONHOME` 干扰；另做第二次独立调用。

源码导出和派生比较提供可复查的对应记录，**不构成特权执行器的来源认证**。产物里的
提交号只是元数据；执行器不能相信 agent 自报的提交或 store 路径。正式实现还需在可信
构建上下文中，从获批提交和锁定 channels 独立取得预期派生及产物，再匹配请求。该步骤
应在普通用户阶段进行，不让 root 求值 agent 提交的 Guix 构建代码。

## 当前取得的证据

3 项本地检查通过：

1. 临时 Git 仓库有未提交修改和未跟踪文件时，仍只导出选定提交的四个输入；再次导出
   的文件和来源记录相同。
2. 使用可写的本地测试副本验证 Python 入口：清空环境和干扰搜索路径所得结果相同，
   第二次调用可用，非法参数被拒绝。这个副本不是 Guix 构建产物。
3. 模拟构建命令失败时，检查脚本返回失败状态，保留完整 stderr，不报告 Guix 检查通过。

命令为 `python3 exp/store-artifact_20261201/selftest.py`。使用 store 中已有的
Guix 1.5.0-6.64d4de2 执行 `guix repl exp/store-artifact_20261201/task.scm`，构建定义加载
通过；加载不需要 daemon，也不验证依赖是否真的可构建。

真实 `guix build` 在 sandbox 外失败，完整错误为：

```text
guix build: error: failed to connect to `/var/guix/daemon-socket/socket': No such file or directory
```

会话只挂载了只读 store，没有主机 daemon socket。没有构建成功的任务产物，闭包查询、
GC root 登记及产物执行都尚未验证；真实盒内与宿主分别运行同一产物也仍待完成。

## 在主机运行

在包含本原型提交的 worktree 根目录，以普通用户执行。使用准备核对的 Guix channel
profile；无需 sudo。输出目录必须尚不存在。若 Guix 来自非默认 profile，可加
`--guix /absolute/path/to/guix`。

```sh
mkdir -p out
nohup python3 exp/store-artifact_20261201/run.py \
  --revision HEAD --output out/store-artifact-host \
  > out/store-artifact-host.log 2>&1 < /dev/null &
```

任务可能需要取得软件依赖，日志与状态持续写入磁盘，不依赖 agent session 存活。
查看进度与结果：

```sh
cat out/store-artifact-host/report.json
tail -n 30 out/store-artifact-host.log
```

`report.json` 的 `status` 为 `running`、`failed` 或 `passed`；`step` 指向当前或失败步骤，
各步骤的 stdout、stderr 及实际命令保存在同一输出目录。失败后保留目录，再次运行请换
一个输出目录。完整通过应有 7 项检查，其中包含源码变化、GC root、环境干扰与依赖闭包。
查看产物入口和来源时，使用报告内的 `artifact`、`derivation`、`source` 和 `channels.stdout`。
报告与日志可能含主机本地路径，先筛选再引用进公开文档。

`result` 和 `derivation-root` 是普通用户的临时 GC roots，测试后删除这两个链接即可释放
保留；脚本不执行 GC。正式审批等待期间应由盒内不能改写的执行器管理这些 roots。

## 还不能据此认定的事情

即使主机脚本通过，也只证明这个任务的打包与运行，不证明任意脚本的依赖都完整。
第二次调用仅说明产物可重复使用，没有实现操作授权、请求去重或撤销；`--label` 也不是
权限策略。代码、运行环境固定后，设备、服务状态、目标文件和秘密仍须作为外部输入
明确限定。手机审批、root 身份执行、真实部署任务及 System 激活均不在本次原型内。
