# 独立服务账号的系统启动接入

领域：[guix-packages](../guix-packages.md)。本指南说明软件包使用方怎样接入宿主服务；
账号、权限和宿主部署仍由部署侧负责。
本例适用于不承载交互桌面的独立服务账号。跨主机统一用户服务、常驻用户 Shepherd
与桌面会话的取舍见[环境组合的推广边界](../resources/guix-environment-composition.md#跨主机的服务归属)。

## 宿主只接运行入口

宿主先提供账号、HOME、网络及所需设备权限。目标用户独立部署 Home、配置应用并
完成登录；不把 Home 声明或它的软件包派生加入 System。

宿主的 System Shepherd 服务需要以下设置：

| 项目 | 要求 |
|---|---|
| 服务名 | 独立名称，避免覆盖既有 Paseo 服务 |
| 运行身份 | 明确普通用户、主组、HOME 和工作目录，运行程序不使用 root 身份 |
| 启动命令 | 目标用户部署的 `~/.local/state/pylon/start-paseo.sh` 的绝对路径 |
| 启动顺序 | 账号、用户文件系统及网络服务就绪；不依赖其他用户的 Home 激活 |
| 进程管理 | 前台执行，开机自动启动，异常退出后自动重启，停止时终止该服务的进程组 |
| 初始环境 | 显式提供 HOME 和宿主基础 PATH；应用环境由 `paseo-home` 选择 |
| 日志 | 系统服务错误写管理员指定的 `/var/log/` 文件；应用启动输出留目标用户目录 |

启动脚本先解析当前 Home 并登记运行代际的 GC root，再调用
`~/.local/bin/paseo-home … paseo daemon run`。GC 登记脚本可以从已验证的
[`register-root.scm`](../../src/guix/pylon/register-root.scm)部署到
`~/.local/state/pylon/register-root.scm`，由宿主已有 Guix 执行；启动时不运行
`guix time-machine`、获取 channel 或构建 Home，也不要求源码检出留在启动目录。
保留正在使用的 root，旧代际在对应进程停止后再核对、释放。

缺少 Home、必要程序或启动文件时报告错误，不借用其他用户的环境。服务启用自动
重启，连续启动失败还会受 Shepherd 的重启限制；修好运行条件后由管理员重新启动。

## 接管与维护

首次加入宿主服务需要一次 System 部署。先构建、预演并核对变更范围，记录原系统、
目标 Home、配对身份、配置与登录文件哈希、会话 ID，以及既有服务的进程与启动时间。
等目标用户的任务空闲，停止原手动进程，再让 System Shepherd 启动服务，避免双重管理。
System 部署可能执行既有激活步骤，须记录其实际范围；不能据此声称其他用户的 Home
没有被激活。

以 root 执行 System 激活时明确使用 `umask 022`；Guix 的复制步骤会继承调用者的
umask，`077` 会令 `/etc/hosts` 和系统 SSH 公钥文件失去普通用户的读取权限。
私有部署记录可单独用 `0700` 目录、`0600` 文件保护，不能把这一限制继承给系统
激活程序。应用服务自身仍可以使用 `077`，保护它以普通用户创建的状态文件。

在宿主上由管理员执行，将 `SERVICE` 换成部署侧确定的名称：

```sh
sudo herd status SERVICE
sudo herd stop SERVICE
sudo herd start SERVICE
```

目标用户仍用应用命令查看连接与 provider：

```sh
~/.local/bin/paseo-home paseo daemon status --json
~/.local/bin/paseo-home paseo provider diagnostic codex --json
```

托管期间由 Shepherd 控制起停。`paseo daemon stop` 会触发自动重启，不能用于维护
停机。更新或回滚时，管理员先停服务，目标用户再执行自己的 Home 操作，最后管理员
启动服务，核对 worker 使用的新代际。后续软件维护不需要重新部署 System。
Home 回滚不回滚会话、登录和工作仓库。

撤销开机接入时，由管理员从宿主声明移除服务并重新部署。保留独立 Home、可变数据
和部署记录；需要恢复手动启动时，先确认系统服务已经停止且不会再次自动拉起。

## 验收

核对新系统的启动配置包含服务且启用自动启动，并实际验证在该用户没有登录会话时
启动、停止和再次启动。核对运行 UID、父进程、Home 代际、连接、provider、会话与
长期身份保留，以及既有服务是否变化。SSH 断开后服务应继续运行。

检查启动配置和无登录启停不能替代整机冷启动。只有实际重启宿主并验证后，才记录
整机重启验收通过；否则明确留下这一项限制。首例证据见
[归档 TODO](../archive/projects/261203-guix-profile-composition/TODO.md#首例验收汇总)；
实际冷启动留待部署侧下次正常重启时验证，结果记在新的部署记录中。
