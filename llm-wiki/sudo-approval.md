---
description: WebAuthn 怎样绑定请求内容，以及静态审批页、URL fragment 和 ntfy 的边界
category: security
sources:
  - https://www.w3.org/TR/webauthn-3/#sctn-verifying-assertion
  - https://www.w3.org/TR/webauthn-3/#sctn-code-injection
  - https://www.rfc-editor.org/rfc/rfc3986#section-3.5
  - https://docs.ntfy.sh/publish/#limitations
  - https://www.freedesktop.org/software/polkit/docs/latest/polkit.8.html
  - https://git-scm.com/docs/git-archive
  - https://codeberg.org/guix/guix/src/commit/b5a4d619c848bd00cbeec9d27d045112636881aa/guix/gexp.scm#L692-L717
  - https://guix.gnu.org/manual/en/html_node/Substitute-Authentication.html
  - https://guix.gnu.org/manual/en/html_node/Invoking-guix-daemon.html
  - https://guix.gnu.org/manual/en/html_node/Invoking-guix-challenge.html
  - https://codeberg.org/guix/guix/src/commit/64d4de2a920445e5992f020e56490f5fcbdbba7c/guix/gexp.scm
  - https://codeberg.org/guix/guix/src/commit/64d4de2a920445e5992f020e56490f5fcbdbba7c/guix/scripts/build.scm
  - https://guix.gnu.org/manual/en/html_node/Invoking-guix-gc.html
  - https://docs.python.org/3/using/cmdline.html#cmdoption-I
  - https://www.sudo.ws/docs/man/1.9.14/sudoers.man.pdf
  - https://man.openbsd.org/sshd
  - https://codeberg.org/guix/guix/src/commit/a22ac73df32103f8fd217937ff370b0cb0472e8b/guix/scripts/gc.scm
  - https://codeberg.org/guix/guix/src/commit/a22ac73df32103f8fd217937ff370b0cb0472e8b/guix/store/roots.scm
  - https://codeberg.org/guix/guix/src/commit/a22ac73df32103f8fd217937ff370b0cb0472e8b/guix/remote-procedures.scm
checked: 2026-12-02
---

# WebAuthn 请求签名与通知中转

## 请求绑定和页面可信性

WebAuthn assertion 的签名覆盖 `authenticatorData` 与 `SHA-256(clientDataJSON)`；
`clientDataJSON` 含 challenge 和 origin。把固定请求字节的 hash 用作 challenge，能把
有效签名绑定到这些字节。验签要按 [W3C 的完整步骤][verify]核对 credential、challenge、
origin、RP ID 和用户在场、用户验证等条件，不能只验证密码学签名。

设计含义（推论）：一次执行请求要包含不可重复的随机标识，执行方还要管理有效期与
一次性消费；需要重复执行时，可签名批准范围明确的授权，再逐次核对独立执行请求。
不能用重放旧请求表示一次新的执行。执行环境和脚本如果不在绑定内容中，签名也不会固定它们。

[W3C 的代码注入讨论][injection]指出，同一凭据作用域内的恶意页面代码会破坏 WebAuthn
的保证。用于审批时，页面显示的内容与 challenge 必须一致；验签成功本身不证明页面
向人正确展示了请求。凭据使用专用 RP ID，并严格核对预期 origin。

## URL fragment 与 ntfy

[RFC 3986 §3.5][fragment]规定，fragment 在取资源前与 URI 分离。页面 HTTP 请求不会
携带它，但页面脚本能读取，承载完整 URL 的通知中转也能看到；它不是加密。

[ntfy 发布文档][ntfy]给出消息正文上限 4096 字节，超过时按附件处理。这不能用来推断
`click` 或 action URL 的最大长度；长审批链接需要另测通知服务、手机 app 和浏览器。
通道能传签名不等于能可靠送达通知，两者应分别验证。

## 临时授权的缓存粒度

[polkit 的规则文档][polkit]明确提醒，`AUTH_SELF_KEEP`、`AUTH_ADMIN_KEEP` 对相同
subject 与 action 的缓存可能在传入变量变化后继续放行。依赖变量限权的规则不应直接
使用这种缓存。设计含义（推论）：按资源、参数限定的重复授权必须逐次检查完整范围，
不能仅缓存“这个调用者刚批准过此动作”。这条约束不要求使用 polkit 实现。

## 代码版本与执行环境

[Git archive][archive]可按指定 tree 或 commit 导出文件。设计含义（推论）：它能提供
审批绑定的那份源代码，不能重建解释器、已安装依赖、未提交输入和运行中状态。代码 hash
固定了哪些字节，不证明构建产物来自这些源码，也不证明在另一个环境中可执行。

Guix 的 [`program-file`][gexp]把 gexp 表示为可执行 store 对象，编译时调用
`gexp->script` 并指定 Guile 与模块路径。它提供固定代码和软件依赖引用的机制；运行时
需要的模块和外部工具仍须显式纳入构建定义。设计含义（推论）：可把程序及软件环境
准备成固定 store 入口，但可变目标文件、设备和服务状态仍属于外部输入；store 路径
本身也不证明产物来自某份获批源码。此处仅核对机制与源码，未做任务打包实测。

Guix 手册的 Substitute Authentication、Invoking guix-daemon 与 Invoking guix challenge
区分了替代品签名认证、隔离构建与独立构建结果比较。已在本地 Guix 1.5.0-6.64d4de2 的
随附手册核对，网络手册抓取被拒绝：构建过程使用受限的文件系统和构建用户；这一环境
不自动延续到产物的普通执行。替代品认证依赖受信公钥；独立重构建可比较内容，不能由
“store 路径匹配”推导已独立核实所有源码与产物。

设计含义（推论）：可信来源链需要固定源码、构建定义和其余输入，并信任实际构建与
接受替代品的路径。它仍不能说明程序在任意主机状态下的行为。运行时配置、可加载代码、
文件系统与服务状态需要另外定义边界；记录命令与返回码不等于记录全部输入或副作用。

Guix 1.5.0-6.64d4de2 的 `local-file` 将显式本地输入导入 store，`computed-file` 表示由
gexp 构建的产物。`guix build --derivations --root=FILE` 为派生登记 root，普通构建的
`--root` 则保留产物；两种分支都调用 `register-root`。`guix gc --requisites` 查询运行时
引用闭包。此处核对了已安装的 Guix 源码与随附手册。比较派生身份和重构建后比较产物
字节，是两项不同检查。

Guix `a22ac73` 的 `guix gc --list-roots` 在客户端枚举 gcroots 和 profiles 目录；只挂载
daemon socket 而看不到主机 gcroots 目录时，可能漏掉已登记的 root。`(guix store)` 的
`find-roots` 则查询 daemon，返回 root／target 对。核验时精确匹配二者，普通链接的存在
不等于已登记。源码核对与真实 daemon 实测一致：已登记 root 可以查到，指向同一产物的
未登记链接不在结果中。该查询可能清理失效的间接 root 链接；无需为核验执行 store GC。

[Python 的 `-I`][python-isolated] 忽略 `PYTHON*` 环境变量，并将脚本目录和用户
site-packages 排除出模块搜索路径。设计含义（推论）：store 中的 Python 入口可使用
绝对解释器路径和 `-I`，再显式加入自身不可变模块目录；外部工具也要使用确定路径。
这样减少对调用者环境的依赖，不会自动限制程序能访问的文件、设备或网络。

## sudo 缓存与授权期限

sudoers 官方手册区分身份验证缓存的 `timestamp_timeout` 与缓存粒度 `timestamp_type`；
缓存可按终端、父进程或用户共享，不能假定一次批准自然对应一个盒子或一条 SSH 连接。
手册的 Security Notes 也指出，获准程序可启动其他程序，`sudo ALL` 能取得 root shell。

设计含义（推论）：审批后端自定义的截止时间与撤销，必须覆盖目标机实际的 sudo 检查
路径，不能被另一层身份验证缓存绕过；到期不等于已取得的 root 权限、进程和系统改动
自动消失。“仅用于排错”在授予通用 root 权限时是工作约定，不是 sudo 能强制的语义边界。
sudo 调用日志也不自动完整记录该程序后续启动的全部动作。

## SSH 的执行位置

OpenSSH 的 `sshd(8)` 说明，认证后由服务端运行登录用户的 shell 或指定命令，命令通过
该用户的登录 shell 执行；客户端取得服务端程序的退出状态。SSH 登录本身不等于 root。
设计含义（推论）：同一执行通道也可指向客户端所在机器上的 sshd；在其登录会话里调用
sudo 时，提权发生在 sshd 所在系统，仍须通过该系统的 sudo 策略和身份验证。

[verify]: https://www.w3.org/TR/webauthn-3/#sctn-verifying-assertion
[injection]: https://www.w3.org/TR/webauthn-3/#sctn-code-injection
[fragment]: https://www.rfc-editor.org/rfc/rfc3986#section-3.5
[ntfy]: https://docs.ntfy.sh/publish/#limitations
[polkit]: https://www.freedesktop.org/software/polkit/docs/latest/polkit.8.html
[archive]: https://git-scm.com/docs/git-archive
[gexp]: https://codeberg.org/guix/guix/src/commit/b5a4d619c848bd00cbeec9d27d045112636881aa/guix/gexp.scm#L692-L717
[python-isolated]: https://docs.python.org/3/using/cmdline.html#cmdoption-I
