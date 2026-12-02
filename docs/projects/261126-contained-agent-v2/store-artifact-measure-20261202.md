# store 产物真实构建实测（2026-12-02）

## 范围与结论

人关闭命令沙箱后，当前会话能直接连接既有 Guix daemon。对无副作用打包原型运行完整
检查，7 项通过：真实 store 产物可脱离导出的源码目录与调用者环境执行，派生及产物的
GC roots 已由 daemon 核实，依赖闭包包含解释器和外部工具。

本次只补齐打包实验的证据，不改变 v2 的 SSH＋sudo 方案。没有修改主机配置、调用 sudo
或部署服务；未运行 store 垃圾回收。

## 实测输入与结果

| 项目 | 实测值 |
|---|---|
| 输入与检查代码提交 | `4474f7e396a5bb624dc4348c2fb731e1932b426b` |
| Guix 提交 | `a22ac73df32103f8fd217937ff370b0cb0472e8b` |
| channels 文件 SHA-256 | `4cfc6717d082652f2546b089d46e62c3648077f3d272d199815d8e53bbf342dd` |
| 派生 | `/gnu/store/yv0ykr0kvv6ixynb7zy2sqyh94i9m6yb-store-task-probe.drv` |
| 产物 | `/gnu/store/rj0dkrwr9ghqabk4cn944cf6vbrwnaa6-store-task-probe` |
| Python | `3.12.12` |
| 外部工具 | coreutils `9.1` 的 `cat` |
| 最终报告 | `status: passed`，7 项检查 |

检查命令：

```sh
python3 exp/store-artifact_20261201/run.py \
  --revision 4474f7e396a5bb624dc4348c2fb731e1932b426b \
  --output out/store-artifact-20261202T222845681042Z
```

实际运行使用当时 PATH 中 Guix 的绝对路径，并脱离终端运行；实际命令保存在输出目录的
`commands.jsonl`。报告、channels 和每一步完整 stdout、stderr 均留在该目录。
重跑需用包含该提交的检出和新的输出目录；不同 channels 可能得到不同派生和产物。

7 项已验证的行为：

1. 同一提交在另一个目录导出，得到相同派生。
2. 改动输入数据后，派生改变。
3. `result` 与 `derivation-root` 的链接目标正确，daemon 返回对应的 root／target 对。
4. 删除源码导出后，从临时目录、空环境运行 store 入口，得到预期 JSON。
5. 注入假的 `PATH`、Python 模块、`PYTHONPATH`、`PYTHONHOME` 和 HOME，结果仍相同。
6. 同一产物的第二次独立调用得到预期结果。
7. 依赖闭包共有 21 个 store 对象，包含该产物、Python 与 `cat`。

3 项本地检查也通过。额外反例：创建指向同一真实产物、但未登记的普通符号链接，
`roots.scm` 返回 1；查询两个已登记 root 返回 0。检查不会只凭链接存在就认定登记成功。

## 首次运行发现的检查问题

首次真实构建已成功，但旧脚本停在 `result is missing from registered GC roots`。
完整日志保存在 `out/store-artifact-20261202T222525784079Z/`。

**源码核对与实测一致：** `guix gc --list-roots` 扫描客户端可见的 gcroots 和 profiles
目录，不通过 daemon 查询。当前会话没有主机的 `/var/guix/gcroots`，因此漏掉已由
`guix build --root` 登记的两个 root。

修正为通过 `(guix store)` 的 `find-roots` 向 daemon 查询，由 `roots.scm` 精确匹配
指定 root 的路径及 target；只输出本次请求的两项。该查询可能顺带清理失效的间接 root
链接，本次观察到了这一行为；它没有删除 store 产物。

## 保留与边界

最终输出目录中的 `result`、`derivation-root` 暂时保留产物和派生；复查完成后可删除这
两个链接。首次失败目录里的同名链接也可在不再需要时删除，无须运行 GC。

本次执行发生在当前会话，并未分别进入真实 v2 盒子与宿主测试。没有完成独立重构建的
字节比较、获批 PR 的可信来源认证、运行时文件系统隔离或操作授权。闭包与空环境运行
也不证明任意脚本的依赖完整或行为安全。实验不作为 v2 当前实现、验收的前置。

## 参考

- [Guix gc 命令](https://codeberg.org/guix/guix/src/commit/a22ac73df32103f8fd217937ff370b0cb0472e8b/guix/scripts/gc.scm)和
  [客户端 root 枚举](https://codeberg.org/guix/guix/src/commit/a22ac73df32103f8fd217937ff370b0cb0472e8b/guix/store/roots.scm)：在当前安装源码中核对。
- [daemon 查询接口](https://codeberg.org/guix/guix/src/commit/a22ac73df32103f8fd217937ff370b0cb0472e8b/guix/remote-procedures.scm)：`find-roots` 返回 root／target 对。
