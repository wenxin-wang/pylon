# emacs

领域：emacs（[领域表](../README.md#areas)）。

维护 Emacs 的日常编辑体验与配置，包括键盘和鼠标操作、中文输入、中文分词、
Lisp 结构化编辑和 Clojure 开发环境。级别：能讲（explain）。

维护标准：人能说明按键如何成为编辑命令、选区如何建立和失效、输入法如何与命令
配合，以及配置怎样加载、更新和恢复。编辑方式和关键设计由人与 agent 一起选择；
以人在日常编辑中确认顺手为验收依据。

## 当前改进范围

先解决键位和中文输入、分词造成的不便，再继续 Clojure 开发环境与 Lisp 结构化编辑。
候选是适合人的模式编辑方案，或原生 Emacs 键位配合鼠标；Boon 与 God mode 是
当前讨论的重点，尚未选定替代 Meow 的包。agent 交互、批注和外观不在本阶段范围。

人使用图形 Emacs 和 fcitx5。当前最直接的输入困难是每次离开输入状态要手动关
输入法，回来又要手动打开；自动切换与恢复规则需要随候选编辑方式一起验证。

- [编辑方式比较](resources/emacs-editing.md)：home-row mods 的工作方式、Boon、
  God mode 与原生键位加鼠标的取舍，以及输入法和分词需要分别验证的行为。
- [issue #56](https://github.com/wenxin-wang/pylon/issues/56)：改进需求的起点。
- [uraj 的现有配置](https://github.com/wenxin-wang/uraj/tree/main/env/emacs)：
  Meow、smartparens、straight.el 等配置的当前来源。
- [uraj-migration](projects/261119-uraj-migration/README.md)：配置迁入的边界。

pylon 尚无 Emacs 安装或配置加载入口；现有配置仍由 uraj 管理。迁入哪些配置、
如何接入用户环境，以及 Emacs Lisp 与仓库实现语言规则的衔接，随具体实现讨论。
领域表尚未登记实现依赖；实际复用其他领域的实现时再核对依赖和级别。

## 影响范围

当前 pylon 的本领域内容是文档，不安装软件、写入用户的 Emacs 配置或启动服务。
已安装的 Emacs、输入法与用户数据继续由现有环境管理。

配置迁入时，用法手册须说明配置和包写入哪些目录、访问哪些文件与网络、是否启动
外部进程，以及停用和恢复旧配置的方法。输入法或键盘重映射若影响整个桌面，需要
单独确定范围并经人批准后部署；领域登记本身不授权主机修改。
