# Chinese Prose Before/After Examples

Six original before/after pairs showing recurring failure modes in substantive Chinese technical and analytical writing. Load alongside [SKILL.md](../SKILL.md) when drafting substantive Chinese prose or performing an editorial review.

## 1. Chatty setup and rhetorical questions → concrete input first

- **Before** (stacked rhetorical questions + premature overview):

  > 设想你让搜索服务列出日志里所有带 `ERROR` 的行号。它扫了一遍，只返回第 2、3 行。你翻到末尾一看，第 8 行明明也有。这时你大概会想，是不是该再查一次？如果接口每次只吐两条，调用方又凭什么知道后面还有没有？这一节我们就来动手写一个可靠的小工具……

- **After** (concrete input, exact expected output, one-line rule, then introduce the cap):

  > 下面是一段 5 行日志，要求按升序列出包含 `ERROR`（区分大小写）的行号，同一行命中多次只记一次：
  >
  > ```text
  > 1  start
  > 2  ERROR disk
  > 3  ERROR retry ERROR
  > 4  error ignored
  > 5  ERROR end
  > ```
  >
  > 本地扫描直接得到 `[2, 3, 5]`：`[i for i, line in enumerate(lines, 1) if "ERROR" in line]`。
  >
  > 现在把文件挪到远端服务，每次请求最多返回 2 个行号。查询第 1–5 行时，接口只回 `[2, 3]`，没有告诉调用方第 4–5 行是否还有命中。

## 2. Author interjection and translationese clauses → short sentences + concrete display + table

- **Before** (author aside + calqued English relative clauses):

  > 很有意思的是他最后的迟疑。把牵涉其中的两个模块分开，各自编写详尽的测试去验证它们是否兑现了各自向用户许下的承诺，两者都能通过。要把这件事写成一道回归测试，首先得有人替两位作者裁决一件他们单独工作时都无须面对的事。

- **After** (plain short sentences, concrete wrapped-line case, and a compact table):

  > 两个模块单独测试都没错，合在一起却起了冲突。一行大纲标题在窄窗口里折成两排：
  >
  > ```text
  > * TODO Read editor
  > history
  > ```
  >
  > 光标停在 `history` 末尾时，按 `Ctrl+A` 应当跳到哪里？大纲模块想跳过 `* TODO ` 停在 `Read` 前，折行模块想停在当前屏幕排的 `history` 前。同时启用两者后，实际绑定的命令如下：
  >
  > | 按键 | 预期动作 | 实际触发命令 |
  > | --- | --- | --- |
  > | `Ctrl+A` | 跳到标题正文开头 | 移到当前折行开头 |
  > | `Ctrl+E` | 跳到逻辑行尾 | 移到当前折行末尾 |

## 3. Jumping straight to abstract labels → unpack each inference step

Given three remarks heard after a weekend hands-on workshop (“下周我们还来”“讲义能发一份吗”“下个月能再帮我们带一场吗？还按上次合同价。”):

- **Before** (abstract labels without showing the reasoning):

  > 第一句说明日程表上有位置。第二句说明另一位大人愿意自己动手。第三句才开始回答能不能靠它维生。

- **After** (spell out what each remark actually tests and where uncertainty remains):

  > 第一句说明家长愿意带孩子再来一次。第二句说明对方想把讲义带回去自己试；只有他真的照着带过一次，才能知道脱离作者本人、光靠这份材料能不能跑通。第三句出自主办方，代表有复购意愿，但即使下个月如约付款，也不能证明明年还有稳定预算。

## 4. Play-by-play research log in body prose → key decision snapshot + compact table

- **Before** (turn-by-turn narrative drowning out the real tradeoff):

  > 第一轮花 2 买甲、花 2 买乙。第二轮花 4 升级，剩下的钱买不起货架上的两张丙和一张乙，于是三张一起冻住。第三轮拿到 6 块，刚好把冻住的三张全买下来。第四轮拿到 9 块，没有升级，花了 2 刷新、3 买丁、4 买两件经济道具……

- **After** (cut to the round-5 fork, compress setup into a state block and a 3-row table; keep full round-by-round logs in an appendix or `exp/`):

  > 第五轮只剩 2 块，买不起货架上两件各值 3 块的物品，方案选择直接花 2 块刷新，而不是冻结留到下轮。走到这个岔路前的关键铺垫如下：
  >
  > ```text
  > 商店 2 级 | 余款 2 | 刷新花费 2 | 赠牌计数 3/4
  > 货架：经济道具(3) | 目标牌(3) | 其余三张
  > ```
  >
  > | 阶段 | 资金去向 | 留给当前岔路的条件 |
  > | --- | --- | --- |
  > | 二至三 | 升二级后冻结三张低阶牌，次轮以 6 全买 | 留住两张待合成的核心牌 |
  > | 四 | 9 块未升三级，花 4 买两件每轮加钱道具，其余补牌并刷新 | 第五轮起每轮多 2 块 |
  > | 五前半 | 补齐核心牌并凑成一对辅助牌 | 余 2 块，距赠牌只差 1 次刷新 |
  >
  > 此时冻结虽能下轮买齐两件，却会清空本轮 3/4 的赠牌计数；卖牌凑钱又必须拆掉手里的核心牌或对子。花 2 块刷新一次，换一排新货加一张赠牌，是三者中代价最小的分支。

## 5. Suspense or clickbait heading → plain heading stating the mechanism

- **Before**: `02　九点钟，轮到谁读书`
- **After**: `02　课表怎样决定课程`

## 6. Stiff Chinese translations and compressed jargon → plain behavior + original English terms

Given a desktop runtime whose docs describe two launch modes (default exposes only module exports; debug exposes all internal functions for live redefinition in the interactive shell), a built-in frame debugger window that records each draw step for data inspection and step-by-step replay, a compiler that compiles itself (`self-hosting`), delimited continuations for control flow, and a condition system for error recovery:

- **Before** (opaque noun stacks and literal Chinese translations that hide what the system actually does):

  > 该系统主打双模式运行与渲染管线自省，底层采用自举编译器，靠界定续体实现控制流切换，遇到异常再交给条件系统接管。

- **After** (plain description of behavior, keeping established Chinese terms like "编译器" and using original English terms with a brief explanation on first mention for unfamiliar concepts):

  > 这个系统有两种启动模式：默认模式只开放模块导出的接口；调试模式把内部函数全部敞开，可以在交互式命令行（REPL）里直接替换正在运行的逻辑。内置调试窗会记录界面的每一步绘制操作，既能逐条查看数据，也能单步回放。
  >
  > 底层编译器已经能自己编译自己（`self-hosting`）。控制流切换靠 `delimited continuations`（把从当前位置到指定边界之间尚未完成的计算保存成值，需要时再恢复），出错时则交给 `condition system`（在退栈前由上层选择恢复策略，而不必直接中断退出）处理。
