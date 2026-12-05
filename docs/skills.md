# skills

领域：skills（[领域表](../README.md#areas)）。

把全局 skill、它们要的 hook 和人的偏好装给 Claude Code 和 Codex。

维护标准：获准来源的 `main` 上的全局 skill 和偏好在预定工具中可用，声明的 hook 装入
Claude Code；来源更新经过批准与盒子策略格式检查，获准 agent 策略能按盒导出完整快照。
更新只改受管链接、hook、快照与发布状态，已有的其他配置保持完整。
范围包括来源同步、生效前检查、链接和 hook 安装、每盒导出；项目 skill 由各仓库自行提供。

- **全局 skill**：来自一个或多个来源仓库的 `skills/<name>/`（里面有 `SKILL.md`）。
  每个来源有一份只跟 `main` 的检出，所以人在自己的工作副本里切分支，不会改变 agent
  读到的 skill。来源都是策略仓库，现在只有一个：agent-policy；来源列表在
  `src/python/pylon/skills.py` 的 `SOURCES`。
- **hook**：全局 skill 要工具在开工、压缩等时候跑它的脚本，就在自己目录里放一个
  `hooks.json`，格式和 Claude Code 配置里的 `"hooks"` 一样，Codex 的 `hooks.json` 也是这个
  格式。命令通过 `~/.agents/skills/<name>/` 跑脚本，两个工具都有这个链接。这个模块把它合并进
  `~/.claude/settings.json`：用户级的 hook 只能写在这个文件里。Codex 还没接：它要人在
  `/hooks` 里逐个信任、hook 一改就要重新信任，而且现在唯一要 hook 的 session-notes 有一半
  （压缩前提醒）在 Codex 里不起作用。
- **偏好**：策略仓库里的 `preferences.md`，链接成各工具的全局说明文件，每个 session
  都会加载。见 [agent-policy](projects/261120-agent-policy/README.md)。
- **项目 skill** 不归这个模块管：只在一个仓库里用的 skill 放在那个仓库的
  `.claude/skills/<name>/`，`.agents/skills` 是指向 `.claude/skills` 的符号链接。
  工具直接从当前检出的分支读取，随仓库分支变化。

级别：能管。

## 与 boxes 的分工

本领域负责确认来源获准、盒子策略格式有效，再构造本盒获准清单的 agent 策略快照；
[boxes](boxes.md)负责运行盒子、执行授权和收到通知后的对账。

- 批准与格式检查放在现有 `pylon-skills update`，两道都过才推进生效来源；失败保留
  上一版，不另建同步程序。格式校验与 boxes 共用一份实现，至少按 operate 维护，
  校验入口不要求先启动管理服务。
- 导出使用已核实的固定提交，记录清单与摘要，完整构造后再发布；受管入口冲突不覆盖
  本盒文件，缩小授权时同步清理不再获准内容，清理失败报告旧快照残留。
- 来源同步、批准检查和导出由本领域维护，boxes 负责盒子策略字段的执行语义与运行时
  复核。实际模块或命令依赖随接入登记在领域表，保持一份共享实现。

## 用法

当前正式命令提供来源快进与宿主链接、hook 安装。批准检查、盒子策略校验和每盒导出
仍待正式接入，其实现与验证见 [contained-agent-v2 TODO](projects/261126-contained-agent-v2/TODO.md)；
下面的 `update` 尚未执行这两道生效前检查。

```sh
bin/pylon-skills update   # 每个来源：第一次克隆，之后快进到 origin/main；再建好链接、写好 hook
bin/pylon-skills status   # 各检出在哪个提交，各工具目录里有哪些链接，各配置文件里有哪些 skill 的 hook
bin/pylon-skills remove   # 删掉所有链接（包括全局说明文件）和装的 hook，检出保留
```

从任何一份 pylon 检出运行都行，链接总是指向 `~/.local/share/agent-policies/<来源>`。
来源合并新的 skill 后跑一次 `update`；agent 新开的 session 才会读到。

测试：

```sh
PYTHONPATH=src/python python3 -m unittest discover -s test/python/pylon
```

## 影响范围

- **写哪些文件**：
  - `~/.local/share/agent-policies/<来源>`：每个来源的检出，只在 `main` 上快进。检出不在
    `main` 或有本地改动时，`update` 报错退出，不动它。
  - `~/.claude/skills/<name>`、`~/.agents/skills/<name>`：符号链接，指向某个检出里的
    `skills/<name>`。同名的东西如果不是这个模块建的链接，就跳过并报错，不覆盖；
    两个来源有同名 skill 时，两边都不链接，报错；来源里删掉的 skill，链接也删掉。
  - `~/.claude/CLAUDE.md`、`~/.codex/AGENTS.md`：符号链接，指向策略仓库的
    `preferences.md`。已有的文件不覆盖，跳过并报错；`preferences.md` 删掉后链接也删掉。
  - Claude Code 的配置：`~/.claude/settings.json`，和旁边所有 `settings.json.*` 变体。人用
    `settings.json` 链到其中一个来切换，所以链接本身不动，只顺着链接改真正的文件。只增删
    这个模块装的 hook：命令里跑的是 `~/.agents/skills/<name>/` 下的代码，而 `<name>` 是这个
    模块的链接，或者已经不存在（skill 删了，hook 跟着删）。别的 hook 和设置都不动。
    skill 声明的 hook，命令里要出现 `~/.agents/skills/<name>/`，模块靠它认 hook 归哪个 skill；
    这不算安全检查，人合并来源仓库的 PR 才是那一道。`hooks.json` 读不懂、或者命令里不是
    自己的路径：跳过并报错，这个 skill 已经装上的 hook 也会删掉。人手动贴进配置、跑这些
    skill 代码的 hook 也算这个模块的，`update` 会删掉，要加就写进 skill 的 `hooks.json`。
  - 内容有变才写：先把原文件复制到
    `~/.local/state/pylon/settings-backup/<时间>/<原文件的绝对路径>`，再写临时文件（先建成
    0600，写完再改成原文件的权限）、改名替换，中途出错不会留下半个文件。重写后的 JSON
    统一 2 格缩进，键的顺序不变。`<时间>` 目录是 0700，但里面的副本沿用原文件的权限
    （现在 644）；副本不会自动删。
  - 写不了的文件（只读、在 `/gnu/store` 里）、读不懂的文件、断掉的链接：跳过并报错；写不了
    的会打出它应有的 `"hooks"`，人可以手贴。
- **每个 session 都会读到什么**：全局 skill 的名字和描述，以及偏好全文。所以来源
  仓库的 `main` 上有什么，所有 agent 都会看到、照着做。来源仓库的改动要经人批准合并。
- **每个 session 都会跑什么**：skill 声明的 hook。`update` 之后，来源仓库 `main` 上的这些
  脚本在每个 Claude Code session 开工、压缩等时候自动运行，不经过 agent，用人的权限。
  审批也是那一道：人合并来源仓库的 PR。Claude Code 文档说会自己发现配置文件变了，已经开着的
  session 应该也会用上新的 hook，没实测；这里换文件是改名替换 `settings.json` 链接指向的
  那个文件，文档没说文件监视会不会看到。
- **网络**：`update` 用 `git` 通过 HTTPS 访问 `github.com`，只读。agent-policy 是私有的，
  靠 `gh` 配好的 git 凭据（`gh auth setup-git`）。
- **权限和秘密**：不用 sudo。会读、改上面那些配置文件，里面可能有 `env`（token 之类）；
  副本留在备份目录里，见上。
- **坏了会怎样**：所有 agent 新开的 session 同时受影响；已经开着的 session 不受影响，
  hook 除外，见上。
- **怎么关掉**：`bin/pylon-skills remove` 删掉所有链接和装的 hook；配置文件改坏了，把
  备份目录里的文件拷回原路径；要回到旧版本，在检出里
  `git checkout <提交>`，下次 `update` 会因为不在 `main` 而停下，直到人切回 `main`。
- **容器**：容器里要只读挂载 `~/.local/share/agent-policies`、`~/.agents`，用 Codex 的话还有
  `~/.codex`，否则链接是断的。

### 盒子接入的影响范围

以下是本领域承接的接入边界，随上述正式能力实现后适用；当前命令的行为仍以上面为准。

- **网络与身份。** 增加 GitHub API 读取与批准判定；身份只用于读取检查所需信息，不因
  同步或导出取得目标机 root 权限。
- **写入与数据。** 在已核实的固定来源上校验盒子策略，写每盒快照版本、发布链接、
  受管入口和更新状态；快照只含获准 agent 策略，不携带盒子策略、凭据或无关 Git 历史。
  本盒新增 skill 和用户文件由本盒维护，不被来源更新覆盖。
- **失败与残留。** 批准、格式、导出和清理失败分别报告，保留仍有效的上一版。
  撤销后的旧快照不能仅靠切换 `current` 链接视为已清理；残留明确交给 boxes 与人处理。
- **启停与恢复。** 通知 boxes 对账，不代执行 root 命令。定时同步和管理服务的身份、
  启停、恢复与残留处理须在实际部署时写入指南并实测；停止定时同步不会收回已发内容
  或停止正在运行的盒子，运行授权的撤销由 boxes 处理。

## 项目

- [contained-agent-v2](projects/261126-contained-agent-v2/README.md)：盒子策略生效前检查、
  每盒 agent 策略导出及与运行授权的衔接。
- [agent-policy](projects/261120-agent-policy/README.md)：来源策略与权限格式，权限接入随 v2 推进。

## 为什么不经 Guix

reconfigure 慢，skill 和偏好要合并后马上生效，所以直接用只跟 `main` 的 git 检出。
备选是单独一个 Guix profile，里面只装 skill：比 reconfigure 快，有代数能回退，
容器共享 store 时直接可见；代价是每次更新都要过一遍 Guix。容器需要时再看。
