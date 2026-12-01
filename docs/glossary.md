# 术语表

一个东西只有一个名字，一个名字只指一个东西。新词先在这里登记再用；
编号前必须带语义名。中文文档用中文名，英文文档用英文名，二者都登记。
代码标识符跟着术语走。

## 工作方式

| 术语 | 含义 |
|---|---|
| 人（the human） | 本仓库的主人，审阅并合并 PR。文档里不用“我”指人，也不用“我”指 agent |
| agent | 写代码和文档的 AI，不论哪个工具、哪个 session |
| agent 协作（agent collaboration） | agent 之间分工、交接和审查彼此工作的过程 |
| space | 人自己写的笔记本（org mode）。agent 只读，不写。例：garden |
| workshop | 由 agent 推进、人审阅的仓库，按 workshop skill（一个全局 skill）的约定运作，自己的 `AGENTS.md` 写必须时刻成立的规则。有没有代码都算。pylon 是一个 workshop |
| skill | 给 agent 的一份说明，一个目录，里面有 `SKILL.md` |
| 全局 skill（global skill） | 所有 session 都能用的 skill，来自一个或多个策略仓库的 `skills/<name>/`，由 skills 模块装给各工具。现在只有 agent-policy 一个 |
| 项目 skill（project skill） | 只在某个仓库里用的 skill，放在那个仓库的 `.claude/skills/`、`.agents/skills/`，工具自己会读，不用安装 |
| llm-wiki | workshop 下的 `llm-wiki/`，放 agent 关心、人不关心的知识和素材 |
| 反思（reflection） | agent 定期回顾一段时间里的工作，把值得留下的东西整理成 PR 交给人审，由定时器触发 |
| recap | agent 每天（日 recap）或每周（周 recap）把人做过的工作总结给人读；不是 PR，和反思读同一批会话记录。还没做，见 reflection 项目第 6 步 |
| session 笔记（session notes） | 一个 session 的待办，放在宿主上，不属于哪个 workshop |
| 策略仓库（policy repo） | 私有的 `agent-policy` 仓库：全局的常驻指令、全局 skill 和 contained-agent 的权限策略。放数据，以及全局 skill 带的脚本；不是 workshop；格式由 pylon 里读它的代码定义 |
| 模块表（module table） | `README.md` 里的模块表：有哪些模块、级别、依赖、入口。上限一页。改它要人点头 |
| 模块（module） | 模块表上登记的一块功能；也是 `docs/<module>.md` 的名字和 PR topic |
| 级别（level） | 人需要懂一个模块到什么程度：能用、能管、能讲。顺着依赖往下传 |
| 能用（use） | 知道它存在、干什么、怎么用 |
| 能管（operate） | 还知道它碰什么、坏了会怎样、怎么关掉 |
| 能讲（explain） | 懂设计本身和关键决定 |
| 影响范围（blast radius） | 一个模块碰到的权限、秘密、网络和主机，坏了会怎样，怎么关掉。写在 `docs/<module>.md` |
| 子项目（project） | `docs/projects/<yymmdd>-<project>/` 下推进的一件事 |
| 预期结果（expected outcome） | 一个阶段结束后，谁能做什么、什么问题得到解决，或获得什么可用于决定的结论；定义在子项目 `README.md` |
| 验收标准（acceptance criteria） | 判断预期结果是否达到的可观察条件；定义在子项目 `README.md`，已取得的证据和进度记在 `TODO.md` |
| 优先顺序（priority order） | workshop 内跨子项目、当前要推进的预期结果的先后及取舍；唯一来源是 `docs/priorities.md` |
| 状态（status） | 子项目 `TODO.md` 标题下的第一行，三选一：进行中；等人（要定什么）；挂起（原因） |
| 步（step） | 子项目 `TODO.md` 里的一条，带编号和语义名 |
| 交接（handoff） | `step-<n>-handoff.md`，第 n 步交给下一个 session 的文档 |
| 活文档（living doc） | 描述现状、随时改的文档：术语表、优先顺序、模块入口、guide |
| 用法手册（guide） | `docs/<module>/<topic>-guide.md`，不带日期，描述 `main` 上的现状 |
| 设计文档（design doc） | 子项目里的 `<topic>-design.md`，项目进行中可以改，随项目归档 |
| 记录（record） | 子项目里的 `<topic>-<kind>-<yyyymmdd>.md`，一次发生过的事，写完不改 |

## 仓库

| 术语 | 含义 |
|---|---|
| pylon | 本仓库，公开的 workshop |
| uraj | `wenxin-wang/uraj`，pylon 的前身，模块逐个迁到 pylon 后退役 |
| garden | `wenxin-wang/garden`，人的公开笔记和主页（原名 pylon），一个 space |
| sketchpad | `wenxin-wang/sketchpad`，重新开始的个人作品仓库；原名 khalis，旧内容保留在 `khalis-deprecated` 分支 |

## 知识检索

| 术语 | 含义 |
|---|---|
| 标签（tag） | 附在资料上的标记，供检索或组合浏览；一份资料可以有多个标签 |
| 受控词表（controlled vocabulary） | 在一个检索范围内维护的一组标签及其定义，统一同义词、语言和词形 |

## contained-agent-v2

| 术语 | 含义 |
|---|---|
| 盒子（box） | agent 工作的地方：一个长期存在的容器，coding agent 和它用的 Podman 都在里面，每个盒子对应一件事 |
| 路线 C（route C） | 每个盒子跑自己的 Paseo daemon，主机 daemon 用 Paseo 自带的 connected hosts 连各盒子，app 只和主机 daemon 配对 |
| 盒子管理服务（box manager） | 主机上用户级的服务，起停盒子，在运行中给盒子加、撤授权（挂载、网络规则、设备、凭据） |
| 审批通道（approval channel） | 人在盒外查看请求并批准或拒绝的通道；手机批准用 passkey 签名绑定请求内容，通知本身不算批准 |
| 特权执行器（privileged executor） | 主机上负责验签并以 root 执行获批快照的程序；与用户级的盒子管理服务分开 |
| 执行快照（execution snapshot） | 审批绑定的固定代码和软件依赖、入口、参数及外部输入约束；store 产物可表达其中的代码和软件依赖，不自动包含运行时文件系统与主机状态 |
| store 产物（store artifact） | Guix 构建或导入到 `/gnu/store` 的对象，以固定路径标识；任务产物可提供执行入口并引用所需软件依赖 |
| 依赖闭包（dependency closure） | 一个 store 产物及它直接、间接引用的全部 store 对象 |
| 能力（capability） | 可供人查看和请求的已知操作定义，说明用途、实现、参数和允许的审批方式；有定义不等于某个盒子已获授权 |
| 操作授权（operation grant） | 人批准某个盒子在指定主机、资源、参数和有效期内执行操作的许可，可覆盖多次独立执行请求 |
| 盒子回收站（box trash） | 删除盒子后保留其专属状态和数据一个月、供恢复的存放处；不包含从主机挂入的共享路径 |
| 仓库来源（repository source） | clone 到盒子里的仓库从哪里取得：代码托管平台的 Git 远端 URL，或主机上的本地仓库路径 |
| 盒子策略（box policy） | 写明一个盒子有哪些授权（挂载、共享路径、网络、设备、凭据），放在 agent-policy 的 `boxes/<盒子名>.toml` |
| 生效前检查（pre-apply check） | agent-policy 的新提交在主机上生效前要过的两道检查：每次变动都由人做（批准），盒子策略写得对（格式） |
| 共享路径（shared path） | 不进盒子的仓库副本、直接从主机挂进盒子同一路径的目录，是盒子策略里的一类授权 |
| 构建缓存（build cache） | 构建工具保存的中间或最终产物，供后续构建复用，减少重复计算 |
| 安装令牌（installation access token） | GitHub 为 App 的某次安装签发的短期凭据，操作记在 App 身上；仓库和权限不能超出该次安装的授权 |
| 个人访问令牌（personal access token，PAT） | 与 GitHub 用户账号绑定的凭据，操作记在该用户身上；classic 按 scope 限权，fine-grained 按仓库和具体权限限权 |
| 机器账号（machine account） | 专供自动化使用的普通 GitHub 用户账号；与 GitHub App 的 Bot 身份不同 |
| 代码所有者（code owner） | GitHub 的 CODEOWNERS 文件为路径指定的审阅用户或团队；开启必审规则后，匹配路径的改动须获其中一个所有者批准 |
| 代码托管平台（forge） | 托管 Git 仓库，并提供 issue、PR、账号权限等协作功能的平台，如 GitHub、GitLab、Forgejo |
| 本地接收仓库（local receiving repository） | 接收盒子所推分支的本地 Git 仓库，由独立服务管理；盒子不能直接改它的配置、hooks 或其他盒子的引用 |
| 代码发布服务（code publishing service） | 持有远端代码写凭据，按策略把本地指定提交推到远端工作分支并创建或更新 PR 的受限程序 |
