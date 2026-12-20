# agent-policy

## 目标

一个私有的策略仓库管所有 agent 的配置：全局的常驻指令（人的偏好）、全局 skill，
以及 contained-agent 的权限策略。明文，由宿主同步；偏好、skill 和获准的配置分发给
agent。改动经 PR、人批准合并后才生效，不用 reconfigure。v2 盒内 agent 缺权限时向
这个仓库提 issue，由人在盒外改策略并批准，无须在盒子里另行 clone 策略仓库。合并后，
人不用再给每个工具、每台机器重复说偏好，agent 也能看到自己有什么权限。

## 预期结果

### 近期（原验收提议）

实际验收范围和转交给 v2 的问题见 [TODO](TODO.md)。

- 结果：v2 盒子的授权有统一的策略来源；agent 能查看自己的授权，缺权限时能申请，
  人在盒外审阅并批准后，由宿主校验和生效。
- 验收：用一个真实盒子验证策略读取、权限申请及获准变更的生效；盒内没有代码写权限
  时仍能提 issue，issue 本身不改变授权。未获批准或格式不合要求的策略不能生效。
- 范围：偏好和全局 skill 的分发沿用 [skills](../../../skills.md)；本阶段随 v2 接入权限
  策略。GitHub 身份和保护沿用 [v2 当前取舍](../../../projects/261126-contained-agent-v2/README.md#以后再讨论)，
  集中代码发布、分支部署和平台迁移留待以后讨论。
- 依赖：v2 的盒子策略读取、盒内申请入口，以及宿主上的批准校验与生效能力，与相应
  接入步骤一起验证。

## 背景

- 人的偏好（例如时间一律用北京时间）现在散在各工具自己的 memory 里，换个工具就没了。
  Claude Code 的 `~/.claude/CLAUDE.md`、Codex 的 `~/.codex/AGENTS.md` 是每个 session
  都会加载的全局说明文件，适合放偏好。
- 常驻指令会进每个 session，等于给以后所有 agent 下指令。agent 如果能自己改，就和
  自己给自己加权限是一类风险，所以和权限策略走同一道审批。
- contained-agent 的策略现在有几处来源：公开的要 reconfigure，私有的只有人能改、
  agent 读不到，加密的要在主机上 reconfigure。大多数内容不是秘密，只是不想公开。
  结果 agent 看不到自己的权限，排查问题全靠人转述。
- uraj 进入维护状态，不再加新功能，所以这件事在 pylon 里做。
- 策略仓库不属于 pylon，也不是 workshop：它描述所有 workshop，pylon 只是其中一个。
  pylon 提供读它、执行它的机制（skills 模块，以后的 contained-agent-v2），文件格式
  由这些代码定义，所以设计在这里讨论。

公开仓库里只写这个私有仓库的用途和在宿主上的路径，不写它的内容。

关联领域是 [skills](../../../skills.md)与 [boxes](../../../boxes.md)：前者负责来源检查和
agent 策略分发，后者负责盒子运行与授权执行；接入由 v2 项目推进。

## 交给 v2 的问题

- **已有 CI 的 secrets 隔离**在 v2 接入实际仓库时检查；不支持 environment secrets 的仓库，
  如有需要再定秘密放在哪里。见 [v2 的待定项](../../../projects/261126-contained-agent-v2/README.md#待定)，
  已迁设计见
  [agent 的 GitHub 身份](../../../projects/261126-contained-agent-v2/box-design.md#agent-的-github-身份)。

## 决定

- 12/01：v2 盒内不另行 clone agent-policy，缺权限时提 issue；人在盒外改策略并批准，
  主机仍保留策略检出、校验和生效流程，偏好与 skill 继续分发。见
  [运行中改授权](../../../projects/261126-contained-agent-v2/box-design.md#运行中改授权)。
- 12/01：先沿用现有 GitHub 身份和保护，接受仍未被技术性限制的风险；集中代码发布、
  分支部署和平台迁移以后再讨论，见 [v2 的取舍](../../../projects/261126-contained-agent-v2/README.md#以后再讨论)。
- 11/20：偏好和 contained-agent 策略合进同一个私有仓库，分两步：先只放偏好，
  同步用和 skills 一样只跟 `main` 的检出；再加权限策略、agent 自己的 GitHub 身份和批准校验。
- 11/20：仓库叫 `agent-policy`（`wenxin-wang/agent-policy`，私有，人已建好）。
  全局只有一个：里面没有任何一方的隐私，只有不想公开的域名、机器之类；11/26 定了单位
  盒子的策略也放这里。
- 11/20：pylon 的 skills 模块负责同步这个仓库，并把其中的偏好文件链接到
  `~/.claude/CLAUDE.md` 和 `~/.codex/AGENTS.md`。skills 的影响范围因此变大，
  见 [docs/skills.md](../../../skills.md)。
- 11/21：全局 skill 也放这里统一管理，包括 workshop skill，不公开。
- 11/20：在 pylon 里做；uraj 进入维护状态，不再加新功能。
- 11/26：不给真部署命令加确认。起因是 11/25 一个 session 在人给的条件满足前就部署了线上服务。
  看过三种做法：每条命令弹确认（`permissions.ask`），太耽误事；每台主机每个 session
  确认一次，要自己写 hook，而且拦不住同一 session 里先批过的主机；让另一个模型读会话
  记录判断批准了没有，和 Claude Code 的 auto mode、Codex 的 auto-review 是同一类，人
  觉得不准。Claude Code 现在用 bypassPermissions。
- 11/26：权限策略由 contained-agent-v2 读，第 2 步跟 v2 一起做，不给 uraj 的 v1 加来源。
- 11/28：盒子策略的分法、格式和生效前的批准校验见 contained-agent-v2 的
  [盒子策略](../../../projects/261126-contained-agent-v2/box-design.md#盒子策略)。
- 11/30：自己的个人和组织仓库用 GitHub App 的 installation access token（下文简称
  App token），私钥留在宿主上，盒子拿一小时有效的 App token；
  公开上游贡献用无本仓写权限的机器账号和 `public_repo` 范围的 classic PAT。暂不支持
  CI 编辑：App 不给 Workflows，PAT 不给 `workflow`。也在 v2 里做，v1 的凭据不改。
  设计和权限边界见 [v2 的设计](../../../projects/261126-contained-agent-v2/box-design.md#agent-的-github-身份)。
- 11/30：支持 ruleset 的仓库要求人工代码所有者必审，覆盖全部文件和 CODEOWNERS 自身，
  新改动使旧批准失效；主机的生效前检查仍单独核对实际操作者。见
  [v2 的设计](../../../projects/261126-contained-agent-v2/box-design.md#main-和-actions-secrets)。
- 11/30：每盒的 App token 仓库范围写进盒子策略，增加权限走 PR；撤销停止续签，已有
  App token 最多残留一小时。公开贡献 PAT 的范围和有效期另算，见
  [v2 的设计](../../../projects/261126-contained-agent-v2/box-design.md#agent-的-github-身份)。

## 文档

- [TODO](TODO.md)：进度。
