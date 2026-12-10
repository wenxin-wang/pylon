# system-dev 首次 Bot review 接入方案

本轮让 `system-dev` 内实际运行的 coding agent 审查一个真实 pylon PR，再用本盒凭据入口
领取 installation access token（下文简称 App token），提交评论式 Bot review。验收范围沿用
[近期结果](README.md#近期结果)，执行进度与证据只记在 [TODO](TODO.md)。

## 接入范围

- 使用已准备的 `system-dev` 持久 HOME，保留本盒认证、配置与信任；不重新初始化 HOME。
  Codex 认证沿用已选的 `copy-host`，正常进入不再复制宿主认证。
- 本轮 GitHub 目标仅为 `wenxin-wang/pylon`，沿用已确定的 App 安装与 Contents、Pull requests
  写权限。每次签发只覆盖该仓库及这两项权限，不增加 App 安装或权限。
- 宿主只推进已审阅的盒子授权，继续使用现有来源批准与格式检查实现。运行前固定来源
  的起止提交，核对差异只有本轮授权；来源或版本变化则停止，重新核对影响范围。
- 使用现有临时 HOME 入口、原生 Codex 和 gh、rootless Podman 与 pasta，不安装常驻服务。
  这条临时路径尚未接入正式 v2 的目的地址规则、资源限制、盒子管理与 Paseo。

## 来源更新与临时运行

宿主命令与机器路径单独在执行环境准备，不把机器专属配置、App 私钥或认证加入公开仓库。
实际执行前，由人批准以下具体变更；批准后按顺序完成，失败先检查实际状态。

1. **只更新来源授权。** 从干净的受管 `main` 快进到预检过的固定提交，同时使用全局更新锁
   和该来源的更新锁，再次核对批准链、策略格式及仓库范围。调用现有 `skills.update_checkout`，
   本轮不执行完整的 `pylon skills update`，避免连带安装宿主缺少的全局入口和 hook。
   全局偏好与 skills 的内容须与更新前一致；差异超出授权文件时停止。
2. **启动本盒凭据进程。** 按[凭据指南](../../boxes/github-credentials-guide.md#前台运行与停止)
   建立独立的 `0700` 目录及 `0600` socket，前台进程只服务 `system-dev`。私钥留在宿主原位置，
   不挂入盒内；启动时不签发 token，实际领取时才签发。
3. **进入实际 agent session。** 使用现有盒内仓库和已准备的全局偏好、skills，挂入本盒
   socket 与只读客户端。先由人完成项目和 hook 首次信任，再由盒内 agent 完成真实模型请求，
   确认偏好、凭据 skill 和 pylon 索引可读；离线 `login status` 只作为登录识别检查。
4. **审查并发布。** 选择本接入方案的 PR 为首例，开始前固定 PR 编号与完整 head 提交，确认
   PR 仍打开。agent 读取实际差异，独立执行适合的检查，自己撰写审查正文；需要凭据时按
   skill 领取，再直接用原生 gh 发布一次评论式 review。联网及写入沿用该 session 的审批流程。
   领取失败就停止，不改用其他身份；发布结果不确定时先查询，不自动重发。
5. **核对并停止。** 独立 gh 命令复用本次登录，从 GitHub 核对 review URL、Bot 身份、
   `commit_id` 与 `COMMENTED` 状态。退出 agent、停止前台进程，检查 socket 删除及入口
   `report.json` 的清理结果，保留本盒 HOME。停止进程只阻止新签发，已发 token 按原期限失效。

第 1 项复用现有函数的一次性宿主脚本属于本轮接入准备，不新增公开命令或来源同步机制。
未来正式入口仍按[skills 分工](../../skills.md#与-boxes-的分工)接入。

## 盒内审查任务

运行前将下面的 `PR_NUMBER` 与 `REVIEWED_HEAD` 替换为选定 PR 的真实编号与完整提交。
PR 已合入、关闭或 head 变化时停止，重新选择目标或固定新提交。

```text
在当前 system-dev 盒内审查 wenxin-wang/pylon PR #PR_NUMBER，固定提交为 REVIEWED_HEAD。
先读取仓库 AGENTS.md、workshop skill 和 github-credentials skill，核对 PR 仍打开且 head 未变。
独立审查实际差异，并运行适合的检查；审查实验放在 /tmp，不修改作者分支。
缺凭据时按 skill 使用 pylon github-credentials acquire --repository wenxin-wang/pylon，
随后直接使用原生 gh；领取失败就停止，不换用人的身份。
根据实际发现自己撰写正文，按 workshop 的审查格式标明 Review round 1、结论和完整被审提交。
提交前再次核对 PR 状态和 head，再用 gh pr review --comment --body-file 提交一次评论式 review。
保留 session、skill 读取、检查和领取调用记录；报告 review URL、Bot 身份、commit_id 与状态。
不要输出 token、私钥、模型认证或完整环境。写入结果不确定时先查询，不自动重发。
```

## 验收与未覆盖项

验收必须同时取得真实模型请求、盒内 agent 的审查与 skill 调用记录、GitHub 返回的 Bot
身份和固定提交、独立 gh 复用登录及停止清理证据。用盒子发布预先写好的 review 只验证
发布身份；PR 合入、人的审阅、来源格式检查与离线测试均不替代这些证据。

本轮不验收等待超过一小时的真实续签、缩小授权后的平台行为、新 Workspace 的 push、
提 PR 与补授权。正式 v2 入口接好后，须再次覆盖同一 Bot review 流程。
