# llm-wiki 进度

状态：已结束（11/23），已归档。

1. ~~写进 skill~~ 已完成。workshop skill 的 llm-wiki 一节和索引脚本
   `skills/workshop/scripts/llm_wiki_index.py`（agent-policy PR #8、#9，三轮审查）。
2. ~~搬素材、接 hook~~ 已完成。三篇素材搬进 pylon 的 `llm-wiki/`（PR #14）；hook 配在
   pylon 仓库里（PR #15）。Claude Code 上人验证过：开工和压缩后都拿到索引，压缩前提醒
   有效。当时 Codex 因 contained-agent 退出丢失配置、项目信任不保留而未验证成，
   后续已移交 contained-agent-v2。
   ~~Codex 持久信任、启动及压缩后索引验证~~ 已在 v2 临时入口完成原型验收；
   证据和正式接入的下一项统一见其
   [TODO](../../../projects/261126-contained-agent-v2/TODO.md)。
