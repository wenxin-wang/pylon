# uraj-migration 进度

状态：进行中。人已解除 `lappie` 宿主配置迁入暂缓；分层架构设计与领域调整已起草，正按拆分的 PR 栈依次推进命名收敛与 `lappie` 实现落地。

预期结果：[近期目标与验收标准](README.md#近期)；架构设计见 [分层系统架构设计](hosts-layered-design.md)。

当前：第 3 步。

1. **已完成：定首批迁移边界、环境组合首例与首批 Guix 包。**
   - 12/03 将可复用部署方式独立为 [guix-profile-composition](../../archive/projects/261203-guix-profile-composition/README.md)，首例及证据见其 [TODO](../../archive/projects/261203-guix-profile-composition/TODO.md)（PR [#54](https://github.com/wenxin-wang/pylon/pull/54)）。
   - 12/04 从 uraj `1e434fd433fb872225f2d20cca9df174ff278d77` 迁入首批 Guix 包（Codex、Paseo 与 Chromium wrapper helper）至 `src/guix/pylon/packages/`，归属 [guix-packages](../../guix-packages.md)（`operate`），整仓统一采用根目录 [LICENSE](../../../LICENSE)（MIT）。
2. **进行中：日常盒子迁移。** 仍在独立项目 [boxes](../261126-contained-agent-v2/README.md) 跟踪。
3. **进行中：分层系统架构设计、`contained-agent-v2` 命名收敛与 `lappie` 迁入。**
   - 迁入来源：`wenxin-wang/uraj` `origin/main` 提交 `766b3df058936715c4e381682bed1dcfe2d5492a`。
   - **子步 3a（设计 PR [#191](https://github.com/wenxin-wang/pylon/pull/191)）**：完成四类目标形态盘点、[分层系统架构设计](hosts-layered-design.md)、新增 [secrets](../../secrets.md)（`explain`）与 [hosts](../../hosts.md)（`operate`）领域入口、[术语表](../../glossary.md) 登记与 [优先顺序](../../priorities.md) 更新。
   - **子步 3b（命名收敛与缺口修复 Draft PR [#192](https://github.com/wenxin-wang/pylon/pull/192)）**：清理 `contained-agent-v2` / `v2` 过渡命名，修复 approvals 默认 `host_label` 重复后缀问题，落地统一的 `src/guix/pylon/services/boxes.scm`（含 `pylon-approvals` 正式接入与 `/run/pylon/<uid>` 准备，并将宿主 Paseo 服务一步改名为 `paseo-host`）。
   - **子步 3c（`lappie` 分层实现 Draft PR [#193](https://github.com/wenxin-wang/pylon/pull/193)）**：落地 `env/guix/channels-hosts-lock.scm`、所需 Guix 包（保留 `shepherd-1.0` 并移除 `pantherx`/`small-guix`/`gocix`）、System 共享底座（含持久化 `fs.inotify.max_user_instances = 1024` 与按宿主开关的 `guix-publish`）、SOPS 轻量防手滑守卫与纯数据私有仓加载边界（VPN 拓扑统一声明式生成、无许可固件原件留在私有仓）、独立桌面 Home（含 `pylon` 同源 `paseo-desktop` 及 foreign distro 兼容）、`env/guix/hosts/lappie.scm`（含 `TO_ISO=1` 最小图形救援 Home 与 `ISO_CONSOLE=1`）、合成测试夹具、[切换指南](../../hosts/lappie-migration-guide.md)、[SOPS 指南](../../secrets/sops-and-privacy-guide.md) 与自动化验证 `test/python/pylon/test_hosts_migration.py`。待人审阅合并后，由人在真机空闲窗口执行首次无损切换与验收。
4. **待安排：`hypie`、`storie` 宿主配置与 foreign distro 主机 playbook 迁入。** 依托第 3 步建立的分层底座逐台推进。
