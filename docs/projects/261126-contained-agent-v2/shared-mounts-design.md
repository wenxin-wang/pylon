# 共享路径与绑定挂载扩展设计

状态：讨论中，尚未确定近期范围。进度见 [TODO](TODO.md) 第 6 项；下列候选和建议均待人确认。

## 要解决的问题

1. `system-dev` 需要像 uraj 中的项目配置那样查看宿主日志，包括 Paseo 日志、`/var/log` 和 `~/.local/state/shepherd` 等；具体清单待确认。
2. 共享路径还需要支持单文件挂载、源与目标不同路径、符号链接路径，以及 NFS automount 挂载点。
3. 以后其他盒子需要读写访问 NFS 共享数据。这些盒子尚未创建，不先给现有盒子增加这项授权。

[特权盒子（privileged box）](privileged-box-design.md)已决定直接通过 SSH 登录宿主普通用户操作宿主文件，因此本设计聚焦普通盒子的只读日志访问、共享挂载能力扩展和未来盒子的 NFS 共享数据，不再为特权盒子放宽禁止目录规则或规划运行中按需临时挂载。

## 已核对的现状

- 共享路径目前是 agent-policy 中的 `[[shared_paths]]` 授权，支持目录、盒内同路径、`ro` 或 `rw`，并可选 `allow_git`。授权只在启动或重建盒子时应用，更新策略不会改动运行中的挂载；限制见 [盒子用法](../../boxes.md#用法与接入)与[盒子策略首版格式](box-policy-design.md)。当前校验允许把 `/var/log`、`~/.local/state/shepherd` 写成共享路径，但实际内容和权限仍需实测。
- 实现位于 `src/python/pylon/box/shared_paths.py`。启动前会逐级用 `O_NOFOLLOW` 打开目录，拒绝路径中任何符号链接，核对目录身份并检查 `.git`；默认 `allow_git = false` 时会递归遍历挂载目录查找 `.git`。启动容器期间通过保持打开的目录描述符和 `/proc/<pid>/fd/<n>`，在 rootless Podman 的用户命名空间内以非递归 bind mount 固定该目录。
- 递归查找 `.git` 时，遇到无权遍历的子目录会直接报错并中止启动（`_check_no_git` 把 `os.fwalk` 的错误转为 `BoxError`）。因此整目录挂载 `/var/log` 等候选即使目标日志文件本身可读，仍可能在启动前检查阶段失败；不能仅靠文件读取权限验证判断可行性，也不应为绕过失败而无条件放宽 `allow_git`。
- 盒子启动使用 `--userns=keep-id` 和 `--group-add=keep-groups`。在当前宿主上观察到宿主用户属于 `log-readers`，`/var/log/messages` 和 `/var/log/pylon/*` 等日志是 `root:log-readers`、权限 `0640`；盒内是否实际保留该附加组、因而能读这些日志而仍读不了仅 root 可读的日志，需要实测确认。
- 宿主 Paseo 的服务输出在 `/var/log/pylon/paseo-host-v2.log`，位于 `/var/log` 之下。宿主 Paseo 自己的日志则在 `~/.local/state/pylon/paseo-host/` 中，与 `config.json`、凭据和会话数据库混在一起。`~/.local/state/pylon` 也是盒子策略当前拒绝共享的宿主目录，因此即使只挂其中单个日志文件，也需要先处理这条禁止规则。单文件 bind mount 还会遇到日志轮转或文件被改名重建后盒内仍指向旧 inode 的问题。
- 宿主使用 autofs 间接映射挂载 `/mnt/storie`，`/core-data` 和 `/media-data` 是指向 `/mnt/storie/core-data` 和 `/mnt/storie/media-data` 的符号链接。uraj 的宿主配置在启动 Shepherd 前把根挂载设为 shared，并让 agent 命名空间使用 `MS_SLAVE` 而不是 private，使 autofs 触发的挂载能传播到命名空间；参见文末参考。

## 待讨论

1. **`system-dev` 的日志清单。** 确认需要哪些 Paseo 日志和系统日志，以及哪些目录或文件可以直接只读挂入、哪些必须避开凭据与会话数据。候选：A，只读挂载整个 `/var/log` 和 `~/.local/state/shepherd`；规则少，覆盖系统、Shepherd 和 `/var/log/pylon` 服务日志，但会暴露当前用户可读的全部日志文件，仅 root 可读的文件仍不可读，且默认递归 `.git` 检查遇到无权遍历子目录会导致启动前失败；B，只挂载 `/var/log/pylon` 和具体日志文件，或先验证专用日志目录；范围更窄，但需要更多策略条目，部分还要单文件挂载。日志权限沿用宿主用户和 `log-readers` 组，不额外给盒子 root 读取能力；具体范围由人确认。
2. **Paseo 日志的提供方式。** 候选：A，调整宿主 Paseo 的日志落点或增加专用日志目录，例如放到 `/var/log/pylon` 下只含日志的目录，再由普通目录挂载提供；目录挂载能跟随轮转，不需要为 `~/.local/state/pylon` 开放例外，代价是修改宿主日志配置并验证轮转。B，为 `~/.local/state/pylon/paseo-host/` 中的指定日志文件增加受控的单文件挂载例外；改动集中在盒子挂载，但要处理已确认的禁止目录规则和日志轮转后看不到新文件的问题。建议先核对宿主 Paseo 的日志配置；如果能单独输出日志，优先 A，否则再定 B 的文件清单和轮转限制。
3. **挂载能力和策略格式。** 确认单文件挂载的语义（文件被替换或截断时如何处理）、源与目标不同路径的字段、符号链接路径的解析与检查时机、目标路径冲突和重叠规则，以及只读/读写和 `allow_git` 在文件与大目录上的行为。候选：继续在 `[[shared_paths]]` 上扩展字段，保持盒子策略单一来源；代价是校验、冲突检查和挂载实现都要覆盖文件、符号链接和不同目标路径。暂不建议另立一套独立的挂载配置。
4. **NFS automount 与 rootless Podman。** 需要实测当前共享路径的预打开目录描述符和 bind mount 能否触发并保持 autofs/NFS，以及空闲卸载后盒内访问、重新挂载、只读/读写和删盒清理分别会怎样；`allow_git` 的递归检查不能无意遍历整个 NFS 共享。候选：A，保持预打开并固定挂载目录的方式，验证 autofs 和空闲卸载行为；改动少，但可能无法触发挂载或保留 NFS 挂载。B，调整宿主或容器挂载传播，或对 NFS 采用显式挂载处理；需要重新验证隔离和清理边界。建议先做实测，再按结果选择。
5. **候选验收（待讨论）。** 例如：`system-dev` 能读所需日志而读不了仅 root 可读的文件及不应进入盒子的凭据、数据库；挂载目录包含无权遍历子目录时能按方案明确处理或在启动前报错，不因默认递归 `.git` 检查意外失败且不为通过而无条件放宽 `allow_git`；获准的单文件、路径映射、符号链接和 NFS 挂载按预期工作；NFS 空闲卸载与重新访问不损坏或丢失数据；删除盒子不修改宿主共享目录。最终验收随近期范围确认。

## 决定

- 2026-12-18：[特权盒子（privileged box）](privileged-box-design.md)改走直接 SSH 登录宿主普通用户，不再通过共享路径扩展或运行中按需临时挂载向其提供宿主配置文件；本设计聚焦启动时按已批准策略挂载，运行中增减挂载仍按[盒子设计](box-design.md#运行中改授权)另行安排。

## 参考

- [uraj 的挂载传播配置][uraj-base]与 [agent 命名空间设置][uraj-supervisor]（固定提交 `1e434fd433fb872225f2d20cca9df174ff278d77`）。
- [uraj 的 pylon 服务日志配置][uraj-pylon-logs]（固定提交 `de9811670bd8ac901860573a64fd951f95211348`）。

[uraj-base]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/guix/uraj/system/base.scm
[uraj-supervisor]: https://github.com/wenxin-wang/uraj/blob/1e434fd433fb872225f2d20cca9df174ff278d77/src/c/uraj/paseo/agent-supervisor.c
[uraj-pylon-logs]: https://github.com/wenxin-wang/uraj/blob/de9811670bd8ac901860573a64fd951f95211348/src/guix/uraj/services/pylon.scm
