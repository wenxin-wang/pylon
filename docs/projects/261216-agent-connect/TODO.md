# agent-connect 进度

状态：进行中。微信连续追问已通过手机实测，正在验证[近期结果](README.md#近期)中的定时通知和恢复。

飞书的[验证设想](#飞书账号与聊天追溯)单独列出。

## 待验收

1. 保持微信静默超过 24 小时，核对手机是否收到一次定时通知。分别记录服务端是否接受、
   手机是否显示。单次成功不能说明长期推送额度。
2. 等任务自动归档后，引用通知询问本次随机编号。核对手机回答、原工作区是否恢复，
   以及追问是否出现在原会话。再参照[指南](../../boxes/agent-connect-guide.md#每日调研)按日期找回同一次运行。
3. 下次正常重建盒子后，引用重建前的通知，确认追问回到原会话、上下文仍在，
   已处理的问题没有重复执行。

## 已验证

- [扫码工具和早期试用](https://github.com/wenxin-wang/pylon/pull/109)。锁定输入下，
  cc-connect 1.5.5 的构建、版本检查、`guix build --check` 和离线 lint 通过。
  模拟微信网关分别收到 Codex 和 Google Antigravity CLI 的真实回复。这只验证了早期
  直连方式。正式收发由 pylon 负责。
- [微信引用追问](https://github.com/wenxin-wang/pylon/pull/147)和
  [宿主收件服务](https://github.com/wenxin-wang/pylon/pull/149)。首次通知在手机上没看到。
  第二次收到后，人连续追问两次，原会话先答出第二次的编号，再答出第一次的编号。
  人确认手机收到正确答案。这验证了原会话上下文和答案回传。
- [投递单元测试](../../../test/python/pylon/agent_connect/test_delivery.py)验证了非绑定者
  和群聊消息不会生成追问任务。绑定者没有引用或引用无法识别时，收件程序提示重新引用，
  不把问题交给盒子。
- [单独归档的普通会话](https://github.com/wenxin-wang/pylon/pull/152)。隔离检查用真实 Paseo
  和模拟微信验证了普通会话恢复、同工作区会话隔离和定时任务自动归档后的恢复。
  这些检查没有覆盖真实盒子重建。
- 飞书通知与话题追问后端（与微信并列保留，由宿主 `config.toml` 选择通道，零外部 Python 依赖）：
  - `feishu.py` 实现 OpenAPI 发卡/话题回复与纯标准库 TLS WebSocket + `pbbp2` 长连接，支持
    `app_secret` 或 SOPS 投放的 `app_secret_file`，并新增 `probe-feishu` 一次探测 `chat_id` 与 `owner_open_id`。
  - 已通过离线单测（[test_feishu.py](../../../test/python/pylon/agent_connect/test_feishu.py)、
    [test_delivery.py](../../../test/python/pylon/agent_connect/test_delivery.py)、
    [test_box_policy.py](../../../test/python/pylon/policy/test_box_policy.py)、
    [test_box.py](../../../test/python/pylon/box/test_box.py)）以及对真实飞书长连接端点的纯标准库认证与 ping/pong 连通验证。
  - 待宿主部署后实测：正式切换宿主配置到飞书后，验证一次每日调研主动推送与自动归档后的话题追问恢复。

## 飞书账号与聊天追溯

[飞书设想](README.md#飞书设想)先验证能否从多选消息找回原聊天。以下是 12/19 的试验结果。

- 用盒内个人账号直连读到了单聊和群聊。按两条消息 ID 批量回读、按关键词和时间找回
  消息及链接都成功了。还没验证转发后能否拿到原消息 ID。
- 从 `lark-cli` 1.0.101 源码临时编译了带 `authsidecar` 标记的客户端和
  [官方认证代理示例](https://github.com/larksuite/cli/tree/v1.0.101/sidecar/server-demo)。
  同一盒子里，两个 Bubblewrap 沙箱各用独立的家目录和套接字，查到了同一账号身份，
  其中一个还读到了知识库列表。盒内安装的 1.0.101 发布版没有启用认证代理。
  真实跨盒续期和撤权待验。

  [实验文件](../../../exp/261216-agent-connect/lark-sidecar/)保留两种试法。构建命令见脚本开头，
  在上游 `v1.0.101` 的独立检出中构建，再到实验目录运行脚本。两者都需要 Guix 盒内的
  Python 3 和 Bubblewrap。脚本会先检查飞书个人登录是否有效、令牌类型是否为 `DPoP`，
  以及用于证明令牌持有者身份的密钥是否可用。检查通过后会读取当前用户信息和一页知识库列表。
  - [probe.py](../../../exp/261216-agent-connect/lark-sidecar/probe.py) 使用未修改的上游源码，
    用 Python 在回环地址和 Unix socket 之间转发请求，按账号别名模拟授权和撤销。
  - [unix_probe.py](../../../exp/261216-agent-connect/lark-sidecar/unix_probe.py) 需要先应用
    [unix.patch](../../../exp/261216-agent-connect/lark-sidecar/unix.patch)，再重新构建客户端和示例服务端。
    它检查直接使用 Unix socket 时，停止一个代理是否影响另一个，以及重启后旧密钥是否失效。
    这些检查只模拟同盒内的两个客户端，不会加载或更改盒子策略。
- 同盒两个事件订阅者曾同时就绪，尚未验证真实收件。

下面是候选试法，收件方式、账号接口和部署位置都待验证。

1. **找回漏选的回复。** 在已知来源的单聊和群聊各选几条不连续的消息，逐条转发、
   合并转发各试一次。将转发项或[展开的子消息](https://github.com/larksuite/cli/blob/v1.0.101/shortcuts/im/convert_lib/merge.go)
   与原消息链接、`chat_id` 和 `message_id` 对照，验证能否用获准账号回读原话题，
   找到漏选的更正并给出可点回原处的链接。
   - 缺少标识时，试用发送人、时间、文字片段和多条消息的顺序交叉核对。另试不同群的
     相同文本、二次转发和无权访问原群，检查不会误认来源或换账号继续搜。
2. **把一组消息交给同一会话。** 比较转给机器人和粘贴多条原消息链接。让人选会话，
   核对发起人、账号和目标盒子的授权。只把发起人的明确要求当指令，转发和补读的聊天
   只作材料。结果只交还发起人，代人向原聊天发消息另行授权。
3. **试用一次登录、按盒授权。** 考虑由宿主按别名管理账号，保管应用密钥、用于证明
   请求来自令牌持有者的私钥和刷新令牌。盒子策略指定可用账号和默认账号，试用
   `lark-cli --profile` 选择飞书账号配置。未获授权、别名错误或授权失效时明确报错。
   - 用 Guix 构建官方 `authsidecar` 客户端，试用官方服务端示例，评估还要自己维护哪些
     逐盒授权和启停逻辑。先试 `socat` 将盒内回环地址转到每盒独立的 Unix socket，
     需要时再比较原生 Unix socket 补丁。
   - 用两个盒子验证并发、到期刷新、重启、重建和单盒撤权。拿到第二个账号后，核对
     一盒多账号和各盒分用不同账号时的实际身份。经代理复验文档、电子表格、多维表格、
     知识库读写和消息检索。
4. **验证机器人收件。** 在宿主按应用试用官方事件总线和 WebSocket，订阅
   `im.message.receive_v1`。验证只有获准的会话收到任务，断线重连、重复投递或多个
   订阅者同时在线时，同一请求只处理一次。
5. **另验个人账号的持续跟踪。** 机器人事件只覆盖机器人可见的消息。对人选定的单聊
   和群聊，试用用户身份增量读取，验证限流、断线和重启后能补读、去重，撤权后停读。
