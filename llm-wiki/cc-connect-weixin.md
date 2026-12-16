---
description: cc-connect 个人微信扫码的白名单默认值、收件进度与 Codex、agy 的权限模式
category: agents
sources:
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/docs/weixin.md
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/cmd/cc-connect/weixin.go
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/config/config.go
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/core/message.go
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/platform/weixin/weixin.go
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/agent/antigravity/acp_session.go
  - https://github.com/chenhg5/cc-connect/blob/v1.5.5/agent/codex/appserver_session.go
checked: 2026-12-16
---

# cc-connect 接个人微信

核对版本 v1.5.5。其他平台的权限和管理接口见[飞书接入](feishu-coding-agent.md)。

- **扫码和白名单。** 微信指南称 `--set-allow-from-empty` 默认开启，
  [命令实现](https://github.com/chenhg5/cc-connect/blob/v1.5.5/cmd/cc-connect/weixin.go#L90)
  默认关闭。显式传这个选项也只会把扫码者并入原名单，保留已有的 `*`。
  [扫码成功](https://github.com/chenhg5/cc-connect/blob/v1.5.5/cmd/cc-connect/weixin.go#L370-L383)
  不保证返回用户 ID，[空名单或星号](https://github.com/chenhg5/cc-connect/blob/v1.5.5/core/message.go#L82-L93)
  允许所有发送者。只接扫码者时，用全新配置扫码，确认写回了单一、非空、非通配的
  `allow_from` 再启动。配置也保存登录凭据。
- **切换后端。** [微信平台](https://github.com/chenhg5/cc-connect/blob/v1.5.5/platform/weixin/weixin.go#L206-L216)
  允许用 `state_dir` 单独指定收件游标和回复凭据目录。由此可让两个后端各用独立的
  `data_dir` 保存会话，同一微信绑定共用 `state_dir`。一次只运行一个轮询进程，
  不同绑定不要共用这个目录。
- **权限。** [Codex app_server](https://github.com/chenhg5/cc-connect/blob/v1.5.5/agent/codex/appserver_session.go#L453-L485)
  在 `suggest` 且没有指定权限 profile 时请求只读沙箱、按需审批。
  [Antigravity 适配器](https://github.com/chenhg5/cc-connect/blob/v1.5.5/agent/antigravity/acp_session.go#L25-L46)
  探测到 `agy` 1.5.13 及以上会用 ACP，`plan` 会传 `--sandbox` 并请求规划模式。
  两者都不会隔离 cc-connect 进程自身的文件访问。
