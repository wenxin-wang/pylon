---
description: WebAuthn 怎样绑定请求内容，以及静态审批页、URL fragment 和 ntfy 的边界
category: security
sources:
  - https://www.w3.org/TR/webauthn-3/#sctn-verifying-assertion
  - https://www.w3.org/TR/webauthn-3/#sctn-code-injection
  - https://www.rfc-editor.org/rfc/rfc3986#section-3.5
  - https://docs.ntfy.sh/publish/#limitations
checked: 2026-12-01
---

# WebAuthn 请求签名与通知中转

## 请求绑定和页面可信性

WebAuthn assertion 的签名覆盖 `authenticatorData` 与 `SHA-256(clientDataJSON)`；
`clientDataJSON` 含 challenge 和 origin。把固定请求字节的 hash 用作 challenge，能把
有效签名绑定到这些字节。验签要按 [W3C 的完整步骤][verify]核对 credential、challenge、
origin、RP ID 和用户在场、用户验证等条件，不能只验证密码学签名。

设计含义（推论）：请求要包含不可重复的随机标识，执行方还要管理有效期与一次性消费；
否则绑定内容不等于防止重放。执行环境和脚本如果不在绑定内容中，签名也不会固定它们。

[W3C 的代码注入讨论][injection]指出，同一凭据作用域内的恶意页面代码会破坏 WebAuthn
的保证。用于审批时，页面显示的内容与 challenge 必须一致；验签成功本身不证明页面
向人正确展示了请求。凭据使用专用 RP ID，并严格核对预期 origin。

## URL fragment 与 ntfy

[RFC 3986 §3.5][fragment]规定，fragment 在取资源前与 URI 分离。页面 HTTP 请求不会
携带它，但页面脚本能读取，承载完整 URL 的通知中转也能看到；它不是加密。

[ntfy 发布文档][ntfy]给出消息正文上限 4096 字节，超过时按附件处理。这不能用来推断
`click` 或 action URL 的最大长度；长审批链接需要另测通知服务、手机 app 和浏览器。
通道能传签名不等于能可靠送达通知，两者应分别验证。

[verify]: https://www.w3.org/TR/webauthn-3/#sctn-verifying-assertion
[injection]: https://www.w3.org/TR/webauthn-3/#sctn-code-injection
[fragment]: https://www.rfc-editor.org/rfc/rfc3986#section-3.5
[ntfy]: https://docs.ntfy.sh/publish/#limitations
