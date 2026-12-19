"""Single-reader replay of text quotes. No login, polling or network transport."""

from dataclasses import dataclass
import tempfile

from revisit import Run, Unavailable


@dataclass(frozen=True)
class Notice:
    box: str
    run: Run
    name: str


def message_id(value):
    # iLink message IDs can exceed the range of exact floating-point integers.
    raw = str(value)
    if not raw.isascii() or not raw.isdecimal() or raw.startswith("0"):
        raise Unavailable("无效的消息 ID。")
    return raw


def quoted_text(items):
    if len(items) != 1 or items[0].get("type") != 1:
        raise Unavailable("只支持引用一条消息后用文字追问。")
    item = items[0]
    text = (item.get("text_item") or {}).get("text", "").strip()
    ref = item.get("ref_msg") or {}
    inner = ref.get("message_item") or {}
    ids = {message_id(v) for v in (inner.get("msg_id"), ref.get("svr_id")) if v is not None}
    if len(ids) != 1 or not text:
        raise Unavailable("请引用一条调研通知或回答再追问。")
    return ids.pop(), text


def format_answer(name, question, answer):
    # The phone displayed only the body even when sendmessage accepted ref_msg.
    excerpt = " ".join(question.split())
    if len(excerpt) > 40:
        excerpt = excerpt[:40] + "…"
    return f"【{name}】\n↪ 你问「{excerpt}」\n{answer}"


def ask(paseo, run, question):
    paseo.reopen(run)

    def timeline():
        log = paseo.cli("logs", run.agent)
        if log["agentId"] != run.agent:
            raise Unavailable("会话不匹配。")
        return [i for i in log["items"] if i["type"] in ("user_message", "assistant_message")]

    before = timeline()
    if not before or before[-1]["type"] != "assistant_message":
        raise Unavailable("原会话还没回答完，请稍后再试。")
    prompt = f"【微信追问】{question}"
    with tempfile.NamedTemporaryFile("w", encoding="utf-8") as f:
        f.write(prompt)
        f.flush()
        result = paseo.cli("send", run.agent, "--behavior", "queue", "--prompt-file", f.name)
    if result["agentId"] == run.agent and result["status"] == "completed":
        after = timeline()
        # Never forward the last message on its own. Another client may be talking too.
        if (len(after) == len(before) + 2 and after[:-2] == before
                and after[-2]["type"] == "user_message" and after[-2]["text"] == prompt
                and after[-1]["type"] == "assistant_message" and after[-1]["text"].strip()):
            return after[-1]["text"]
    raise Unavailable("无法确认哪条回答属于这次追问，请在 Paseo 查看。")


class Inbox:
    """One bound account. A transport supplies the server ID after each send."""

    def __init__(self, owner, boxes):
        if not owner or owner.strip() != owner or "*" in owner or "," in owner:
            raise ValueError("需要指定唯一的微信用户。")
        self.owner = owner
        self.boxes = boxes
        self.sent = {}
        self.received = set()

    def remember(self, receipt, notice):
        mid = message_id(receipt)
        if mid in self.sent or notice.box not in self.boxes or not notice.name.strip():
            raise Unavailable("无法唯一绑定通知。")
        self.sent[mid] = notice

    def receive(self, message):
        if message.get("from_user_id") != self.owner or message.get("group_id"):
            return None
        mid = message_id(message.get("message_id"))
        if mid in self.received:
            return None
        quoted, text = quoted_text(message.get("item_list") or [])
        notice = self.sent.get(quoted)
        if not notice or notice.box not in self.boxes:
            raise Unavailable("这条消息对应的会话已不可用，请在 Paseo 查看。")
        self.received.add(mid)
        answer = ask(self.boxes[notice.box], notice.run, text)
        return notice, {
            "type": 1,
            "text_item": {"text": format_answer(notice.name, text, answer)},
        }
