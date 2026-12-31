import assert from "node:assert/strict";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import fs from "node:fs";
import test from "node:test";

import {
  buildDecideSocketPayload,
  callDecisionSocket,
  LineFrameDecoder,
} from "../../../src/javascript/pylon/paseo-approvals-plugin/server/socket.js";
import {
  deriveHandoffPrimaryAction,
  formatTargetDestination,
} from "../../../src/javascript/pylon/paseo-approvals-plugin/client/approval-action.js";

test("buildDecideSocketPayload forwards ack_project only when explicitly true", () => {
  // Legacy client UI omits ackProject -> server must NOT vouch for it.
  assert.deepEqual(
    buildDecideSocketPayload({ requestId: "apr_1", decision: "approve" }),
    { op: "decide", request_id: "apr_1", decision: "approve" },
  );
  // Non-boolean truthy values must not be coerced to ack_project: true.
  assert.deepEqual(
    buildDecideSocketPayload({ requestId: "apr_1", decision: "approve", ackProject: "yes" }),
    { op: "decide", request_id: "apr_1", decision: "approve" },
  );
  // Updated client UI explicitly passes ackProject: true.
  assert.deepEqual(
    buildDecideSocketPayload({
      requestId: "apr_1",
      decision: "approve",
      ackProject: true,
      note: "ok",
    }),
    { op: "decide", request_id: "apr_1", decision: "approve", ack_project: true, note: "ok" },
  );
});

test("deriveHandoffPrimaryAction requires expanding before approving", () => {
  assert.deepEqual(
    deriveHandoffPrimaryAction({
      hasPrompt: true,
      promptReviewed: false,
      loadingPrompt: false,
      busy: false,
    }),
    { action: "expand", disabled: false, label: "审批（先展开全文）" },
  );

  assert.deepEqual(
    deriveHandoffPrimaryAction({
      hasPrompt: true,
      promptReviewed: false,
      loadingPrompt: true,
      busy: false,
    }),
    { action: "none", disabled: true, label: "正在读取全文..." },
  );

  assert.deepEqual(
    deriveHandoffPrimaryAction({
      hasPrompt: true,
      promptReviewed: true,
      loadingPrompt: false,
      busy: false,
    }),
    { action: "approve", disabled: false, label: "确认批准并创建会话" },
  );

  assert.deepEqual(
    deriveHandoffPrimaryAction({
      hasPrompt: true,
      promptReviewed: true,
      loadingPrompt: false,
      busy: true,
    }),
    { action: "none", disabled: true, label: "处理中..." },
  );
});

test("formatTargetDestination distinguishes project match fallback and explicit cwd", () => {
  assert.equal(
    formatTargetDestination({ project: "pylon", cwd: "/home/wenxin" }),
    "目标项目（发起盒建议）：pylon（未唯一匹配时回退 /home/wenxin）",
  );
  assert.equal(
    formatTargetDestination({ project: null, cwd: "/home/wenxin/src/pylon" }),
    "目标目录：/home/wenxin/src/pylon",
  );
  assert.equal(formatTargetDestination({}), null);
});

test("LineFrameDecoder preserves multi-byte UTF-8 characters split mid-codepoint", () => {
  const sample = JSON.stringify({
    ok: true,
    title: "请核对实际记录和描述是否一致 😀",
  }) + "\n";
  const raw = Buffer.from(sample, "utf8");
  const decoder = new LineFrameDecoder(65536);

  // Feed 1 byte at a time so every multi-byte Chinese/emoji character crosses chunk boundaries.
  const lines = [];
  for (let i = 0; i < raw.length; i += 1) {
    lines.push(...decoder.push(raw.subarray(i, i + 1)));
  }
  assert.equal(lines.length, 1);
  assert.deepEqual(JSON.parse(lines[0]), {
    ok: true,
    title: "请核对实际记录和描述是否一致 😀",
  });
});

test("callDecisionSocket handles split UTF-8 chunks across Unix socket writes", async () => {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "pylon-plugin-utf8-"));
  const sockPath = path.join(dir, "decision.sock");
  const payload = JSON.stringify({
    ok: true,
    host_label: "测试宿主",
    requests: [{ id: "apr_1", title: "请核对实际记录和描述是否一致" }],
  }) + "\n";
  const raw = Buffer.from(payload, "utf8");
  // Split right inside the 3-byte UTF-8 encoding of '实'.
  const splitIdx = raw.indexOf(Buffer.from("实", "utf8")) + 1;

  const server = net.createServer((conn) => {
    conn.once("data", () => {
      conn.write(raw.subarray(0, splitIdx));
      setTimeout(() => {
        conn.write(raw.subarray(splitIdx));
      }, 20);
    });
  });

  await new Promise((resolve) => server.listen(sockPath, resolve));
  try {
    const res = await callDecisionSocket(sockPath, { op: "list" }, 5000);
    assert.equal(res.host_label, "测试宿主");
    assert.equal(res.requests[0].title, "请核对实际记录和描述是否一致");
  } finally {
    await new Promise((resolve) => server.close(resolve));
    fs.rmSync(dir, { recursive: true, force: true });
  }
});
