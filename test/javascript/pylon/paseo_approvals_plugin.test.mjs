import assert from "node:assert/strict";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import fs from "node:fs";
import test from "node:test";

import {
  lookupBoxServerIds,
  requestHasSessionTarget,
  resolveBoxServerIds,
} from "../../../src/javascript/pylon/paseo-approvals-plugin/server/hosts.js";
import {
  buildDecideSocketPayload,
  callDecisionSocket,
  createApprovalChangeHub,
  LineFrameDecoder,
  mapHostSocketEventToChange,
} from "../../../src/javascript/pylon/paseo-approvals-plugin/server/socket.js";
import {
  approvalsQueryKey,
  badgeRefetchIntervalMs,
  deriveHandoffPrimaryAction,
  deriveSidebarPendingBadge,
  formatPendingBadge,
  formatTargetDestination,
  isHostOnline,
  isHostRegistered,
  openApprovalSession,
  resolveApprovalSessionNavigation,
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

test("formatPendingBadge formats counts, caps at 99+, handles truncation and disconnect", () => {
  assert.equal(formatPendingBadge(undefined), null);
  assert.equal(formatPendingBadge({ connected: false, requests: [{ status: "pending" }] }), null);
  assert.equal(formatPendingBadge({ connected: true, requests: [] }), null);
  assert.equal(
    formatPendingBadge({
      connected: true,
      requests: [{ status: "approved" }, { status: "expired" }],
    }),
    null,
  );
  assert.equal(
    formatPendingBadge({
      connected: true,
      requests: [{ status: "pending" }, { status: "approved" }, { status: "pending" }],
    }),
    "2",
  );
  assert.equal(
    formatPendingBadge({
      connected: true,
      truncated: true,
      requests: [{ status: "pending" }, { status: "pending" }],
    }),
    "2+",
  );
  assert.equal(
    formatPendingBadge({
      connected: true,
      truncated: false,
      requests: Array.from({ length: 99 }, () => ({ status: "pending" })),
    }),
    "99",
  );
  assert.equal(
    formatPendingBadge({
      connected: true,
      truncated: false,
      requests: Array.from({ length: 100 }, () => ({ status: "pending" })),
    }),
    "99+",
  );
  assert.deepEqual(approvalsQueryKey("srv_1"), ["pylon-approvals", "srv_1"]);
  assert.deepEqual(approvalsQueryKey("srv_1", "pending"), ["pylon-approvals", "srv_1", "pending"]);
  assert.deepEqual(approvalsQueryKey("", "list"), ["pylon-approvals", "default", "list"]);
  assert.equal(badgeRefetchIntervalMs("live"), 30_000);
  assert.equal(badgeRefetchIntervalMs("error"), 10_000);
  assert.equal(badgeRefetchIntervalMs("offline"), 10_000);
});

test("isHostOnline and deriveSidebarPendingBadge hide stale badge on disconnect or query error", () => {
  const hostsOnline = [{ serverId: "srv_1", label: "host", status: "online" }];
  const hostsOffline = [{ serverId: "srv_1", label: "host", status: "offline" }];
  const hostsReconnecting = [{ serverId: "srv_1", label: "host", status: "connecting" }];
  const staleData = {
    connected: true,
    requests: [{ status: "pending" }, { status: "pending" }],
  };

  assert.equal(isHostOnline(hostsOnline, "srv_1"), true);
  assert.equal(isHostOnline(hostsOffline, "srv_1"), false);
  assert.equal(isHostOnline(hostsReconnecting, "srv_1"), false);
  assert.equal(isHostOnline(hostsOnline, "srv_other"), false);

  assert.equal(
    deriveSidebarPendingBadge({
      hostOnline: true,
      isError: false,
      isFetchedAfterMount: true,
      data: staleData,
    }),
    "2",
  );
  assert.equal(
    deriveSidebarPendingBadge({
      hostOnline: true,
      isError: false,
      isFetchedAfterMount: false,
      data: staleData,
    }),
    null,
  );
  assert.equal(
    deriveSidebarPendingBadge({
      hostOnline: false,
      isError: false,
      isFetchedAfterMount: true,
      data: staleData,
    }),
    null,
  );
  assert.equal(
    deriveSidebarPendingBadge({
      hostOnline: true,
      isError: true,
      isFetchedAfterMount: true,
      data: staleData,
    }),
    null,
  );
});

test("mapHostSocketEventToChange maps host approval events cleanly", () => {
  assert.deepEqual(mapHostSocketEventToChange({ event: "request.created" }), { type: "changed" });
  assert.deepEqual(mapHostSocketEventToChange({ event: "request.updated" }), { type: "changed" });
  assert.deepEqual(mapHostSocketEventToChange({ event: "ready" }), { type: "reconnected" });
  assert.equal(mapHostSocketEventToChange({ event: "unknown" }), null);
  assert.equal(mapHostSocketEventToChange(null), null);
});

test("createApprovalChangeHub fans out, coalesces slow pushes, isolates failures, and cleans up", async () => {
  const hub = createApprovalChangeHub({ maxSubscribers: 2 });
  const receivedA = [];
  let releaseFirstPush;
  const firstPushHeld = new Promise((resolve) => {
    releaseFirstPush = resolve;
  });

  const controllerA = new AbortController();
  const unsubA = hub.subscribe(async (event) => {
    receivedA.push(event);
    if (receivedA.length === 1) {
      await firstPushHeld;
    }
  }, controllerA.signal);

  const receivedB = [];
  const unsubB = hub.subscribe(async (event) => {
    receivedB.push(event);
    throw new Error("transient client disconnect");
  });

  assert.equal(hub.size(), 2);
  assert.throws(() => hub.subscribe(async () => {}), /Too many approval change subscribers/);

  // Publish a burst while subscriber A's first push is still in flight.
  hub.publish({ type: "changed" });
  hub.publish({ type: "reconnected" });
  hub.publish({ type: "changed" });
  hub.publish({ type: "reconnected" });

  releaseFirstPush();
  await new Promise((resolve) => setTimeout(resolve, 20));

  // First event plus one coalesced follow-up preferring "changed" over "reconnected".
  assert.deepEqual(receivedA, [{ type: "changed" }, { type: "changed" }]);
  assert.deepEqual(receivedB, [{ type: "changed" }]);

  // Abort cleans up subscriber A and unsubB cleans up subscriber B.
  controllerA.abort();
  assert.equal(hub.size(), 1);
  unsubA();
  unsubB();
  assert.equal(hub.size(), 0);

  // Already-aborted signal is ignored without registering.
  const aborted = new AbortController();
  aborted.abort();
  hub.subscribe(async () => {}, aborted.signal);
  assert.equal(hub.size(), 0);
});

test("resolveBoxServerIds maps unique sourceKeys, prefers single online entry, and omits ambiguous boxes", () => {
  const mapped = resolveBoxServerIds({
    hosts: [
      {
        serverId: "srv_priv",
        enabled: true,
        status: "online",
        metadata: { sourceKey: "privileged" },
      },
      // Duplicate registration with the same serverId is unambiguous.
      {
        serverId: "srv_priv",
        enabled: true,
        status: "offline",
        meta: { sourceKey: "privileged" },
      },
      // Disabled registration is ignored.
      {
        serverId: "srv_disabled",
        enabled: false,
        status: "online",
        metadata: { sourceKey: "dev" },
      },
      {
        serverId: "srv_dev_live",
        enabled: true,
        status: "online",
        metadata: { sourceKey: "dev" },
      },
      // Stale offline entry with different serverId loses to single online entry.
      {
        serverId: "srv_dev_old",
        enabled: true,
        status: "offline",
        metadata: { sourceKey: "dev" },
      },
      // Two distinct online serverIds for the same box are ambiguous -> omitted.
      {
        serverId: "srv_amb_1",
        enabled: true,
        status: "online",
        metadata: { sourceKey: "ambiguous" },
      },
      {
        serverId: "srv_amb_2",
        enabled: true,
        status: "online",
        metadata: { sourceKey: "ambiguous" },
      },
      // Two distinct offline serverIds with no online winner -> omitted.
      {
        serverId: "srv_off_1",
        enabled: true,
        status: "offline",
        metadata: { sourceKey: "offline_dup" },
      },
      {
        serverId: "srv_off_2",
        enabled: true,
        status: "offline",
        metadata: { sourceKey: "offline_dup" },
      },
      // Prototype keys are ignored safely.
      {
        serverId: "srv_proto",
        enabled: true,
        status: "online",
        metadata: { sourceKey: "__proto__" },
      },
      {
        serverId: null,
        enabled: true,
        status: "online",
        metadata: { sourceKey: "missing_id" },
      },
    ],
  });

  assert.deepEqual(mapped, {
    privileged: "srv_priv",
    dev: "srv_dev_live",
  });
  assert.equal(Object.hasOwn(mapped, "__proto__"), false);
  assert.equal(Object.prototype.polluted, undefined);
});

test("requestHasSessionTarget and lookupBoxServerIds handle missing APIs, rejections, and timeouts", async () => {
  assert.equal(
    requestHasSessionTarget({
      kind: "handoff",
      target_box: "privileged",
      result_agent_id: "agt_1",
      result_workspace_id: null,
    }),
    true,
  );
  assert.equal(
    requestHasSessionTarget({
      kind: "handoff",
      target_box: "privileged",
      result_agent_id: null,
      result_workspace_id: "wks_1",
    }),
    true,
  );
  assert.equal(
    requestHasSessionTarget({
      kind: "handoff",
      target_box: "privileged",
      result_agent_id: null,
      result_workspace_id: null,
    }),
    false,
  );
  assert.equal(
    requestHasSessionTarget({
      kind: "external_link",
      target_box: "privileged",
      result_agent_id: "agt_1",
    }),
    false,
  );

  assert.deepEqual(await lookupBoxServerIds(null), {});
  assert.deepEqual(
    await lookupBoxServerIds({
      hosts: {
        list: async () => ({
          hosts: [{ serverId: "srv_priv", enabled: true, status: "online", metadata: { sourceKey: "privileged" } }],
        }),
      },
    }),
    { privileged: "srv_priv" },
  );
  assert.deepEqual(
    await lookupBoxServerIds({
      hosts: {
        list: async () => {
          throw new Error("daemon offline");
        },
      },
    }),
    {},
  );
  assert.deepEqual(
    await lookupBoxServerIds(
      {
        hosts: {
          list: () => new Promise(() => {}),
        },
      },
      20,
    ),
    {},
  );
});

test("resolveApprovalSessionNavigation and openApprovalSession guard host registration and support agent/workspace fallback", () => {
  const hosts = [
    { serverId: "srv_host", label: "lappie", status: "online" },
    { serverId: "srv_priv", label: "privileged-lappie", status: "idle" },
  ];
  assert.equal(isHostRegistered(hosts, "srv_priv"), true);
  assert.equal(isHostRegistered(hosts, "srv_unknown"), false);
  assert.equal(isHostRegistered(null, "srv_priv"), false);

  const calls = [];
  const navWithFocus = {
    supportsFocusHost: true,
    openAgent: (input) => calls.push(["agent", input]),
    openWorkspace: (input) => calls.push(["workspace", input]),
  };
  const navLegacy = {
    openAgent: (input) => calls.push(["legacy-agent", input]),
    openWorkspace: (input) => calls.push(["legacy-workspace", input]),
  };

  const approvedItem = {
    kind: "handoff",
    status: "approved",
    target_box: "privileged",
    result_workspace_id: "wks_1",
    result_agent_id: "agt_1",
  };

  const agentTarget = resolveApprovalSessionNavigation({
    item: approvedItem,
    targetServerId: "srv_priv",
    boxServerIds: { privileged: "srv_other" },
    hosts,
    navigation: navWithFocus,
  });
  assert.deepEqual(agentTarget, {
    kind: "agent",
    serverId: "srv_priv",
    agentId: "agt_1",
    focusHost: true,
    label: "打开会话",
  });
  assert.equal(openApprovalSession(agentTarget, navWithFocus), true);

  // Legacy navigation without supportsFocusHost omits focusHost.
  const legacyTarget = resolveApprovalSessionNavigation({
    item: approvedItem,
    boxServerIds: { privileged: "srv_priv" },
    hosts,
    navigation: navLegacy,
  });
  assert.equal(openApprovalSession(legacyTarget, navLegacy), true);

  // Partial workspace-only item falls back to openWorkspace.
  const wsOnlyTarget = resolveApprovalSessionNavigation({
    item: {
      kind: "handoff",
      status: "uncertain",
      target_box: "privileged",
      result_workspace_id: "wks_partial",
      result_agent_id: null,
    },
    boxServerIds: { privileged: "srv_priv" },
    hosts,
    navigation: navWithFocus,
  });
  assert.deepEqual(wsOnlyTarget, {
    kind: "workspace",
    serverId: "srv_priv",
    workspaceId: "wks_partial",
    focusHost: true,
    label: "打开工作区",
  });
  assert.equal(openApprovalSession(wsOnlyTarget, navWithFocus), true);

  assert.deepEqual(calls, [
    ["agent", { agentId: "agt_1", serverId: "srv_priv", focusHost: true }],
    ["legacy-agent", { agentId: "agt_1", serverId: "srv_priv" }],
    ["workspace", { workspaceId: "wks_partial", serverId: "srv_priv", focusHost: true }],
  ]);

  // Unregistered serverId must NOT navigate (prevents redirecting to a wrong host).
  assert.equal(
    resolveApprovalSessionNavigation({
      item: approvedItem,
      targetServerId: "srv_unregistered",
      hosts,
      navigation: navWithFocus,
    }),
    null,
  );
  // Missing navigation prop on older Paseo clients hides navigation cleanly.
  assert.equal(
    resolveApprovalSessionNavigation({
      item: approvedItem,
      targetServerId: "srv_priv",
      hosts,
      navigation: undefined,
    }),
    null,
  );
  // Prototype key lookup must not resolve.
  assert.equal(
    resolveApprovalSessionNavigation({
      item: { ...approvedItem, target_box: "toString" },
      boxServerIds: { privileged: "srv_priv" },
      hosts,
      navigation: navWithFocus,
    }),
    null,
  );
});
