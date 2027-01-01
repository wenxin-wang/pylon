import assert from "node:assert/strict";
import net from "node:net";
import os from "node:os";
import path from "node:path";
import fs from "node:fs";
import test from "node:test";

import {
  linkHasSessionTarget,
  lookupBoxServerIds,
  requestHasSessionTarget,
  resolveBoxServerIds,
} from "../../../src/javascript/pylon/paseo-approvals-plugin/server/hosts.js";
import {
  buildDecideSocketPayload,
  buildLinkCloseSocketPayload,
  buildLinkListSocketPayload,
  buildLinkRenewSocketPayload,
  buildListSocketPayload,
  buildSubscribeSocketPayload,
  callDecisionSocket,
  createApprovalChangeHub,
  formatApprovalNotification,
  LineFrameDecoder,
  mapHostSocketEventToChange,
} from "../../../src/javascript/pylon/paseo-approvals-plugin/server/socket.js";
import {
  approvalsQueryKey,
  badgeRefetchIntervalMs,
  buildDecisionErrorNotice,
  buildDecisionNotice,
  buildLinkActionNotice,
  buildLinkErrorNotice,
  defaultLeaseSecondsForTarget,
  deriveCardAlert,
  deriveHandoffPrimaryAction,
  deriveLinkEffectiveStatus,
  deriveLinkRenewActions,
  deriveSidebarPendingBadge,
  formatLeaseDuration,
  formatLinkClosedBy,
  formatPendingBadge,
  formatSessionLabel,
  formatTargetDestination,
  hasExplicitCwdFallback,
  hasProjectDefaultFallback,
  isHostOnline,
  isHostRegistered,
  leasePresetsForTarget,
  mergeLinkBucketResults,
  openApprovalSession,
  resolveApprovalSessionNavigation,
  resolveLinkEndpointNavigation,
  resolveLinkRenewRecipientAgentId,
  resolveSelectedLeaseSeconds,
  splitLinksByState,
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
    formatTargetDestination({
      project: "pylon",
      cwd: "/home/wenxin",
      effective_cwd: "/home/wenxin/src/pylon",
    }),
    "目标项目（发起盒建议）：pylon → 实际目录：/home/wenxin/src/pylon",
  );
  assert.equal(
    formatTargetDestination({
      project: "pylon",
      cwd: "/home/wenxin",
      effective_cwd: "/home/wenxin",
    }),
    "目标项目（发起盒建议）：pylon（未落入项目目录，已回退到默认目录 /home/wenxin）",
  );
  assert.equal(
    formatTargetDestination({ project: null, cwd: "/home/wenxin/src/pylon" }),
    "目标目录：/home/wenxin/src/pylon",
  );
  assert.equal(
    formatTargetDestination({
      project: null,
      cwd: "/home/wenxin/only-in-atk",
      effective_cwd: "/home/wenxin",
    }),
    "目标目录：/home/wenxin/only-in-atk（目标盒不存在，已回退到默认目录 /home/wenxin）",
  );
  assert.equal(formatTargetDestination({}), null);

  assert.equal(
    hasExplicitCwdFallback({
      project: null,
      cwd: "/home/wenxin/only-in-atk",
      effective_cwd: "/home/wenxin",
    }),
    true,
  );
  assert.equal(
    hasExplicitCwdFallback({
      project: "pylon",
      cwd: "/home/wenxin",
      effective_cwd: "/home/wenxin/src/pylon",
    }),
    false,
  );
  assert.equal(
    hasProjectDefaultFallback({
      project: "pylon",
      cwd: "/home/wenxin",
      effective_cwd: "/home/wenxin",
    }),
    true,
  );
});

test("buildDecisionNotice and buildDecisionErrorNotice assign tones for failure, uncertain, and cwd fallback", () => {
  const normalApproved = buildDecisionNotice(
    {
      id: "apr_ok",
      status: "approved",
      target_box: "privileged",
      cwd: "/home/wenxin",
      effective_cwd: "/home/wenxin",
      result_workspace_id: "wks_1",
    },
    { navTarget: { kind: "agent", serverId: "srv_priv", agentId: "agt_1" } },
  );
  assert.equal(normalApproved.tone, "info");
  assert.match(normalApproved.text, /已批准 apr_ok/);

  const fallbackApproved = buildDecisionNotice(
    {
      id: "apr_fb",
      status: "approved",
      target_box: "privileged",
      project: null,
      cwd: "/home/wenxin/only-in-atk",
      effective_cwd: "/home/wenxin",
      result_workspace_id: "wks_2",
    },
    { navTarget: null },
  );
  assert.equal(fallbackApproved.tone, "warning");
  assert.match(fallbackApproved.title, /已回退到默认目录/);
  assert.match(fallbackApproved.text, /\/home\/wenxin\/only-in-atk/);
  assert.match(fallbackApproved.text, /\/home\/wenxin/);

  const navFailed = buildDecisionNotice(
    {
      id: "apr_nav",
      status: "approved",
      target_box: "privileged",
      cwd: "/home/wenxin",
      effective_cwd: "/home/wenxin",
      result_workspace_id: "wks_3",
    },
    { navTarget: { kind: "agent" }, navError: "route failed" },
  );
  assert.equal(navFailed.tone, "warning");
  assert.match(navFailed.text, /route failed/);

  const failed = buildDecisionNotice({
    id: "apr_fail",
    status: "failed",
    target_box: "privileged",
    error: "Directory not found: /missing",
  });
  assert.equal(failed.tone, "error");
  assert.match(failed.title, /失败/);
  assert.match(failed.text, /Directory not found/);

  const uncertain = buildDecisionNotice({
    id: "apr_unc",
    status: "uncertain",
    target_box: "privileged",
    result_workspace_id: "wks_p",
    result_agent_id: null,
    error: "prompt dispatch timed out",
  });
  assert.equal(uncertain.tone, "warning");
  assert.match(uncertain.title, /未确认/);
  assert.match(uncertain.text, /wks_p/);
  assert.match(uncertain.text, /prompt dispatch timed out/);

  const rpcErr = buildDecisionErrorNotice(new Error("socket timeout"), "apr_rpc");
  assert.equal(rpcErr.tone, "error");
  assert.match(rpcErr.text, /apr_rpc/);
  assert.match(rpcErr.text, /socket timeout/);
});

test("deriveCardAlert highlights failed, uncertain, explicit cwd fallback, and inline RPC errors", () => {
  const failedAlert = deriveCardAlert(
    { id: "apr_1", status: "failed", error: "provider crashed" },
    { tone: "error", title: "old", text: "old" },
  );
  assert.equal(failedAlert.tone, "error");
  assert.match(failedAlert.title, /执行失败/);
  assert.equal(failedAlert.text, "provider crashed");

  const uncertainAlert = deriveCardAlert({
    id: "apr_2",
    status: "uncertain",
    target_box: "privileged",
    error: "outcome unknown",
  });
  assert.equal(uncertainAlert.tone, "warning");
  assert.match(uncertainAlert.title, /privileged/);
  assert.equal(uncertainAlert.text, "outcome unknown");

  const fallbackAlert = deriveCardAlert({
    id: "apr_3",
    status: "approved",
    target_box: "privileged",
    project: null,
    cwd: "/home/wenxin/missing",
    effective_cwd: "/home/wenxin",
  });
  assert.equal(fallbackAlert.tone, "warning");
  assert.match(fallbackAlert.title, /回退到默认目录/);
  assert.match(fallbackAlert.text, /\/home\/wenxin\/missing/);

  assert.equal(
    deriveCardAlert({
      id: "apr_4",
      status: "approved",
      target_box: "privileged",
      project: null,
      cwd: "/home/wenxin",
      effective_cwd: "/home/wenxin",
    }),
    null,
  );

  const inline = { tone: "error", title: "操作未确认完成", text: "timed out" };
  assert.deepEqual(deriveCardAlert({ id: "apr_5", status: "pending" }, inline), inline);
  assert.deepEqual(deriveCardAlert({ id: "apr_6", status: "executing" }, inline), inline);
  assert.equal(deriveCardAlert({ id: "apr_7", status: "approved", cwd: "/home/wenxin", effective_cwd: "/home/wenxin" }, inline), null);
  assert.equal(deriveCardAlert({ id: "apr_8", status: "rejected" }, inline), null);
  assert.equal(deriveCardAlert({ id: "apr_9", status: "expired" }, inline), null);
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
    label: "打开会话",
  });
  assert.equal(openApprovalSession(agentTarget, navWithFocus), true);

  // Navigation without supportsFocusHost uses the same payload without focusHost.
  const legacyTarget = resolveApprovalSessionNavigation({
    item: approvedItem,
    boxServerIds: { privileged: "srv_priv" },
    hosts,
    navigation: navLegacy,
  });
  assert.equal(openApprovalSession(legacyTarget, navLegacy), true);

  // Partial workspace-only item falls back to openWorkspace without setting focusHost.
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
    label: "打开工作区",
  });
  assert.equal(openApprovalSession(wsOnlyTarget, navWithFocus), true);

  assert.deepEqual(calls, [
    ["agent", { agentId: "agt_1", serverId: "srv_priv" }],
    ["legacy-agent", { agentId: "agt_1", serverId: "srv_priv" }],
    ["workspace", { workspaceId: "wks_partial", serverId: "srv_priv" }],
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

test("socket payload builders enforce ack_link, supports_link_renew, and lease validation", () => {
  assert.deepEqual(buildListSocketPayload({ status: "pending", limit: 25 }), {
    op: "list",
    supports_link_renew: true,
    status: "pending",
    limit: 25,
  });
  assert.deepEqual(buildSubscribeSocketPayload(), {
    op: "subscribe",
    supports_link_renew: true,
  });
  assert.deepEqual(buildLinkListSocketPayload({ status: "active", limit: 20 }), {
    op: "link.list",
    status: "active",
    limit: 20,
  });
  assert.deepEqual(buildLinkCloseSocketPayload({ linkId: "apr_1" }), {
    op: "link.close",
    link_id: "apr_1",
  });
  assert.deepEqual(buildLinkRenewSocketPayload({ linkId: "apr_1" }), {
    op: "link.renew",
    link_id: "apr_1",
  });
  assert.deepEqual(buildLinkRenewSocketPayload({ linkId: "apr_1", leaseSeconds: 900 }), {
    op: "link.renew",
    link_id: "apr_1",
    lease_seconds: 900,
  });
  assert.throws(() => buildLinkRenewSocketPayload({ linkId: "apr_1", leaseSeconds: 0 }), /between 60 and 86400/);
  assert.throws(() => buildLinkRenewSocketPayload({ linkId: "apr_1", leaseSeconds: 59 }), /between 60 and 86400/);
  assert.throws(() => buildLinkRenewSocketPayload({ linkId: "apr_1", leaseSeconds: 86401 }), /between 60 and 86400/);

  // ackLink must only forward ack_link: true for strict boolean true.
  assert.deepEqual(
    buildDecideSocketPayload({
      requestId: "apr_2",
      decision: "approve",
      ackProject: true,
      ackLink: "yes",
    }),
    { op: "decide", request_id: "apr_2", decision: "approve", ack_project: true },
  );
  assert.deepEqual(
    buildDecideSocketPayload({
      requestId: "apr_2",
      decision: "approve",
      ackProject: true,
      ackLink: true,
      leaseSeconds: 0,
    }),
    {
      op: "decide",
      request_id: "apr_2",
      decision: "approve",
      ack_project: true,
      ack_link: true,
      lease_seconds: 0,
    },
  );
  assert.deepEqual(
    buildDecideSocketPayload({
      requestId: "apr_3",
      decision: "approve",
      ackLink: true,
      leaseSeconds: 300,
    }),
    {
      op: "decide",
      request_id: "apr_3",
      decision: "approve",
      ack_link: true,
      lease_seconds: 300,
    },
  );
  assert.throws(
    () => buildDecideSocketPayload({ requestId: "apr_3", decision: "approve", leaseSeconds: 30 }),
    /must be 0 or an integer between 60 and 86400/,
  );
  assert.throws(
    () => buildDecideSocketPayload({ requestId: "apr_3", decision: "approve", leaseSeconds: 1.5 }),
    /must be 0 or an integer between 60 and 86400/,
  );
  assert.throws(
    () => buildDecideSocketPayload({ requestId: "apr_3", decision: "approve", leaseSeconds: "300" }),
    /must be 0 or an integer between 60 and 86400/,
  );
});

test("mapHostSocketEventToChange, formatApprovalNotification, and callDecisionSocket error codes", async () => {
  assert.deepEqual(mapHostSocketEventToChange({ event: "link.created" }), { type: "changed" });
  assert.deepEqual(mapHostSocketEventToChange({ event: "link.updated" }), { type: "changed" });

  assert.deepEqual(
    formatApprovalNotification({
      kind: "link_renew",
      source_box: "dev",
      target_box: "privileged",
      host_label: "lappie",
      title: "续期跨盒连接：查日志",
      summary: "请补看 journalctl 报错",
    }),
    {
      title: "跨盒连接续期审批：dev → privileged (lappie)",
      body: "续期跨盒连接：查日志 — 请补看 journalctl 报错",
    },
  );
  assert.match(
    formatApprovalNotification({
      kind: "handoff",
      source_box: "dev",
      target_box: "privileged",
      host_label: "lappie",
      title: "交接",
      summary: "摘要",
    }).title,
    /^跨盒转交审批：dev → privileged/,
  );

  // Verify callDecisionSocket preserves backend error code on !ok replies.
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "pylon-plugin-code-"));
  const sockPath = path.join(dir, "decision.sock");
  const server = net.createServer((conn) => {
    conn.once("data", () => {
      conn.write(
        `${JSON.stringify({ ok: false, code: "unsupported_op", error: "unsupported decision operation: 'link.list'" })}\n`,
      );
    });
  });
  await new Promise((resolve) => server.listen(sockPath, resolve));
  try {
    await assert.rejects(
      () => callDecisionSocket(sockPath, { op: "link.list" }, 5000),
      (err) => err instanceof Error && err.code === "unsupported_op" && /unsupported decision operation/.test(err.message),
    );
  } finally {
    await new Promise((resolve) => server.close(resolve));
    fs.rmSync(dir, { recursive: true, force: true });
  }
});

test("lease presets, link status helpers, and bidirectional/renewal action derivations", () => {
  assert.equal(defaultLeaseSecondsForTarget("privileged"), 300);
  assert.equal(defaultLeaseSecondsForTarget("dev"), 1800);
  assert.equal(formatLeaseDuration(0), "仅单次（不建连）");
  assert.equal(formatLeaseDuration(300), "5 分钟");
  assert.equal(formatLeaseDuration(1800), "30 分钟");
  assert.equal(formatLeaseDuration(7200), "2 小时");
  assert.equal(formatLeaseDuration(90), "90 秒");

  const privHandoffPresets = leasePresetsForTarget("privileged", { includeOneWay: true });
  assert.deepEqual(
    privHandoffPresets.map((p) => p.seconds),
    [300, 900, 1800, 0],
  );
  const devRenewPresets = leasePresetsForTarget("dev", { includeOneWay: false });
  assert.deepEqual(
    devRenewPresets.map((p) => p.seconds),
    [900, 1800, 7200],
  );

  // Selected lease defaults and overrides.
  assert.equal(
    resolveSelectedLeaseSeconds({}, { id: "apr_1", kind: "handoff", target_box: "privileged", source_agent_id: "agt_1" }, { allowZero: true }),
    300,
  );
  assert.equal(
    resolveSelectedLeaseSeconds({}, { id: "apr_2", kind: "handoff", target_box: "dev", source_agent_id: null }, { allowZero: true }),
    0,
  );
  assert.equal(
    resolveSelectedLeaseSeconds({ apr_1: 0 }, { id: "apr_1", kind: "handoff", target_box: "privileged", source_agent_id: "agt_1" }, { allowZero: true }),
    0,
  );
  // Zero is ignored when allowZero is false (e.g. renewal duration).
  assert.equal(
    resolveSelectedLeaseSeconds({ apr_r: 0 }, { id: "apr_r", kind: "link_renew", target_box: "privileged" }, { allowZero: false }),
    300,
  );

  // Handoff action labels with bidirectional link selection.
  assert.deepEqual(
    deriveHandoffPrimaryAction({
      hasPrompt: true,
      promptReviewed: true,
      loadingPrompt: false,
      busy: false,
      canLink: true,
      leaseSeconds: 300,
    }),
    { action: "approve", disabled: false, label: "确认批准并建连（5 分钟）" },
  );
  assert.deepEqual(
    deriveHandoffPrimaryAction({
      hasPrompt: true,
      promptReviewed: true,
      loadingPrompt: false,
      busy: false,
      canLink: true,
      leaseSeconds: 0,
    }),
    { action: "approve", disabled: false, label: "确认批准（仅单次转交）" },
  );

  // Link renewal actions require expanding full message before either renew or send-once.
  assert.deepEqual(
    deriveLinkRenewActions({
      hasPrompt: true,
      promptReviewed: false,
      loadingPrompt: false,
      busy: false,
      leaseSeconds: 300,
    }),
    {
      mode: "expand",
      primary: { action: "expand", disabled: false, label: "审批（先展开全文）" },
      sendOnce: null,
    },
  );
  assert.deepEqual(
    deriveLinkRenewActions({
      hasPrompt: true,
      promptReviewed: true,
      loadingPrompt: false,
      busy: false,
      leaseSeconds: 300,
    }),
    {
      mode: "approve",
      primary: { action: "approve_renew", disabled: false, label: "批准并续期（5 分钟）" },
      sendOnce: { action: "approve_once", disabled: false, label: "仅发本条并关闭" },
    },
  );

  assert.equal(formatSessionLabel("agt_1", "修测试"), "修测试（agt_1）");
  assert.equal(formatSessionLabel("agt_1", null), "agt_1");
  assert.equal(formatLinkClosedBy("host"), "宿主");
  assert.equal(formatLinkClosedBy("send_once"), "单次放行后关闭");
  assert.equal(formatLinkClosedBy("peer_archived"), "对端会话已归档或删除");
  assert.equal(formatLinkClosedBy("dev"), "盒子 dev");

  const nowMs = Date.parse("2027-01-01T12:00:00Z");
  const activeLink = {
    id: "apr_a",
    status: "active",
    effective_status: "active",
    lease_expires_at: "2027-01-01T12:10:00Z",
  };
  const expiredLink = {
    id: "apr_e",
    status: "active",
    effective_status: "active",
    lease_expires_at: "2027-01-01T11:55:00Z",
  };
  const closedLink = {
    id: "apr_c",
    status: "closed",
    effective_status: "closed",
    lease_expires_at: "2027-01-01T12:10:00Z",
  };
  assert.equal(deriveLinkEffectiveStatus(activeLink, nowMs), "active");
  assert.equal(deriveLinkEffectiveStatus(expiredLink, nowMs), "expired");
  assert.equal(deriveLinkEffectiveStatus(closedLink, nowMs), "closed");
  const grouped = splitLinksByState([closedLink, expiredLink, activeLink], nowMs);
  assert.deepEqual(grouped.activeLinks.map((l) => l.id), ["apr_a"]);
  assert.deepEqual(grouped.expiredLinks.map((l) => l.id), ["apr_e"]);
  assert.deepEqual(grouped.openLinks.map((l) => l.id), ["apr_a", "apr_e"]);
  assert.deepEqual(grouped.closedLinks.map((l) => l.id), ["apr_c"]);
});

test("notices, alerts, and session navigation handle link_renew and cross-box links", () => {
  const handoffWithLink = buildDecisionNotice(
    {
      id: "apr_h1",
      kind: "handoff",
      status: "approved",
      target_box: "privileged",
      result_workspace_id: "wks_1",
      link_id: "apr_h1",
      lease_seconds: 300,
    },
    { link: { id: "apr_h1", lease_expires_at: "2027-01-01T12:05:00Z" } },
  );
  assert.equal(handoffWithLink.tone, "info");
  assert.match(handoffWithLink.text, /已建立双向连接 apr_h1（租约 5 分钟）/);

  const renewApproved = buildDecisionNotice(
    {
      id: "apr_r1",
      kind: "link_renew",
      status: "approved",
      target_box: "privileged",
      link_id: "apr_h1",
      lease_seconds: 900,
    },
    { link: { id: "apr_h1", lease_expires_at: "2027-01-01T12:15:00Z" } },
  );
  assert.equal(renewApproved.tone, "info");
  assert.equal(renewApproved.title, "已批准并续期");
  assert.match(renewApproved.text, /15 分钟/);
  assert.match(renewApproved.text, /UTC\+8/);

  const renewSendOnce = buildDecisionNotice({
    id: "apr_r2",
    kind: "link_renew",
    status: "approved",
    target_box: "privileged",
    link_id: "apr_h1",
    lease_seconds: 0,
  });
  assert.equal(renewSendOnce.title, "已批准并关闭连接");
  assert.match(renewSendOnce.text, /单次放行关闭/);

  const renewUncertainOnce = buildDecisionNotice({
    id: "apr_r3",
    kind: "link_renew",
    status: "uncertain",
    target_box: "privileged",
    link_id: "apr_h1",
    lease_seconds: 0,
    error: "peer timed out",
  });
  assert.equal(renewUncertainOnce.tone, "warning");
  assert.match(renewUncertainOnce.text, /连接已按单次放行关闭/);

  const renewFailedAlert = deriveCardAlert({
    id: "apr_r4",
    kind: "link_renew",
    status: "failed",
    target_box: "privileged",
    error: "recipient offline",
  });
  assert.equal(renewFailedAlert.tone, "error");
  assert.match(renewFailedAlert.title, /续期投递失败/);

  const linkRenewNotice = buildLinkActionNotice("renew", {
    id: "apr_h1",
    source_box: "dev",
    target_box: "privileged",
    lease_expires_at: "2027-01-01T12:30:00Z",
  });
  assert.equal(linkRenewNotice.tone, "info");
  assert.equal(linkRenewNotice.title, "已续期连接");
  assert.match(linkRenewNotice.text, /dev ↔ privileged/);

  const linkCloseNotice = buildLinkActionNotice("close", {
    id: "apr_h1",
    source_box: "dev",
    target_box: "privileged",
  });
  assert.equal(linkCloseNotice.title, "已关闭连接");

  const linkErrNotice = buildLinkErrorNotice("close", new Error("link_closed"), "apr_h1");
  assert.equal(linkErrNotice.tone, "error");
  assert.match(linkErrNotice.text, /apr_h1/);

  // Navigation for link_renew requests and link endpoints.
  assert.equal(
    requestHasSessionTarget({
      kind: "link_renew",
      target_box: "privileged",
      result_agent_id: "agt_priv",
    }),
    true,
  );
  assert.equal(
    linkHasSessionTarget({
      source_box: "dev",
      source_agent_id: "agt_dev",
      target_box: "privileged",
      target_agent_id: "agt_priv",
    }),
    true,
  );

  const hosts = [
    { serverId: "srv_dev", status: "online" },
    { serverId: "srv_priv", status: "online" },
  ];
  const boxServerIds = { dev: "srv_dev", privileged: "srv_priv" };
  const nav = { openAgent: () => {}, openWorkspace: () => {} };

  assert.deepEqual(
    resolveApprovalSessionNavigation({
      item: {
        kind: "link_renew",
        target_box: "privileged",
        result_agent_id: "agt_priv",
      },
      boxServerIds,
      hosts,
      navigation: nav,
    }),
    {
      kind: "agent",
      serverId: "srv_priv",
      agentId: "agt_priv",
      label: "打开接收会话",
    },
  );

  const sampleLink = {
    source_box: "dev",
    source_agent_id: "agt_dev",
    source_workspace_id: "wks_dev",
    target_box: "privileged",
    target_agent_id: "agt_priv",
    target_workspace_id: "wks_priv",
  };
  assert.deepEqual(
    resolveLinkEndpointNavigation({
      link: sampleLink,
      side: "source",
      boxServerIds,
      hosts,
      navigation: nav,
    }),
    {
      kind: "agent",
      serverId: "srv_dev",
      agentId: "agt_dev",
      label: "打开来源会话",
    },
  );
  assert.deepEqual(
    resolveLinkEndpointNavigation({
      link: sampleLink,
      side: "target",
      boxServerIds,
      hosts,
      navigation: nav,
    }),
    {
      kind: "agent",
      serverId: "srv_priv",
      agentId: "agt_priv",
      label: "打开目标会话",
    },
  );
  // Prototype keys and unregistered hosts must not navigate.
  assert.equal(
    resolveLinkEndpointNavigation({
      link: { ...sampleLink, source_box: "__proto__" },
      side: "source",
      boxServerIds,
      hosts,
      navigation: nav,
    }),
    null,
  );
});

test("R1 review regressions: mid-delivery link closure, bucketed link lists (>50), precheck errors, and recipient ID", () => {
  // B1: link_renew approved while link closed mid-delivery must NOT claim renewed.
  const closedMidDelivery = buildDecisionNotice(
    {
      id: "apr_r_closed",
      kind: "link_renew",
      status: "approved",
      target_box: "privileged",
      link_id: "apr_link_1",
      lease_seconds: 300,
    },
    {
      link: {
        id: "apr_link_1",
        status: "closed",
        closed_by: "host",
        lease_expires_at: "2027-01-01T12:00:00Z",
      },
    },
  );
  assert.equal(closedMidDelivery.tone, "warning");
  assert.match(closedMidDelivery.title, /连接已关闭，未续期/);
  assert.match(closedMidDelivery.text, /宿主/);
  assert.doesNotMatch(closedMidDelivery.text, /已续期/);

  // B2: split bucket merging preserves >50 expired links, deduplicates transitions, and flags limits.
  const fiftyOneExpired = Array.from({ length: 51 }, (_, i) => ({
    id: `apr_exp_${i}`,
    status: "active",
    effective_status: "expired",
    lease_expires_at: "2027-01-01T11:00:00Z",
  }));
  const mergedOk = mergeLinkBucketResults({
    active: {
      connected: true,
      truncated: false,
      links: [{ id: "apr_exp_0", status: "active", effective_status: "active", lease_expires_at: "2027-01-01T12:30:00Z" }],
      boxServerIds: { dev: "srv_dev" },
    },
    expired: {
      connected: true,
      truncated: false,
      links: fiftyOneExpired,
      boxServerIds: { privileged: "srv_priv" },
    },
    closed: {
      connected: true,
      truncated: false,
      links: Array.from({ length: 50 }, (_, i) => ({
        id: `apr_cls_${i}`,
        status: "closed",
        effective_status: "closed",
        lease_expires_at: "2027-01-01T10:00:00Z",
      })),
      boxServerIds: {},
    },
    activeLimit: 200,
    expiredLimit: 200,
    closedLimit: 50,
  });
  assert.equal(mergedOk.connected, true);
  assert.equal(mergedOk.links.length, 101);
  // Transitioning link apr_exp_0 keeps stricter expired status over active.
  assert.equal(mergedOk.links.find((l) => l.id === "apr_exp_0").effective_status, "expired");
  assert.equal(mergedOk.activeMayBeIncomplete, false);
  assert.equal(mergedOk.expiredMayBeIncomplete, false);
  assert.equal(mergedOk.closedMayBeIncomplete, true);
  assert.deepEqual(mergedOk.boxServerIds, { dev: "srv_dev", privileged: "srv_priv" });

  // Reaching expiredLimit flags expiredMayBeIncomplete even when truncated is false.
  const atLimit = mergeLinkBucketResults({
    active: { connected: true, truncated: false, links: [] },
    expired: {
      connected: true,
      truncated: false,
      links: Array.from({ length: 200 }, (_, i) => ({ id: `e_${i}`, status: "active", effective_status: "expired" })),
    },
    closed: { connected: true, truncated: false, links: [] },
    activeLimit: 200,
    expiredLimit: 200,
    closedLimit: 50,
  });
  assert.equal(atLimit.expiredMayBeIncomplete, true);

  // Unsupported backend short-circuits cleanly.
  const unsup = mergeLinkBucketResults({
    active: { connected: true, unsupported: true, error: "upgrade backend", links: [] },
    expired: { connected: true, unsupported: true, error: "upgrade backend", links: [] },
    closed: { connected: true, unsupported: true, error: "upgrade backend", links: [] },
  });
  assert.equal(unsup.unsupported, true);
  assert.equal(unsup.error, "upgrade backend");

  // D1: send-once link_renew failure warns that the link may still be open.
  const sendOnceFailedNotice = buildDecisionNotice({
    id: "apr_r_fail0",
    kind: "link_renew",
    status: "failed",
    target_box: "privileged",
    lease_seconds: 0,
    error: "peer offline",
  });
  assert.equal(sendOnceFailedNotice.tone, "error");
  assert.match(sendOnceFailedNotice.text, /连接未自动关闭/);
  const sendOnceFailedAlert = deriveCardAlert({
    id: "apr_r_fail0",
    kind: "link_renew",
    status: "failed",
    target_box: "privileged",
    lease_seconds: 0,
    error: "peer offline",
  });
  assert.match(sendOnceFailedAlert.text, /连接未因本次失败而关闭/);

  // D2 (gemini): link precheck failure guides user to pick one-way instead of claiming outcome unknown.
  const precheckErr = buildDecisionErrorNotice(
    new Error("target box 'privileged' does not have an active request socket on this approval service; approve with --one-way"),
    "apr_h_pre",
  );
  assert.equal(precheckErr.tone, "warning");
  assert.match(precheckErr.title, /未创建目标会话/);
  assert.match(precheckErr.text, /仅单次（不建连）/);

  // D3 (astra): link renew/close transport timeout is marked uncertain, while explicit service error stays failed.
  const linkTimeoutErr = buildLinkErrorNotice(
    "close",
    new Error("Timed out waiting for pylon approvals service; refresh to check final status"),
    "apr_link_1",
  );
  assert.equal(linkTimeoutErr.tone, "warning");
  assert.match(linkTimeoutErr.title, /未确认完成/);
  const explicitClosedErr = Object.assign(new Error("cross-box link apr_link_1 is closed"), {
    code: "link_closed",
  });
  const linkBusinessErr = buildLinkErrorNotice("renew", explicitClosedErr, "apr_link_1");
  assert.equal(linkBusinessErr.tone, "error");
  assert.match(linkBusinessErr.title, /续期连接失败/);

  // D3 (gemini): pending link_renew resolves verified recipient agent ID from associated link in both directions.
  const linkRecord = {
    id: "apr_link_1",
    source_box: "dev",
    source_agent_id: "agt_dev_1",
    target_box: "privileged",
    target_agent_id: "agt_priv_1",
  };
  assert.equal(
    resolveLinkRenewRecipientAgentId(
      { kind: "link_renew", source_box: "dev", target_box: "privileged" },
      linkRecord,
    ),
    "agt_priv_1",
  );
  assert.equal(
    resolveLinkRenewRecipientAgentId(
      { kind: "link_renew", source_box: "privileged", target_box: "dev" },
      linkRecord,
    ),
    "agt_dev_1",
  );
  assert.equal(
    resolveLinkRenewRecipientAgentId(
      { kind: "link_renew", source_box: "dev", target_box: "other" },
      linkRecord,
    ),
    null,
  );
});
