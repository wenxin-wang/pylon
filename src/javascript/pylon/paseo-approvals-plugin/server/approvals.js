import net from "node:net";
import {
  approvalChangesSub,
  closeLinkRpc,
  decideApprovalRpc,
  getApprovalRpc,
  listApprovalsRpc,
  listLinksRpc,
  renewLinkRpc,
} from "../shared/approvals.js";
import {
  linkHasSessionTarget,
  lookupBoxServerIds,
  requestHasSessionTarget,
} from "./hosts.js";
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
  MAX_FRAME_BYTES,
} from "./socket.js";

const INITIAL_RECONNECT_MS = 1_000;
const MAX_RECONNECT_MS = 30_000;

function socketPathFromEnv() {
  return process.env.PYLON_APPROVALS_SOCKET || "";
}

export default function contribute(server) {
  const sockPath = socketPathFromEnv();
  const changeHub = createApprovalChangeHub();
  let stopped = false;
  let reconnectDelay = INITIAL_RECONNECT_MS;
  let reconnectTimer = null;
  let subSocket = null;

  const scheduleReconnect = () => {
    if (stopped || !sockPath) return;
    if (reconnectTimer) return;
    const delay = reconnectDelay;
    reconnectDelay = Math.min(reconnectDelay * 2, MAX_RECONNECT_MS);
    reconnectTimer = setTimeout(() => {
      reconnectTimer = null;
      connectSubscriber();
    }, delay);
  };

  const connectSubscriber = () => {
    if (stopped || !sockPath) return;
    const conn = net.createConnection(sockPath);
    const decoder = new LineFrameDecoder(MAX_FRAME_BYTES * 2);
    subSocket = conn;

    conn.on("connect", () => {
      reconnectDelay = INITIAL_RECONNECT_MS;
      conn.write(`${JSON.stringify(buildSubscribeSocketPayload())}\n`);
    });

    conn.on("data", (chunk) => {
      let lines;
      try {
        lines = decoder.push(chunk);
      } catch {
        conn.destroy();
        return;
      }
      for (const rawLine of lines) {
        const line = rawLine.trim();
        if (!line) continue;
        let msg;
        try {
          msg = JSON.parse(line);
        } catch {
          continue;
        }
        if (msg.event === "request.created" && msg.request) {
          const copy = formatApprovalNotification(msg.request);
          void server.notifications
            .send({
              title: copy.title,
              body: copy.body,
              open: { type: "screen", screenId: "approvals" },
              key: `pylon-approval-${msg.request.id}`,
            })
            .catch((err) => {
              console.error("[pylon-approvals] notification send failed:", err);
            });
        }
        const change = mapHostSocketEventToChange(msg);
        if (change) {
          changeHub.publish(change);
        }
      }
    });

    const onDisconnect = () => {
      if (subSocket === conn) subSocket = null;
      scheduleReconnect();
    };

    conn.on("error", onDisconnect);
    conn.on("close", onDisconnect);
  };

  connectSubscriber();

  server.handle(listApprovalsRpc, async ({ status, limit }, ctx) => {
    const fallbackLabel = server.host.label ?? server.host.id;
    if (!sockPath) {
      return {
        connected: false,
        hostLabel: fallbackLabel,
        socketPath: "",
        error: "PYLON_APPROVALS_SOCKET 未配置，请使用 pylon paseo-host 启动宿主 Paseo。",
        truncated: false,
        requests: [],
        boxServerIds: {},
      };
    }
    try {
      const reply = await callDecisionSocket(
        sockPath,
        buildListSocketPayload({ status, limit }),
      );
      const requests = reply.requests || [];
      const boxServerIds = requests.some(requestHasSessionTarget)
        ? await lookupBoxServerIds(server.paseo ?? ctx?.paseo)
        : {};
      return {
        connected: true,
        hostLabel: reply.host_label || fallbackLabel,
        socketPath: sockPath,
        error: null,
        truncated: Boolean(reply.truncated),
        requests,
        boxServerIds,
      };
    } catch (err) {
      return {
        connected: false,
        hostLabel: fallbackLabel,
        socketPath: sockPath,
        error: err instanceof Error ? err.message : String(err),
        truncated: false,
        requests: [],
        boxServerIds: {},
      };
    }
  });

  server.handle(getApprovalRpc, async ({ requestId }) => {
    const reply = await callDecisionSocket(sockPath, {
      op: "get",
      request_id: requestId,
    });
    return {
      hostLabel: reply.host_label || server.host.label || server.host.id,
      request: reply.request,
      link: reply.link ?? null,
    };
  });

  server.handle(approvalChangesSub, (_input, { push, signal }) => changeHub.subscribe(push, signal));

  server.handle(
    decideApprovalRpc,
    async ({ requestId, decision, note, ackProject, ackLink, leaseSeconds }, ctx) => {
      const reply = await callDecisionSocket(
        sockPath,
        buildDecideSocketPayload({
          requestId,
          decision,
          note,
          ackProject,
          ackLink,
          leaseSeconds,
        }),
      );
      changeHub.publish({ type: "changed" });
      let targetServerId = null;
      if (requestHasSessionTarget(reply.request)) {
        const boxServerIds = await lookupBoxServerIds(server.paseo ?? ctx?.paseo);
        const boxName = reply.request.target_box;
        if (boxName && Object.hasOwn(boxServerIds, boxName)) {
          targetServerId = boxServerIds[boxName];
        }
      }
      return {
        hostLabel: reply.host_label || server.host.label || server.host.id,
        request: reply.request,
        link: reply.link ?? null,
        targetServerId,
      };
    },
  );

  server.handle(listLinksRpc, async ({ status, limit }, ctx) => {
    const fallbackLabel = server.host.label ?? server.host.id;
    if (!sockPath) {
      return {
        connected: false,
        unsupported: false,
        hostLabel: fallbackLabel,
        socketPath: "",
        error: "PYLON_APPROVALS_SOCKET 未配置，请使用 pylon paseo-host 启动宿主 Paseo。",
        truncated: false,
        links: [],
        boxServerIds: {},
      };
    }
    try {
      const reply = await callDecisionSocket(
        sockPath,
        buildLinkListSocketPayload({ status, limit }),
      );
      const links = reply.links || [];
      const boxServerIds = links.some(linkHasSessionTarget)
        ? await lookupBoxServerIds(server.paseo ?? ctx?.paseo)
        : {};
      return {
        connected: true,
        unsupported: false,
        hostLabel: reply.host_label || fallbackLabel,
        socketPath: sockPath,
        error: null,
        truncated: Boolean(reply.truncated),
        links,
        boxServerIds,
      };
    } catch (err) {
      const unsupported = Boolean(err && typeof err === "object" && err.code === "unsupported_op");
      return {
        connected: unsupported,
        unsupported,
        hostLabel: fallbackLabel,
        socketPath: sockPath,
        error: unsupported
          ? "当前宿主 pylon-approvals 服务版本尚不支持双向连接，请先升级并重启宿主审批服务。"
          : err instanceof Error
            ? err.message
            : String(err),
        truncated: false,
        links: [],
        boxServerIds: {},
      };
    }
  });

  server.handle(renewLinkRpc, async ({ linkId, leaseSeconds }) => {
    const reply = await callDecisionSocket(
      sockPath,
      buildLinkRenewSocketPayload({ linkId, leaseSeconds }),
    );
    changeHub.publish({ type: "changed" });
    return {
      hostLabel: reply.host_label || server.host.label || server.host.id,
      link: reply.link,
    };
  });

  server.handle(closeLinkRpc, async ({ linkId }) => {
    const reply = await callDecisionSocket(
      sockPath,
      buildLinkCloseSocketPayload({ linkId }),
    );
    changeHub.publish({ type: "changed" });
    return {
      hostLabel: reply.host_label || server.host.label || server.host.id,
      link: reply.link,
    };
  });

  return () => {
    stopped = true;
    changeHub.clear();
    if (reconnectTimer) {
      clearTimeout(reconnectTimer);
      reconnectTimer = null;
    }
    if (subSocket) {
      subSocket.destroy();
      subSocket = null;
    }
  };
}
