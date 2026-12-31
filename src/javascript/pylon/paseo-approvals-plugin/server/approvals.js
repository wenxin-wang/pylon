import net from "node:net";
import { decideApprovalRpc, getApprovalRpc, listApprovalsRpc } from "../shared/approvals.js";
import { callDecisionSocket, LineFrameDecoder, MAX_FRAME_BYTES } from "./socket.js";

const INITIAL_RECONNECT_MS = 1_000;
const MAX_RECONNECT_MS = 30_000;

function socketPathFromEnv() {
  return process.env.PYLON_APPROVALS_SOCKET || "";
}

function notificationCopy(req) {
  if (req.kind === "external_link") {
    return {
      title: `外部审批：${req.source_box} (${req.host_label})`,
      body: `${req.title} — 点击查看并打开外部签名页。`,
    };
  }
  const route = `${req.source_box} → ${req.target_box || "?"}`;
  return {
    title: `跨盒转交审批：${route} (${req.host_label})`,
    body: `${req.title} — ${req.summary}`.slice(0, 220),
  };
}

export default function contribute(server) {
  const sockPath = socketPathFromEnv();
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
      conn.write(`${JSON.stringify({ op: "subscribe" })}\n`);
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
          const copy = notificationCopy(msg.request);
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

  server.handle(listApprovalsRpc, async ({ status, limit }) => {
    const fallbackLabel = server.host.label ?? server.host.id;
    if (!sockPath) {
      return {
        connected: false,
        hostLabel: fallbackLabel,
        socketPath: "",
        error: "PYLON_APPROVALS_SOCKET 未配置，请使用 pylon paseo-host 启动宿主 Paseo。",
        truncated: false,
        requests: [],
      };
    }
    try {
      const reply = await callDecisionSocket(sockPath, {
        op: "list",
        ...(status ? { status } : {}),
        ...(limit ? { limit } : {}),
      });
      return {
        connected: true,
        hostLabel: reply.host_label || fallbackLabel,
        socketPath: sockPath,
        error: null,
        truncated: Boolean(reply.truncated),
        requests: reply.requests || [],
      };
    } catch (err) {
      return {
        connected: false,
        hostLabel: fallbackLabel,
        socketPath: sockPath,
        error: err instanceof Error ? err.message : String(err),
        truncated: false,
        requests: [],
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
    };
  });

  server.handle(decideApprovalRpc, async ({ requestId, decision, note }) => {
    const reply = await callDecisionSocket(sockPath, {
      op: "decide",
      request_id: requestId,
      decision,
      ack_project: true,
      ...(note ? { note } : {}),
    });
    return {
      hostLabel: reply.host_label || server.host.label || server.host.id,
      request: reply.request,
    };
  });

  return () => {
    stopped = true;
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
