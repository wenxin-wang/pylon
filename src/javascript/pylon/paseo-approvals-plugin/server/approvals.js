import net from "node:net";
import { decideApprovalRpc, listApprovalsRpc } from "../shared/approvals.js";

const MAX_FRAME_BYTES = 128 * 1024;
const RPC_TIMEOUT_MS = 45_000;
const INITIAL_RECONNECT_MS = 1_000;
const MAX_RECONNECT_MS = 30_000;

function socketPathFromEnv() {
  return process.env.PYLON_APPROVALS_SOCKET || "";
}

function callDecisionSocket(sockPath, payload, timeoutMs = RPC_TIMEOUT_MS) {
  return new Promise((resolve, reject) => {
    if (!sockPath) {
      reject(new Error("PYLON_APPROVALS_SOCKET is not configured"));
      return;
    }
    const client = net.createConnection(sockPath);
    let settled = false;
    let buffer = "";

    const finish = (err, value) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      client.destroy();
      if (err) reject(err);
      else resolve(value);
    };

    const timer = setTimeout(() => {
      finish(new Error("Timed out waiting for pylon approvals service"));
    }, timeoutMs);

    client.on("error", (err) => {
      finish(new Error(`Cannot connect to pylon approvals socket: ${err.message}`));
    });

    client.on("connect", () => {
      client.write(`${JSON.stringify(payload)}\n`);
    });

    client.on("data", (chunk) => {
      buffer += chunk.toString("utf8");
      if (Buffer.byteLength(buffer, "utf8") > MAX_FRAME_BYTES) {
        finish(new Error("Response from pylon approvals service exceeded frame limit"));
        return;
      }
      const idx = buffer.indexOf("\n");
      if (idx === -1) return;
      const line = buffer.slice(0, idx);
      try {
        const parsed = JSON.parse(line);
        if (!parsed.ok) {
          finish(new Error(parsed.error || parsed.code || "Approval service error"));
          return;
        }
        finish(null, parsed);
      } catch (err) {
        finish(new Error(`Invalid JSON from pylon approvals service: ${err.message}`));
      }
    });

    client.on("end", () => {
      if (!settled) {
        finish(new Error("pylon approvals service closed connection before replying"));
      }
    });
  });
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
    subSocket = conn;
    let buf = "";

    conn.on("connect", () => {
      reconnectDelay = INITIAL_RECONNECT_MS;
      conn.write(`${JSON.stringify({ op: "subscribe" })}\n`);
    });

    conn.on("data", (chunk) => {
      buf += chunk.toString("utf8");
      if (Buffer.byteLength(buf, "utf8") > MAX_FRAME_BYTES * 2) {
        conn.destroy();
        return;
      }
      let idx = buf.indexOf("\n");
      while (idx !== -1) {
        const line = buf.slice(0, idx).trim();
        buf = buf.slice(idx + 1);
        idx = buf.indexOf("\n");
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
        requests: reply.requests || [],
      };
    } catch (err) {
      return {
        connected: false,
        hostLabel: fallbackLabel,
        socketPath: sockPath,
        error: err instanceof Error ? err.message : String(err),
        requests: [],
      };
    }
  });

  server.handle(decideApprovalRpc, async ({ requestId, decision, note }) => {
    const reply = await callDecisionSocket(sockPath, {
      op: "decide",
      request_id: requestId,
      decision,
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
