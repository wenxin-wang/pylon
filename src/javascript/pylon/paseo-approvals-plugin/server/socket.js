import net from "node:net";

export const MAX_FRAME_BYTES = 256 * 1024;
// Stay strictly under Paseo 0.23.0's 30s plugin RPC timeout.
export const RPC_TIMEOUT_MS = 25_000;

export class LineFrameDecoder {
  constructor(maxBytes = MAX_FRAME_BYTES) {
    this.maxBytes = maxBytes;
    this.chunks = [];
    this.bufferedBytes = 0;
  }

  push(chunk) {
    const buf = Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk);
    if (buf.length === 0) return [];
    this.chunks.push(buf);
    this.bufferedBytes += buf.length;
    if (this.bufferedBytes > this.maxBytes) {
      throw new Error("Response from pylon approvals service exceeded frame limit");
    }
    const merged = this.chunks.length === 1 ? this.chunks[0] : Buffer.concat(this.chunks, this.bufferedBytes);
    const lines = [];
    let start = 0;
    while (true) {
      const nl = merged.indexOf(0x0a, start);
      if (nl === -1) break;
      // Decode complete UTF-8 line bytes only after framing, never mid-codepoint.
      lines.push(merged.subarray(start, nl).toString("utf8"));
      start = nl + 1;
    }
    if (start > 0) {
      const remainder = merged.subarray(start);
      this.chunks = remainder.length > 0 ? [Buffer.from(remainder)] : [];
      this.bufferedBytes = remainder.length;
    } else if (this.chunks.length > 1) {
      this.chunks = [merged];
    }
    return lines;
  }
}

export const MIN_LEASE_SECONDS = 60;
export const MAX_LEASE_SECONDS = 86400;

function validateOptionalLeaseSeconds(leaseSeconds, { allowZero }) {
  if (leaseSeconds === undefined || leaseSeconds === null) {
    return null;
  }
  if (typeof leaseSeconds !== "number" || !Number.isInteger(leaseSeconds)) {
    throw new Error(
      allowZero
        ? `leaseSeconds must be 0 or an integer between ${MIN_LEASE_SECONDS} and ${MAX_LEASE_SECONDS}`
        : `leaseSeconds must be an integer between ${MIN_LEASE_SECONDS} and ${MAX_LEASE_SECONDS}`,
    );
  }
  if (leaseSeconds === 0 && allowZero) {
    return 0;
  }
  if (leaseSeconds < MIN_LEASE_SECONDS || leaseSeconds > MAX_LEASE_SECONDS) {
    throw new Error(
      allowZero
        ? `leaseSeconds must be 0 or an integer between ${MIN_LEASE_SECONDS} and ${MAX_LEASE_SECONDS}`
        : `leaseSeconds must be an integer between ${MIN_LEASE_SECONDS} and ${MAX_LEASE_SECONDS}`,
    );
  }
  return leaseSeconds;
}

export function buildListSocketPayload({ status, limit } = {}) {
  return {
    op: "list",
    supports_link_renew: true,
    ...(status ? { status } : {}),
    ...(limit ? { limit } : {}),
  };
}

export function buildSubscribeSocketPayload() {
  return {
    op: "subscribe",
    supports_link_renew: true,
  };
}

export function buildDecideSocketPayload({
  requestId,
  decision,
  note,
  ackProject,
  ackLink,
  leaseSeconds,
}) {
  const validatedLease = validateOptionalLeaseSeconds(leaseSeconds, { allowZero: true });
  return {
    op: "decide",
    request_id: requestId,
    decision,
    ...(ackProject === true ? { ack_project: true } : {}),
    ...(ackLink === true ? { ack_link: true } : {}),
    ...(validatedLease !== null ? { lease_seconds: validatedLease } : {}),
    ...(note ? { note } : {}),
  };
}

export function buildLinkListSocketPayload({ status, limit } = {}) {
  return {
    op: "link.list",
    ...(status ? { status } : {}),
    ...(limit ? { limit } : {}),
  };
}

export function buildLinkRenewSocketPayload({ linkId, leaseSeconds }) {
  const validatedLease = validateOptionalLeaseSeconds(leaseSeconds, { allowZero: false });
  return {
    op: "link.renew",
    link_id: linkId,
    ...(validatedLease !== null ? { lease_seconds: validatedLease } : {}),
  };
}

export function buildLinkCloseSocketPayload({ linkId }) {
  return {
    op: "link.close",
    link_id: linkId,
  };
}

export function formatApprovalNotification(req) {
  if (req.kind === "external_link") {
    return {
      title: `外部审批：${req.source_box} (${req.host_label})`,
      body: `${req.title} — 点击查看并打开外部签名页。`,
    };
  }
  const route = `${req.source_box} → ${req.target_box || "?"}`;
  if (req.kind === "link_renew") {
    return {
      title: `跨盒连接续期审批：${route} (${req.host_label})`,
      body: `${req.title} — ${req.summary}`.slice(0, 220),
    };
  }
  return {
    title: `跨盒转交审批：${route} (${req.host_label})`,
    body: `${req.title} — ${req.summary}`.slice(0, 220),
  };
}

export function mapHostSocketEventToChange(msg) {
  if (!msg || typeof msg !== "object") return null;
  if (
    msg.event === "request.created" ||
    msg.event === "request.updated" ||
    msg.event === "link.created" ||
    msg.event === "link.updated"
  ) {
    return { type: "changed" };
  }
  if (msg.event === "ready") {
    return { type: "reconnected" };
  }
  return null;
}

export function createApprovalChangeHub({ maxSubscribers = 64 } = {}) {
  const subscribers = new Set();

  function subscribe(push, signal) {
    if (signal?.aborted) {
      return () => {};
    }
    if (subscribers.size >= maxSubscribers) {
      throw new Error("Too many approval change subscribers");
    }

    let closed = false;
    let inFlight = false;
    let pending = null;

    const drain = async (firstEvent) => {
      inFlight = true;
      let current = firstEvent;
      try {
        while (current && !closed && !signal?.aborted) {
          try {
            await push(current);
          } catch {
            pending = null;
            break;
          }
          current = pending;
          pending = null;
        }
      } finally {
        inFlight = false;
      }
    };

    const entry = {
      enqueue(event) {
        if (closed || signal?.aborted) return;
        if (inFlight) {
          if (!pending || event.type === "changed") {
            pending = event;
          }
          return;
        }
        void drain(event);
      },
      close() {
        if (closed) return;
        closed = true;
        pending = null;
        subscribers.delete(entry);
        signal?.removeEventListener?.("abort", unsubscribe);
      },
    };

    const unsubscribe = () => {
      entry.close();
    };

    subscribers.add(entry);
    signal?.addEventListener?.("abort", unsubscribe, { once: true });
    return unsubscribe;
  }

  function publish(event) {
    if (!event) return;
    for (const entry of Array.from(subscribers)) {
      entry.enqueue(event);
    }
  }

  function clear() {
    for (const entry of Array.from(subscribers)) {
      entry.close();
    }
  }

  return {
    subscribe,
    publish,
    clear,
    size: () => subscribers.size,
  };
}

export function callDecisionSocket(sockPath, payload, timeoutMs = RPC_TIMEOUT_MS) {
  return new Promise((resolve, reject) => {
    if (!sockPath) {
      reject(new Error("PYLON_APPROVALS_SOCKET is not configured"));
      return;
    }
    const client = net.createConnection(sockPath);
    const decoder = new LineFrameDecoder(MAX_FRAME_BYTES);
    let settled = false;

    const finish = (err, value) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      client.destroy();
      if (err) reject(err);
      else resolve(value);
    };

    const timer = setTimeout(() => {
      finish(new Error("Timed out waiting for pylon approvals service; refresh to check final status"));
    }, timeoutMs);

    client.on("error", (err) => {
      finish(new Error(`Cannot connect to pylon approvals socket: ${err.message}`));
    });

    client.on("connect", () => {
      client.write(`${JSON.stringify(payload)}\n`);
    });

    client.on("data", (chunk) => {
      let lines;
      try {
        lines = decoder.push(chunk);
      } catch (err) {
        finish(err instanceof Error ? err : new Error(String(err)));
        return;
      }
      if (lines.length === 0) return;
      try {
        const parsed = JSON.parse(lines[0]);
        if (!parsed.ok) {
          const serviceErr = new Error(parsed.error || parsed.code || "Approval service error");
          if (typeof parsed.code === "string" && parsed.code) {
            serviceErr.code = parsed.code;
          }
          finish(serviceErr);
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
