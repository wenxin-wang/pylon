export const HOST_LOOKUP_TIMEOUT_MS = 2_000;

function nonEmptyString(value) {
  if (typeof value !== "string") return null;
  const trimmed = value.trim();
  return trimmed ? trimmed : null;
}

function readSourceKey(entry) {
  const meta =
    entry && typeof entry === "object"
      ? (entry.metadata && typeof entry.metadata === "object"
          ? entry.metadata
          : entry.meta && typeof entry.meta === "object"
            ? entry.meta
            : null)
      : null;
  return nonEmptyString(meta?.sourceKey);
}

/**
 * Map each pylon box name (metadata.sourceKey) to its unique connected-host serverId.
 * Disabled entries are ignored; conflicting serverIds for the same box are omitted unless
 * a single unique online serverId disambiguates them.
 */
export function resolveBoxServerIds(directory) {
  const hosts = Array.isArray(directory?.hosts) ? directory.hosts : [];
  const grouped = new Map();

  for (const entry of hosts) {
    if (!entry || typeof entry !== "object") continue;
    if (entry.enabled === false) continue;
    const boxName = readSourceKey(entry);
    const serverId = nonEmptyString(entry.serverId);
    if (!boxName || !serverId) continue;
    let list = grouped.get(boxName);
    if (!list) {
      list = [];
      grouped.set(boxName, list);
    }
    list.push({ serverId, online: entry.status === "online" });
  }

  const entries = [];
  for (const [boxName, candidates] of grouped.entries()) {
    if (boxName === "__proto__" || boxName === "constructor" || boxName === "prototype") {
      continue;
    }
    const allIds = new Set(candidates.map((item) => item.serverId));
    if (allIds.size === 1) {
      entries.push([boxName, candidates[0].serverId]);
      continue;
    }
    const onlineIds = new Set(
      candidates.filter((item) => item.online).map((item) => item.serverId),
    );
    if (onlineIds.size === 1) {
      entries.push([boxName, onlineIds.values().next().value]);
    }
  }
  return Object.fromEntries(entries);
}

export function requestHasSessionTarget(request) {
  return Boolean(
    request &&
      (request.kind === "handoff" || request.kind === "link_renew") &&
      nonEmptyString(request.target_box) &&
      (nonEmptyString(request.result_agent_id) || nonEmptyString(request.result_workspace_id)),
  );
}

export function linkHasSessionTarget(link) {
  if (!link || typeof link !== "object") {
    return false;
  }
  const hasSource = Boolean(
    nonEmptyString(link.source_box) &&
      (nonEmptyString(link.source_agent_id) || nonEmptyString(link.source_workspace_id)),
  );
  const hasTarget = Boolean(
    nonEmptyString(link.target_box) &&
      (nonEmptyString(link.target_agent_id) || nonEmptyString(link.target_workspace_id)),
  );
  return hasSource || hasTarget;
}

export async function lookupBoxServerIds(paseo, timeoutMs = HOST_LOOKUP_TIMEOUT_MS) {
  if (typeof paseo?.hosts?.list !== "function") {
    return {};
  }
  let timer = null;
  const listPromise = Promise.resolve()
    .then(() => paseo.hosts.list())
    .catch(() => null);
  const timeoutPromise = new Promise((resolve) => {
    timer = setTimeout(() => resolve(null), timeoutMs);
  });
  try {
    const directory = await Promise.race([listPromise, timeoutPromise]);
    return directory ? resolveBoxServerIds(directory) : {};
  } finally {
    if (timer !== null) {
      clearTimeout(timer);
    }
  }
}
