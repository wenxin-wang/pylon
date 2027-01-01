export const PENDING_BADGE_LIMIT = 100;
export const DEFAULT_LEASE_SECONDS = 1800;
export const PRIVILEGED_LEASE_SECONDS = 300;
export const MIN_LEASE_SECONDS = 60;
export const MAX_LEASE_SECONDS = 86400;

export function approvalsQueryKey(hostId, scope) {
  const normalizedHost = hostId || "default";
  return scope ? ["pylon-approvals", normalizedHost, scope] : ["pylon-approvals", normalizedHost];
}

export function defaultLeaseSecondsForTarget(targetBox) {
  return targetBox === "privileged" ? PRIVILEGED_LEASE_SECONDS : DEFAULT_LEASE_SECONDS;
}

export function formatLeaseDuration(seconds) {
  if (seconds === 0) {
    return "仅单次（不建连）";
  }
  if (typeof seconds !== "number" || !Number.isFinite(seconds) || seconds < 0) {
    return "";
  }
  if (seconds % 3600 === 0) {
    return `${seconds / 3600} 小时`;
  }
  if (seconds % 60 === 0) {
    return `${seconds / 60} 分钟`;
  }
  return `${seconds} 秒`;
}

export function leasePresetsForTarget(targetBox, { includeOneWay = false } = {}) {
  const base =
    targetBox === "privileged"
      ? [
          { seconds: 300, label: "5 分钟（默认）", shortLabel: "5 分钟" },
          { seconds: 900, label: "15 分钟", shortLabel: "15 分钟" },
          { seconds: 1800, label: "30 分钟", shortLabel: "30 分钟" },
        ]
      : [
          { seconds: 900, label: "15 分钟", shortLabel: "15 分钟" },
          { seconds: 1800, label: "30 分钟（默认）", shortLabel: "30 分钟" },
          { seconds: 7200, label: "2 小时", shortLabel: "2 小时" },
        ];
  if (includeOneWay) {
    return [...base, { seconds: 0, label: "仅单次（不建连）", shortLabel: "仅单次" }];
  }
  return base;
}

export function resolveSelectedLeaseSeconds(selectionMap, item, { allowZero = false } = {}) {
  const id = item?.id;
  if (id && selectionMap && Object.hasOwn(selectionMap, id)) {
    const picked = selectionMap[id];
    const valid =
      typeof picked === "number" &&
      Number.isInteger(picked) &&
      ((allowZero && picked === 0) || (picked >= MIN_LEASE_SECONDS && picked <= MAX_LEASE_SECONDS));
    if (valid) {
      return picked;
    }
  }
  if (allowZero && item?.kind === "handoff" && !nonEmptyString(item?.source_agent_id)) {
    return 0;
  }
  return defaultLeaseSecondsForTarget(item?.target_box);
}

export function formatSessionLabel(agentId, title) {
  const cleanId = nonEmptyString(agentId);
  const cleanTitle = nonEmptyString(title);
  if (cleanTitle && cleanId) {
    return `${cleanTitle}（${cleanId}）`;
  }
  return cleanId || cleanTitle || "-";
}

export function deriveLinkEffectiveStatus(link, nowMs = Date.now()) {
  if (!link || link.status === "closed") {
    return "closed";
  }
  const expiresMs = Date.parse(link.lease_expires_at);
  if (!Number.isNaN(expiresMs) && expiresMs <= nowMs) {
    return "expired";
  }
  if (link.effective_status === "expired") {
    return "expired";
  }
  return "active";
}

export function splitLinksByState(links, nowMs = Date.now()) {
  const activeLinks = [];
  const expiredLinks = [];
  const closedLinks = [];
  if (!Array.isArray(links)) {
    return { activeLinks, expiredLinks, openLinks: [], closedLinks };
  }
  for (const link of links) {
    const state = deriveLinkEffectiveStatus(link, nowMs);
    if (state === "active") {
      activeLinks.push(link);
    } else if (state === "expired") {
      expiredLinks.push(link);
    } else {
      closedLinks.push(link);
    }
  }
  return {
    activeLinks,
    expiredLinks,
    openLinks: [...activeLinks, ...expiredLinks],
    closedLinks,
  };
}

export function resolveLinkRenewRecipientAgentId(item, link) {
  if (!item || item.kind !== "link_renew" || !link) {
    return null;
  }
  const targetBox = nonEmptyString(item.target_box);
  if (!targetBox) {
    return null;
  }
  if (targetBox === nonEmptyString(link.target_box)) {
    return nonEmptyString(link.target_agent_id);
  }
  if (targetBox === nonEmptyString(link.source_box)) {
    return nonEmptyString(link.source_agent_id);
  }
  return null;
}

export function mergeLinkBucketResults({
  active,
  expired,
  closed,
  activeLimit = 200,
  expiredLimit = 200,
  closedLimit = 50,
}) {
  const buckets = [active, expired, closed].filter(Boolean);
  const unsupportedBucket = buckets.find((b) => b.unsupported === true);
  if (unsupportedBucket) {
    return {
      connected: true,
      unsupported: true,
      error: unsupportedBucket.error || null,
      links: [],
      boxServerIds: {},
      activeMayBeIncomplete: false,
      expiredMayBeIncomplete: false,
      closedMayBeIncomplete: false,
    };
  }

  const failedBucket = buckets.find((b) => b.connected === false || b.error);
  const byId = new Map();
  // Priority: closed > expired > active so concurrent state transitions don't regress to a looser state.
  const rank = { active: 0, expired: 1, closed: 2 };
  for (const bucket of [active, expired, closed]) {
    if (!Array.isArray(bucket?.links)) continue;
    for (const link of bucket.links) {
      if (!link || typeof link.id !== "string" || !link.id) continue;
      const existing = byId.get(link.id);
      if (!existing) {
        byId.set(link.id, link);
        continue;
      }
      const nextRank = rank[link.effective_status] ?? (link.status === "closed" ? 2 : 0);
      const prevRank = rank[existing.effective_status] ?? (existing.status === "closed" ? 2 : 0);
      if (nextRank >= prevRank) {
        byId.set(link.id, link);
      }
    }
  }

  const boxServerIds = {};
  for (const bucket of [closed, expired, active]) {
    if (bucket?.boxServerIds && typeof bucket.boxServerIds === "object") {
      for (const [k, v] of Object.entries(bucket.boxServerIds)) {
        if (k === "__proto__" || k === "constructor" || k === "prototype") continue;
        if (typeof v === "string" && v) {
          boxServerIds[k] = v;
        }
      }
    }
  }

  const activeCount = Array.isArray(active?.links) ? active.links.length : 0;
  const expiredCount = Array.isArray(expired?.links) ? expired.links.length : 0;
  const closedCount = Array.isArray(closed?.links) ? closed.links.length : 0;

  return {
    connected: !failedBucket,
    unsupported: false,
    error: failedBucket ? failedBucket.error || "连接列表查询失败" : null,
    links: Array.from(byId.values()),
    boxServerIds,
    activeMayBeIncomplete: Boolean(active?.truncated || activeCount >= activeLimit),
    expiredMayBeIncomplete: Boolean(expired?.truncated || expiredCount >= expiredLimit),
    closedMayBeIncomplete: Boolean(closed?.truncated || closedCount >= closedLimit),
  };
}

export function formatLinkClosedBy(closedBy) {
  const clean = nonEmptyString(closedBy);
  if (!clean) return "未知";
  if (clean === "host") return "宿主";
  if (clean === "send_once") return "单次放行后关闭";
  if (clean === "peer_archived") return "对端会话已归档或删除";
  return `盒子 ${clean}`;
}

export function formatPendingBadge(result) {
  if (!result || result.connected !== true || !Array.isArray(result.requests)) {
    return null;
  }
  const count = result.requests.filter((item) => item?.status === "pending").length;
  if (count <= 0) {
    return null;
  }
  if (count > 99) {
    return "99+";
  }
  if (result.truncated) {
    return `${count}+`;
  }
  return String(count);
}

export function isHostOnline(hosts, hostId) {
  if (!Array.isArray(hosts) || !hostId) {
    return true;
  }
  const entry = hosts.find((item) => item?.serverId === hostId);
  return entry?.status === "online";
}

function nonEmptyString(value) {
  if (typeof value !== "string") return null;
  const trimmed = value.trim();
  return trimmed ? trimmed : null;
}

export function isHostRegistered(hosts, serverId) {
  const id = nonEmptyString(serverId);
  if (!id || !Array.isArray(hosts)) {
    return false;
  }
  return hosts.some((item) => item?.serverId === id);
}

export function resolveApprovalSessionNavigation({
  item,
  targetServerId,
  boxServerIds,
  hosts,
  navigation,
}) {
  if (!item || (item.kind !== "handoff" && item.kind !== "link_renew") || !navigation) {
    return null;
  }
  const agentId = nonEmptyString(item.result_agent_id);
  const workspaceId = nonEmptyString(item.result_workspace_id);
  if (!agentId && !workspaceId) {
    return null;
  }
  const targetBox = nonEmptyString(item.target_box);
  const mappedServerId =
    targetBox && boxServerIds && Object.hasOwn(boxServerIds, targetBox)
      ? nonEmptyString(boxServerIds[targetBox])
      : null;
  const serverId = nonEmptyString(targetServerId) ?? mappedServerId;
  if (!isHostRegistered(hosts, serverId)) {
    return null;
  }
  const isRenew = item.kind === "link_renew";
  if (agentId && typeof navigation.openAgent === "function") {
    return {
      kind: "agent",
      serverId,
      agentId,
      label: isRenew ? "打开接收会话" : "打开会话",
    };
  }
  if (workspaceId && typeof navigation.openWorkspace === "function") {
    return {
      kind: "workspace",
      serverId,
      workspaceId,
      label: isRenew ? "打开接收工作区" : "打开工作区",
    };
  }
  return null;
}

export function resolveLinkEndpointNavigation({
  link,
  side,
  boxServerIds,
  hosts,
  navigation,
}) {
  if (!link || (side !== "source" && side !== "target") || !navigation) {
    return null;
  }
  const boxName = nonEmptyString(side === "source" ? link.source_box : link.target_box);
  const agentId = nonEmptyString(side === "source" ? link.source_agent_id : link.target_agent_id);
  const workspaceId = nonEmptyString(
    side === "source" ? link.source_workspace_id : link.target_workspace_id,
  );
  if (!boxName || (!agentId && !workspaceId)) {
    return null;
  }
  const serverId =
    boxServerIds && Object.hasOwn(boxServerIds, boxName)
      ? nonEmptyString(boxServerIds[boxName])
      : null;
  if (!isHostRegistered(hosts, serverId)) {
    return null;
  }
  const sideLabel = side === "source" ? "来源" : "目标";
  if (agentId && typeof navigation.openAgent === "function") {
    return {
      kind: "agent",
      serverId,
      agentId,
      label: `打开${sideLabel}会话`,
    };
  }
  if (workspaceId && typeof navigation.openWorkspace === "function") {
    return {
      kind: "workspace",
      serverId,
      workspaceId,
      label: `打开${sideLabel}工作区`,
    };
  }
  return null;
}

export function openApprovalSession(target, navigation) {
  if (!target || !navigation) {
    return false;
  }
  if (target.kind === "agent" && typeof navigation.openAgent === "function") {
    navigation.openAgent({
      agentId: target.agentId,
      serverId: target.serverId,
    });
    return true;
  }
  if (target.kind === "workspace" && typeof navigation.openWorkspace === "function") {
    navigation.openWorkspace({
      workspaceId: target.workspaceId,
      serverId: target.serverId,
    });
    return true;
  }
  return false;
}

export function deriveSidebarPendingBadge({ hostOnline, isError, isFetchedAfterMount, data }) {
  if (hostOnline === false || isError === true || isFetchedAfterMount === false) {
    return null;
  }
  return formatPendingBadge(data);
}

export function badgeRefetchIntervalMs(subscriptionStatus) {
  return subscriptionStatus === "live" ? 30_000 : 10_000;
}

export function formatBeijingTime(iso) {
  if (!iso) return "";
  const ms = Date.parse(iso);
  if (Number.isNaN(ms)) return iso;
  const shifted = new Date(ms + 8 * 3600 * 1000);
  const pad = (n) => String(n).padStart(2, "0");
  return (
    `${shifted.getUTCFullYear()}-${pad(shifted.getUTCMonth() + 1)}-${pad(shifted.getUTCDate())} ` +
    `${pad(shifted.getUTCHours())}:${pad(shifted.getUTCMinutes())}:${pad(shifted.getUTCSeconds())} UTC+8`
  );
}

export function deriveHandoffPrimaryAction({
  hasPrompt,
  promptReviewed,
  loadingPrompt,
  busy,
  canLink = false,
  leaseSeconds = 0,
}) {
  if (busy) {
    return { action: "none", disabled: true, label: "处理中..." };
  }
  if (loadingPrompt) {
    return { action: "none", disabled: true, label: "正在读取全文..." };
  }
  if (hasPrompt && !promptReviewed) {
    return { action: "expand", disabled: false, label: "审批（先展开全文）" };
  }
  if (canLink) {
    if (leaseSeconds > 0) {
      return {
        action: "approve",
        disabled: false,
        label: `确认批准并建连（${formatLeaseDuration(leaseSeconds)}）`,
      };
    }
    return {
      action: "approve",
      disabled: false,
      label: "确认批准（仅单次转交）",
    };
  }
  return { action: "approve", disabled: false, label: "确认批准并创建会话" };
}

export function deriveLinkRenewActions({
  hasPrompt,
  promptReviewed,
  loadingPrompt,
  busy,
  leaseSeconds,
}) {
  if (busy) {
    return {
      mode: "busy",
      primary: { action: "none", disabled: true, label: "处理中..." },
      sendOnce: null,
    };
  }
  if (loadingPrompt) {
    return {
      mode: "loading",
      primary: { action: "none", disabled: true, label: "正在读取全文..." },
      sendOnce: null,
    };
  }
  if (hasPrompt && !promptReviewed) {
    return {
      mode: "expand",
      primary: { action: "expand", disabled: false, label: "审批（先展开全文）" },
      sendOnce: null,
    };
  }
  return {
    mode: "approve",
    primary: {
      action: "approve_renew",
      disabled: false,
      label: `批准并续期（${formatLeaseDuration(leaseSeconds)}）`,
    },
    sendOnce: {
      action: "approve_once",
      disabled: false,
      label: "仅发本条并关闭",
    },
  };
}

export function hasExplicitCwdFallback(item) {
  return Boolean(
    item &&
      !item.project &&
      typeof item.cwd === "string" &&
      item.cwd.length > 0 &&
      typeof item.effective_cwd === "string" &&
      item.effective_cwd.length > 0 &&
      item.effective_cwd !== item.cwd,
  );
}

export function hasProjectDefaultFallback(item) {
  return Boolean(
    item &&
      item.project &&
      typeof item.cwd === "string" &&
      item.cwd.length > 0 &&
      typeof item.effective_cwd === "string" &&
      item.effective_cwd.length > 0 &&
      item.effective_cwd === item.cwd,
  );
}

export function formatTargetDestination(item) {
  if (item?.project) {
    const fallback = item.cwd || "~";
    if (item.effective_cwd) {
      if (hasProjectDefaultFallback(item)) {
        return `目标项目（发起盒建议）：${item.project}（未落入项目目录，已回退到默认目录 ${item.effective_cwd}）`;
      }
      return `目标项目（发起盒建议）：${item.project} → 实际目录：${item.effective_cwd}`;
    }
    return `目标项目（发起盒建议）：${item.project}（未唯一匹配时回退 ${fallback}）`;
  }
  if (item?.cwd) {
    if (hasExplicitCwdFallback(item)) {
      return `目标目录：${item.cwd}（目标盒不存在，已回退到默认目录 ${item.effective_cwd}）`;
    }
    return `目标目录：${item.cwd}`;
  }
  return null;
}

export function buildDecisionNotice(req, { link = null, navTarget = null, navError = null } = {}) {
  if (!req) {
    return null;
  }
  const isRenew = req.kind === "link_renew";

  if (req.status === "approved") {
    if (isRenew) {
      const linkId = req.link_id || link?.id || "";
      if (req.lease_seconds === 0) {
        return {
          tone: "info",
          title: "已批准并关闭连接",
          text: `已批准 ${req.id}：消息已排队投递到 ${req.target_box}，连接 ${linkId} 已按单次放行关闭。`,
        };
      }
      if (link?.status === "closed") {
        const closedBy = link.closed_by ? `（关闭方：${formatLinkClosedBy(link.closed_by)}）` : "";
        return {
          tone: "warning",
          title: "消息已投递（连接已关闭，未续期）",
          text: `已批准 ${req.id}：消息已排队投递到 ${req.target_box}，但连接 ${linkId} 在投递期间已关闭${closedBy}，未延长租约。`,
        };
      }
      const leaseLabel =
        typeof req.lease_seconds === "number" && req.lease_seconds > 0
          ? formatLeaseDuration(req.lease_seconds)
          : "";
      const expiryPart = link?.lease_expires_at
        ? `（到期：${formatBeijingTime(link.lease_expires_at)}）`
        : "";
      return {
        tone: "info",
        title: "已批准并续期",
        text: `已批准 ${req.id}：消息已排队投递到 ${req.target_box}，连接 ${linkId} 已续期${leaseLabel ? ` ${leaseLabel}` : ""}${expiryPart}。`,
      };
    }

    const wsPart = req.result_workspace_id ? ` ${req.result_workspace_id}` : "";
    const linkId = req.link_id || link?.id || null;
    const linkPart =
      linkId && (req.lease_seconds == null || req.lease_seconds > 0)
        ? `，已建立双向连接 ${linkId}${
            typeof req.lease_seconds === "number" && req.lease_seconds > 0
              ? `（租约 ${formatLeaseDuration(req.lease_seconds)}）`
              : ""
          }`
        : "";
    const base = `已批准 ${req.id}：已在 ${req.target_box} 创建工作区${wsPart}${linkPart}`;
    const explicitFallback = hasExplicitCwdFallback(req);
    const projectFallback = hasProjectDefaultFallback(req);
    const fallbackDetail = explicitFallback
      ? `原目标目录 ${req.cwd} 在 ${req.target_box} 不存在，已回退到默认目录 ${req.effective_cwd}。`
      : projectFallback
        ? `未落入项目 ${req.project}，已回退到默认目录 ${req.effective_cwd}。`
        : "";
    if (navError) {
      return {
        tone: "warning",
        title: explicitFallback ? "已批准（目录已回退，且自动跳转失败）" : "已批准，但自动跳转失败",
        text: `${base}。${fallbackDetail}自动跳转失败：${navError}`,
      };
    }
    if (explicitFallback) {
      return {
        tone: "warning",
        title: "已批准（目标目录不存在，已回退到默认目录）",
        text: navTarget
          ? `${base}。${fallbackDetail}`
          : `${base}。${fallbackDetail}请手动切换到 ${req.target_box} 查看。`,
      };
    }
    if (projectFallback) {
      return {
        tone: "info",
        title: "已批准（已回退到默认目录）",
        text: navTarget
          ? `${base}。${fallbackDetail}`
          : `${base}。${fallbackDetail}请手动切换到 ${req.target_box} 查看。`,
      };
    }
    return {
      tone: "info",
      title: "已批准",
      text: navTarget ? base : `${base}，请手动切换到 ${req.target_box} 查看。`,
    };
  }
  if (req.status === "rejected") {
    return {
      tone: "info",
      title: "已拒绝",
      text: `已拒绝 ${req.id}`,
    };
  }
  if (req.status === "uncertain") {
    const partial =
      req.result_workspace_id || req.result_agent_id
        ? `（已返回 workspace=${req.result_workspace_id || "-"} / agent=${req.result_agent_id || "-"}）`
        : "";
    const detail = req.error ? ` 详情：${req.error}` : "";
    if (isRenew) {
      const closedNote =
        req.lease_seconds === 0 ? "连接已按单次放行关闭，" : "";
      return {
        tone: "warning",
        title: "投递结果未确认（请先核对目标盒）",
        text: `续期投递已发出但未收到确认回执（${req.id}）${partial}：${closedNote}请先在 ${req.target_box} 的 Paseo 核对消息是否已送达，切勿盲目重发。${detail}`,
      };
    }
    return {
      tone: "warning",
      title: "结果未确认（请先核对目标盒）",
      text: `批准已发出但结果未确认（${req.id}）${partial}：请先在 ${req.target_box} 的 Paseo 核对会话是否已创建，切勿盲目重试。${detail}`,
    };
  }
  if (req.status === "failed") {
    if (isRenew) {
      const stillOpenNote =
        req.lease_seconds === 0
          ? " 本次单次放行失败，连接未自动关闭，请在下方「双向连接」核对并按需手动关闭。"
          : "";
      return {
        tone: "error",
        title: "续期投递失败",
        text: `批准已记录，但向 ${req.target_box} 投递消息失败（${req.id}）：${req.error || "未知错误"}${stillOpenNote}`,
      };
    }
    return {
      tone: "error",
      title: "创建目标会话失败",
      text: `批准已记录，但创建目标会话失败（${req.id}）：${req.error || "未知错误"}`,
    };
  }
  return {
    tone: "info",
    title: "状态已更新",
    text: `已更新 ${req.id}：${req.status}`,
  };
}

function isLinkPrecheckRejection(message) {
  return (
    typeof message === "string" &&
    (/cannot open a bidirectional link because/i.test(message) ||
      /does not have an active request socket/i.test(message))
  );
}

function isUncertainTransportError(err, message) {
  if (err && typeof err === "object" && typeof err.code === "string" && err.code) {
    return false;
  }
  return (
    typeof message === "string" &&
    /timed out|closed connection before replying|cannot connect to pylon approvals socket|network|econnreset|epipe|aborted/i.test(
      message,
    )
  );
}

export function buildDecisionErrorNotice(err, requestId) {
  const message = err instanceof Error ? err.message : String(err);
  const prefix = requestId ? `请求 ${requestId} ` : "";
  if (isLinkPrecheckRejection(message)) {
    return {
      tone: "warning",
      title: "无法建立双向连接（未创建目标会话）",
      text: `${prefix}仍处于待审批状态，未创建目标会话。原因：${message}。如需继续转交，请在卡片中选择「仅单次（不建连）」后重新批准。`,
    };
  }
  return {
    tone: "error",
    title: "操作未确认完成",
    text: `${prefix}操作未确认完成：${message}。请先刷新核对当前状态与目标盒会话，避免重复提交。`,
  };
}

export function buildLinkActionNotice(action, link) {
  if (!link) return null;
  const route = `${link.source_box} ↔ ${link.target_box}`;
  if (action === "renew") {
    return {
      tone: "info",
      title: "已续期连接",
      text: `已为连接 ${link.id}（${route}）续期至 ${formatBeijingTime(link.lease_expires_at)}。`,
    };
  }
  if (action === "close") {
    return {
      tone: "info",
      title: "已关闭连接",
      text: `已关闭连接 ${link.id}（${route}），两端会话不再允许继续往返投递。`,
    };
  }
  return null;
}

export function buildLinkErrorNotice(action, err, linkId) {
  const message = err instanceof Error ? err.message : String(err);
  const actionLabel = action === "close" ? "关闭连接" : "续期连接";
  const prefix = linkId ? `连接 ${linkId} ` : "";
  if (isUncertainTransportError(err, message)) {
    return {
      tone: "warning",
      title: `${actionLabel}未确认完成`,
      text: `${prefix}${actionLabel}未收到明确回执：${message}。宿主可能已完成处理，请先刷新核对连接当前状态。`,
    };
  }
  return {
    tone: "error",
    title: `${actionLabel}失败`,
    text: `${prefix}${actionLabel}失败：${message}`,
  };
}

export function deriveCardAlert(item, inlineFeedback) {
  const isRenew = item?.kind === "link_renew";
  if (item?.status === "failed") {
    const stillOpenNote =
      isRenew && item?.lease_seconds === 0
        ? " 连接未因本次失败而关闭，请在下方「双向连接」核对并按需手动关闭。"
        : "";
    return {
      tone: "error",
      title: isRenew ? "续期投递失败（消息未送达）" : "执行失败（未创建目标会话）",
      text: `${
        item.error ||
        (isRenew ? "向目标盒投递消息失败，未返回详细错误信息。" : "创建目标会话失败，未返回详细错误信息。")
      }${stillOpenNote}`,
    };
  }
  if (item?.status === "uncertain") {
    return {
      tone: "warning",
      title: `${isRenew ? "投递结果未确认" : "结果未确认"}（请先核对 ${item.target_box || "目标盒"}）`,
      text:
        item.error ||
        (isRenew
          ? "续期消息可能已发往目标盒，请先核对目标盒 Paseo 会话状态，切勿盲目重发。"
          : "批准请求可能已在目标盒部分执行，请先核对目标盒 Paseo 会话状态，切勿盲目重试。"),
    };
  }
  if (item?.status === "approved" && !isRenew && hasExplicitCwdFallback(item)) {
    return {
      tone: "warning",
      title: "目标目录不存在，已回退到默认目录",
      text: `原指定目录 ${item.cwd} 在 ${item.target_box || "目标盒"} 不存在，已自动回退到默认目录 ${item.effective_cwd} 创建会话。`,
    };
  }
  if (item?.error) {
    return {
      tone: "error",
      title: "错误信息",
      text: item.error,
    };
  }
  if (inlineFeedback && (item?.status === "pending" || item?.status === "executing")) {
    return inlineFeedback;
  }
  return null;
}
