export const PENDING_BADGE_LIMIT = 100;

export function approvalsQueryKey(hostId, scope) {
  const normalizedHost = hostId || "default";
  return scope ? ["pylon-approvals", normalizedHost, scope] : ["pylon-approvals", normalizedHost];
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

export function deriveSidebarPendingBadge({ hostOnline, isError, isFetchedAfterMount, data }) {
  if (hostOnline === false || isError === true || isFetchedAfterMount === false) {
    return null;
  }
  return formatPendingBadge(data);
}

export function badgeRefetchIntervalMs(subscriptionStatus) {
  return subscriptionStatus === "live" ? 30_000 : 10_000;
}

export function deriveHandoffPrimaryAction({ hasPrompt, promptReviewed, loadingPrompt, busy }) {
  if (busy) {
    return { action: "none", disabled: true, label: "处理中..." };
  }
  if (loadingPrompt) {
    return { action: "none", disabled: true, label: "正在读取全文..." };
  }
  if (hasPrompt && !promptReviewed) {
    return { action: "expand", disabled: false, label: "审批（先展开全文）" };
  }
  return { action: "approve", disabled: false, label: "确认批准并创建会话" };
}

export function formatTargetDestination(item) {
  if (item?.project) {
    const fallback = item.cwd || "~";
    return `目标项目（发起盒建议）：${item.project}（未唯一匹配时回退 ${fallback}）`;
  }
  if (item?.cwd) {
    return `目标目录：${item.cwd}`;
  }
  return null;
}
