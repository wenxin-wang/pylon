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
  if (!item || item.kind !== "handoff" || !navigation) {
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
  const focusHost = Boolean(navigation.supportsFocusHost);
  if (agentId && typeof navigation.openAgent === "function") {
    return {
      kind: "agent",
      serverId,
      agentId,
      focusHost,
      label: "打开会话",
    };
  }
  if (workspaceId && typeof navigation.openWorkspace === "function") {
    return {
      kind: "workspace",
      serverId,
      workspaceId,
      focusHost,
      label: "打开工作区",
    };
  }
  return null;
}

export function openApprovalSession(target, navigation) {
  if (!target || !navigation) {
    return false;
  }
  const focusOption = target.focusHost ? { focusHost: true } : {};
  if (target.kind === "agent" && typeof navigation.openAgent === "function") {
    navigation.openAgent({
      agentId: target.agentId,
      serverId: target.serverId,
      ...focusOption,
    });
    return true;
  }
  if (target.kind === "workspace" && typeof navigation.openWorkspace === "function") {
    navigation.openWorkspace({
      workspaceId: target.workspaceId,
      serverId: target.serverId,
      ...focusOption,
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
