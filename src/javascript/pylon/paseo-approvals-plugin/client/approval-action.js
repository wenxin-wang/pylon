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
  if (agentId && typeof navigation.openAgent === "function") {
    return {
      kind: "agent",
      serverId,
      agentId,
      label: "打开会话",
    };
  }
  if (workspaceId && typeof navigation.openWorkspace === "function") {
    return {
      kind: "workspace",
      serverId,
      workspaceId,
      label: "打开工作区",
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

export function buildDecisionNotice(req, { navTarget = null, navError = null } = {}) {
  if (!req) {
    return null;
  }
  if (req.status === "approved") {
    const wsPart = req.result_workspace_id ? ` ${req.result_workspace_id}` : "";
    const base = `已批准 ${req.id}：已在 ${req.target_box} 创建工作区${wsPart}`;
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
    return {
      tone: "warning",
      title: "结果未确认（请先核对目标盒）",
      text: `批准已发出但结果未确认（${req.id}）${partial}：请先在 ${req.target_box} 的 Paseo 核对会话是否已创建，切勿盲目重试。${detail}`,
    };
  }
  if (req.status === "failed") {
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

export function buildDecisionErrorNotice(err, requestId) {
  const message = err instanceof Error ? err.message : String(err);
  const prefix = requestId ? `请求 ${requestId} ` : "";
  return {
    tone: "error",
    title: "操作未确认完成",
    text: `${prefix}操作未确认完成：${message}。请先刷新核对当前状态与目标盒会话，避免重复提交。`,
  };
}

export function deriveCardAlert(item, inlineFeedback) {
  if (item?.status === "failed") {
    return {
      tone: "error",
      title: "执行失败（未创建目标会话）",
      text: item.error || "创建目标会话失败，未返回详细错误信息。",
    };
  }
  if (item?.status === "uncertain") {
    return {
      tone: "warning",
      title: `结果未确认（请先核对 ${item.target_box || "目标盒"}）`,
      text: item.error || "批准请求可能已在目标盒部分执行，请先核对目标盒 Paseo 会话状态，切勿盲目重试。",
    };
  }
  if (item?.status === "approved" && hasExplicitCwdFallback(item)) {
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
