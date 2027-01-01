import { useHosts, useRpc, useSubscription } from "@getpaseo/plugin/client";
import { useMutation, useQuery, useQueryClient } from "@tanstack/react-query";
import { useEffect, useMemo, useRef, useState } from "react";
import { Pressable, ScrollView, Text, View } from "react-native";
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
  approvalsQueryKey,
  buildDecisionErrorNotice,
  buildDecisionNotice,
  buildLinkActionNotice,
  buildLinkErrorNotice,
  deriveCardAlert,
  deriveHandoffPrimaryAction,
  deriveLinkEffectiveStatus,
  deriveLinkRenewActions,
  formatBeijingTime,
  formatLeaseDuration,
  formatLinkClosedBy,
  formatTargetDestination,
  isHostOnline,
  leasePresetsForTarget,
  mergeLinkBucketResults,
  openApprovalSession,
  resolveApprovalSessionNavigation,
  resolveLinkEndpointNavigation,
  resolveLinkRenewRecipientAgentId,
  resolveSelectedLeaseSeconds,
  splitLinksByState,
} from "./approval-action.js";
import { openExternalHttps } from "./web.js";

const EMPTY_SUB_INPUT = {};
const ACTIVE_LINKS_LIMIT = 200;
const EXPIRED_LINKS_LIMIT = 200;
const CLOSED_LINKS_LIMIT = 50;

export function ApprovalChangeSubscriber({ hostId, onStatusChange }) {
  const queryClient = useQueryClient();
  const sub = useSubscription(approvalChangesSub, EMPTY_SUB_INPUT, () => {
    void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
  });

  useEffect(() => {
    onStatusChange?.(sub.status);
    if (sub.status === "live") {
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
    }
  }, [hostId, onStatusChange, queryClient, sub.status]);

  return null;
}

const STATUS_LABELS = {
  pending: "待审批",
  executing: "执行中",
  approved: "已批准",
  rejected: "已拒绝",
  expired: "已过期",
  failed: "执行失败",
  uncertain: "结果未确认（请先核对目标盒）",
};

const KIND_LABELS = {
  handoff: "跨盒转交",
  link_renew: "连接续期",
  external_link: "外部签名",
};

const LINK_STATUS_LABELS = {
  active: "活跃",
  expired: "租约已到期",
  closed: "已关闭",
};

export function ApprovalsScreen({ host, theme, layout, navigation }) {
  const hostId = host?.id ?? "default";
  const hosts = useHosts();
  const hostOnline = isHostOnline(hosts, host?.id);
  const queryClient = useQueryClient();
  const listApprovals = useRpc(listApprovalsRpc);
  const getApproval = useRpc(getApprovalRpc);
  const decideApproval = useRpc(decideApprovalRpc);
  const listLinks = useRpc(listLinksRpc);
  const renewLinkRpcFn = useRpc(renewLinkRpc);
  const closeLinkRpcFn = useRpc(closeLinkRpc);
  const [notice, setNotice] = useState(null);
  const [cardFeedback, setCardFeedback] = useState({});
  const [linkFeedback, setLinkFeedback] = useState({});
  const [expanded, setExpanded] = useState({});
  const [loadedPrompts, setLoadedPrompts] = useState({});
  const [loadedLinks, setLoadedLinks] = useState({});
  const [leaseSelections, setLeaseSelections] = useState({});
  const [linkLeaseSelections, setLinkLeaseSelections] = useState({});
  const [showClosedLinks, setShowClosedLinks] = useState(false);
  const [loadingId, setLoadingId] = useState(null);
  const [pendingIds, setPendingIds] = useState({});
  const [linkPendingIds, setLinkPendingIds] = useState({});
  const [subStatus, setSubStatus] = useState("connecting");
  const mountedRef = useRef(true);
  const pendingReqRef = useRef(new Set());
  const pendingLinkRef = useRef(new Set());
  const hostsRef = useRef(hosts);
  const navigationRef = useRef(navigation);
  const boxServerIdsRef = useRef({});
  hostsRef.current = hosts;
  navigationRef.current = navigation;

  useEffect(() => {
    mountedRef.current = true;
    return () => {
      mountedRef.current = false;
    };
  }, []);

  useEffect(() => {
    if (!hostOnline) {
      setSubStatus("offline");
      return;
    }
    void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
  }, [hostId, hostOnline, queryClient]);

  const effectiveSubStatus = hostOnline ? subStatus : "offline";

  const query = useQuery({
    queryKey: approvalsQueryKey(hostId, "list"),
    queryFn: () => listApprovals({ status: "all", limit: 50 }),
    enabled: hostOnline,
    refetchInterval: effectiveSubStatus === "live" ? 30_000 : 5_000,
  });

  const linksQuery = useQuery({
    queryKey: approvalsQueryKey(hostId, "links"),
    queryFn: async () => {
      const [active, expired, closed] = await Promise.all([
        listLinks({ status: "active", limit: ACTIVE_LINKS_LIMIT }),
        listLinks({ status: "expired", limit: EXPIRED_LINKS_LIMIT }),
        listLinks({ status: "closed", limit: CLOSED_LINKS_LIMIT }),
      ]);
      return mergeLinkBucketResults({
        active,
        expired,
        closed,
        activeLimit: ACTIVE_LINKS_LIMIT,
        expiredLimit: EXPIRED_LINKS_LIMIT,
        closedLimit: CLOSED_LINKS_LIMIT,
      });
    },
    enabled: hostOnline,
    refetchInterval: effectiveSubStatus === "live" ? 30_000 : 5_000,
  });

  const boxServerIds = useMemo(
    () => ({
      ...(linksQuery.data?.boxServerIds ?? {}),
      ...(query.data?.boxServerIds ?? {}),
    }),
    [linksQuery.data?.boxServerIds, query.data?.boxServerIds],
  );
  boxServerIdsRef.current = boxServerIds;

  const decide = useMutation({
    mutationFn: async (vars) => {
      setPendingIds((prev) => ({ ...prev, [vars.requestId]: true }));
      setCardFeedback((prev) => {
        if (!Object.hasOwn(prev, vars.requestId)) return prev;
        const next = { ...prev };
        delete next[vars.requestId];
        return next;
      });
      return await decideApproval(vars);
    },
    onSuccess: (res) => {
      const req = res.request;
      const link = res.link ?? null;
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
      if (req.status === "approved" && req.kind === "handoff") {
        const navTarget = mountedRef.current
          ? resolveApprovalSessionNavigation({
              item: req,
              targetServerId: res.targetServerId,
              boxServerIds: boxServerIdsRef.current,
              hosts: hostsRef.current,
              navigation: navigationRef.current,
            })
          : null;
        if (navTarget) {
          let navError = null;
          try {
            openApprovalSession(navTarget, navigationRef.current);
          } catch (err) {
            navError = err instanceof Error ? err.message : String(err);
          }
          setNotice(buildDecisionNotice(req, { link, navTarget, navError }));
        } else {
          setNotice(buildDecisionNotice(req, { link }));
        }
        return;
      }
      const nextNotice = buildDecisionNotice(req, { link });
      setNotice(nextNotice);
      if (nextNotice && (req.status === "failed" || req.status === "uncertain")) {
        setCardFeedback((prev) => ({ ...prev, [req.id]: nextNotice }));
      }
    },
    onError: (err, vars) => {
      const errNotice = buildDecisionErrorNotice(err, vars?.requestId);
      setNotice(errNotice);
      if (vars?.requestId) {
        setCardFeedback((prev) => ({ ...prev, [vars.requestId]: errNotice }));
      }
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
    },
    onSettled: (_data, _err, vars) => {
      if (!vars?.requestId) return;
      pendingReqRef.current.delete(vars.requestId);
      setPendingIds((prev) => {
        if (!Object.hasOwn(prev, vars.requestId)) return prev;
        const next = { ...prev };
        delete next[vars.requestId];
        return next;
      });
    },
  });

  const submitDecision = (vars) => {
    if (!vars?.requestId || pendingReqRef.current.has(vars.requestId)) {
      return;
    }
    pendingReqRef.current.add(vars.requestId);
    setPendingIds((prev) => ({ ...prev, [vars.requestId]: true }));
    decide.mutate(vars);
  };

  const renewLink = useMutation({
    mutationFn: async (vars) => {
      setLinkPendingIds((prev) => ({ ...prev, [vars.linkId]: true }));
      setLinkFeedback((prev) => {
        if (!Object.hasOwn(prev, vars.linkId)) return prev;
        const next = { ...prev };
        delete next[vars.linkId];
        return next;
      });
      return await renewLinkRpcFn(vars);
    },
    onSuccess: (res) => {
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
      setNotice(buildLinkActionNotice("renew", res.link));
    },
    onError: (err, vars) => {
      const errNotice = buildLinkErrorNotice("renew", err, vars?.linkId);
      setNotice(errNotice);
      if (vars?.linkId) {
        setLinkFeedback((prev) => ({ ...prev, [vars.linkId]: errNotice }));
      }
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
    },
    onSettled: (_data, _err, vars) => {
      if (!vars?.linkId) return;
      pendingLinkRef.current.delete(vars.linkId);
      setLinkPendingIds((prev) => {
        if (!Object.hasOwn(prev, vars.linkId)) return prev;
        const next = { ...prev };
        delete next[vars.linkId];
        return next;
      });
    },
  });

  const closeLink = useMutation({
    mutationFn: async (vars) => {
      setLinkPendingIds((prev) => ({ ...prev, [vars.linkId]: true }));
      setLinkFeedback((prev) => {
        if (!Object.hasOwn(prev, vars.linkId)) return prev;
        const next = { ...prev };
        delete next[vars.linkId];
        return next;
      });
      return await closeLinkRpcFn(vars);
    },
    onSuccess: (res) => {
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
      setNotice(buildLinkActionNotice("close", res.link));
    },
    onError: (err, vars) => {
      const errNotice = buildLinkErrorNotice("close", err, vars?.linkId);
      setNotice(errNotice);
      if (vars?.linkId) {
        setLinkFeedback((prev) => ({ ...prev, [vars.linkId]: errNotice }));
      }
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
    },
    onSettled: (_data, _err, vars) => {
      if (!vars?.linkId) return;
      pendingLinkRef.current.delete(vars.linkId);
      setLinkPendingIds((prev) => {
        if (!Object.hasOwn(prev, vars.linkId)) return prev;
        const next = { ...prev };
        delete next[vars.linkId];
        return next;
      });
    },
  });

  const submitLinkRenew = (vars) => {
    if (!vars?.linkId || pendingLinkRef.current.has(vars.linkId)) {
      return;
    }
    pendingLinkRef.current.add(vars.linkId);
    setLinkPendingIds((prev) => ({ ...prev, [vars.linkId]: true }));
    renewLink.mutate(vars);
  };

  const submitLinkClose = (vars) => {
    if (!vars?.linkId || pendingLinkRef.current.has(vars.linkId)) {
      return;
    }
    pendingLinkRef.current.add(vars.linkId);
    setLinkPendingIds((prev) => ({ ...prev, [vars.linkId]: true }));
    closeLink.mutate(vars);
  };

  const togglePrompt = async (item) => {
    const id = item.id;
    if (expanded[id]) {
      setExpanded((prev) => ({ ...prev, [id]: false }));
      return;
    }
    if (item.prompt != null) {
      setLoadedPrompts((prev) => ({ ...prev, [id]: item.prompt }));
      setExpanded((prev) => ({ ...prev, [id]: true }));
      return;
    }
    if (loadedPrompts[id] !== undefined) {
      setExpanded((prev) => ({ ...prev, [id]: true }));
      return;
    }
    setLoadingId(id);
    try {
      const res = await getApproval({ requestId: id });
      setLoadedPrompts((prev) => ({ ...prev, [id]: res.request.prompt ?? "" }));
      if (res.link?.id) {
        setLoadedLinks((prev) => ({ ...prev, [res.link.id]: res.link }));
      }
      setExpanded((prev) => ({ ...prev, [id]: true }));
    } catch (err) {
      setNotice({
        tone: "error",
        title: item.kind === "link_renew" ? "读取完整消息内容失败" : "读取完整交接内容失败",
        text: `读取完整内容失败（${id}）：${err instanceof Error ? err.message : String(err)}`,
      });
    } finally {
      setLoadingId((prev) => (prev === id ? null : prev));
    }
  };

  const styles = useMemo(() => {
    const dangerColor = theme.colors.statusDanger ?? "#e5484d";
    const warningColor = theme.colors.statusWarning ?? "#d97706";
    const borderColor = theme.colors.border ?? "#444";
    return {
      screen: {
        flex: 1,
        backgroundColor: theme.colors.surface0,
      },
      scroll: {
        flex: 1,
      },
      content: {
        padding: layout.compact ? 14 : 24,
        gap: 12,
      },
      pinnedNoticeWrap: {
        paddingHorizontal: layout.compact ? 14 : 24,
        paddingTop: layout.compact ? 10 : 14,
        paddingBottom: 6,
        backgroundColor: theme.colors.surface0,
        borderBottomWidth: 1,
        borderBottomColor: borderColor,
      },
      headerRow: {
        flexDirection: "row",
        justifyContent: "space-between",
        alignItems: "center",
        flexWrap: "wrap",
        gap: 8,
      },
      heading: {
        fontSize: 18,
        fontWeight: "600",
        color: theme.colors.foreground,
      },
      sectionTitle: {
        fontSize: 14,
        fontWeight: "600",
        color: theme.colors.foreground,
        marginTop: 6,
      },
      muted: {
        fontSize: 13,
        color: theme.colors.foregroundSecondary ?? theme.colors.foreground,
      },
      statusError: {
        fontWeight: "700",
        color: dangerColor,
      },
      statusWarning: {
        fontWeight: "700",
        color: warningColor,
      },
      statusAccent: {
        fontWeight: "700",
        color: theme.colors.accent,
      },
      card: {
        padding: 14,
        borderRadius: 10,
        backgroundColor: theme.colors.surface1 ?? theme.colors.surface0,
        borderWidth: 1,
        borderColor,
        gap: 8,
      },
      cardHeaderRow: {
        flexDirection: "row",
        justifyContent: "space-between",
        alignItems: "flex-start",
        gap: 8,
      },
      cardTitle: {
        flex: 1,
        fontSize: 15,
        fontWeight: "600",
        color: theme.colors.foreground,
      },
      pill: {
        paddingVertical: 2,
        paddingHorizontal: 8,
        borderRadius: 999,
        borderWidth: 1,
        borderColor,
        backgroundColor: theme.colors.surface0,
      },
      pillWarning: {
        borderColor: warningColor,
        backgroundColor: "rgba(217, 119, 6, 0.14)",
      },
      pillAccent: {
        borderColor: theme.colors.accent,
        backgroundColor: theme.colors.surface0,
      },
      pillText: {
        fontSize: 11,
        fontWeight: "600",
        color: theme.colors.foreground,
      },
      pillTextWarning: {
        color: warningColor,
      },
      pillTextAccent: {
        color: theme.colors.accent,
      },
      metaBox: {
        padding: 10,
        borderRadius: 6,
        backgroundColor: theme.colors.surface0,
        borderWidth: 1,
        borderColor,
        gap: 3,
      },
      leaseBox: {
        padding: 10,
        borderRadius: 6,
        backgroundColor: theme.colors.surface0,
        borderWidth: 1,
        borderColor,
        gap: 6,
      },
      leaseLabel: {
        fontSize: 12,
        fontWeight: "600",
        color: theme.colors.foreground,
      },
      chipRow: {
        flexDirection: "row",
        flexWrap: "wrap",
        gap: 6,
      },
      chip: {
        paddingVertical: 6,
        paddingHorizontal: 10,
        minHeight: 34,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#666",
        backgroundColor: theme.colors.surface1 ?? theme.colors.surface0,
        justifyContent: "center",
        alignItems: "center",
      },
      chipActive: {
        borderColor: theme.colors.accent,
        backgroundColor: theme.colors.accent,
      },
      chipText: {
        fontSize: 12,
        fontWeight: "600",
        color: theme.colors.foreground,
      },
      chipTextActive: {
        color: theme.colors.accentForeground,
      },
      warningBox: {
        padding: 10,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: warningColor,
        backgroundColor: "rgba(217, 119, 6, 0.14)",
        gap: 4,
      },
      warningTitle: {
        fontSize: 13,
        fontWeight: "700",
        color: warningColor,
      },
      warningText: {
        fontSize: 13,
        color: theme.colors.foreground,
      },
      errorBox: {
        padding: 10,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: dangerColor,
        backgroundColor: "rgba(229, 72, 77, 0.14)",
        gap: 4,
      },
      errorTitle: {
        fontSize: 13,
        fontWeight: "700",
        color: dangerColor,
      },
      errorText: {
        fontSize: 13,
        color: theme.colors.foreground,
      },
      untrustedBox: {
        padding: 10,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#555",
        gap: 6,
      },
      untrustedHeader: {
        fontSize: 12,
        fontWeight: "600",
        color: theme.colors.foregroundSecondary ?? theme.colors.foreground,
      },
      promptText: {
        fontSize: 13,
        color: theme.colors.foreground,
      },
      expandBtn: {
        paddingVertical: 10,
        paddingHorizontal: 12,
        minHeight: 42,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#666",
        backgroundColor: theme.colors.surface0,
        justifyContent: "center",
        alignItems: "center",
      },
      expandBtnText: {
        fontSize: 13,
        fontWeight: "600",
        color: theme.colors.foreground,
      },
      row: {
        flexDirection: "row",
        flexWrap: "wrap",
        gap: 8,
        marginTop: 4,
      },
      primaryBtn: {
        paddingVertical: 10,
        paddingHorizontal: 14,
        minHeight: 40,
        borderRadius: 6,
        backgroundColor: theme.colors.accent,
        justifyContent: "center",
        alignItems: "center",
      },
      primaryBtnDisabled: {
        opacity: 0.5,
      },
      primaryBtnText: {
        color: theme.colors.accentForeground,
        fontWeight: "600",
      },
      secondaryBtn: {
        paddingVertical: 10,
        paddingHorizontal: 14,
        minHeight: 40,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#666",
        justifyContent: "center",
        alignItems: "center",
      },
      secondaryBtnText: {
        color: theme.colors.foreground,
      },
      warningBtn: {
        paddingVertical: 10,
        paddingHorizontal: 14,
        minHeight: 40,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: warningColor,
        backgroundColor: "rgba(217, 119, 6, 0.14)",
        justifyContent: "center",
        alignItems: "center",
      },
      warningBtnText: {
        color: warningColor,
        fontWeight: "600",
      },
      dangerBtn: {
        paddingVertical: 10,
        paddingHorizontal: 14,
        minHeight: 40,
        borderRadius: 6,
        borderWidth: 1,
        borderColor: dangerColor,
        backgroundColor: "rgba(229, 72, 77, 0.14)",
        justifyContent: "center",
        alignItems: "center",
      },
      dangerBtnText: {
        color: dangerColor,
        fontWeight: "600",
      },
      notice: {
        padding: 10,
        borderRadius: 8,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#666",
        backgroundColor: theme.colors.surface1 ?? theme.colors.surface0,
        gap: 4,
      },
      noticeRow: {
        flexDirection: "row",
        justifyContent: "space-between",
        alignItems: "flex-start",
        gap: 10,
      },
      noticeBody: {
        flex: 1,
        gap: 3,
      },
      noticeInfoTitle: {
        fontSize: 13,
        fontWeight: "700",
        color: theme.colors.foreground,
      },
      noticeDismissBtn: {
        paddingVertical: 4,
        paddingHorizontal: 8,
        borderRadius: 4,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#666",
      },
      noticeDismissText: {
        fontSize: 12,
        color: theme.colors.foreground,
      },
    };
  }, [theme, layout.compact]);

  const requests = query.data?.requests ?? [];
  const pendingItems = requests.filter((r) => r.status === "pending" || r.status === "executing");
  const historyItems = requests.filter((r) => r.status !== "pending" && r.status !== "executing");

  const links = linksQuery.data?.links ?? [];
  const { activeLinks, expiredLinks, openLinks, closedLinks } = splitLinksByState(links);
  const linksById = useMemo(() => {
    const map = { ...loadedLinks };
    for (const link of links) {
      if (link?.id) {
        map[link.id] = link;
      }
    }
    return map;
  }, [links, loadedLinks]);

  const openSessionWithNotice = (target) => {
    try {
      openApprovalSession(target, navigation);
    } catch (err) {
      setNotice({
        tone: "error",
        title: "打开目标会话失败",
        text: `打开目标会话失败：${err instanceof Error ? err.message : String(err)}`,
      });
    }
  };

  const renderCard = (item) => {
    const busy = Boolean(pendingIds[item.id]);
    const loadingPrompt = loadingId === item.id;
    const isPending = item.status === "pending";
    const isHandoff = item.kind === "handoff";
    const isRenew = item.kind === "link_renew";
    const isPrivilegedTarget = (isHandoff || isRenew) && item.target_box === "privileged";
    const canLink = isHandoff && Boolean(item.source_agent_id);
    const isExpanded = Boolean(expanded[item.id]);
    const fullPrompt = item.prompt ?? loadedPrompts[item.id];
    const hasPrompt = Boolean(item.has_prompt ?? item.prompt);
    const promptReviewed = !hasPrompt || loadedPrompts[item.id] !== undefined || item.prompt != null;
    const selectedLease = isHandoff
      ? resolveSelectedLeaseSeconds(leaseSelections, item, { allowZero: true })
      : isRenew
        ? resolveSelectedLeaseSeconds(leaseSelections, item, { allowZero: false })
        : 0;
    const handoffAction = isHandoff
      ? deriveHandoffPrimaryAction({
          hasPrompt,
          promptReviewed,
          loadingPrompt,
          busy,
          canLink,
          leaseSeconds: selectedLease,
        })
      : null;
    const renewActions = isRenew
      ? deriveLinkRenewActions({
          hasPrompt,
          promptReviewed,
          loadingPrompt,
          busy,
          leaseSeconds: selectedLease,
        })
      : null;
    const leasePresets = canLink
      ? leasePresetsForTarget(item.target_box, { includeOneWay: true })
      : isRenew
        ? leasePresetsForTarget(item.target_box, { includeOneWay: false })
        : [];
    const destinationLabel = isHandoff ? formatTargetDestination(item) : null;
    const cardAlert = deriveCardAlert(item, cardFeedback[item.id]);
    const statusTextStyle =
      item.status === "failed"
        ? styles.statusError
        : item.status === "uncertain"
          ? styles.statusWarning
          : null;
    const sessionNavTarget = !isPending
      ? resolveApprovalSessionNavigation({
          item,
          boxServerIds,
          hosts,
          navigation,
        })
      : null;
    const route = isHandoff
      ? `${item.source_box} → ${item.target_box || "?"}`
      : isRenew
        ? `${item.source_box} → ${item.target_box || "?"}（连接续期投递）`
        : `${item.source_box}（外部签名）`;
    const kindLabel = KIND_LABELS[item.kind] || item.kind;
    const associatedLink =
      isRenew && item.link_id && Object.hasOwn(linksById, item.link_id)
        ? linksById[item.link_id]
        : null;
    const renewRecipientAgentId = isRenew
      ? resolveLinkRenewRecipientAgentId(item, associatedLink)
      : null;

    return (
      <View key={item.id} style={styles.card}>
        <View style={styles.cardHeaderRow}>
          <Text style={styles.cardTitle}>{item.title}</Text>
          <View style={[styles.pill, isRenew ? styles.pillWarning : null]}>
            <Text style={[styles.pillText, isRenew ? styles.pillTextWarning : null]}>
              {kindLabel}
            </Text>
          </View>
        </View>

        <View style={styles.metaBox}>
          <Text style={styles.muted}>宿主（已核实）：{item.host_label}</Text>
          <Text style={styles.muted}>方向（已核实）：{route}</Text>
          {isRenew && item.link_id ? (
            <Text style={styles.muted}>连接 ID（已核实）：{item.link_id}</Text>
          ) : null}
          {isHandoff && item.source_agent_id ? (
            <Text style={styles.muted}>来源会话 ID（已核实）：{item.source_agent_id}</Text>
          ) : null}
          {isHandoff && item.source_agent_title ? (
            <Text style={styles.muted}>来源会话标题参考：{item.source_agent_title}</Text>
          ) : null}
          {isHandoff && !item.source_agent_id && isPending ? (
            <Text style={styles.muted}>连接模式：仅单次转交（发起盒未绑定来源会话）</Text>
          ) : null}
          {isRenew && item.source_agent_id ? (
            <Text style={styles.muted}>发送会话 ID（已核实）：{item.source_agent_id}</Text>
          ) : null}
          {isRenew && item.source_agent_title ? (
            <Text style={styles.muted}>会话标题参考：{item.source_agent_title}</Text>
          ) : null}
          {isRenew && isPending && renewRecipientAgentId ? (
            <Text style={styles.muted}>接收会话 ID（已核实）：{renewRecipientAgentId}</Text>
          ) : null}
          {destinationLabel ? <Text style={styles.muted}>{destinationLabel}</Text> : null}
          {!isPending && isHandoff && item.status === "approved" && item.link_id ? (
            <Text style={styles.muted}>
              双向连接：{item.link_id}
              {typeof item.lease_seconds === "number" && item.lease_seconds > 0
                ? `（初始租约 ${formatLeaseDuration(item.lease_seconds)}）`
                : ""}
            </Text>
          ) : null}
          {!isPending &&
          isHandoff &&
          item.status === "approved" &&
          !item.link_id &&
          item.lease_seconds === 0 ? (
            <Text style={styles.muted}>连接模式：仅单次转交</Text>
          ) : null}
          {!isPending && isRenew && typeof item.lease_seconds === "number" ? (
            <Text style={styles.muted}>
              {item.lease_seconds === 0
                ? item.status === "approved"
                  ? "放行方式：仅发送本条消息并关闭连接"
                  : item.status === "uncertain"
                    ? "原选放行方式：仅发送本条消息并关闭连接（已按单次放行关闭连接，但消息投递未确认）"
                    : "原选放行方式：仅发送本条消息并关闭连接（本次投递失败，连接可能仍处于开放状态，请在下方核对并按需手动关闭）"
                : `原选续期时长：${formatLeaseDuration(item.lease_seconds)}`}
            </Text>
          ) : null}
          <Text style={styles.muted}>
            状态：
            <Text style={statusTextStyle}>{STATUS_LABELS[item.status] || item.status}</Text>
            {" "}· 请求 ID：{item.id}
          </Text>
          <Text style={styles.muted}>到期：{formatBeijingTime(item.expires_at)}</Text>
          {item.decided_at ? (
            <Text style={styles.muted}>处理时间：{formatBeijingTime(item.decided_at)}</Text>
          ) : null}
          {item.result_workspace_id || item.result_agent_id ? (
            <Text style={styles.muted}>
              目标会话记录：workspace={item.result_workspace_id || "-"} / agent={item.result_agent_id || "-"}
            </Text>
          ) : null}
        </View>

        {cardAlert ? (
          <View style={cardAlert.tone === "error" ? styles.errorBox : styles.warningBox}>
            <Text style={cardAlert.tone === "error" ? styles.errorTitle : styles.warningTitle}>
              {cardAlert.title}
            </Text>
            <Text style={cardAlert.tone === "error" ? styles.errorText : styles.warningText}>
              {cardAlert.text}
            </Text>
          </View>
        ) : null}

        {isPrivilegedTarget ? (
          <View style={styles.warningBox}>
            <Text style={styles.warningText}>
              {isRenew
                ? "目标为特权盒子（privileged）：批准仅续期并排队投递本条消息到特权盒既有会话，不授权修改宿主配置、重启服务或运行 sudo。"
                : "目标为特权盒子（privileged）：批准仅在特权盒中创建可见主会话，不授权直接改宿主配置或运行 sudo。"}
            </Text>
          </View>
        ) : null}

        <View style={styles.untrustedBox}>
          <Text style={styles.untrustedHeader}>
            {isRenew ? "发起盒待投递消息（未经宿主核实）" : "发起盒自述（未经宿主核实）"}
          </Text>
          <Text style={styles.promptText}>{item.summary}</Text>
          {hasPrompt ? (
            <>
              <Pressable
                accessibilityRole="button"
                disabled={loadingPrompt}
                style={[styles.expandBtn, loadingPrompt ? styles.primaryBtnDisabled : null]}
                onPress={() => void togglePrompt(item)}
              >
                <Text style={styles.expandBtnText}>
                  {loadingPrompt
                    ? "正在读取完整内容..."
                    : isExpanded
                      ? isRenew
                        ? "收起完整消息内容 ▲"
                        : "收起完整交接内容 ▲"
                      : isRenew
                        ? "展开查看完整消息内容 ▼"
                        : "展开查看完整交接内容 ▼"}
                </Text>
              </Pressable>
              {isExpanded && fullPrompt != null ? (
                <Text style={styles.promptText}>{fullPrompt}</Text>
              ) : null}
            </>
          ) : null}
        </View>

        {isPending && leasePresets.length > 0 ? (
          <View style={styles.leaseBox}>
            <Text style={styles.leaseLabel}>
              {isRenew ? "续期时长（批准续期时生效）" : "双向连接租约"}
            </Text>
            <View style={styles.chipRow}>
              {leasePresets.map((preset) => {
                const active = selectedLease === preset.seconds;
                return (
                  <Pressable
                    key={preset.seconds}
                    accessibilityRole="button"
                    disabled={busy}
                    style={[
                      styles.chip,
                      active ? styles.chipActive : null,
                      busy ? styles.primaryBtnDisabled : null,
                    ]}
                    onPress={() =>
                      setLeaseSelections((prev) => ({ ...prev, [item.id]: preset.seconds }))
                    }
                  >
                    <Text style={[styles.chipText, active ? styles.chipTextActive : null]}>
                      {preset.label}
                    </Text>
                  </Pressable>
                );
              })}
            </View>
            <Text style={styles.muted}>
              {isRenew
                ? "批准并续期将延长租约并排队投递本条消息；若选“仅发本条并关闭”，则发送本条后立即关闭连接。"
                : selectedLease === 0
                  ? "仅创建目标会话，不建立双向连接。"
                  : item.target_box === "privileged"
                    ? `将在 ${formatLeaseDuration(selectedLease)} 内允许 ${item.source_box} → privileged 显式通信；privileged → ${item.source_box} 的结果回传在连接关闭前保持放行。`
                    : `将在 ${formatLeaseDuration(selectedLease)} 内允许两端会话通过显式命令双向通信（不会自动转发人机私聊）。`}
            </Text>
          </View>
        ) : null}

        {isPending ? (
          <View style={styles.row}>
            {isHandoff && handoffAction ? (
              <Pressable
                accessibilityRole="button"
                disabled={handoffAction.disabled}
                style={[
                  styles.primaryBtn,
                  handoffAction.disabled ? styles.primaryBtnDisabled : null,
                ]}
                onPress={() => {
                  if (handoffAction.action === "expand") {
                    void togglePrompt(item);
                  } else if (handoffAction.action === "approve") {
                    submitDecision({
                      requestId: item.id,
                      decision: "approve",
                      ackProject: true,
                      ackLink: true,
                      leaseSeconds: canLink ? selectedLease : 0,
                    });
                  }
                }}
              >
                <Text style={styles.primaryBtnText}>{handoffAction.label}</Text>
              </Pressable>
            ) : isRenew && renewActions ? (
              <>
                <Pressable
                  accessibilityRole="button"
                  disabled={renewActions.primary.disabled}
                  style={[
                    styles.primaryBtn,
                    renewActions.primary.disabled ? styles.primaryBtnDisabled : null,
                  ]}
                  onPress={() => {
                    if (renewActions.primary.action === "expand") {
                      void togglePrompt(item);
                    } else if (renewActions.primary.action === "approve_renew") {
                      submitDecision({
                        requestId: item.id,
                        decision: "approve",
                        ackLink: true,
                        leaseSeconds: selectedLease,
                      });
                    }
                  }}
                >
                  <Text style={styles.primaryBtnText}>{renewActions.primary.label}</Text>
                </Pressable>
                {renewActions.sendOnce ? (
                  <Pressable
                    accessibilityRole="button"
                    disabled={renewActions.sendOnce.disabled}
                    style={[
                      styles.warningBtn,
                      renewActions.sendOnce.disabled ? styles.primaryBtnDisabled : null,
                    ]}
                    onPress={() => {
                      submitDecision({
                        requestId: item.id,
                        decision: "approve",
                        ackLink: true,
                        leaseSeconds: 0,
                      });
                    }}
                  >
                    <Text style={styles.warningBtnText}>{renewActions.sendOnce.label}</Text>
                  </Pressable>
                ) : null}
              </>
            ) : item.external_url ? (
              <Pressable
                accessibilityRole="link"
                style={styles.primaryBtn}
                onPress={() => {
                  void openExternalHttps(item.external_url).catch((err) => {
                    setNotice({
                      tone: "error",
                      title: "打开外部链接失败",
                      text: `打开外部链接失败：${err instanceof Error ? err.message : String(err)}`,
                    });
                  });
                }}
              >
                <Text style={styles.primaryBtnText}>打开 Arbiter（Passkey 签名）</Text>
              </Pressable>
            ) : null}

            <Pressable
              accessibilityRole="button"
              disabled={busy}
              style={[styles.secondaryBtn, busy ? styles.primaryBtnDisabled : null]}
              onPress={() => submitDecision({ requestId: item.id, decision: "reject" })}
            >
              <Text style={styles.secondaryBtnText}>拒绝</Text>
            </Pressable>
          </View>
        ) : sessionNavTarget ? (
          <View style={styles.row}>
            <Pressable
              accessibilityRole="button"
              style={styles.secondaryBtn}
              onPress={() => openSessionWithNotice(sessionNavTarget)}
            >
              <Text style={styles.secondaryBtnText}>{sessionNavTarget.label}</Text>
            </Pressable>
          </View>
        ) : null}
      </View>
    );
  };

  const renderLinkCard = (link) => {
    const effectiveStatus = deriveLinkEffectiveStatus(link);
    const isClosed = effectiveStatus === "closed";
    const isExpired = effectiveStatus === "expired";
    const busy = Boolean(linkPendingIds[link.id]);
    const selectedLease = resolveSelectedLeaseSeconds(linkLeaseSelections, link, {
      allowZero: false,
    });
    const presets = leasePresetsForTarget(link.target_box, { includeOneWay: false });
    const inlineErr = !isClosed ? linkFeedback[link.id] : null;
    const sourceNav = resolveLinkEndpointNavigation({
      link,
      side: "source",
      boxServerIds,
      hosts,
      navigation,
    });
    const targetNav = resolveLinkEndpointNavigation({
      link,
      side: "target",
      boxServerIds,
      hosts,
      navigation,
    });

    return (
      <View key={link.id} style={styles.card}>
        <View style={styles.cardHeaderRow}>
          <Text style={styles.cardTitle}>{link.title}</Text>
          <View
            style={[
              styles.pill,
              isExpired ? styles.pillWarning : !isClosed ? styles.pillAccent : null,
            ]}
          >
            <Text
              style={[
                styles.pillText,
                isExpired ? styles.pillTextWarning : !isClosed ? styles.pillTextAccent : null,
              ]}
            >
              {LINK_STATUS_LABELS[effectiveStatus] || effectiveStatus}
            </Text>
          </View>
        </View>

        <View style={styles.metaBox}>
          <Text style={styles.muted}>
            方向（已核实）：{link.source_box} ↔ {link.target_box} · 连接 ID：{link.id}
          </Text>
          <Text style={styles.muted}>
            来源会话 ID（已核实）：{link.source_box} · {link.source_agent_id}
          </Text>
          {link.source_agent_title ? (
            <Text style={styles.muted}>来源会话标题参考：{link.source_agent_title}</Text>
          ) : null}
          <Text style={styles.muted}>
            目标会话 ID（已核实）：{link.target_box} · {link.target_agent_id}
          </Text>
          <Text style={styles.muted}>
            租约到期：
            <Text style={isExpired ? styles.statusWarning : !isClosed ? styles.statusAccent : null}>
              {formatBeijingTime(link.lease_expires_at)}
            </Text>
          </Text>
          {link.privileged_return_open && !isClosed ? (
            <Text style={styles.muted}>
              {isExpired
                ? `特权盒回传：普通盒 → privileged 需审批续期；privileged → ${link.source_box} 回传在关闭前保持放行`
                : `特权盒回传：privileged → ${link.source_box} 在连接关闭前保持放行`}
            </Text>
          ) : null}
          <Text style={styles.muted}>
            消息统计：已投递 {link.message_count} 条
            {link.last_message_at ? ` · 最近投递 ${formatBeijingTime(link.last_message_at)}` : ""}
          </Text>
          {isClosed && link.closed_at ? (
            <Text style={styles.muted}>
              关闭时间：{formatBeijingTime(link.closed_at)} · 关闭方：{formatLinkClosedBy(link.closed_by)}
            </Text>
          ) : null}
        </View>

        {inlineErr ? (
          <View style={inlineErr.tone === "warning" ? styles.warningBox : styles.errorBox}>
            <Text style={inlineErr.tone === "warning" ? styles.warningTitle : styles.errorTitle}>
              {inlineErr.title}
            </Text>
            <Text style={inlineErr.tone === "warning" ? styles.warningText : styles.errorText}>
              {inlineErr.text}
            </Text>
          </View>
        ) : null}

        {!isClosed ? (
          <View style={styles.leaseBox}>
            <Text style={styles.leaseLabel}>续期时长</Text>
            <View style={styles.chipRow}>
              {presets.map((preset) => {
                const active = selectedLease === preset.seconds;
                return (
                  <Pressable
                    key={preset.seconds}
                    accessibilityRole="button"
                    disabled={busy}
                    style={[
                      styles.chip,
                      active ? styles.chipActive : null,
                      busy ? styles.primaryBtnDisabled : null,
                    ]}
                    onPress={() =>
                      setLinkLeaseSelections((prev) => ({ ...prev, [link.id]: preset.seconds }))
                    }
                  >
                    <Text style={[styles.chipText, active ? styles.chipTextActive : null]}>
                      {preset.label}
                    </Text>
                  </Pressable>
                );
              })}
            </View>
          </View>
        ) : null}

        {!isClosed || sourceNav || targetNav ? (
          <View style={styles.row}>
            {!isClosed ? (
              <>
                <Pressable
                  accessibilityRole="button"
                  disabled={busy}
                  style={[styles.primaryBtn, busy ? styles.primaryBtnDisabled : null]}
                  onPress={() =>
                    submitLinkRenew({
                      linkId: link.id,
                      leaseSeconds: selectedLease,
                    })
                  }
                >
                  <Text style={styles.primaryBtnText}>
                    {busy ? "处理中..." : `续期（${formatLeaseDuration(selectedLease)}）`}
                  </Text>
                </Pressable>
                <Pressable
                  accessibilityRole="button"
                  disabled={busy}
                  style={[styles.dangerBtn, busy ? styles.primaryBtnDisabled : null]}
                  onPress={() => submitLinkClose({ linkId: link.id })}
                >
                  <Text style={styles.dangerBtnText}>关闭连接</Text>
                </Pressable>
              </>
            ) : null}
            {sourceNav ? (
              <Pressable
                accessibilityRole="button"
                style={styles.secondaryBtn}
                onPress={() => openSessionWithNotice(sourceNav)}
              >
                <Text style={styles.secondaryBtnText}>{sourceNav.label}</Text>
              </Pressable>
            ) : null}
            {targetNav ? (
              <Pressable
                accessibilityRole="button"
                style={styles.secondaryBtn}
                onPress={() => openSessionWithNotice(targetNav)}
              >
                <Text style={styles.secondaryBtnText}>{targetNav.label}</Text>
              </Pressable>
            ) : null}
          </View>
        ) : null}
      </View>
    );
  };

  const noticeBoxStyle =
    notice?.tone === "error"
      ? styles.errorBox
      : notice?.tone === "warning"
        ? styles.warningBox
        : styles.notice;
  const noticeTitleStyle =
    notice?.tone === "error"
      ? styles.errorTitle
      : notice?.tone === "warning"
        ? styles.warningTitle
        : styles.noticeInfoTitle;
  const noticeTextStyle =
    notice?.tone === "error"
      ? styles.errorText
      : notice?.tone === "warning"
        ? styles.warningText
        : styles.muted;

  const isRefreshing = query.isFetching || linksQuery.isFetching;

  return (
    <View style={styles.screen}>
      {hostOnline ? (
        <ApprovalChangeSubscriber hostId={hostId} onStatusChange={setSubStatus} />
      ) : null}

      {notice ? (
        <View style={styles.pinnedNoticeWrap}>
          <View style={noticeBoxStyle}>
            <View style={styles.noticeRow}>
              <View style={styles.noticeBody}>
                {notice.title ? <Text style={noticeTitleStyle}>{notice.title}</Text> : null}
                <Text style={noticeTextStyle}>{notice.text}</Text>
              </View>
              <Pressable
                accessibilityRole="button"
                style={styles.noticeDismissBtn}
                onPress={() => setNotice(null)}
              >
                <Text style={styles.noticeDismissText}>关闭</Text>
              </Pressable>
            </View>
          </View>
        </View>
      ) : null}

      <ScrollView style={styles.scroll} contentContainerStyle={styles.content}>
        <View style={styles.headerRow}>
          <View>
            <Text style={styles.heading}>Pylon 审批（Approvals）</Text>
            <Text style={styles.muted}>
              宿主：{query.data ? query.data.hostLabel : host?.label || "加载中..."} ·{" "}
              {!hostOnline
                ? "宿主 Paseo 已断开连接"
                : query.data?.connected
                  ? "审批服务已连接"
                  : "未连接审批服务"}
            </Text>
          </View>
          <Pressable
            accessibilityRole="button"
            style={styles.secondaryBtn}
            onPress={() => {
              void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
            }}
          >
            <Text style={styles.secondaryBtnText}>{isRefreshing ? "刷新中..." : "刷新"}</Text>
          </Pressable>
        </View>

        {query.data?.truncated ? (
          <View style={styles.notice}>
            <Text style={styles.muted}>历史记录较多，列表仅展示最新部分摘要。</Text>
          </View>
        ) : null}

        {query.data?.error ? (
          <View style={styles.warningBox}>
            <Text style={styles.warningText}>审批服务不可用：{query.data.error}</Text>
          </View>
        ) : null}

        {query.error ? (
          <View style={styles.errorBox}>
            <Text style={styles.errorTitle}>读取审批列表失败</Text>
            <Text style={styles.errorText}>{String(query.error)}</Text>
          </View>
        ) : null}

        <Text style={styles.sectionTitle}>待审批（{pendingItems.length}）</Text>
        {pendingItems.length === 0 ? (
          <Text style={styles.muted}>当前没有待审批请求。</Text>
        ) : (
          pendingItems.map(renderCard)
        )}

        <Text style={styles.sectionTitle}>
          双向连接（活跃 {activeLinks.length}
          {linksQuery.data?.activeMayBeIncomplete ? "+" : ""} · 到期 {expiredLinks.length}
          {linksQuery.data?.expiredMayBeIncomplete ? "+" : ""}）
        </Text>
        {linksQuery.data?.activeMayBeIncomplete || linksQuery.data?.expiredMayBeIncomplete ? (
          <View style={styles.warningBox}>
            <Text style={styles.warningTitle}>双向连接列表可能不完整</Text>
            <Text style={styles.warningText}>
              活跃或已到期连接达到界面展示上限，可能仍有更早的连接（含特权盒回传通道）未展示；请在宿主终端运行
              {" "}pylon approvals links 核对并关闭不再需要的连接。
            </Text>
          </View>
        ) : null}
        {linksQuery.data?.unsupported ? (
          <View style={styles.warningBox}>
            <Text style={styles.warningText}>{linksQuery.data.error}</Text>
          </View>
        ) : (
          <>
            {linksQuery.data?.error && !query.data?.error ? (
              <View style={styles.warningBox}>
                <Text style={styles.warningText}>读取双向连接列表存在错误：{linksQuery.data.error}</Text>
              </View>
            ) : null}
            {linksQuery.error ? (
              <View style={styles.errorBox}>
                <Text style={styles.errorTitle}>读取双向连接列表失败</Text>
                <Text style={styles.errorText}>{String(linksQuery.error)}</Text>
              </View>
            ) : null}
            {openLinks.length === 0 && !linksQuery.data?.error && !linksQuery.error ? (
              <Text style={styles.muted}>当前没有活跃或已到期的双向连接。</Text>
            ) : (
              openLinks.map(renderLinkCard)
            )}
          </>
        )}

        {closedLinks.length > 0 ? (
          <>
            <Pressable
              accessibilityRole="button"
              style={styles.expandBtn}
              onPress={() => setShowClosedLinks((prev) => !prev)}
            >
              <Text style={styles.expandBtnText}>
                {showClosedLinks
                  ? `收起已关闭连接（${closedLinks.length}${linksQuery.data?.closedMayBeIncomplete ? "+" : ""}） ▲`
                  : `展开已关闭连接（${closedLinks.length}${linksQuery.data?.closedMayBeIncomplete ? "+" : ""}） ▼`}
              </Text>
            </Pressable>
            {showClosedLinks && linksQuery.data?.closedMayBeIncomplete ? (
              <View style={styles.notice}>
                <Text style={styles.muted}>
                  已关闭连接仅展示最新部分；完整列表请在宿主终端运行 pylon approvals links --status closed 查看。
                </Text>
              </View>
            ) : null}
            {showClosedLinks ? closedLinks.map(renderLinkCard) : null}
          </>
        ) : null}

        {historyItems.length > 0 ? (
          <>
            <Text style={styles.sectionTitle}>最近记录（{historyItems.length}）</Text>
            {historyItems.map(renderCard)}
          </>
        ) : null}
      </ScrollView>
    </View>
  );
}
