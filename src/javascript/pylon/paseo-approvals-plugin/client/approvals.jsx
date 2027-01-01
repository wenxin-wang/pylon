import { useHosts, useRpc, useSubscription } from "@getpaseo/plugin/client";
import { useMutation, useQuery, useQueryClient } from "@tanstack/react-query";
import { useEffect, useMemo, useRef, useState } from "react";
import { Pressable, ScrollView, Text, View } from "react-native";
import {
  approvalChangesSub,
  decideApprovalRpc,
  getApprovalRpc,
  listApprovalsRpc,
} from "../shared/approvals.js";
import {
  approvalsQueryKey,
  buildDecisionErrorNotice,
  buildDecisionNotice,
  deriveCardAlert,
  deriveHandoffPrimaryAction,
  formatTargetDestination,
  isHostOnline,
  openApprovalSession,
  resolveApprovalSessionNavigation,
} from "./approval-action.js";
import { openExternalHttps } from "./web.js";

const EMPTY_SUB_INPUT = {};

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

function formatBeijingTime(iso) {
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

const STATUS_LABELS = {
  pending: "待审批",
  executing: "执行中",
  approved: "已批准",
  rejected: "已拒绝",
  expired: "已过期",
  failed: "执行失败",
  uncertain: "结果未确认（请先核对目标盒）",
};

export function ApprovalsScreen({ host, theme, layout, navigation }) {
  const hostId = host?.id ?? "default";
  const hosts = useHosts();
  const hostOnline = isHostOnline(hosts, host?.id);
  const queryClient = useQueryClient();
  const listApprovals = useRpc(listApprovalsRpc);
  const getApproval = useRpc(getApprovalRpc);
  const decideApproval = useRpc(decideApprovalRpc);
  const [notice, setNotice] = useState(null);
  const [cardFeedback, setCardFeedback] = useState({});
  const [expanded, setExpanded] = useState({});
  const [loadedPrompts, setLoadedPrompts] = useState({});
  const [loadingId, setLoadingId] = useState(null);
  const [pendingId, setPendingId] = useState(null);
  const [subStatus, setSubStatus] = useState("connecting");
  const mountedRef = useRef(true);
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

  const boxServerIds = query.data?.boxServerIds ?? {};
  boxServerIdsRef.current = boxServerIds;

  const decide = useMutation({
    mutationFn: async (vars) => {
      setPendingId(vars.requestId);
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
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
      if (req.status === "approved") {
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
          setNotice(buildDecisionNotice(req, { navTarget, navError }));
        } else {
          setNotice(buildDecisionNotice(req));
        }
        return;
      }
      const nextNotice = buildDecisionNotice(req);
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
    onSettled: () => {
      setPendingId(null);
    },
  });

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
      setExpanded((prev) => ({ ...prev, [id]: true }));
    } catch (err) {
      setNotice({
        tone: "error",
        title: "读取完整交接内容失败",
        text: `读取完整交接内容失败（${id}）：${err instanceof Error ? err.message : String(err)}`,
      });
    } finally {
      setLoadingId((prev) => (prev === id ? null : prev));
    }
  };

  const styles = useMemo(() => {
    const dangerColor = theme.colors.statusDanger ?? "#e5484d";
    const warningColor = theme.colors.statusWarning ?? "#d97706";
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
        borderBottomColor: theme.colors.border ?? "#444",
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
      card: {
        padding: 14,
        borderRadius: 10,
        backgroundColor: theme.colors.surface1 ?? theme.colors.surface0,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#444",
        gap: 8,
      },
      cardTitle: {
        fontSize: 15,
        fontWeight: "600",
        color: theme.colors.foreground,
      },
      metaBox: {
        padding: 10,
        borderRadius: 6,
        backgroundColor: theme.colors.surface0,
        borderWidth: 1,
        borderColor: theme.colors.border ?? "#444",
        gap: 3,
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

  const renderCard = (item) => {
    const busy = pendingId === item.id;
    const loadingPrompt = loadingId === item.id;
    const isPending = item.status === "pending";
    const isPrivilegedTarget = item.kind === "handoff" && item.target_box === "privileged";
    const isExpanded = Boolean(expanded[item.id]);
    const fullPrompt = item.prompt ?? loadedPrompts[item.id];
    const hasPrompt = Boolean(item.has_prompt ?? item.prompt);
    const promptReviewed = !hasPrompt || loadedPrompts[item.id] !== undefined || item.prompt != null;
    const primaryAction = deriveHandoffPrimaryAction({
      hasPrompt,
      promptReviewed,
      loadingPrompt,
      busy,
    });
    const destinationLabel = formatTargetDestination(item);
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
    const route =
      item.kind === "handoff"
        ? `${item.source_box} → ${item.target_box || "?"}`
        : `${item.source_box}（外部签名）`;

    return (
      <View key={item.id} style={styles.card}>
        <Text style={styles.cardTitle}>{item.title}</Text>

        <View style={styles.metaBox}>
          <Text style={styles.muted}>宿主（已核实）：{item.host_label}</Text>
          <Text style={styles.muted}>方向（已核实）：{route}</Text>
          {destinationLabel ? <Text style={styles.muted}>{destinationLabel}</Text> : null}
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
              目标为特权盒子（privileged）：批准仅在特权盒中创建可见主会话，不授权直接改宿主配置或运行 sudo。
            </Text>
          </View>
        ) : null}

        <View style={styles.untrustedBox}>
          <Text style={styles.untrustedHeader}>发起盒自述（未经宿主核实）</Text>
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
                    ? "正在读取完整交接内容..."
                    : isExpanded
                      ? "收起完整交接内容 ▲"
                      : "展开查看完整交接内容 ▼"}
                </Text>
              </Pressable>
              {isExpanded && fullPrompt != null ? (
                <Text style={styles.promptText}>{fullPrompt}</Text>
              ) : null}
            </>
          ) : null}
        </View>

        {isPending ? (
          <View style={styles.row}>
            {item.kind === "handoff" ? (
              <Pressable
                accessibilityRole="button"
                disabled={primaryAction.disabled}
                style={[
                  styles.primaryBtn,
                  primaryAction.disabled ? styles.primaryBtnDisabled : null,
                ]}
                onPress={() => {
                  if (primaryAction.action === "expand") {
                    void togglePrompt(item);
                  } else if (primaryAction.action === "approve") {
                    decide.mutate({
                      requestId: item.id,
                      decision: "approve",
                      ackProject: true,
                    });
                  }
                }}
              >
                <Text style={styles.primaryBtnText}>{primaryAction.label}</Text>
              </Pressable>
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
              onPress={() => decide.mutate({ requestId: item.id, decision: "reject" })}
            >
              <Text style={styles.secondaryBtnText}>拒绝</Text>
            </Pressable>
          </View>
        ) : sessionNavTarget ? (
          <View style={styles.row}>
            <Pressable
              accessibilityRole="button"
              style={styles.secondaryBtn}
              onPress={() => {
                try {
                  openApprovalSession(sessionNavTarget, navigation);
                } catch (err) {
                  setNotice({
                    tone: "error",
                    title: "打开目标会话失败",
                    text: `打开目标会话失败：${err instanceof Error ? err.message : String(err)}`,
                  });
                }
              }}
            >
              <Text style={styles.secondaryBtnText}>{sessionNavTarget.label}</Text>
            </Pressable>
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
            <Text style={styles.secondaryBtnText}>{query.isFetching ? "刷新中..." : "刷新"}</Text>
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
