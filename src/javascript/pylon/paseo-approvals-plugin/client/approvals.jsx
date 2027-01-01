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
      return await decideApproval(vars);
    },
    onSuccess: (res) => {
      const req = res.request;
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
      if (req.status === "approved") {
        const baseNotice = `已批准 ${req.id}：已在 ${req.target_box} 创建工作区 ${req.result_workspace_id || ""}`;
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
          setNotice(baseNotice);
          try {
            openApprovalSession(navTarget, navigationRef.current);
          } catch (err) {
            setNotice(
              `${baseNotice}，自动跳转失败：${err instanceof Error ? err.message : String(err)}`,
            );
          }
        } else {
          setNotice(`${baseNotice}，请手动切换到 ${req.target_box} 查看。`);
        }
      } else if (req.status === "rejected") {
        setNotice(`已拒绝 ${req.id}`);
      } else if (req.status === "uncertain") {
        const partial = req.result_workspace_id || req.result_agent_id
          ? `（已返回 workspace=${req.result_workspace_id || "-"} / agent=${req.result_agent_id || "-"}）`
          : "";
        setNotice(`批准已发出但结果未确认（${req.id}）${partial}：请先在 ${req.target_box} 的 Paseo 核对会话是否已创建，切勿盲目重试。${req.error || ""}`);
      } else if (req.status === "failed") {
        setNotice(`批准已记录，但创建目标会话失败（${req.id}）：${req.error || "未知错误"}`);
      } else {
        setNotice(`已更新 ${req.id}：${req.status}`);
      }
    },
    onError: (err) => {
      setNotice(
        `操作未确认完成：${err instanceof Error ? err.message : String(err)}。请先刷新核对当前状态与目标盒会话，避免重复提交。`,
      );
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
      setNotice(`读取完整交接内容失败（${id}）：${err instanceof Error ? err.message : String(err)}`);
    } finally {
      setLoadingId((prev) => (prev === id ? null : prev));
    }
  };

  const styles = useMemo(
    () => ({
      screen: {
        flex: 1,
        backgroundColor: theme.colors.surface0,
      },
      content: {
        padding: layout.compact ? 14 : 24,
        gap: 12,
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
        borderColor: "#d97706",
        backgroundColor: "rgba(217, 119, 6, 0.12)",
      },
      warningText: {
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
      },
    }),
    [theme, layout.compact],
  );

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
            状态：{STATUS_LABELS[item.status] || item.status} · 请求 ID：{item.id}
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
          {item.error ? <Text style={styles.muted}>错误：{item.error}</Text> : null}
        </View>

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
                    setNotice(`打开外部链接失败：${err instanceof Error ? err.message : String(err)}`);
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
                  setNotice(
                    `打开目标会话失败：${err instanceof Error ? err.message : String(err)}`,
                  );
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

  return (
    <ScrollView style={styles.screen} contentContainerStyle={styles.content}>
      {hostOnline ? (
        <ApprovalChangeSubscriber hostId={hostId} onStatusChange={setSubStatus} />
      ) : null}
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

      {notice ? (
        <View style={styles.notice}>
          <Text style={styles.muted}>{notice}</Text>
        </View>
      ) : null}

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

      {query.error ? <Text style={styles.muted}>读取失败：{String(query.error)}</Text> : null}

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
  );
}
