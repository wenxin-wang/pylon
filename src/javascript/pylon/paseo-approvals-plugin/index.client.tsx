import { useRpc, useSubscription } from "@getpaseo/plugin/client";
import { Icon, SidebarRow } from "@getpaseo/plugin/client/ui";
import { useQuery, useQueryClient } from "@tanstack/react-query";
import { useEffect, useMemo } from "react";
import { Text, View } from "react-native";
import {
  approvalsQueryKey,
  badgeRefetchIntervalMs,
  formatPendingBadge,
  PENDING_BADGE_LIMIT,
} from "./client/approval-action.js";
import { ApprovalsScreen } from "./client/approvals.jsx";
import { approvalChangesSub, listApprovalsRpc } from "./shared/approvals.js";

const EMPTY_SUB_INPUT = {};

function ApprovalsItem({ host, theme, currentScreen, openScreen }) {
  const hostId = host?.id ?? "default";
  const queryClient = useQueryClient();
  const listApprovals = useRpc(listApprovalsRpc);

  const sub = useSubscription(approvalChangesSub, EMPTY_SUB_INPUT, () => {
    void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
  });

  useEffect(() => {
    if (sub.status === "live") {
      void queryClient.invalidateQueries({ queryKey: approvalsQueryKey(hostId) });
    }
  }, [hostId, queryClient, sub.status]);

  const pendingQuery = useQuery({
    queryKey: approvalsQueryKey(hostId, "pending"),
    queryFn: () => listApprovals({ status: "pending", limit: PENDING_BADGE_LIMIT }),
    refetchInterval: badgeRefetchIntervalMs(sub.status),
  });

  const badgeText = formatPendingBadge(pendingQuery.data);
  const hasPending = badgeText !== null;
  const dangerColor = theme?.colors?.statusDanger ?? "#E5484D";
  const dotBorderColor = theme?.colors?.surface0 ?? "#14171C";

  const icon = useMemo(() => {
    if (!hasPending) return "ShieldCheck";
    return function PendingShieldIcon({ size, color }) {
      return (
        <View style={{ width: size, height: size, position: "relative" }}>
          <Icon name="ShieldCheck" size={size} color={color} />
          <View
            pointerEvents="none"
            style={{
              position: "absolute",
              top: -1,
              right: -2,
              width: 7,
              height: 7,
              borderRadius: 999,
              backgroundColor: dangerColor,
              borderWidth: 1,
              borderColor: dotBorderColor,
            }}
          />
        </View>
      );
    };
  }, [hasPending, dangerColor, dotBorderColor]);

  const trailing = badgeText ? (
    <View
      accessible={false}
      style={{
        minWidth: 20,
        height: 18,
        paddingHorizontal: 6,
        borderRadius: 999,
        backgroundColor: dangerColor,
        alignItems: "center",
        justifyContent: "center",
      }}
    >
      <Text
        numberOfLines={1}
        style={{
          color: "#FFFFFF",
          fontSize: 11,
          fontWeight: "700",
          lineHeight: 14,
          includeFontPadding: false,
        }}
      >
        {badgeText}
      </Text>
    </View>
  ) : null;

  return (
    <SidebarRow
      icon={icon}
      active={currentScreen?.screenId === "approvals"}
      trailing={trailing}
      onPress={() => openScreen({ screenId: "approvals" })}
    />
  );
}

export default function contribute(client) {
  client.addScreen({ id: "approvals", title: "Approvals", Component: ApprovalsScreen });
  client.addSidebarHeaderItem({ id: "approvals", title: "Approvals", Component: ApprovalsItem });
  return () => {};
}
