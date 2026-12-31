import { SidebarRow } from "@getpaseo/plugin/client/ui";
import { ApprovalsScreen } from "./client/approvals.jsx";

function ApprovalsItem({ currentScreen, openScreen }) {
  return (
    <SidebarRow
      icon="ShieldCheck"
      active={currentScreen?.screenId === "approvals"}
      onPress={() => openScreen({ screenId: "approvals" })}
    />
  );
}

export default function contribute(client) {
  client.addScreen({ id: "approvals", title: "Approvals", Component: ApprovalsScreen });
  client.addSidebarHeaderItem({ id: "approvals", title: "Approvals", Component: ApprovalsItem });
  return () => {};
}
