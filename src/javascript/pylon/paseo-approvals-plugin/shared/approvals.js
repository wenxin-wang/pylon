import { defineRpc, defineSubscription } from "@getpaseo/plugin";
import { z } from "zod";

const PositiveLeaseSecondsSchema = z.number().int().min(60).max(86400);
const LeaseSecondsOrZeroSchema = z.union([z.literal(0), PositiveLeaseSecondsSchema]);

export const ApprovalRequestSchema = z.object({
  id: z.string(),
  kind: z.enum(["handoff", "external_link", "link_renew"]),
  status: z.enum(["pending", "executing", "approved", "rejected", "expired", "failed", "uncertain"]),
  host_label: z.string(),
  source_box: z.string(),
  target_box: z.string().nullable(),
  title: z.string(),
  summary: z.string(),
  cwd: z.string().nullable(),
  project: z.string().nullable().optional(),
  prompt: z.string().nullable(),
  has_prompt: z.boolean().optional(),
  external_url: z.string().nullable(),
  created_at: z.string(),
  expires_at: z.string(),
  decided_at: z.string().nullable(),
  decision_note: z.string().nullable(),
  result_workspace_id: z.string().nullable(),
  result_agent_id: z.string().nullable(),
  effective_cwd: z.string().nullable().optional(),
  source_agent_id: z.string().nullable().optional(),
  source_workspace_id: z.string().nullable().optional(),
  source_agent_title: z.string().nullable().optional(),
  link_id: z.string().nullable().optional(),
  lease_seconds: z.number().int().nullable().optional(),
  error: z.string().nullable(),
});

export const LinkMessageSchema = z.object({
  id: z.string(),
  link_id: z.string(),
  sender_box: z.string(),
  recipient_box: z.string(),
  status: z.string(),
  via_request_id: z.string().nullable(),
  text_bytes: z.number().int(),
  created_at: z.string(),
  delivered_at: z.string().nullable(),
  error: z.string().nullable(),
});

export const CrossBoxLinkSchema = z.object({
  id: z.string(),
  host_label: z.string(),
  source_box: z.string(),
  source_workspace_id: z.string().nullable(),
  source_agent_id: z.string(),
  source_agent_title: z.string().nullable(),
  target_box: z.string(),
  target_workspace_id: z.string(),
  target_agent_id: z.string(),
  title: z.string(),
  status: z.enum(["active", "closed"]),
  effective_status: z.enum(["active", "expired", "closed"]),
  lease_active: z.boolean(),
  privileged_return_open: z.boolean(),
  created_at: z.string(),
  lease_expires_at: z.string(),
  closed_at: z.string().nullable(),
  closed_by: z.string().nullable(),
  last_message_at: z.string().nullable(),
  message_count: z.number().int(),
  recent_messages: z.array(LinkMessageSchema).optional(),
});

export const listApprovalsRpc = defineRpc({
  name: "approvals.list",
  permissions: ["daemon.manage"],
  input: z.object({
    status: z.enum(["all", "pending", "executing", "approved", "rejected", "expired", "failed", "uncertain"]).optional(),
    limit: z.number().int().min(1).max(200).optional(),
  }),
  output: z.object({
    connected: z.boolean(),
    hostLabel: z.string(),
    socketPath: z.string(),
    error: z.string().nullable(),
    truncated: z.boolean().optional(),
    requests: z.array(ApprovalRequestSchema),
    boxServerIds: z.record(z.string(), z.string()).optional(),
  }),
});

export const getApprovalRpc = defineRpc({
  name: "approvals.get",
  permissions: ["daemon.manage"],
  input: z.object({
    requestId: z.string().min(1),
  }),
  output: z.object({
    hostLabel: z.string(),
    request: ApprovalRequestSchema,
    link: CrossBoxLinkSchema.nullable().optional(),
    targetServerId: z.string().nullable().optional(),
  }),
});

export const decideApprovalRpc = defineRpc({
  name: "approvals.decide",
  permissions: ["daemon.manage"],
  input: z.object({
    requestId: z.string().min(1),
    decision: z.enum(["approve", "reject"]),
    note: z.string().max(500).optional(),
    ackProject: z.boolean().optional(),
    ackLink: z.boolean().optional(),
    leaseSeconds: LeaseSecondsOrZeroSchema.optional(),
  }),
  output: z.object({
    hostLabel: z.string(),
    request: ApprovalRequestSchema,
    link: CrossBoxLinkSchema.nullable().optional(),
    targetServerId: z.string().nullable().optional(),
  }),
});

export const listLinksRpc = defineRpc({
  name: "approvals.links.list",
  permissions: ["daemon.manage"],
  input: z.object({
    status: z.enum(["all", "active", "expired", "closed"]).optional(),
    limit: z.number().int().min(1).max(200).optional(),
  }),
  output: z.object({
    connected: z.boolean(),
    unsupported: z.boolean().optional(),
    hostLabel: z.string(),
    socketPath: z.string(),
    error: z.string().nullable(),
    truncated: z.boolean().optional(),
    links: z.array(CrossBoxLinkSchema),
    boxServerIds: z.record(z.string(), z.string()).optional(),
  }),
});

export const renewLinkRpc = defineRpc({
  name: "approvals.links.renew",
  permissions: ["daemon.manage"],
  input: z.object({
    linkId: z.string().min(1),
    leaseSeconds: PositiveLeaseSecondsSchema.optional(),
  }),
  output: z.object({
    hostLabel: z.string(),
    link: CrossBoxLinkSchema,
  }),
});

export const closeLinkRpc = defineRpc({
  name: "approvals.links.close",
  permissions: ["daemon.manage"],
  input: z.object({
    linkId: z.string().min(1),
  }),
  output: z.object({
    hostLabel: z.string(),
    link: CrossBoxLinkSchema,
  }),
});

export const approvalChangesSub = defineSubscription({
  name: "approvals.changes",
  permissions: ["daemon.manage"],
  input: z.object({}),
  event: z.object({
    type: z.enum(["changed", "reconnected"]),
  }),
});
