import { defineRpc, defineSubscription } from "@getpaseo/plugin";
import { z } from "zod";

export const ApprovalRequestSchema = z.object({
  id: z.string(),
  kind: z.enum(["handoff", "external_link"]),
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
  error: z.string().nullable(),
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
  }),
  output: z.object({
    hostLabel: z.string(),
    request: ApprovalRequestSchema,
    targetServerId: z.string().nullable().optional(),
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
