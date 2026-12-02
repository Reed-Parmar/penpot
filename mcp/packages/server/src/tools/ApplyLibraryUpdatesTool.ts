import type { ApplyLibraryUpdatesTaskParams } from "@penpot/mcp-common";
import { z } from "zod";
import type { PenpotMcpServer } from "../PenpotMcpServer";
import { Tool } from "../Tool";
import { TextResponse } from "../ToolResponse";
import { ApplyLibraryUpdatesPluginTask } from "../tasks/ApplyLibraryUpdatesPluginTask";

type ApplyLibraryUpdatesArgs = ApplyLibraryUpdatesTaskParams & {
    sessionId?: string;
};

/** Requests, uses or revokes a library update approval in Penpot. */
export class ApplyLibraryUpdatesTool extends Tool<ApplyLibraryUpdatesArgs> {
    constructor(mcpServer: PenpotMcpServer) {
        super(mcpServer, {
            approvalId: z.string().uuid().optional().describe("Approval ID from a previous call to this tool."),
            scope: z.enum(["once", "session"]).optional().describe("Approval scope when requesting permission."),
            revoke: z.boolean().optional().describe("Revoke the supplied approval ID."),
            sessionId: Tool.SESSION_ID_SCHEMA,
        });
    }

    public getToolName(): string {
        return "apply_library_updates";
    }

    public getToolDescription(): string {
        return (
            "Apply pending library updates to the open Penpot file with the user's approval. Call without an " +
            "approval ID to show a prompt in Penpot. The default scope is once, for the set of updates currently " +
            "pending. Use scope session to request approval for repeated updates in the same tab before work " +
            "begins, even when there are no pending updates. Ask the user to review the prompt, then use the " +
            "returned approval ID and the same Penpot session. Reuse an ID only when the result confirms " +
            "scope session. Keep the ID within this workflow and revoke it when the workflow ends."
        );
    }

    protected formatArgs({ sessionId }: ApplyLibraryUpdatesArgs): string {
        return super.formatArgs({ sessionId });
    }

    protected async executeCore({ sessionId, ...params }: ApplyLibraryUpdatesArgs): Promise<TextResponse> {
        if (params.revoke && !params.approvalId) {
            throw new Error("Revoking permission requires an approval ID.");
        }
        if (params.approvalId && params.scope) {
            throw new Error("Choose the scope only when requesting a new approval.");
        }
        const task = new ApplyLibraryUpdatesPluginTask(params);
        const result = await this.mcpServer.pluginBridge.executePluginTask(task, sessionId);
        const approvalResult = result.data;
        if (approvalResult === undefined) {
            throw new Error("Penpot did not return a library update approval result.");
        }
        return new TextResponse(JSON.stringify(approvalResult, null, 2));
    }
}
