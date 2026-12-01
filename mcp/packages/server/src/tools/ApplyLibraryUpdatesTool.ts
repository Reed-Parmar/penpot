import { z } from "zod";
import type { PenpotMcpServer } from "../PenpotMcpServer";
import { Tool } from "../Tool";
import { TextResponse } from "../ToolResponse";
import { ApplyLibraryUpdatesPluginTask } from "../tasks/ApplyLibraryUpdatesPluginTask";

type ApplyLibraryUpdatesArgs = {
    approvalId?: string;
    sessionId?: string;
};

/** Requests user approval in Penpot and applies a previously approved set of changes. */
export class ApplyLibraryUpdatesTool extends Tool<ApplyLibraryUpdatesArgs> {
    constructor(mcpServer: PenpotMcpServer) {
        super(mcpServer, {
            approvalId: z.string().uuid().optional().describe("Approval ID from a previous call to this tool."),
            sessionId: Tool.SESSION_ID_SCHEMA,
        });
    }

    public getToolName(): string {
        return "apply_library_updates";
    }

    public getToolDescription(): string {
        return (
            "Apply pending library updates to the open Penpot file. Call without an approval ID to show a prompt " +
            "in Penpot. Ask the user to review it, then call again with the returned approval ID and the same " +
            "Penpot session. Each approval expires after two minutes and can be used once."
        );
    }

    protected formatArgs({ sessionId }: ApplyLibraryUpdatesArgs): string {
        return super.formatArgs({ sessionId });
    }

    protected async executeCore(args: ApplyLibraryUpdatesArgs): Promise<TextResponse> {
        const task = new ApplyLibraryUpdatesPluginTask({ approvalId: args.approvalId });
        const result = await this.mcpServer.pluginBridge.executePluginTask(task, args.sessionId);
        const approvalResult = result.data;
        if (approvalResult === undefined) {
            throw new Error("Penpot did not return a library update approval result.");
        }
        return new TextResponse(JSON.stringify(approvalResult, null, 2));
    }
}
