import type { ApplyLibraryUpdatesTaskParams } from "../../../common/src";
import { TaskHandler, type Task } from "../TaskHandler.ts";

/** Applies approved library updates and waits for them to be saved. */
export class ApplyLibraryUpdatesTaskHandler extends TaskHandler<ApplyLibraryUpdatesTaskParams> {
    readonly taskType = "applyLibraryUpdates";

    async handle(task: Task<ApplyLibraryUpdatesTaskParams>): Promise<void> {
        if (typeof penpot.library.applyPendingUpdates !== "function") {
            throw new Error("The connected Penpot build does not support library update approvals.");
        }
        const { approvalId, scope, revoke } = task.params;
        if (revoke) {
            if (!approvalId || typeof penpot.library.revokeUpdateApproval !== "function") {
                throw new Error("Revoking an approval requires its ID and a Penpot build that supports revocation.");
            }
            penpot.library.revokeUpdateApproval(approvalId);
            task.sendSuccess({ status: "revoked" });
            return;
        }
        const result = await penpot.library.applyPendingUpdates(approvalId, scope);
        if (result.status === "applied") {
            await penpot.waitForSave();
        }
        task.sendSuccess(result);
    }
}
