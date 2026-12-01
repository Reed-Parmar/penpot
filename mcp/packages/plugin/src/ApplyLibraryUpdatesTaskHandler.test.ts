import { afterEach, test } from "node:test";
import assert from "node:assert/strict";
import { ApplyLibraryUpdatesTaskHandler } from "./task-handlers/ApplyLibraryUpdatesTaskHandler.ts";
import type { Task } from "./TaskHandler.ts";
import type { ApplyLibraryUpdatesResult, ApplyLibraryUpdatesTaskParams } from "../../common/src";

afterEach(() => {
    Reflect.deleteProperty(globalThis, "penpot");
});

function setup(
    result: ApplyLibraryUpdatesResult,
    save: () => Promise<void>,
    params: ApplyLibraryUpdatesTaskParams = {}
) {
    let sent: ApplyLibraryUpdatesResult | undefined;
    Object.defineProperty(globalThis, "penpot", {
        configurable: true,
        value: {
            library: {
                async applyPendingUpdates(id?: string, scope?: ApplyLibraryUpdatesTaskParams["scope"]) {
                    assert.equal(params.revoke, undefined);
                    assert.equal(id, params.approvalId);
                    assert.equal(scope, params.scope);
                    return result;
                },
                revokeUpdateApproval(id: string) {
                    assert.equal(params.revoke, true);
                    assert.equal(id, params.approvalId);
                },
            },
            waitForSave: save,
        },
    });
    const task = {
        params,
        sendSuccess(value: ApplyLibraryUpdatesResult) {
            sent = value;
        },
    } as Task<ApplyLibraryUpdatesTaskParams>;
    return { run: () => new ApplyLibraryUpdatesTaskHandler().handle(task), sent: () => sent };
}

test("returns an approval request without waiting for a save", async () => {
    const expected = { status: "awaiting-approval", approvalId: "approval" } as const;
    const { run, sent } = setup(expected, async () => {
        assert.fail("A request for approval does not edit the file");
    });
    await run();
    assert.deepEqual(sent(), expected);
});

test("waits for the save before reporting applied updates", async () => {
    const expected = { status: "applied", libraryIds: ["library"] } as const;
    const result: ApplyLibraryUpdatesResult = { ...expected, libraryIds: [...expected.libraryIds] };
    let saved = false;
    const { run, sent } = setup(
        result,
        async () => {
            assert.equal(sent(), undefined);
            saved = true;
        },
        { approvalId: "approval" }
    );
    await run();
    assert.equal(saved, true);
    assert.deepEqual(sent(), expected);
});

test("does not report success when the save fails", async () => {
    const { run, sent } = setup(
        { status: "applied", libraryIds: ["library"] },
        async () => {
            throw new Error("save failed");
        },
        { approvalId: "approval" }
    );
    await assert.rejects(run(), /save failed/);
    assert.equal(sent(), undefined);
});

test("requests session approval up front without waiting for a save", async () => {
    const expected = { status: "awaiting-approval", approvalId: "approval" } as const;
    const { run, sent } = setup(expected, async () => assert.fail("Requesting approval does not edit a file"), {
        scope: "session",
    });
    await run();
    assert.deepEqual(sent(), expected);
});

test("revokes approval without applying updates or waiting for a save", async () => {
    const expected = { status: "revoked" } as const;
    const { run, sent } = setup(expected, async () => assert.fail("Revoking approval does not edit a file"), {
        approvalId: "approval",
        revoke: true,
    });
    await run();
    assert.deepEqual(sent(), expected);
});
