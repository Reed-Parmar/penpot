import type { ApplyLibraryUpdatesResult, ApplyLibraryUpdatesTaskParams, PluginTaskResult } from "@penpot/mcp-common";
import { PluginTask } from "../PluginTask";

/** Dispatches the library update request to the connected Penpot plugin. */
export class ApplyLibraryUpdatesPluginTask extends PluginTask<
    ApplyLibraryUpdatesTaskParams,
    PluginTaskResult<ApplyLibraryUpdatesResult>
> {
    constructor(params: ApplyLibraryUpdatesTaskParams) {
        super("applyLibraryUpdates", params);
    }
}
