import { ostiary, rpc } from "~/common/worker.js";

import { applyLargeChange } from "./doc.js";

/**
 * Dedicated worker for bulk document saves.
 *
 * A document can't cross the worker boundary, so the main thread sends its
 * snapshot bytes. What comes back is an update plus the document's snapshot and
 * the entry to push, so the caller doesn't serialise anything twice.
 *
 * The same function runs inline when the engine itself is hosted in a worker;
 * see `isWorkerScope()` in the element.
 */

ostiary((context) => {
  rpc(context, { applyLargeChange });
});
