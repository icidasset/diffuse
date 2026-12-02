import { hostOutput } from "~/common/worker/output-host.js";

import { COLLECTIONS } from "./constants.js";

/**
 * SharedWorker host for the Record Sync output.
 *
 * The worker is created per `identifier` (element name + group + namespace), so
 * one instance owns the engine for every tab using that output.
 */

hostOutput({
  ns: "record-sync",
  localName: "dob-record-sync",
  collections: COLLECTIONS,
  loadClass: () => import("./element.js").then((module) => module.CLASS),
});
