import { hostOutput } from "~/common/worker/output-host.js";

import { COLLECTIONS } from "./constants.js";

/**
 * SharedWorker host for the Loro output.
 *
 * One engine per `identifier` (element name + group + namespace) owns the Loro
 * documents and the Firkin log for every tab using that output. Tabs forward
 * saves and lifecycle events, and receive the collections plus the ready flag.
 */

hostOutput({
  ns: "loro-output",
  localName: "dob-firkin-loro",
  collections: COLLECTIONS,
  loadClass: () => import("./element.js").then((module) => module.CLASS),
});
