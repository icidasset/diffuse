import { effect } from "~/common/signal.js";
import { insertPreludes } from "~/common/facets/prelude.js";
import foundation from "~/common/foundation.js";

const elements = document.createElement("div");
elements.id = "elements-container";
document.body.appendChild(elements);

let preludeInserted = false;

effect(() => {
  const out = foundation.signals.orchestrator.output();
  if (!out) return;

  const col = out.facets.collection();
  if (col.state !== "loaded") return;

  if (preludeInserted === false) {
    preludeInserted = true;
    insertPreludes(col.data, elements)
      .catch((err) => {
        console.error("Failed to insert preludes:", err);
      });
  }
});

export async function output() {
  const out = await foundation.orchestrator.output();

  // Don't hand an output to the page until a stored selection has resolved to
  // its output element. `waitForSelected` also settles when the selection is
  // dropped as stale, so a bad selection can't block the page forever.
  if (out.hasSelected() && !out.selected()) {
    await out.waitForSelected();
  }

  return out;
}
