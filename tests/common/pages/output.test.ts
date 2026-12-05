import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("common/pages/output", () => {
  it("resolves when the selected output never appears", async () => {
    const result = await testWeb(async () => {
      const key = "diffuse/configurator/output/selected/id";
      localStorage.setItem(key, "do-output__dc-output__missing");

      const foundation = (await import("~/common/foundation.js")).default;
      const { output } = await import("~/common/pages/output.js");

      await foundation.orchestrator.output();

      const resolved = await Promise.race([
        output().then(() => true),
        new Promise((resolve) => setTimeout(() => resolve(false), 5_000)),
      ]);

      localStorage.removeItem(key);
      return resolved;
    });

    expect(result).toBe(true);
  });

  it("waits for a stored selection to resolve before returning an output", async () => {
    const result = await testWeb(async () => {
      const key = "diffuse/configurator/output/selected/id";
      localStorage.setItem(key, "late-output");

      const { CLASS: IndexedDbOutput } = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const foundation = (await import("~/common/foundation.js")).default;
      const { output } = await import("~/common/pages/output.js");

      const out = await foundation.orchestrator.output();

      let resolved = false;
      const pending = output().then(() => {
        resolved = true;
      });

      await new Promise((resolve) => setTimeout(resolve, 200));
      const resolvedBeforeOption = resolved;

      const late = new IndexedDbOutput();
      late.id = "late-output";
      late.setAttribute("namespace", `late-output-${crypto.randomUUID()}`);
      out.outputConfigurator.append(late);
      await out.loadSelected();

      await pending;
      localStorage.removeItem(key);

      return {
        resolvedBeforeOption,
        resolved,
        selected: out.selected()?.id ?? null,
      };
    });

    expect(result).toEqual({
      resolvedBeforeOption: false,
      resolved: true,
      selected: "late-output",
    });
  });
});
