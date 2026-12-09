import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("do-output render", () => {
  it("renders every part of the output chain", async () => {
    const result = await testWeb(async () => {
      const foundation = (await import("~/common/foundation.js")).default;
      const out = await foundation.orchestrator.output();

      // The configurator resolves its options and selection asynchronously.
      await new Promise((resolve) => setTimeout(resolve, 100));

      const root = out.root();
      const options = await out.options();

      return {
        output: root.querySelector("#do-output__output")?.localName ?? null,
        configurator: root.querySelector("#do-output__dc-output")?.localName ??
          null,
        options: options.map((option) => ({
          id: option.id,
          label: option.label,
        })),
      };
    });

    expect(result.output).toBe("dtor-default");
    expect(result.configurator).toBe("dc-output");
    expect(result.options).toEqual([
      { id: "do-output__dc-output__local", label: "Local" },
      { id: "do-output__dc-output__atproto-spaces", label: "Atmosphere" },
    ]);
  });
});
