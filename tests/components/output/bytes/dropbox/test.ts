import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/output/bytes/dropbox", () => {
  it("reports a read problem and clears it on success", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/output/bytes/dropbox/element.js"
      );
      const output = new mod.CLASS();
      document.body.append(output);

      const proxy: any = {
        get: async () => ({
          ok: false,
          problem: {
            kind: "auth",
            message: "Your Dropbox connection expired.",
          },
        }),
        put: async () => ({ ok: true, data: undefined }),
      };

      (output as any).proxy = proxy;

      await output.setRefreshToken("refresh-token");

      await output.tracks.reload();

      const problem = output.problem();
      const ready = output.ready();

      proxy.get = async () => ({ ok: true, data: undefined });
      await output.tracks.reload();

      return {
        problem,
        ready,
        clearedProblem: output.problem(),
        readyAfter: output.ready(),
      };
    });

    expect(result.problem?.kind).toBe("auth");
    expect(result.problem?.message).toBe(
      "Your Dropbox connection expired.",
    );
    expect(result.ready).toBe(false);
    expect(result.clearedProblem).toBe(null);
    expect(result.readyAfter).toBe(true);
  });
});
