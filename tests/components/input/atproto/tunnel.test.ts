// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/input/atproto tunnel", () => {
  it("works through the input configurator worker bridge", async () => {
    const result = await testWeb(async () => {
      const foundation = (await import("~/common/foundation.js")).default;
      const inputConfigurator = await foundation.configurator.input();
      await customElements.whenDefined(inputConfigurator.localName);

      const mod = await import("~/components/input/atproto/element.js");
      inputConfigurator.append(new mod.CLASS());

      const source = "at:space/did:plc:test/sh.diffuse.output.library/self";
      const consult = await inputConfigurator.consult(source);
      const listed = await inputConfigurator.list([
        {
          $type: "sh.diffuse.output.track",
          id: "1",
          kind: "placeholder",
          uri: source,
        },
      ]);

      return { consult, listedUri: listed[0]?.uri };
    });

    expect(result.consult).toEqual({ supported: true, consult: "no" });
    expect(result.listedUri).toBe(
      "at:space/did:plc:test/sh.diffuse.output.library/self",
    );
  });
});
