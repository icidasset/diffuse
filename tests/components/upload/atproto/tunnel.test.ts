// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/upload/atproto tunnel", () => {
  it("works through the upload configurator worker bridge", async () => {
    const result = await testWeb(async () => {
      const foundation = (await import("~/common/foundation.js")).default;
      const uploadConfigurator = await foundation.configurator.upload();
      await customElements.whenDefined(uploadConfigurator.localName);

      const mod = await import("~/components/upload/atproto/element.js");
      uploadConfigurator.append(new mod.CLASS());

      const source = "at:space/did:plc:test/sh.diffuse.output.library/self";
      const consult = await uploadConfigurator.consult(source);

      let createError = "";
      try {
        await uploadConfigurator.createSource({
          scheme: "at",
          refreshToken: "",
          directoryPath: "/",
        });
      } catch (err) {
        createError = err instanceof Error ? err.message : String(err);
      }

      return { consult, createError };
    });

    expect(result.consult).toEqual({ supported: true, consult: "no" });
    expect(result.createError).toContain("Atmosphere is not connected");
  });
});
