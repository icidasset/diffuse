// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/input/atproto", () => {
  it("reports not connected without an Atmosphere session", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/input/atproto/element.js");
      const input = new mod.CLASS();
      document.body.append(input);

      const did = "did:plc:test";
      const source = `at:space/${did}/sh.diffuse.output.library/self`;
      const fileUri = `${source}/${did}/sh.diffuse.output.audioFile/rkey`;
      const consult = await input.consult(source);
      const groupConsult = await input.groupConsult([source]);
      const sources = input.sources([
        { $type: "sh.diffuse.output.track", id: "1", uri: source },
      ]);
      const listed = await input.list([
        {
          $type: "sh.diffuse.output.track",
          id: "1",
          kind: "placeholder",
          uri: source,
        },
      ]);
      const resolved = await input.resolve({ uri: fileUri });

      return {
        name: mod.NAME,
        scheme: input.SCHEME,
        consult,
        groupConsult,
        sources,
        listedUri: listed[0]?.uri,
        resolved: resolved === undefined,
      };
    });

    expect(result.name).toBe("di-atproto");
    expect(result.scheme).toBe("at");
    expect(result.consult).toEqual({ supported: true, consult: "no" });
    expect(result.groupConsult.at.available).toBe("no");
    expect(result.sources).toEqual([
      {
        label: "Atmosphere",
        uri: "at:space/did:plc:test/sh.diffuse.output.library/self",
        canSync: false,
      },
    ]);
    expect(result.listedUri).toBe(
      "at:space/did:plc:test/sh.diffuse.output.library/self",
    );
    expect(result.resolved).toBe(true);
  });
});
