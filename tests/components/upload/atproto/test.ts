// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/upload/atproto", () => {
  it("reports not connected without an Atmosphere session", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/upload/atproto/element.js");
      const upload = new mod.CLASS();
      document.body.append(upload);

      const did = "did:plc:test";
      const source = `at:space/${did}/sh.diffuse.output.library/self`;
      const fileUri = `${source}/${did}/sh.diffuse.output.audioFile/rkey`;
      const consult = await upload.consult(source);
      const file = new File([new Uint8Array([1, 2, 3])], "a.mp3", {
        type: "audio/mpeg",
      });

      let uploadError = "";
      try {
        await upload.upload({ file, uri: source });
      } catch (err) {
        uploadError = err instanceof Error ? err.message : String(err);
      }

      let createError = "";
      try {
        await upload.createSource({});
      } catch (err) {
        createError = err instanceof Error ? err.message : String(err);
      }

      let deleteError = "";
      try {
        await upload.delete(fileUri);
      } catch (err) {
        deleteError = err instanceof Error ? err.message : String(err);
      }

      return {
        name: mod.NAME,
        scheme: upload.SCHEME,
        consult,
        uploadError,
        createError,
        deleteError,
      };
    });

    expect(result.name).toBe("du-atproto");
    expect(result.scheme).toBe("at");
    expect(result.consult).toEqual({ supported: true, consult: "no" });
    expect(result.uploadError).toContain("Atmosphere is not connected");
    expect(result.createError).toContain("Atmosphere is not connected");
    expect(result.deleteError).toContain("Atmosphere is not connected");
  });
});
