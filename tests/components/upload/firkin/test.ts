// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/upload/firkin", () => {
  it("reports not connected and rejects actions without a session", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/upload/firkin/element.js");
      const { buildBlobURI } = await import("~/common/firkin/files.js");
      const { cidForBytes } = await import("~/vendor/firkin/index.js");

      const upload = new mod.CLASS();
      // Bypass any service-worker-cached worker bundle from an earlier test
      // run; the query is ignored by the worker itself.
      upload.workerQuery = () => ({ v: String(Date.now()) });
      document.body.append(upload);

      const source = "firkin://firkin.test";
      const blob = buildBlobURI({
        host: "firkin.test",
        cid: cidForBytes(new Uint8Array([1, 2, 3]), { codec: 0x55 }),
        name: "a.mp3",
      });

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

      let deleteError = "";
      try {
        await upload.delete(blob);
      } catch (err) {
        deleteError = err instanceof Error ? err.message : String(err);
      }

      let createError = "";
      try {
        await upload.createSource({});
      } catch (err) {
        createError = err instanceof Error ? err.message : String(err);
      }

      return {
        name: mod.NAME,
        scheme: upload.SCHEME,
        consult,
        uploadError,
        deleteError,
        createError,
      };
    });

    expect(result.name).toBe("du-firkin");
    expect(result.scheme).toBe("firkin");
    expect(result.consult).toEqual({ supported: true, consult: "no" });
    expect(result.uploadError).toContain("Firkin is not connected");
    expect(result.deleteError).toContain("Firkin is not connected");
    expect(result.createError).toContain("Firkin is not connected");
  });
});
