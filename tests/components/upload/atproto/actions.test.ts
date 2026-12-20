// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/upload/atproto actions", () => {
  it("creates a source, uploads, lists, resolves and deletes", async () => {
    const result = await testWeb(async () => {
      const spaces = await import(
        "~/components/output/raw/atproto-spaces/element.js"
      );
      const uploadMod = await import("~/components/upload/atproto/element.js");
      const inputMod = await import("~/components/input/atproto/element.js");

      const did = "did:plc:test";
      const space = `at:space/${did}/sh.diffuse.output.library/self`;
      localStorage.setItem("diffuse/output/raw/atproto-spaces/did", did);

      const element = document.createElement(spaces.NAME);
      document.body.append(element);

      /** @type {Map<string, any>} */
      const records = new Map();
      let next = 0;

      element.did = () => did;
      element.space = () => space;
      element.ready = () => true;
      element.whenRestored = () => Promise.resolve();
      element.uploadAudioFile = async (file) => {
        const rkey = `rkey-${++next}`;
        const record = {
          rkey,
          name: file.name,
          mimeType: file.type || "application/octet-stream",
          cid: `cid-${next}`,
          size: file.size,
          createdAt: new Date().toISOString(),
        };
        records.set(rkey, record);
        return record;
      };
      element.listAudioFiles = async () => [...records.values()];
      const foreignRecord = {
        rkey: "foreign-rkey",
        name: "Foreign.mp3",
        mimeType: "audio/mpeg",
        cid: "foreign-cid",
        size: 3,
      };
      const recordCalls = [];
      const urlCalls = [];
      const byteCalls = [];
      element.getAudioFileRecord = async (rkey, repo) => {
        recordCalls.push({ rkey, repo });
        if (rkey === foreignRecord.rkey) return foreignRecord;
        const record = records.get(rkey);
        if (!record) throw new Error("not found");
        return record;
      };
      element.getAudioFileURL = async (cid, repo) => {
        urlCalls.push({ cid, repo });
        return {
          url: `https://diffuse.sh/__diffuse/proxy?cid=${cid}`,
          expiresAt: 123,
        };
      };
      element.getAudioFileBytes = async (cid, repo) => {
        byteCalls.push({ cid, repo });
        return new TextEncoder().encode("audio");
      };
      element.deleteAudioFile = async (rkey) => {
        records.delete(rkey);
      };

      const upload = new uploadMod.CLASS();
      const input = new inputMod.CLASS();
      document.body.append(upload, input);

      const source = await upload.createSource({
        scheme: upload.SCHEME,
        refreshToken: "",
        directoryPath: "/",
      });
      const file = new File([new Uint8Array([1, 2, 3])], "track.mp3", {
        type: "audio/mpeg",
      });
      const fileUri = await upload.upload({ file, uri: source.uri });
      const consult = await upload.consult(source.uri);
      const listed = await input.list([source]);
      const resolved = await input.resolve({ uri: fileUri });
      const wholeFile = await input.resolve({
        uri: fileUri,
        wholeFile: true,
      });
      const sources = input.sources(listed);
      const detached = await input.detach({
        fileUriOrScheme: fileUri,
        tracks: listed,
      });

      const foreignUri =
        `${space}/did:plc:other/sh.diffuse.output.audioFile/foreign-rkey`;
      const foreignConsult = await input.consult(foreignUri);
      const foreignResolved = await input.resolve({ uri: foreignUri });
      const foreignListed = await input.list([
        ...listed,
        {
          $type: "sh.diffuse.output.track",
          id: "foreign",
          uri: foreignUri,
        },
      ]);

      await upload.delete(fileUri);

      return {
        sourceUri: source.uri,
        fileUri,
        consult,
        listedCount: listed.filter((track) => !track.kind).length,
        resolvedUrl: Boolean(resolved?.url),
        wholeFileUrl: wholeFile?.url?.startsWith("blob:") ?? false,
        sources,
        detachedCount: detached.length,
        foreignConsult,
        foreignResolvedUrl: Boolean(foreignResolved?.url),
        foreignPreserved: foreignListed.some((track) =>
          track.uri === foreignUri
        ),
        recordCalls,
        urlCalls,
        byteCalls,
        recordsLeft: records.size,
      };
    });

    expect(result.sourceUri).toBe(
      "at:space/did:plc:test/sh.diffuse.output.library/self",
    );
    expect(result.fileUri).toBe(
      "at:space/did:plc:test/sh.diffuse.output.library/self/did:plc:test/sh.diffuse.output.audioFile/rkey-1",
    );
    expect(result.consult).toEqual({ supported: true, consult: "yes" });
    expect(result.listedCount).toBe(1);
    expect(result.resolvedUrl).toBe(true);
    expect(result.sources).toEqual([
      {
        label: "File manager",
        uri: "at:space/did:plc:test/sh.diffuse.output.library/self",
        canSync: true,
      },
    ]);
    expect(result.detachedCount).toBe(1);
    expect(result.foreignConsult).toEqual({ supported: true, consult: "yes" });
    expect(result.foreignResolvedUrl).toBe(true);
    expect(result.foreignPreserved).toBe(true);
    expect(result.recordCalls).toContainEqual({
      rkey: "foreign-rkey",
      repo: "did:plc:other",
    });
    expect(result.urlCalls).toContainEqual({
      cid: "foreign-cid",
      repo: "did:plc:other",
    });
    expect(result.wholeFileUrl).toBe(true);
    expect(result.byteCalls).toContainEqual({
      cid: "cid-1",
      repo: "did:plc:test",
    });
    expect(result.recordsLeft).toBe(0);
  });
});
