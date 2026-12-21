import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";
import type { Track } from "~/definitions/types.d.ts";

describe("components/configurator/input", () => {
  it("listCached returns an empty array initially", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);
      return configurator.listCached();
    });

    expect(result).toEqual([]);
  });

  it("consult with an unsupported scheme returns supported: false", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);
      return configurator.consult("ipfs://QmSomeCid");
    });

    expect(result.supported).toBe(false);
  });

  it("resolve with an unsupported scheme returns undefined", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);
      const r = await configurator.resolve({ uri: "ipfs://QmSomeCid" });
      return r ?? null;
    });

    expect(result).toBe(null);
  });

  it("detach with no matching input returns all tracks unchanged", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);

      const tracks: Track[] = [
        { $type: "sh.diffuse.output.track", id: "t1", uri: "ipfs://Qm1" },
        { $type: "sh.diffuse.output.track", id: "t2", uri: "ipfs://Qm2" },
      ];

      return configurator.detach({ fileUriOrScheme: "ipfs", tracks });
    });

    expect(result.map((t) => t.id)).toEqual(["t1", "t2"]);
  });

  it("detach routes at: SpaceRef source URIs to the Atmosphere input", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const ATProtoInput = await import(
        "~/components/input/atproto/element.js"
      );

      const configurator = new mod.CLASS();
      const atprotoInput = new ATProtoInput.CLASS();
      configurator.appendChild(atprotoInput);
      document.body.append(configurator);

      const did = "did:plc:test";
      const source = `at:space/${did}/sh.diffuse.output.library/self`;
      const file = `${source}/${did}/sh.diffuse.output.audioFile/rkey`;
      const tracks: Track[] = [
        {
          $type: "sh.diffuse.output.track",
          id: "placeholder",
          kind: "placeholder",
          uri: source,
        },
        { $type: "sh.diffuse.output.track", id: "file", uri: file },
        {
          $type: "sh.diffuse.output.track",
          id: "other",
          uri: "https://example.com/a.mp3",
        },
      ];

      return configurator.detach({ fileUriOrScheme: source, tracks });
    });

    expect(result.map((t) => t.id)).toEqual(["other"]);
  });

  it("detach routes at: file URIs to the Atmosphere input", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const ATProtoInput = await import(
        "~/components/input/atproto/element.js"
      );

      const configurator = new mod.CLASS();
      const atprotoInput = new ATProtoInput.CLASS();
      configurator.appendChild(atprotoInput);
      document.body.append(configurator);

      const did = "did:plc:test";
      const source = `at:space/${did}/sh.diffuse.output.library/self`;
      const file = `${source}/${did}/sh.diffuse.output.audioFile/rkey`;
      const tracks: Track[] = [
        {
          $type: "sh.diffuse.output.track",
          id: "placeholder",
          kind: "placeholder",
          uri: source,
        },
        { $type: "sh.diffuse.output.track", id: "file", uri: file },
      ];

      return configurator.detach({ fileUriOrScheme: file, tracks });
    });

    expect(result.map((t) => t.id)).toEqual(["placeholder"]);
  });

  it("groupConsult marks unsupported schemes as unavailable", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);

      return configurator.groupConsult([
        "ipfs://QmA",
        "ipfs://QmB",
      ]);
    });

    expect(result["ipfs"]?.available).toBe("no");
    expect(result["ipfs"]?.uris).toEqual(["ipfs://QmA", "ipfs://QmB"]);
  });

  it("artwork with an unsupported scheme returns null", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);
      return configurator.artwork("ipfs://QmSomeCid");
    });

    expect(result).toBe(null);
  });

  it("artwork delegates to the appropriate input and returns null", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const HttpsInput = await import(
        "~/components/input/https/element.js"
      );

      const configurator = new mod.CLASS();
      const httpsInput = new HttpsInput.CLASS();
      configurator.appendChild(httpsInput);
      document.body.append(configurator);

      return configurator.artwork("https://example.com/audio.mp3");
    });

    expect(result).toBe(null);
  });

  it("inputs maps child input elements by their SCHEME", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const HttpsInput = await import(
        "~/components/input/https/element.js"
      );

      const configurator = new mod.CLASS();
      const httpsInput = new HttpsInput.CLASS();
      configurator.appendChild(httpsInput);
      document.body.append(configurator);

      return Object.keys(configurator.inputs());
    });

    expect(result).toContain("https");
  });

  it("consult with an HTTPS URI delegates to the HTTPS input", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const HttpsInput = await import(
        "~/components/input/https/element.js"
      );

      const configurator = new mod.CLASS();
      const httpsInput = new HttpsInput.CLASS();
      configurator.appendChild(httpsInput);
      document.body.append(configurator);

      return configurator.consult("https://example.com/audio.mp3");
    });

    expect(result.supported).toBe(true);
  });

  it("cacheBlob stores a blob and returns an ephemeral+cache:// URI", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);

      const blob = new Blob(["audio data"], { type: "audio/mpeg" });
      return configurator.cacheBlob(blob);
    });

    expect(result).toMatch(/^ephemeral\+cache:\/\//);
  });

  it("cacheBlob returns the same URI for identical blobs", async () => {
    const [uri1, uri2] = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);

      const uri1 = await configurator.cacheBlob(
        new Blob(["same content"], { type: "audio/mpeg" }),
      );
      const uri2 = await configurator.cacheBlob(
        new Blob(["same content"], { type: "audio/mpeg" }),
      );
      return [uri1, uri2];
    });

    expect(uri1).toBe(uri2);
  });

  it("cacheBlob returns different URIs for different blobs", async () => {
    const [uri1, uri2] = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);

      const uri1 = await configurator.cacheBlob(
        new Blob(["content A"], { type: "audio/mpeg" }),
      );
      const uri2 = await configurator.cacheBlob(
        new Blob(["content B"], { type: "audio/mpeg" }),
      );
      return [uri1, uri2];
    });

    expect(uri1).not.toBe(uri2);
  });

  it("copyCachedBlobs copies a cached blob to another URI", async () => {
    const result = await testWeb(async () => {
      const IDB = await import("idb-keyval");
      const { CACHE_KEY_PREFIX } = await import(
        "~/components/input/ephemeral-cache/constants.js"
      );
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);

      const uri = await configurator.cacheBlob(
        new Blob(["uploaded audio"], { type: "audio/mpeg" }),
      );
      const remote =
        "at:space/did:plc:test/sh.diffuse.output.library/self/did:plc:test/sh.diffuse.output.audioFile/bafkreitest";

      await configurator.copyCachedBlobs([{ fromUri: uri, toUri: remote }]);

      const stored = await IDB.get(CACHE_KEY_PREFIX + remote);
      const resolved = await configurator.resolve({ uri: remote });
      const fetched = resolved && "url" in resolved
        ? await fetch(resolved.url).then((response) => response.text())
        : null;

      await configurator.removeFromCache([uri, remote]);

      return {
        stored: stored instanceof Blob,
        type: stored?.type ?? null,
        fetched,
      };
    });

    expect(result.stored).toBe(true);
    expect(result.type).toBe("audio/mpeg");
    expect(result.fetched).toBe("uploaded audio");
  });

  it("removeFromCache deletes a previously cached blob", async () => {
    const result = await testWeb(async () => {
      const IDB = await import("idb-keyval");
      const { CACHE_KEY_PREFIX } = await import(
        "~/components/input/ephemeral-cache/constants.js"
      );
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const configurator = new mod.CLASS();
      document.body.append(configurator);

      const uri = await configurator.cacheBlob(
        new Blob(["to be removed"], { type: "audio/mpeg" }),
      );
      await configurator.removeFromCache([uri]);

      const stored = await IDB.get(CACHE_KEY_PREFIX + uri);
      return stored ?? null;
    });

    expect(result).toBe(null);
  });

  it("resolve with an HTTPS URI returns a url via the HTTPS input", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/configurator/input/element.js"
      );
      const HttpsInput = await import(
        "~/components/input/https/element.js"
      );

      const configurator = new mod.CLASS();
      const httpsInput = new HttpsInput.CLASS();
      configurator.appendChild(httpsInput);
      document.body.append(configurator);

      return configurator.resolve({ uri: "https://example.com/audio.mp3" });
    });

    expect(result).not.toBe(null);
    if (result && "url" in result) {
      expect(result.url).toBe("https://example.com/audio.mp3");
    }
  });

  it("resolve returns a blob URL for a cached track", async () => {
    const result = await testWeb(async () => {
      const IDB = await import("idb-keyval");
      const { CACHE_KEY_PREFIX } = await import(
        "~/components/input/ephemeral-cache/constants.js"
      );
      const mod = await import(
        "~/components/configurator/input/element.js"
      );

      const uri = "https://example.com/cached.mp3";
      await IDB.set(
        CACHE_KEY_PREFIX + uri,
        new Blob(["cached audio"], { type: "audio/mpeg" }),
      );

      const configurator = new mod.CLASS();
      document.body.append(configurator);
      const resolved = await configurator.resolve({ uri });
      const text = resolved && "url" in resolved
        ? await fetch(resolved.url).then((response) => response.text())
        : null;

      await configurator.removeFromCache([uri]);

      return {
        url: resolved && "url" in resolved ? resolved.url : null,
        infiniteExpiry: resolved?.expiresAt === Infinity,
        mimeType: resolved && "mimeType" in resolved ? resolved.mimeType : null,
        size: resolved?.size ?? null,
        text,
      };
    });

    expect(result.url?.startsWith("blob:")).toBe(true);
    expect(result.infiniteExpiry).toBe(true);
    expect(result.mimeType).toBe("audio/mpeg");
    expect(result.size).toBe(12);
    expect(result.text).toBe("cached audio");
  });

  it("resolve automatically caches Atmosphere tracks", async () => {
    const result = await testWeb(async () => {
      const IDB = await import("idb-keyval");
      const { CACHE_KEY_PREFIX } = await import(
        "~/components/input/ephemeral-cache/constants.js"
      );
      const { rpc } = await import("~/common/worker.js");
      const worker = await import(
        "~/components/configurator/input/worker.js"
      );

      const uri = "at:file/did:plc:test/space/self/rkey/value";
      const text = "atproto cached bytes";
      const bytes = new TextEncoder().encode(text);
      const base64 = btoa(String.fromCharCode(...bytes));
      let calls = 0;

      const channel = new MessageChannel();
      rpc(channel.port2, {
        resolve: async () => {
          calls += 1;
          return {
            url: `data:audio/mpeg;base64,${base64}`,
            expiresAt: Math.floor(Date.now() / 1000) + 60,
            mimeType: "audio/mpeg",
            size: bytes.length,
            cacheRequired: true,
          };
        },
      });
      channel.port2.start();

      const first = await worker.resolve({
        data: { method: "GET", uri },
        ports: { at: channel.port1 },
      });
      const second = await worker.resolve({
        data: { method: "GET", uri },
        ports: { at: channel.port1 },
      });

      const fetched = first && "url" in first
        ? await fetch(first.url).then((response) => response.text())
        : null;
      const stored = await IDB.get(CACHE_KEY_PREFIX + uri);

      await worker.removeFromCache({ data: [uri], ports: {} });
      const removed = await IDB.get(CACHE_KEY_PREFIX + uri);

      channel.port1.close();
      channel.port2.close();

      return {
        calls,
        firstUrl: first && "url" in first ? first.url : null,
        secondUrl: second && "url" in second ? second.url : null,
        infiniteExpiry: first?.expiresAt === Infinity,
        mimeType: first && "mimeType" in first ? first.mimeType : null,
        size: first?.size ?? null,
        fetched,
        storedIsBlob: stored instanceof Blob,
        removed: removed ?? null,
      };
    });

    expect(result.calls).toBe(1);
    expect(result.firstUrl?.startsWith("blob:")).toBe(true);
    expect(result.secondUrl).toBe(result.firstUrl);
    expect(result.infiniteExpiry).toBe(true);
    expect(result.mimeType).toBe("audio/mpeg");
    expect(result.size).toBe(20);
    expect(result.fetched).toBe("atproto cached bytes");
    expect(result.storedIsBlob).toBe(true);
    expect(result.removed).toBe(null);
  });
});
