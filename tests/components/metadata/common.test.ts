// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/metadata/common", () => {
  it("streams the full response when the source does not support Range", async () => {
    const result = await testWeb(async () => {
      const { musicMetadataTags } = await import(
        "~/components/metadata/common.js"
      );

      const blob = await fetch(
        "http://localhost:3000/testing/sample/audio.mp3",
      ).then((r) => r.blob());
      const realFetch = globalThis.fetch.bind(globalThis);

      let headCalls = 0;
      let rangeGets = 0;
      let fullGets = 0;

      globalThis.fetch = async (input, init) => {
        const url = typeof input === "string" ? input : input.url;
        if (url !== "https://pds.example/blob") {
          return realFetch(input, init);
        }

        const method = init?.method ?? "GET";
        if (method === "HEAD") {
          headCalls++;
          return new Response(null, {
            status: 200,
            headers: {
              "content-type": "audio/mpeg",
              "content-length": String(blob.size),
            },
          });
        }

        if (new Headers(init?.headers).has("range")) {
          rangeGets++;
        } else {
          fullGets++;
        }

        // A PDS blob response ignores Range and always returns the full body.
        return new Response(blob, {
          status: 200,
          headers: {
            "content-type": "audio/mpeg",
            "content-length": String(blob.size),
          },
        });
      };

      try {
        const { tags, artwork } = await musicMetadataTags({
          filename: "track.mp3",
          includeArtwork: true,
          urls: {
            get: "https://pds.example/blob",
            head: "https://pds.example/blob",
          },
        });

        return {
          title: tags.title ?? null,
          artworkCount: artwork?.length ?? 0,
          headCalls,
          rangeGets,
          fullGets,
        };
      } finally {
        globalThis.fetch = realFetch;
      }
    });

    expect(result.title).toBe("Mr. Sandman");
    expect(result.artworkCount).toBeGreaterThan(0);
    expect(result.headCalls).toBe(1);
    expect(result.rangeGets).toBe(1);
    // One streaming GET for the full response, parsed as a ReadableStream.
    expect(result.fullGets).toBe(1);
  });

  it("only makes ranged reads when the source supports Range", async () => {
    const result = await testWeb(async () => {
      const { musicMetadataTags } = await import(
        "~/components/metadata/common.js"
      );

      const blob = await fetch(
        "http://localhost:3000/testing/sample/audio.mp3",
      ).then((r) => r.blob());
      const bytes = new Uint8Array(await blob.arrayBuffer());
      const total = bytes.byteLength;
      const realFetch = globalThis.fetch.bind(globalThis);

      let fullGets = 0;
      let rangeGets = 0;

      globalThis.fetch = async (input, init) => {
        const url = typeof input === "string" ? input : input.url;
        if (url !== "https://range.example/blob") {
          return realFetch(input, init);
        }

        const method = init?.method ?? "GET";
        if (method === "HEAD") {
          return new Response(null, {
            status: 200,
            headers: {
              "content-type": "audio/mpeg",
              "content-length": String(total),
              "accept-ranges": "bytes",
            },
          });
        }

        const range = new Headers(init?.headers).get("range");
        if (!range) {
          fullGets++;
          return new Response(bytes, {
            status: 200,
            headers: {
              "content-type": "audio/mpeg",
              "content-length": String(total),
              "accept-ranges": "bytes",
            },
          });
        }

        rangeGets++;
        const match = /^bytes=(\d+)-(\d*)$/.exec(range.trim());
        const start = Number(match?.[1] ?? 0);
        const end = match?.[2]
          ? Math.min(Number(match[2]), total - 1)
          : total - 1;
        const chunk = bytes.slice(start, end + 1);
        return new Response(chunk, {
          status: 206,
          headers: {
            "content-type": "audio/mpeg",
            "content-length": String(chunk.byteLength),
            "content-range": `bytes ${start}-${end}/${total}`,
            "accept-ranges": "bytes",
          },
        });
      };

      try {
        const { tags } = await musicMetadataTags({
          filename: "track.mp3",
          urls: {
            get: "https://range.example/blob",
            head: "https://range.example/blob",
          },
        });

        return {
          title: tags.title ?? null,
          fullGets,
          rangeGets,
        };
      } finally {
        globalThis.fetch = realFetch;
      }
    });

    expect(result.title).toBe("Mr. Sandman");
    expect(result.fullGets).toBe(0);
    expect(result.rangeGets).toBeGreaterThan(0);
  });
});
