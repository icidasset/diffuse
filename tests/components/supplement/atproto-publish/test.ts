import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

// NOTE: The `testWeb` callback is serialized and evaluated inside the browser,
// so it can't reference module-scope values. Keys are inlined on purpose.

describe("components/supplement/atproto-publish", () => {
  // Initial state

  it("did returns null when not authenticated", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/supplement/atproto-publish/element.js"
      );
      const el = new mod.CLASS();
      document.body.append(el);
      return el.did();
    });

    expect(result).toBe(null);
  });

  it("handle returns null when not authenticated", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/supplement/atproto-publish/element.js"
      );
      const el = new mod.CLASS();
      document.body.append(el);
      return el.handle();
    });

    expect(result).toBe(null);
  });

  it("ready returns false when not authenticated", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/supplement/atproto-publish/element.js"
      );
      const el = new mod.CLASS();
      document.body.append(el);
      return el.ready();
    });

    expect(result).toBe(false);
  });

  it("syncing returns false initially", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/supplement/atproto-publish/element.js"
      );
      const el = new mod.CLASS();
      document.body.append(el);
      return el.syncing();
    });

    expect(result).toBe(false);
  });

  // Unauthenticated actions

  it("publish resolves without throwing when not authenticated", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/supplement/atproto-publish/element.js"
      );
      const el = new mod.CLASS();
      document.body.append(el);

      await el.publish();

      return el.syncing();
    });

    expect(result).toBe(false);
  });

  it("restores an expired session without spending the refresh token", async () => {
    const result = await testWeb(async () => {
      const pair = await crypto.subtle.generateKey(
        { name: "ECDSA", namedCurve: "P-256" },
        true,
        ["sign", "verify"],
      );
      const dpopKey = await crypto.subtle.exportKey("jwk", pair.privateKey);
      dpopKey.alg = "ES256";

      const did = "did:plc:example";
      localStorage.setItem("diffuse/supplement/atproto-publish/did", did);
      localStorage.setItem(
        "diffuse/supplement/atproto-publish/atcute/oauth:sessions:" + did,
        JSON.stringify({
          value: {
            dpopKey,
            info: {
              sub: did,
              aud: "https://pds.example",
              server: {
                issuer: "https://auth.example",
                token_endpoint: "https://auth.example/token",
              },
            },
            token: {
              scope: "atproto",
              type: "DPoP",
              access: "access-1",
              refresh: "refresh-1",
              expires_at: Date.now() - 1_000,
            },
          },
          expiresAt: null,
          revision: 1,
        }),
      );

      const originalFetch = globalThis.fetch;
      let tokenRequests = 0;
      globalThis.fetch = ((input) => {
        const url = typeof input === "string"
          ? input
          : input instanceof URL
          ? input.href
          : input.url;

        if (url.startsWith("https://auth.example/")) tokenRequests++;
        return Promise.resolve(new Response("", { status: 503 }));
      }) as typeof globalThis.fetch;

      try {
        const mod = await import(
          "~/components/supplement/atproto-publish/element.js"
        );
        const el = new mod.CLASS();
        document.body.append(el);
        await el.whenRestored();

        return { did: el.did(), tokenRequests };
      } finally {
        globalThis.fetch = originalFetch;
      }
    });

    expect(result.did).toBe("did:plc:example");
    expect(result.tokenRequests).toBe(0);
  });

  it("clears the stored DID when the OAuth session is gone", async () => {
    const result = await testWeb(async () => {
      localStorage.setItem(
        "diffuse/supplement/atproto-publish/did",
        "did:plc:example",
      );

      const mod = await import(
        "~/components/supplement/atproto-publish/element.js"
      );
      const el = new mod.CLASS();
      document.body.append(el);

      await el.whenRestored();

      return {
        did: el.did(),
        ready: el.ready(),
        stored: localStorage.getItem(
          "diffuse/supplement/atproto-publish/did",
        ),
      };
    });

    expect(result.did).toBe(null);
    expect(result.ready).toBe(false);
    expect(result.stored).toBe(null);
  });
});
