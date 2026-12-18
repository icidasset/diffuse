// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("common/firkin/session", () => {
  it("reads the shared session and builds a client", async () => {
    const result = await testWeb(async () => {
      const sdk = await import("~/vendor/firkin/index.js");
      const {
        deleteSession,
        getSessionClient,
        saveSession,
      } = await import("~/common/firkin/session.js");

      const account = await sdk.Signer.generate();
      // Only persistence and client construction are under test; no signing
      // happens, so a widely-supported P-256 handle is enough here.
      const keyPair = await crypto.subtle.generateKey(
        { name: "ECDSA", namedCurve: "P-256" },
        false,
        ["sign"],
      );

      const session = {
        apiBase: "http://example.invalid",
        did: account.did(),
        privateKey: keyPair.privateKey,
        publicKey: account.pubkeyBytes,
        proof: new Uint8Array([1]),
        proofCid: "bafkreitest",
        expiresAt: Date.now() + 60_000,
      };

      await saveSession(session);

      const client = await getSessionClient();
      const connected = Boolean(client);
      const did = client?.session.did;

      await deleteSession();
      const afterDelete = await getSessionClient();

      // A future session is valid, but an expired record is ignored.
      await saveSession({ ...session, expiresAt: Date.now() - 1 });
      const expired = await getSessionClient();

      return {
        connected,
        did,
        expectedDid: account.did(),
        afterDelete: Boolean(afterDelete),
        expired: Boolean(expired),
      };
    });

    expect(result).toEqual({
      connected: true,
      did: result.expectedDid,
      expectedDid: result.expectedDid,
      afterDelete: false,
      expired: false,
    });
  });

  it("publishes a by-CID delegation once, and re-publishes on recovery", async () => {
    const result = await testWeb(async () => {
      const { Signer, delegate, WebCryptoSigner } = await import(
        "~/vendor/firkin/index.js"
      );

      // Sign through the SDK's pure-JS signer: the test browser's WebCrypto
      // predates native Ed25519. Verification is not exercised here.
      const hex = (bytes) =>
        Array.from(bytes).map((b) => b.toString(16).padStart(2, "0")).join("");

      const signerByPub = new Map();
      const ogSign = WebCryptoSigner.prototype.sign;

      WebCryptoSigner.prototype.sign = async function (message) {
        const signer = this.pubkeyBytes
          ? signerByPub.get(hex(this.pubkeyBytes))
          : undefined;

        if (signer) return signer.sign(message);
        return ogSign.call(this, message);
      };

      /** @type {string[]} */
      const publishes = [];
      const realFetch = globalThis.fetch;

      globalThis.fetch = async (input, init) => {
        const url = typeof input === "string" ? input : input.url;

        if (url.startsWith("https://firkin.test/v1/tokens/delegation/")) {
          publishes.push(url);
          return new Response(JSON.stringify({ ok: true }), {
            status: 200,
            headers: { "Content-Type": "application/json" },
          });
        }

        if (url.startsWith("https://firkin-network.test/")) {
          throw new TypeError("offline");
        }

        if (url.startsWith("https://firkin-quota.test/")) {
          return new Response(JSON.stringify({ error: "delegation store full" }), {
            status: 409,
            headers: { "Content-Type": "application/json" },
          });
        }

        throw new Error(`unexpected call: ${init?.method ?? "GET"} ${url}`);
      };

      try {
        const IDB = await import("idb-keyval");

        const sessionSigner = await Signer.fromSeed(
          crypto.getRandomValues(new Uint8Array(32)),
        );
        signerByPub.set(hex(sessionSigner.pubkeyBytes), sessionSigner);

        // Persistence and token minting only sign through the shim above, so a
        // widely-supported P-256 handle stands in for the session key.
        const sessionKey = await crypto.subtle.generateKey(
          { name: "ECDSA", namedCurve: "P-256" },
          false,
          ["sign"],
        );

        const accountSigner = await Signer.fromSeed(
          crypto.getRandomValues(new Uint8Array(32)),
        );
        const { proof, cid: proofCid } = await delegate(accountSigner, {
          subject: accountSigner.did(),
          audience: sessionSigner.did(),
          command: "/firkin",
          expireIn: 60 * 60,
        });

        const session = {
          apiBase: "https://firkin.test",
          did: accountSigner.did(),
          privateKey: sessionKey.privateKey,
          publicKey: sessionSigner.pubkeyBytes,
          proof,
          proofCid,
          expiresAt: Date.now() + 60 * 60 * 1000,
          inlineProofs: false,
        };

        await IDB.set("diffuse/firkin/session", session);

        const {
          ensureSessionDelegation,
          publishSessionDelegation,
          republishSessionDelegation,
        } = await import("~/common/firkin/session.js");

        const ensured = await ensureSessionDelegation({ ...session });
        const cached = await ensureSessionDelegation({ ...session });
        const afterEnsure = publishes.length;

        const recovered = await republishSessionDelegation({ ...session });
        const throttled = await republishSessionDelegation({ ...session });

        // A by-CID session written without an explicit flag stays by-CID on a
        // network failure, and a network failure cannot be retried right away.
        const networkSession = {
          ...session,
          apiBase: "https://firkin-network.test",
        };
        delete networkSession.inlineProofs;

        const networkPublished = await publishSessionDelegation(networkSession);
        const networkInline = networkSession.inlineProofs;
        const networkRetry = await republishSessionDelegation({
          ...networkSession,
        });

        // A server response falls back to inline proofs, and that shape is
        // usable for a retry.
        const quotaSession = {
          ...session,
          apiBase: "https://firkin-quota.test",
        };
        delete quotaSession.inlineProofs;

        const quotaRetry = await republishSessionDelegation(quotaSession);
        const quotaInline = quotaSession.inlineProofs;

        // An inline session has nothing to republish, but a 403 can be a
        // transient replay rejection and still gets one bounded retry.
        const inlineSession = {
          ...session,
          apiBase: "https://firkin-inline.test",
          inlineProofs: true,
        };
        const inlineDenied = await republishSessionDelegation(inlineSession);
        const inlineRetry = await republishSessionDelegation(inlineSession, {
          allowInline: true,
        });
        const inlineThrottled = await republishSessionDelegation(
          inlineSession,
          { allowInline: true },
        );

        return {
          ensured,
          cached,
          afterEnsure,
          recovered,
          throttled,
          total: publishes.length,
          networkPublished,
          networkInline,
          networkRetry,
          quotaRetry,
          quotaInline,
          inlineDenied,
          inlineRetry,
          inlineThrottled,
        };
      } finally {
        globalThis.fetch = realFetch;
      }
    });

    expect(result).toEqual({
      ensured: true,
      cached: true,
      afterEnsure: 1,
      recovered: true,
      throttled: false,
      total: 2,
      networkPublished: false,
      networkInline: undefined,
      networkRetry: false,
      quotaRetry: true,
      quotaInline: true,
      inlineDenied: false,
      inlineRetry: true,
      inlineThrottled: false,
    });
  });

  it("classifies only authorization failures", async () => {
    const result = await testWeb(async () => {
      const { ApiError } = await import("~/vendor/firkin/index.js");
      const { isUnauthorized } = await import("~/common/firkin/session.js");

      return {
        unauthorized: isUnauthorized(new ApiError("unauthorized", 401)),
        forbidden: isUnauthorized(new ApiError("forbidden", 403)),
        missing: isUnauthorized(new ApiError("missing", 404)),
        server: isUnauthorized(new ApiError("server", 500)),
        plain: isUnauthorized(new Error("network")),
      };
    });

    expect(result).toEqual({
      unauthorized: true,
      forbidden: true,
      missing: false,
      server: false,
      plain: false,
    });
  });
});
