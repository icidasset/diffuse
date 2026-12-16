// @ts-nocheck -- the fake server, crypto shim and dynamic wiring are untyped

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

/**
 * A by-CID session's tokens reference its delegation in the server's store.
 * An instance that was restarted or re-created without that store rejects
 * every request as unauthorized even though the session key is still valid.
 *
 * The output must re-publish the (idempotent) delegation and retry instead of
 * flipping to "not connected" and asking the user to sign in again.
 */
describe("components/output/raw/firkin/encrypted/incremental-loro recovery", () => {
  it("re-publishes the delegation when the server rejects a by-CID session", async () => {
    const result = await testWeb(async () => {
      const { Signer, delegate, WebCryptoSigner } = await import(
        "~/vendor/firkin/index.js"
      );

      // --- Ed25519 shim ------------------------------------------------------
      const signerByPub = new Map();
      const pubBytes = new Map();

      const hex = (bytes) =>
        Array.from(bytes).map((b) => b.toString(16).padStart(2, "0")).join("");

      const ogImportKey = crypto.subtle.importKey.bind(crypto.subtle);
      const ogVerify = crypto.subtle.verify.bind(crypto.subtle);

      const decoyKey = () =>
        ogImportKey(
          "raw",
          new Uint8Array([0]),
          { name: "HMAC", hash: "SHA-256" },
          false,
          ["sign", "verify"],
        );

      crypto.subtle.importKey = async (
        format,
        data,
        alg,
        extractable,
        usages,
      ) => {
        if (alg?.name === "Ed25519") {
          const bytes = new Uint8Array(data);
          const id = hex(bytes);
          let decoy = pubBytes.get(id);
          if (!decoy) {
            decoy = await decoyKey();
            pubBytes.set(decoy, bytes);
          }
          return decoy;
        }
        return ogImportKey(format, data, alg, extractable, usages);
      };

      crypto.subtle.verify = async (alg, key, signature, data) => {
        const name = typeof alg === "string" ? alg : alg?.name;
        const bytes = pubBytes.get(key);
        if (name === "Ed25519" && bytes) {
          const verifier = new Signer(new Uint8Array(32), bytes);
          return await verifier.verify(
            new Uint8Array(signature),
            new Uint8Array(data),
          );
        }
        return ogVerify(alg, key, signature, data);
      };

      const ogWebSign = WebCryptoSigner.prototype.sign;
      WebCryptoSigner.prototype.sign = async function (message) {
        const signer = this.pubkeyBytes
          ? signerByPub.get(hex(this.pubkeyBytes))
          : undefined;
        if (signer) return signer.sign(message);
        return ogWebSign.call(this, message);
      };

      // --- Fake Firkin server ------------------------------------------------
      const blobs = new Map();
      const registry = new Map();
      const calls = [];
      const warnings = [];

      const ogWarn = console.warn.bind(console);
      console.warn = (...args) => {
        warnings.push(args.map((arg) => String(arg)).join(" "));
        ogWarn(...args);
      };

      /**
       * Reject the next registry reads, as a lost delegation store would.
       *
       * Two rejections model a second failure landing during/after recovery:
       * a late request carrying a pre-republish token, or the retried pull.
       */
      let rejectCount = 0;
      let publishes = 0;
      let registryReads = 0;

      const json = (body, status = 200) =>
        new Response(JSON.stringify(body), {
          status,
          headers: { "Content-Type": "application/json" },
        });

      const realFetch = globalThis.fetch;

      const fakeFetch = async (input, init) => {
        const url = typeof input === "string" ? input : input.url;
        if (!url.startsWith("https://firkin.test")) {
          return realFetch(url, init);
        }

        const path = decodeURIComponent(new URL(url).pathname);
        const method = init?.method ?? "GET";

        calls.push(`${method} ${path}`);

        if (
          path.startsWith("/v1/tokens/delegation/") && method === "PUT"
        ) {
          publishes++;
          return json({ ok: true });
        }

        if (path === "/v1/registry") return json({ namespaces: [] });

        if (path === "/v1/registry/lookup") {
          const body = JSON.parse(init.body);
          const found = {};
          for (const name of body.names ?? []) {
            const cid = registry.get(`${body.namespace}/${name}`);
            if (cid) found[name] = cid;
          }
          return json({ found });
        }

        if (path.startsWith("/v1/registry/") && method === "PUT") {
          const [ns, name] = path.slice("/v1/registry/".length).split("/");
          registry.set(`${ns}/${name}`, JSON.parse(init.body).cid);
          return new Response(null, { status: 204 });
        }

        if (path.startsWith("/v1/registry/")) {
          registryReads++;

          if (rejectCount > 0) {
            rejectCount--;
            return json(
              { error: "proof is not in the delegation store" },
              401,
            );
          }

          const ns = path.slice("/v1/registry/".length);
          const names = {};
          for (const [key, cid] of registry) {
            const [kns, kname] = key.split("/");
            if (kns === ns) names[kname] = cid;
          }
          return json({ names });
        }

        // The hint channel is optional; refusing it must not break the output.
        if (path.startsWith("/v1/channel/")) {
          return new Response("missing", { status: 404 });
        }

        if (path.startsWith("/v1/blob/") && method === "PUT") {
          const cid = path.slice("/v1/blob/".length);
          blobs.set(
            cid,
            new Uint8Array(await new Response(init.body).arrayBuffer()),
          );
          return json({ status: "stored" });
        }

        if (path.startsWith("/v1/blob/")) {
          const bytes = blobs.get(path.slice("/v1/blob/".length));
          if (!bytes) return new Response("missing", { status: 404 });
          return new Response(bytes, { status: 200 });
        }

        if (path === "/v1/car" && method === "POST") {
          const { parseCarBlocks } = await import("~/vendor/firkin/index.js");
          const blocks = parseCarBlocks(
            new Uint8Array(await new Response(init.body).arrayBuffer()),
          );
          for (const [cid, bytes] of blocks) blobs.set(cid, bytes);

          return json({
            blocks: blocks.size,
            stored: blocks.size,
            already: 0,
            failed_total: 0,
            failed: [],
          });
        }

        if (path.startsWith("/v1/dag/pull/") && method === "POST") {
          const { carFile } = await import("~/vendor/firkin/index.js");
          const { CID } = await import("~/vendor/multiformats/cid.js");
          const root = path.slice("/v1/dag/pull/".length);
          if (!blobs.has(root)) return new Response("missing", { status: 404 });

          const car = carFile(
            CID.parse(root),
            [...blobs].map(([cid, data]) => [CID.parse(cid), data]),
          );

          return new Response(car, {
            status: 200,
            headers: { "Content-Type": "application/vnd.ipld.car" },
          });
        }

        throw new Error(`unexpected call: ${method} ${path}`);
      };

      globalThis.fetch = fakeFetch;

      try {
        const IDB = await import("idb-keyval");
        const namespace = `recovery-${crypto.randomUUID()}`;

        const sessionSigner = await Signer.fromSeed(
          crypto.getRandomValues(new Uint8Array(32)),
        );
        const sessionKey = await decoyKey();
        signerByPub.set(hex(sessionSigner.pubkeyBytes), sessionSigner);

        const accountSigner = await Signer.fromSeed(
          crypto.getRandomValues(new Uint8Array(32)),
        );
        const { proof, cid: proofCid } = await delegate(accountSigner, {
          subject: accountSigner.did(),
          audience: sessionSigner.did(),
          command: "/firkin",
          expireIn: 365 * 24 * 3600,
        });

        await IDB.set("diffuse/firkin/session", {
          apiBase: "https://firkin.test",
          did: accountSigner.did(),
          privateKey: sessionKey,
          publicKey: sessionSigner.pubkeyBytes,
          proof,
          proofCid,
          expiresAt: Date.now() + 365 * 24 * 3600 * 1000,
          // The delegation is stored on the server (by CID), so this is the
          // shape that breaks when the instance loses its delegation store.
          inlineProofs: false,
        });

        const { unlockOutputKeyWithPassphrase } = await import(
          "~/common/firkin/output-key.js"
        );
        await unlockOutputKeyWithPassphrase("test-passphrase");

        await import(
          "~/components/output/raw/firkin/encrypted/incremental-loro/element.js"
        );

        const option = document.createElement("dob-firkin-loro");
        option.id = `option-${namespace}`;
        option.setAttribute("namespace", namespace);
        option.setAttribute("keep", "64");
        document.body.append(option);

        const until = async (fn, ms = 5_000) => {
          const deadline = Date.now() + ms;
          while (Date.now() < deadline) {
            if (await fn()) return true;
            await new Promise((resolve) => setTimeout(resolve, 20));
          }
          return await fn();
        };

        const ready = await until(() => option.ready());
        const publishesOnStart = publishes;

        // The startup read(s) must have settled before the rejection is
        // planted, or they would consume it instead of the reload below.
        await new Promise((resolve) => setTimeout(resolve, 200));

        // Watch for the output flipping to disconnected while it recovers.
        let sawUnready = false;
        const watcher = setInterval(() => {
          if (ready && !option.ready()) sawUnready = true;
        }, 10);

        rejectCount = 2;

        // A bfcache restore forces a fresh read (it invalidates the listing
        // cache), which is where the fake server rejects the cycle.
        globalThis.dispatchEvent(
          new PageTransitionEvent("pageshow", { persisted: true }),
        );

        const recovered = await until(() => publishes > publishesOnStart);
        clearInterval(watcher);

        return {
          ready,
          publishesOnStart,
          recovered,
          publishes,
          registryReads,
          readyAfter: option.ready(),
          problem: option.problem?.() ?? null,
          sawUnready,
          online: navigator.onLine,
          warnings,
          calls,
          errors: calls.filter((call) => call.startsWith("PUT /v1/tokens/")),
        };
      } finally {
        globalThis.fetch = realFetch;
      }
    });

    console.log("RECOVERY_RESULT", JSON.stringify(result, null, 2));

    expect(result.ready).toBe(true);
    expect(result.publishesOnStart).toBe(1);
    expect(result.recovered).toBe(true);
    expect(result.publishes).toBe(2);
    expect(result.registryReads).toBeGreaterThanOrEqual(2);
    expect(result.readyAfter).toBe(true);
    expect(result.problem).toBe(null);
    expect(result.sawUnready).toBe(false);
    expect(result.errors.length).toBe(2);
  });
});
