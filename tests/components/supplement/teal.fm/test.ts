import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

// NOTE: The `testWeb` callback is serialized and evaluated inside the browser,
// so it can't reference module-scope values. Keys are inlined on purpose.

describe("components/supplement/teal.fm", () => {
  // Initial state

  it("isAuthenticated returns false initially", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);
      return el.isAuthenticated();
    });

    expect(result).toBe(false);
  });

  it("isAuthenticating returns false initially", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);
      return el.isAuthenticating();
    });

    expect(result).toBe(false);
  });

  it("handle returns null initially", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);
      return el.handle();
    });

    expect(result).toBe(null);
  });

  // Connection state must reflect the OAuth session, not just the saved marker.

  it("does not report connected when the saved session marker has no OAuth session", async () => {
    const result = await testWeb(async () => {
      localStorage.setItem(
        "diffuse/supplement/teal.fm/session",
        JSON.stringify({ did: "did:plc:example" }),
      );

      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      // #tryRestore is async; wait for it to settle.
      await new Promise((r) => setTimeout(r, 50));

      return {
        authenticated: el.isAuthenticated(),
        handle: el.handle(),
        marker: localStorage.getItem("diffuse/supplement/teal.fm/session"),
      };
    });

    expect(result.authenticated).toBe(false);
    expect(result.handle).toBe(null);
    // The stale marker must be removed so the next load doesn't show
    // "connected" either.
    expect(result.marker).toBe(null);
  });

  it("marks the account for reconnection when the OAuth session is gone", async () => {
    const result = await testWeb(async () => {
      localStorage.setItem(
        "diffuse/supplement/teal.fm/session",
        JSON.stringify({ did: "did:plc:example" }),
      );
      // A DID with no stored atcute session means the session is gone.
      localStorage.setItem(
        "diffuse/supplement/teal.fm/atproto/did",
        "did:plc:example",
      );

      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      await new Promise((r) => setTimeout(r, 100));

      return {
        authenticated: el.isAuthenticated(),
        handle: el.handle(),
        status: el.status(),
        did: localStorage.getItem("diffuse/supplement/teal.fm/atproto/did"),
        marker: localStorage.getItem("diffuse/supplement/teal.fm/session"),
        reauth: localStorage.getItem("diffuse/supplement/teal.fm/reauth"),
      };
    });

    expect(result.authenticated).toBe(false);
    // The account is kept around so the UI can ask the user to reconnect.
    expect(result.handle).toBe("did:plc:example");
    expect(result.status).toBe("reauth-required");
    expect(result.did).toBe(null);
    expect(result.marker).toBe(null);
    expect(result.reauth).toBe("did:plc:example");
  });

  it("reports reauth-required from a persisted reauth marker", async () => {
    const result = await testWeb(async () => {
      localStorage.setItem(
        "diffuse/supplement/teal.fm/reauth",
        "did:plc:example",
      );

      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      await new Promise((r) => setTimeout(r, 50));

      return {
        authenticated: el.isAuthenticated(),
        handle: el.handle(),
        status: el.status(),
      };
    });

    expect(result.authenticated).toBe(false);
    expect(result.handle).toBe("did:plc:example");
    expect(result.status).toBe("reauth-required");
  });

  // Sign out

  it("signOut clears the connection state and saved session", async () => {
    const result = await testWeb(async () => {
      localStorage.setItem(
        "diffuse/supplement/teal.fm/session",
        JSON.stringify({ did: "did:plc:example" }),
      );

      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      await new Promise((r) => setTimeout(r, 50));
      await el.signOut();

      return {
        authenticated: el.isAuthenticated(),
        handle: el.handle(),
        status: el.status(),
        marker: localStorage.getItem("diffuse/supplement/teal.fm/session"),
        reauth: localStorage.getItem("diffuse/supplement/teal.fm/reauth"),
      };
    });

    expect(result.authenticated).toBe(false);
    expect(result.handle).toBe(null);
    expect(result.status).toBe("disconnected");
    expect(result.marker).toBe(null);
    expect(result.reauth).toBe(null);
  });

  // Unauthenticated API calls

  it("nowPlaying returns quietly when not authenticated", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      await el.nowPlaying({
        $type: "sh.diffuse.output.track",
        id: "t1",
        uri: "https://example.com/track.mp3",
      });

      return el.isAuthenticated();
    });

    expect(result).toBe(false);
  });

  it("scrobble returns quietly when not authenticated", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/supplement/teal.fm/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      await el.scrobble(
        {
          $type: "sh.diffuse.output.track",
          id: "t1",
          uri: "https://example.com/track.mp3",
        },
        Date.now(),
        { duration: 180_000 },
      );

      return el.isAuthenticated();
    });

    expect(result).toBe(false);
  });

  // Privacy

  it("buildPlayItem omits the track URI", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/supplement/teal.fm/element.js");

      return mod.buildPlayItem(
        {
          $type: "sh.diffuse.output.track",
          id: "t1",
          uri: "https://private.example.com/library/secret-token/track.mp3",
          tags: {
            title: "Song",
            artist: "Artist",
            album: "Album",
            artists: ["Artist"],
            isrc: ["USAAA0000001"],
          },
          stats: { duration: 180_000 },
        },
        Date.UTC(2024, 0, 1, 12, 0, 0),
        180_000,
      );
    });

    expect(result.trackName).toBe("Song");
    expect(result.duration).toBe(180);
    expect("originUri" in result).toBe(false);
    expect(JSON.stringify(result)).not.toContain("secret-token");
  });
});
