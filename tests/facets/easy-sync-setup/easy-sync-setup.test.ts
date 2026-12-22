// @ts-nocheck -- page driving is untyped

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { launch } from "@astral/astral";

const EASY_SYNC_SETUP_URL =
  "http://localhost:3000/l/?path=facets%2Feasy-sync-setup%2Findex.tile";
const SYNC_DATA_URL = "http://localhost:3000/sync-data/";

const NAVIGATE = { waitUntil: "load" };

async function easySyncSetupPageState() {
  const deadline = Date.now() + 15_000;

  const ready = () =>
    document.querySelectorAll("main .sync-item").length === 2 &&
    document.querySelector("#container")?.classList.contains("has-loaded") &&
    !document.querySelector("#diffuse-loader");

  while (Date.now() < deadline && !ready()) {
    await new Promise((resolve) => setTimeout(resolve, 100));
  }

  return {
    rendered: ready(),
    loaderPresent: Boolean(document.querySelector("#diffuse-loader")),
    hasLoaded:
      document.querySelector("#container")?.classList.contains("has-loaded") ??
        false,
    text: document.querySelector("main")?.textContent ?? "",
  };
}

async function syncDataPageState() {
  const deadline = Date.now() + 15_000;

  const ready = () => Boolean(document.querySelector("main .choice-grid"));

  while (Date.now() < deadline && !ready()) {
    await new Promise((resolve) => setTimeout(resolve, 100));
  }

  return {
    rendered: ready(),
    text: document.querySelector("main")?.textContent ?? "",
    links: Array.from(document.querySelectorAll("main a")).map((a) => ({
      text: a.textContent?.trim() ?? "",
      href: a.getAttribute("href") ?? "",
    })),
  };
}

/**
 * The loader replaces the document context as it materialises the tile, so a
 * load-time evaluate can land in the discarded context.
 *
 * @param {any} page
 * @param {() => Promise<any>} evaluate
 */
async function readPage(page, evaluate) {
  let lastError;

  for (let attempt = 0; attempt < 5; attempt++) {
    try {
      return await page.evaluate(evaluate);
    } catch (err) {
      lastError = err;
      await new Promise((resolve) => setTimeout(resolve, 250));
    }
  }

  throw lastError;
}

describe("facets/easy-sync-setup", () => {
  it("renders the Atmosphere and Dropbox options", async () => {
    await using browser = await launch();
    const page = await browser.newPage(EASY_SYNC_SETUP_URL, NAVIGATE);

    const result = await readPage(page, easySyncSetupPageState);

    expect(result.rendered).toBe(true);
    expect(result.hasLoaded).toBe(true);
    expect(result.loaderPresent).toBe(false);
    expect(result.text).toContain("Easy sync setup");
    expect(result.text).toContain("Atmosphere");
    expect(result.text).toContain("Dropbox");
  });

  it("opens the Atmosphere handle dialog when Atmosphere is picked", async () => {
    await using browser = await launch();
    const page = await browser.newPage(EASY_SYNC_SETUP_URL, NAVIGATE);

    const result = await readPage(page, async () => {
      const deadline = Date.now() + 15_000;

      while (
        Date.now() < deadline &&
        document.querySelectorAll("main .sync-item").length !== 2
      ) {
        await new Promise((resolve) => setTimeout(resolve, 100));
      }

      const buttons = Array.from(
        document.querySelectorAll("main .sync-item"),
      );
      const atmosphere = buttons.find((button) =>
        button.textContent?.includes("Atmosphere")
      );
      atmosphere?.click();

      const dialog = document.querySelector("#sync-atmosphere-dialog");
      while (
        Date.now() < deadline && dialog instanceof HTMLDialogElement &&
        !dialog.open
      ) {
        await new Promise((resolve) => setTimeout(resolve, 100));
      }

      return {
        dialogOpen: dialog instanceof HTMLDialogElement && dialog.open,
        hasHandleInput: Boolean(
          document.querySelector("#sync-atmosphere-handle"),
        ),
        hasInviteInput: Boolean(
          document.querySelector("#sync-atmosphere-login-invite"),
        ),
      };
    });

    expect(result.dialogOpen).toBe(true);
    expect(result.hasHandleInput).toBe(true);
    expect(result.hasInviteInput).toBe(true);
  });

  it("suggests handles while typing in the Atmosphere dialog", async () => {
    await using browser = await launch();
    const page = await browser.newPage(EASY_SYNC_SETUP_URL, NAVIGATE);

    const result = await readPage(page, async () => {
      const deadline = Date.now() + 15_000;

      while (
        Date.now() < deadline &&
        document.querySelectorAll("main .sync-item").length !== 2
      ) {
        await new Promise((resolve) => setTimeout(resolve, 100));
      }

      const atmosphere = Array.from(
        document.querySelectorAll("main .sync-item"),
      ).find((button) => button.textContent?.includes("Atmosphere"));
      atmosphere?.click();

      let input = null;
      while (Date.now() < deadline && !input) {
        input = document.querySelector("#sync-atmosphere-handle");
        if (!input) await new Promise((resolve) => setTimeout(resolve, 100));
      }
      if (!(input instanceof HTMLInputElement)) return null;

      const originalFetch = window.fetch;
      window.fetch = async (url, init) => {
        if (String(url).includes("searchActorsTypeahead")) {
          return new Response(
            JSON.stringify({
              actors: [{
                did: "did:plc:alice",
                handle: "alice.test",
                displayName: "Alice",
              }],
            }),
            { status: 200, headers: { "Content-Type": "application/json" } },
          );
        }
        return originalFetch(url, init);
      };

      input.value = "ali";
      input.dispatchEvent(new Event("input", { bubbles: true }));

      let suggestion = null;
      while (Date.now() < deadline && !suggestion) {
        suggestion = document.querySelector(".handle-field__suggestion");
        if (!suggestion) {
          await new Promise((resolve) => setTimeout(resolve, 50));
        }
      }

      const text = suggestion?.textContent ?? "";
      suggestion?.dispatchEvent(
        new MouseEvent("mousedown", { bubbles: true, cancelable: true }),
      );

      return { text, value: input.value };
    });

    expect(result.text).toContain("@alice.test");
    expect(result.value).toBe("alice.test");
  });

  it("marks the active output as selected", async () => {
    await using browser = await launch();
    const page = await browser.newPage(EASY_SYNC_SETUP_URL, NAVIGATE);

    const result = await readPage(page, async () => {
      const deadline = Date.now() + 15_000;

      while (
        Date.now() < deadline &&
        document.querySelectorAll("main .sync-item").length !== 2
      ) {
        await new Promise((resolve) => setTimeout(resolve, 100));
      }

      localStorage.setItem(
        "diffuse/configurator/output/selected/id",
        "do-output__dc-output__atproto-spaces",
      );
      location.reload();
    }).catch(() => {
      // The reload tears down the evaluation context.
    });

    expect(result).toBeUndefined();

    const active = await readPage(page, async () => {
      const deadline = Date.now() + 15_000;

      const panelText = () =>
        document.querySelector("main .service-panel")?.textContent ?? "";
      const ready = () =>
        Boolean(document.querySelector("main .sync-item--active")) &&
        !document.querySelector("#diffuse-loader") &&
        panelText().includes("not signed in");

      while (Date.now() < deadline && !ready()) {
        await new Promise((resolve) => setTimeout(resolve, 100));
      }

      const item = document.querySelector("main .sync-item--active");
      return {
        rendered: ready(),
        text: item?.textContent ?? "",
        pressed: item?.getAttribute("aria-pressed"),
        panel: panelText(),
      };
    });

    expect(active.rendered).toBe(true);
    expect(active.text).toContain("Atmosphere");
    expect(active.pressed).toBe("true");
    expect(active.panel).toContain("Connect Atmosphere");
  });

  it("renders the sync data choice page", async () => {
    await using browser = await launch();
    const page = await browser.newPage(SYNC_DATA_URL, NAVIGATE);

    const result = await readPage(page, syncDataPageState);

    expect(result.rendered).toBe(true);
    expect(result.text).toContain("Easy sync setup");
    expect(result.text).toContain(
      "Pick a single service to sync all your data.",
    );
    expect(result.text).toContain("I'll choose how to sync");
    expect(result.text).toContain(
      "Separately configure how to sync userdata and audio files.",
    );
  });
});
