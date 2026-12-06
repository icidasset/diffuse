// @ts-nocheck -- page driving is untyped

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";
import { launch } from "@astral/astral";

/**
 * @param {any} page
 * @param {() => boolean} fn
 * @param {number} [timeout]
 */
async function until(page, fn, timeout = 20_000) {
  const deadline = Date.now() + timeout;

  while (Date.now() < deadline) {
    if (await page.evaluate(fn)) return true;
    await new Promise((resolve) => setTimeout(resolve, 100));
  }

  return false;
}

describe("facets/misc/notifications/os/prelude", () => {
  it("is seeded disabled but loads when enabled", async () => {
    await using browser = await launch();
    const page = await browser.newPage("http://localhost:3000/dashboard/", {
      waitUntil: "load",
    });

    const booted = await until(
      page,
      () => Boolean(document.querySelector("do-output")),
    );
    expect(booted).toBe(true);

    const inserted = await page.evaluate(async () => {
      const { buildFacets } = await import("~/common/facets/utils.js");
      const { insertPreludes } = await import("~/common/facets/prelude.js");

      const [facet] = buildFacets([
        "facets/misc/notifications/os/prelude/index.tile",
      ]);

      const disabledByDefault = facet.enabled === false;

      await insertPreludes([{ ...facet, enabled: true }]);

      return { disabledByDefault };
    });

    expect(inserted.disabledByDefault).toBe(true);

    const ready = await until(
      page,
      () =>
        document.querySelector("[data-os-notifications]")?.dataset.ready ===
          "true",
    );

    expect(ready).toBe(true);

    const state = await page.evaluate(() => {
      const container = document.querySelector("[data-os-notifications]");
      const button = document.querySelector("[data-enable-os-notifications]");

      return {
        button: Boolean(button),
        hasLabel: (button?.textContent ?? "").includes("OS notifications"),
        hidden: container?.hasAttribute("hidden") ?? null,
        supported: "Notification" in window,
        permission: "Notification" in window
          ? Notification.permission
          : "unsupported",
      };
    });

    expect(state.button).toBe(true);
    expect(state.hasLabel).toBe(true);

    // The prompt is only visible while permission is undecided.
    if (state.supported && state.permission === "default") {
      expect(state.hidden).toBe(false);
    }
  });
});
