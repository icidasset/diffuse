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

describe("facets/misc/notifications/internal/prelude", () => {
  it("renders and dismisses a notification", async () => {
    await using browser = await launch();
    const page = await browser.newPage("http://localhost:3000/dashboard/", {
      waitUntil: "load",
    });

    const ready = await until(
      page,
      () =>
        Boolean(document.querySelector("de-notifications")) &&
        Boolean(document.querySelector("[data-notifications]")),
    );

    expect(ready).toBe(true);

    await page.evaluate(() => {
      const engine = document.querySelector("de-notifications");

      engine.add({
        id: "test",
        kind: "warning",
        title: "Hello",
        message: "World",
        action: { label: "Open", href: "#" },
        timeout: 60_000,
      });
    });

    const rendered = await until(
      page,
      () => Boolean(document.querySelector(".notification")),
    );

    expect(rendered).toBe(true);

    const state = await page.evaluate(() => {
      const card = document.querySelector(".notification");

      return {
        kind: card?.classList.contains("notification--warning") ?? false,
        title: card?.querySelector(".notification__title")?.textContent,
        message: card?.querySelector(".notification__message")?.textContent,
        action: card?.querySelector(".notification__action")?.getAttribute("href"),
        icon: Boolean(card?.querySelector(".notification__icon svg")),
        progress: Boolean(card?.querySelector(".notification__progress")),
      };
    });

    expect(state.kind).toBe(true);
    expect(state.title).toBe("Hello");
    expect(state.message).toBe("World");
    expect(state.action).toBe("#");
    expect(state.icon).toBe(true);
    expect(state.progress).toBe(true);

    const sync = await page.evaluate(async () => {
      const progress = document.querySelector(".notification__progress");
      const animation = progress?.getAnimations()[0];

      if (!animation) return { ok: false, before: 0, after: 0, elapsed: 0 };

      // Simulate a paused background animation, then ask the page to re-sync.
      animation.pause();
      const before = Number(animation.currentTime);

      await new Promise((resolve) => setTimeout(resolve, 300));
      document.dispatchEvent(new Event("visibilitychange"));

      const after = Number(animation.currentTime);
      const createdAt = Number(progress.dataset.createdAt);

      return { ok: true, before, after, elapsed: Date.now() - createdAt };
    });

    expect(sync.ok).toBe(true);
    expect(sync.after).toBeGreaterThan(sync.before);
    expect(Math.abs(sync.after - sync.elapsed)).toBeLessThan(250);

    await page.evaluate(() => {
      document.querySelector(".notification__dismiss")?.click();
    });

    const dismissed = await until(
      page,
      () => document.querySelectorAll(".notification").length === 0,
      5_000,
    );

    expect(dismissed).toBe(true);
  });
});
