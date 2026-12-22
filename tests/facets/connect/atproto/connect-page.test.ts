// @ts-nocheck -- page driving is untyped

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { launch } from "@astral/astral";

const CONNECT_URL =
  "http://localhost:3000/l/?path=facets%2Fconnect%2Fatproto%2Findex.tile";

/**
 * The connect page waits for the account's initial session restore, so
 * `networkidle` may never settle. Wait for the load event instead.
 */
const NAVIGATE = { waitUntil: "load" };

/**
 * Wait until the connect page has rendered, then report what it shows.
 *
 * Standalone (no captures) so it can be handed to `page.evaluate`.
 */
async function atmospherePageState() {
  const deadline = Date.now() + 15_000;

  const ready = () =>
    Boolean(document.querySelector("main .facet__right button")) &&
    !document.querySelector("#diffuse-loader");

  while (Date.now() < deadline && !ready()) {
    await new Promise((resolve) => setTimeout(resolve, 100));
  }

  const text = document.querySelector("main")?.textContent ?? "";
  const buttons = [
    ...document.querySelectorAll("main .facet__right button"),
  ].map((button) => button.textContent?.trim() ?? "");
  const statuses = [
    ...document.querySelectorAll(".atproto-option__status"),
  ].map((status) => status.textContent?.trim() ?? "");

  return {
    rendered: ready(),
    loaderPresent: Boolean(document.querySelector("#diffuse-loader")),
    hasLoaded:
      document.querySelector("#container")?.classList.contains("has-loaded") ??
        false,
    mentionsAtmosphere: text.includes("Atmosphere"),
    buttons,
    statuses,
    hasHandleInput: Boolean(
      document.querySelector("main > .facet__right form input"),
    ),
    dialogOpen: Boolean(
      document.querySelector("#atproto-connect-dialog")?.open,
    ),
  };
}

/**
 * Open the storage configuration directly from the page button.
 *
 * Standalone (no captures) so it can be handed to `page.evaluate`.
 */
async function openStorageModal() {
  const button = [...document.querySelectorAll("main .facet__right button")]
    .find((candidate) =>
      (candidate.textContent ?? "").includes("Use as userdata storage")
    );

  button?.click();
  await new Promise((resolve) => setTimeout(resolve, 100));

  const dialog = document.querySelector("#atproto-connect-dialog");
  const footerButtons = [
    ...(dialog?.querySelectorAll(".dialog-footer button") ?? []),
  ].map((candidate) => candidate.textContent?.trim() ?? "");

  const state = {
    open: Boolean(dialog?.open),
    title: dialog?.querySelector(".dialog-header")?.textContent?.trim() ?? "",
    hasHandleInput: Boolean(
      dialog?.querySelector("#atmosphere-handle-input"),
    ),
    hasInviteInput: Boolean(dialog?.querySelector("#atproto-space-invite")),
    hasSelectStorageButton: [...(dialog?.querySelectorAll("button") ?? [])]
      .some((candidate) =>
        (candidate.textContent ?? "").includes("Use as userdata storage")
      ),
    hasInlineConnectButton: [
      ...(dialog?.querySelectorAll(".atproto-connect-form button") ?? []),
    ]
      .some((candidate) => (candidate.textContent ?? "").includes("Connect")),
    footerButtons,
  };

  dialog?.querySelector(".dialog-header button")?.click();
  await new Promise((resolve) => setTimeout(resolve, 100));

  return {
    ...state,
    closedAfterClose: !document.querySelector("#atproto-connect-dialog")?.open,
  };
}

/**
 * Open the publishing configuration directly from the page button.
 *
 * Standalone (no captures) so it can be handed to `page.evaluate`.
 */
async function openPublishModal() {
  const button = [...document.querySelectorAll("main .facet__right button")]
    .find((candidate) =>
      (candidate.textContent ?? "").includes("Publish playlists & facets")
    );

  button?.click();
  await new Promise((resolve) => setTimeout(resolve, 100));

  const dialog = document.querySelector("#atproto-connect-dialog");
  const footerButtons = [
    ...(dialog?.querySelectorAll(".dialog-footer button") ?? []),
  ].map((candidate) => candidate.textContent?.trim() ?? "");

  return {
    open: Boolean(dialog?.open),
    title: dialog?.querySelector(".dialog-header")?.textContent?.trim() ?? "",
    hasHandleInput: Boolean(
      dialog?.querySelector("#atmosphere-handle-input"),
    ),
    hasInviteInput: Boolean(dialog?.querySelector("#atproto-space-invite")),
    hasInlineConnectButton: [
      ...(dialog?.querySelectorAll(".atproto-connect-form button") ?? []),
    ]
      .some((candidate) => (candidate.textContent ?? "").includes("Connect")),
    footerButtons,
  };
}

/**
 * The loader replaces the document context as it materialises the tile, so a
 * `load`-time evaluate can land in the discarded context.
 *
 * @param {any} page
 * @param {() => Promise<any>} fn
 */
async function readPage(page, fn) {
  let lastError;

  for (let attempt = 0; attempt < 5; attempt++) {
    try {
      return await page.evaluate(fn);
    } catch (err) {
      lastError = err;
      await new Promise((resolve) => setTimeout(resolve, 250));
    }
  }

  throw lastError;
}

describe("connect/atproto", () => {
  it("shows both options with status and no common handle input", async () => {
    await using browser = await launch();
    const page = await browser.newPage(CONNECT_URL, NAVIGATE);

    const result = await readPage(page, atmospherePageState);

    expect(result.rendered).toBe(true);
    expect(result.loaderPresent).toBe(false);
    expect(result.hasLoaded).toBe(true);
    expect(result.mentionsAtmosphere).toBe(true);
    expect(result.buttons.some((b) => b.includes("Use as userdata storage")))
      .toBe(true);
    expect(result.buttons.some((b) => b.includes("Publish playlists & facets")))
      .toBe(true);
    expect(result.statuses).toEqual(["Not connected", "Not connected"]);
    expect(result.hasHandleInput).toBe(false);
    expect(result.dialogOpen).toBe(false);
  });

  it("opens storage configuration directly with an inline connect form", async () => {
    await using browser = await launch();
    const page = await browser.newPage(CONNECT_URL, NAVIGATE);

    await readPage(page, atmospherePageState);
    const result = await readPage(page, openStorageModal);

    expect(result.open).toBe(true);
    expect(result.title).toBe("Use as userdata storage");
    expect(result.hasHandleInput).toBe(true);
    expect(result.hasInviteInput).toBe(true);
    expect(result.hasSelectStorageButton).toBe(false);
    expect(result.hasInlineConnectButton).toBe(true);
    expect(result.footerButtons).toEqual(["Done"]);
    expect(result.closedAfterClose).toBe(true);
  });

  it("opens publishing configuration directly without the invite field", async () => {
    await using browser = await launch();
    const page = await browser.newPage(CONNECT_URL, NAVIGATE);

    await readPage(page, atmospherePageState);
    const result = await readPage(page, openPublishModal);

    expect(result.open).toBe(true);
    expect(result.title).toBe("Publish playlists & facets");
    expect(result.hasHandleInput).toBe(true);
    expect(result.hasInviteInput).toBe(false);
    expect(result.hasInlineConnectButton).toBe(true);
    expect(result.footerButtons).toEqual(["Done"]);
  });
});
