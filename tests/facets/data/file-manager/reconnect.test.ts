// @ts-nocheck -- page driving and the fake WebDAV server are untyped

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { launch } from "@astral/astral";

const FILE_MANAGER_URL =
  "http://localhost:3000/l/?path=facets%2Fdata%2Ffile-manager%2Findex.tile";

const NAVIGATE = { waitUntil: "load" };

/**
 * A tiny WebDAV server with a mutable set of audio files under one directory.
 * Enough for the file manager's connect consult and the input's recursive
 * PROPFIND listing.
 */
function startFakeWebdav(
  initialFiles = ["first.mp3", "second.flac"],
  { deleteDelay = 0 } = {},
) {
  /** @type {Set<string>} */
  const files = new Set(initialFiles);
  const dir = "/music";
  let propfinds = 0;

  const cors = (response) => {
    response.headers.set("Access-Control-Allow-Origin", "*");
    response.headers.set("Access-Control-Allow-Headers", "*");
    response.headers.set(
      "Access-Control-Allow-Methods",
      "GET, HEAD, PUT, DELETE, PROPFIND, OPTIONS",
    );
    return response;
  };

  const multistatus = () => {
    const responses = [...files].map((name) =>
      `<d:response><d:href>${dir}/${name}</d:href><d:propstat><d:prop><d:resourcetype/></d:prop><d:status>HTTP/1.1 200 OK</d:status></d:propstat></d:response>`
    ).join("");

    return `<?xml version="1.0" encoding="utf-8"?>
      <d:multistatus xmlns:d="DAV:">${responses}</d:multistatus>`;
  };

  const http = Deno.serve(
    { port: 0, hostname: "127.0.0.1" },
    async (req) => {
      const url = new URL(req.url);

      if (req.method === "OPTIONS") {
        return cors(new Response(null, { status: 204 }));
      }

      if (req.method === "PROPFIND") {
        propfinds++;
        return cors(
          new Response(multistatus(), {
            status: 207,
            headers: { "Content-Type": "application/xml" },
          }),
        );
      }

      if (req.method === "PUT") {
        files.add(decodeURIComponent(url.pathname.split("/").pop() ?? ""));
        return cors(new Response(null, { status: 201 }));
      }

      if (req.method === "DELETE") {
        // Slow deletes let tests observe the optimistic row removal.
        if (deleteDelay > 0) await settle(deleteDelay);
        files.delete(decodeURIComponent(url.pathname.split("/").pop() ?? ""));
        return cors(new Response(null, { status: 204 }));
      }

      return cors(new Response(null, { status: 404 }));
    },
  );

  const port = /** @type {Deno.NetAddr} */ (http.addr).port;

  return {
    http,
    files,
    dir,
    port,
    get propfinds() {
      return propfinds;
    },
  };
}

const settle = (ms) => new Promise((resolve) => setTimeout(resolve, ms));

const until = async (fn, ms = 20_000) => {
  const deadline = Date.now() + ms;

  while (Date.now() < deadline) {
    const value = await fn();
    if (value) return value;
    await settle(100);
  }

  return await fn();
};

/**
 * Wait until the loader has handed over to the final facet document. Checking
 * only for a selector can succeed in the throwaway loader context, after which
 * every later `page.evaluate` lands in a replaced document.
 */
const waitForPage = (page) =>
  until(async () => {
    try {
      return await page.evaluate(() => {
        const container = document.querySelector("#container");

        return Boolean(document.querySelector("#upload-btn")) &&
          Boolean(document.querySelector("#remote-list")) &&
          container?.classList.contains("has-loaded") === true;
      });
    } catch {
      return false;
    }
  });

/**
 * Open the file manager's upload menu and the WebDAV connect dialog.
 *
 * @param {string} [source] - "new" to connect a new source, otherwise an
 *   existing source option is selected.
 */
async function openWebdavDialog(source) {
  const wait = async (fn, ms = 20_000) => {
    const deadline = Date.now() + ms;
    while (Date.now() < deadline) {
      const value = fn();
      if (value) return value;
      await new Promise((resolve) => setTimeout(resolve, 50));
    }
    return fn();
  };

  const menu = await wait(() => document.querySelector("#upload-menu"));
  menu.showPopover?.();
  document.querySelector("#upload-btn").click();
  await wait(() => document.querySelector("#upload-menu button"));

  const webdav = [...document.querySelectorAll("#upload-menu button")].find(
    (button) => button.textContent.includes("WebDAV"),
  );
  webdav.click();

  await wait(() => document.querySelector("#connect-source-dialog")?.open);

  if (source === "new") {
    await wait(() => document.querySelector("#connect-source-field-host"));
    return "form";
  }

  await wait(() => document.querySelector(".connect-source-option"));
  return "existing";
}

/** Connect a new WebDAV source (fills the dialog and submits it). */
async function connectWebdav({ host, dir }) {
  document.querySelector("#connect-source-field-host").value = host;
  document.querySelector("#connect-source-field-dir").value = dir;
  document.querySelector("#connect-source-submit-btn").click();

  const deadline = Date.now() + 20_000;
  while (Date.now() < deadline) {
    if (!document.querySelector("#connect-source-dialog")?.open) return;
    await new Promise((resolve) => setTimeout(resolve, 100));
  }

  throw new Error("connect dialog did not close");
}

/** Select the existing source in an already-open WebDAV dialog. */
function selectExistingSource() {
  document.querySelector(".connect-source-option").click();
}

/** Delete one remote track through its item menu. */
async function deleteRemote(name) {
  window.confirm = () => true;

  const dialog = document.querySelector("#remote-dialog");
  if (dialog && !dialog.open) {
    document.querySelector("#remote-show-all")?.click();
  }

  const item = [...document.querySelectorAll("#remote-list .file-item")]
    .find((element) =>
      element.querySelector(".file-item__name")?.textContent === name
    );

  if (!item) throw new Error(`No remote item named ${name}`);

  const menu = item.querySelector("[popover]");
  menu.showPopover?.();

  const button = [...menu.querySelectorAll("button")].find((candidate) =>
    candidate.textContent.includes("Delete")
  );

  button.click();
}

/** The names currently shown in the remote tracks dialog. */
function remoteNames() {
  const dialog = document.querySelector("#remote-dialog");
  if (dialog && !dialog.open) {
    document.querySelector("#remote-show-all")?.click();
  }

  return [...document.querySelectorAll("#remote-list .file-item__name")]
    .map((name) => name.textContent ?? "");
}

/**
 * Wait for the automatic on-load track processing pass to finish. Seeding
 * while that pass is in flight lets its listing save overwrite the seeded
 * placeholder with the pre-seed track list.
 */
async function waitForInitialProcessing() {
  const deadline = Date.now() + 20_000;

  while (Date.now() < deadline) {
    if (localStorage.getItem("facets/data/process-tracks/timestamp")) return;
    await new Promise((resolve) => setTimeout(resolve, 50));
  }
}

/** Add a Firkin account placeholder so the sources overview knows the source. */
async function seedFirkinSource() {
  const { default: foundation } = await import("~/common/foundation.js");
  const Output = await import("~/common/output.js");
  const output = await foundation.orchestrator.output();
  const tracks = await Output.data(output.tracks);
  const now = new Date().toISOString();

  await output.tracks.save([
    ...tracks.filter((track) => track.uri !== "firkin://firkin.test"),
    {
      $type: "sh.diffuse.output.track",
      id: "firkin-source",
      createdAt: now,
      updatedAt: now,
      kind: "placeholder",
      uri: "firkin://firkin.test",
    },
  ]);
}

/** Whether the sources orchestrator has picked up the Firkin placeholder. */
async function hasFirkinSource() {
  const { default: foundation } = await import("~/common/foundation.js");
  const sources = await foundation.orchestrator.sources();
  return (sources.sources().firkin ?? []).length > 0;
}

/**
 * Open the Firkin dialog with no stored source and submit it. Without a Firkin
 * session the uploader cannot mint the account source, so the dialog must
 * explain that instead of the File Manager claiming no source is connected.
 */
async function tryFirkinSource() {
  const wait = async (fn, ms = 20_000) => {
    const deadline = Date.now() + ms;
    while (Date.now() < deadline) {
      const value = fn();
      if (value) return value;
      await new Promise((resolve) => setTimeout(resolve, 50));
    }
    return fn();
  };

  const menu = await wait(() => document.querySelector("#upload-menu"));
  menu.showPopover?.();
  document.querySelector("#upload-btn").click();
  await wait(() => document.querySelector("#upload-menu button"));

  const firkin = [...document.querySelectorAll("#upload-menu button")].find(
    (button) => button.textContent.includes("Firkin"),
  );
  firkin.click();

  await wait(() => document.querySelector("#connect-source-dialog")?.open);

  const submit = document.querySelector("#connect-source-submit-btn");
  const caption = document.querySelector("#connect-source-caption");
  const existing = document.querySelector("#connect-source-existing");

  const submitHidden = submit?.hidden ?? null;
  const captionHidden = caption?.hidden ?? null;
  const existingHidden = existing?.hidden ?? null;

  submit?.click();

  const error = await wait(() => {
    const el = document.querySelector("#connect-source-error");
    return el && !el.hidden ? el.textContent : null;
  }, 5_000);

  return { submitHidden, captionHidden, existingHidden, error };
}

/** Open the Firkin dialog and report how it offers destinations. */
async function inspectFirkinDialog() {
  const wait = async (fn, ms = 20_000) => {
    const deadline = Date.now() + ms;
    while (Date.now() < deadline) {
      const value = fn();
      if (value) return value;
      await new Promise((resolve) => setTimeout(resolve, 50));
    }
    return fn();
  };

  const menu = await wait(() => document.querySelector("#upload-menu"));
  menu.showPopover?.();
  document.querySelector("#upload-btn").click();
  await wait(() => document.querySelector("#upload-menu button"));

  const firkin = [...document.querySelectorAll("#upload-menu button")].find(
    (button) => button.textContent.includes("Firkin"),
  );
  firkin.click();

  await wait(() => document.querySelector("#connect-source-dialog")?.open);
  const option = await wait(() =>
    document.querySelector(".connect-source-option")
  );

  return {
    source: option.querySelector(".file-item__name")?.textContent ?? "",
    offersNewSource: (document.querySelector("#connect-source-existing")
      ?.textContent ?? "").includes("Or connect a new one"),
    captionHidden: document.querySelector("#connect-source-caption")?.hidden ??
      false,
    submitHidden:
      document.querySelector("#connect-source-submit-btn")?.hidden ?? false,
  };
}

describe("facets/data/file-manager", () => {
  it("lists a source on reconnect", async () => {
    const server = startFakeWebdav();
    const host = `127.0.0.1:${server.port}`;

    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      // --- Connect a new WebDAV source ---------------------------------
      expect(await page.evaluate(openWebdavDialog, { args: ["new"] })).toBe(
        "form",
      );
      await page.evaluate(connectWebdav, {
        args: [{ host, dir: server.dir }],
      });

      const initiallyListed = await until(async () => {
        const names = await page.evaluate(remoteNames);
        return names.length === 2 ? names : undefined;
      });

      expect(initiallyListed.sort()).toEqual(["first.mp3", "second.flac"]);

      // --- Disconnect, add a file, and reconnect -----------------------
      await page.evaluate(() => {
        document.querySelector("#stop-sync-btn").click();
      });

      await until(async () =>
        page.evaluate(() =>
          document.querySelector("#upload-btn")?.hidden === false
        )
      );

      server.files.add("third.ogg");

      expect(
        await page.evaluate(openWebdavDialog, { args: ["existing"] }),
      ).toBe("existing");
      await page.evaluate(selectExistingSource);

      const relisted = await until(async () => {
        const names = await page.evaluate(remoteNames);
        return names.includes("third.ogg") ? names : undefined;
      });

      expect(relisted.sort()).toEqual([
        "first.mp3",
        "second.flac",
        "third.ogg",
      ]);
    } finally {
      await page.close();
      await server.http.shutdown();
    }
  });

  it("only re-lists the source of a deleted track", async () => {
    const a = startFakeWebdav(["a1.mp3", "a2.mp3"]);
    const b = startFakeWebdav(["b1.mp3"]);

    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      // Two independent WebDAV sources.
      await page.evaluate(openWebdavDialog, { args: ["new"] });
      await page.evaluate(connectWebdav, {
        args: [{ host: `127.0.0.1:${a.port}`, dir: a.dir }],
      });

      await until(async () => {
        const names = await page.evaluate(remoteNames);
        return names.length === 2 ? names : undefined;
      });

      await page.evaluate(() => {
        document.querySelector("#stop-sync-btn").click();
      });
      await until(async () =>
        page.evaluate(() =>
          document.querySelector("#upload-btn")?.hidden === false
        )
      );

      await page.evaluate(openWebdavDialog, { args: ["new"] });
      await page.evaluate(connectWebdav, {
        args: [{ host: `127.0.0.1:${b.port}`, dir: b.dir }],
      });

      const allListed = await until(async () => {
        const names = await page.evaluate(remoteNames);
        return names.includes("b1.mp3") ? names : undefined;
      });
      expect(allListed.sort()).toEqual(["a1.mp3", "a2.mp3", "b1.mp3"]);

      const propfindsA = a.propfinds;
      const propfindsB = b.propfinds;

      await page.evaluate(deleteRemote, { args: ["a1.mp3"] });

      // The row disappears immediately, but the source is re-listed in the
      // background; wait for that before inspecting the request counts.
      const afterDelete = await until(async () => {
        const names = await page.evaluate(remoteNames);
        return a.propfinds > propfindsA && !names.includes("a1.mp3")
          ? names
          : undefined;
      });

      expect(afterDelete.sort()).toEqual(["a2.mp3", "b1.mp3"]);

      // Deleting from source A re-lists A so its cloud state stays accurate,
      // but source B must not be touched.
      expect(a.propfinds).toBeGreaterThan(propfindsA);
      expect(b.propfinds).toBe(propfindsB);
    } finally {
      await page.close();
      await a.http.shutdown();
      await b.http.shutdown();
    }
  });

  it("summarises the remote group and removes a track immediately", async () => {
    const server = startFakeWebdav(["first.mp3", "second.flac"], {
      deleteDelay: 1500,
    });

    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      await page.evaluate(openWebdavDialog, { args: ["new"] });
      await page.evaluate(connectWebdav, {
        args: [{ host: `127.0.0.1:${server.port}`, dir: server.dir }],
      });

      const summary = await until(async () => {
        const value = await page.evaluate(() => ({
          localHidden: document.querySelector("#local-section")?.hidden,
          remoteHidden: document.querySelector("#remote-section")?.hidden,
          remoteSummary:
            document.querySelector("#remote-summary")?.textContent ?? "",
          dialogOpen: document.querySelector("#remote-dialog")?.open === true,
        }));
        return value.remoteSummary.includes("2 tracks") ? value : undefined;
      });

      expect(summary.localHidden).toBe(true);
      expect(summary.remoteHidden).toBe(false);
      expect(summary.remoteSummary).toContain("2 tracks synced with WebDAV");
      // The individual tracks stay tucked away until asked for.
      expect(summary.dialogOpen).toBe(false);

      const listed = await until(async () => {
        const names = await page.evaluate(remoteNames);
        return names.length === 2 ? names : undefined;
      });
      expect(listed.sort()).toEqual(["first.mp3", "second.flac"]);

      // Deleting hides the row straight away, even though the cloud request
      // takes 1.5s to complete.
      const remaining = await page.evaluate(() => {
        window.confirm = () => true;

        const item = [...document.querySelectorAll("#remote-list .file-item")]
          .find((element) =>
            element.querySelector(".file-item__name")?.textContent ===
              "first.mp3"
          );
        if (!item) throw new Error("No remote item named first.mp3");

        const menu = item.querySelector("[popover]");
        menu.showPopover?.();
        const button = [...menu.querySelectorAll("button")].find((candidate) =>
          candidate.textContent.includes("Delete")
        );
        button.click();

        return [...document.querySelectorAll("#remote-list .file-item__name")]
          .map((name) => name.textContent ?? "");
      });

      expect(remaining).not.toContain("first.mp3");
      expect(remaining).toContain("second.flac");

      // The delete still reaches the server eventually.
      await until(() => !server.files.has("first.mp3"));
      const afterDelete = await until(async () => {
        const names = await page.evaluate(remoteNames);
        return names.length === 1 ? names : undefined;
      });
      expect(afterDelete).toEqual(["second.flac"]);
    } finally {
      await page.close();
      await server.http.shutdown();
    }
  });

  it("filters the tracks in the remote list", async () => {
    const server = startFakeWebdav(["alpha.mp3", "beta.mp3", "gamma.flac"]);

    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      await page.evaluate(openWebdavDialog, { args: ["new"] });
      await page.evaluate(connectWebdav, {
        args: [{ host: `127.0.0.1:${server.port}`, dir: server.dir }],
      });

      const all = await until(async () => {
        const names = await page.evaluate(remoteNames);
        return names.length === 3 ? names : undefined;
      });
      expect(all.sort()).toEqual(["alpha.mp3", "beta.mp3", "gamma.flac"]);

      const filtered = await page.evaluate(() => {
        const input = document.querySelector("#remote-filter");
        input.value = "bet";
        input.dispatchEvent(new Event("input", { bubbles: true }));

        return {
          names: [...document.querySelectorAll("#remote-list .file-item__name")]
            .map((name) => name.textContent ?? ""),
          clearHidden: document.querySelector("#remote-filter-clear")?.hidden ??
            true,
          summary: document.querySelector("#remote-summary")?.textContent ?? "",
        };
      });

      expect(filtered.names).toEqual(["beta.mp3"]);
      expect(filtered.clearHidden).toBe(false);
      // The summary still reports the group total, not the filtered count.
      expect(filtered.summary).toContain("3 tracks");

      const noMatch = await page.evaluate(() => {
        const input = document.querySelector("#remote-filter");
        input.value = "nothing";
        input.dispatchEvent(new Event("input", { bubbles: true }));

        return {
          names: [...document.querySelectorAll("#remote-list .file-item__name")]
            .map((name) => name.textContent ?? ""),
          emptyHidden: document.querySelector("#remote-empty")?.hidden,
          emptyText: document.querySelector("#remote-empty")?.textContent ?? "",
        };
      });

      expect(noMatch.names).toEqual([]);
      expect(noMatch.emptyHidden).toBe(false);
      expect(noMatch.emptyText).toContain("No tracks match");

      const cleared = await page.evaluate(() => {
        document.querySelector("#remote-filter-clear")?.click();
        return [...document.querySelectorAll("#remote-list .file-item__name")]
          .map((name) => name.textContent ?? "");
      });
      expect(cleared.sort()).toEqual(["alpha.mp3", "beta.mp3", "gamma.flac"]);
    } finally {
      await page.close();
      await server.http.shutdown();
    }
  });

  it("caches audio files picked from a folder", async () => {
    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      expect(
        await page.evaluate(() =>
          Boolean(document.querySelector("#local-folder-btn")) &&
          document.querySelector("#local-folder-input")?.hasAttribute(
              "webkitdirectory",
            ) === true
        ),
      ).toBe(true);

      await page.evaluate(() => {
        const input = document.querySelector("#local-folder-input");
        if (!input) throw new Error("No folder input");

        const transfer = new DataTransfer();
        transfer.items.add(
          new File([new Uint8Array([1, 2, 3])], "song.mp3", {
            type: "audio/mpeg",
          }),
        );
        transfer.items.add(
          new File([new Uint8Array([4, 5, 6])], "notes.txt", {
            type: "text/plain",
          }),
        );

        input.files = transfer.files;
        input.dispatchEvent(new Event("change", { bubbles: true }));
      });

      const summary = await until(async () => {
        const value = await page.evaluate(() => ({
          localHidden: document.querySelector("#local-section")?.hidden,
          summary: document.querySelector("#local-summary")?.textContent ?? "",
          names: [...document.querySelectorAll("#local-list .file-item__name")]
            .map((name) => name.textContent ?? ""),
        }));
        return value.summary.includes("1 track") ? value : undefined;
      });

      expect(summary.localHidden).toBe(false);
      expect(summary.summary).toContain("1 track cached on this device");
      expect(summary.names).toEqual(["song"]);
    } finally {
      await page.close();
    }
  });

  it("extracts local file metadata before automatic processing", async () => {
    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      await page.evaluate(async () => {
        const { default: foundation } = await import(
          "~/common/foundation.js"
        );
        const Output = await import("~/common/output.js");
        const orchestrator = await foundation.orchestrator.processTracks({
          disableWhenReady: true,
        });
        const original = orchestrator.process;
        const calls = [];
        orchestrator.process = async function (...args) {
          const output = await foundation.orchestrator.output();
          const tracks = await Output.data(output.tracks);
          const local = tracks.find((track) =>
            track.uri.startsWith("ephemeral+cache://")
          );
          calls.push({
            hasTags: Boolean(local?.tags),
            hasStats: Boolean(local?.stats),
            args,
          });
          return await original.apply(this, args);
        };
        window.__fileManagerProcessCalls = calls;

        const input = document.querySelector("#local-folder-input");
        if (!input) throw new Error("No folder input");

        const bytes = await fetch("/testing/sample/audio.mp3").then((r) =>
          r.arrayBuffer()
        );
        const transfer = new DataTransfer();
        transfer.items.add(
          new File([bytes], "original.mp3", { type: "audio/mpeg" }),
        );

        input.files = transfer.files;
        input.dispatchEvent(new Event("change", { bubbles: true }));
      });

      const result = await until(async () => {
        const value = await page.evaluate(async () => {
          const { default: foundation } = await import(
            "~/common/foundation.js"
          );
          const Output = await import("~/common/output.js");
          const output = await foundation.orchestrator.output();
          const tracks = await Output.data(output.tracks);
          const track = tracks.find((t) =>
            t.uri.startsWith("ephemeral+cache://")
          );
          if (!track?.tags || !track?.stats) return undefined;

          const calls = window.__fileManagerProcessCalls ?? [];
          if (calls.length === 0) return undefined;

          return {
            title: track.tags.title ?? null,
            bitrate: track.stats.bitrate ?? null,
            processCalls: calls,
            localNames: [
              ...document.querySelectorAll("#local-list .file-item__name"),
            ].map((name) => name.textContent ?? ""),
          };
        });
        return value;
      });

      expect(result.title).toBe("Mr. Sandman");
      expect(result.bitrate).toBe(143320);
      expect(result.processCalls[0]).toEqual({
        hasTags: true,
        hasStats: true,
        args: [["ephemeral+cache://"]],
      });
      expect(result.localNames.length).toBe(1);
      expect(result.localNames[0]).toContain("Mr. Sandman");
      expect(result.localNames[0]).toContain("The Chordettes");
      expect(result.localNames[0]).not.toContain("original");
    } finally {
      await page.close();
    }
  });

  it("keeps local metadata on uploaded remote tracks", async () => {
    const server = startFakeWebdav([]);
    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      await page.evaluate(openWebdavDialog, { args: ["new"] });
      await page.evaluate(connectWebdav, {
        args: [{ host: `127.0.0.1:${server.port}`, dir: server.dir }],
      });

      await until(async () =>
        page.evaluate(() =>
          document.querySelector("#stop-sync-btn")?.hidden === false
        )
      );

      await page.evaluate(async () => {
        const input = document.querySelector("#local-folder-input");
        if (!input) throw new Error("No folder input");

        const bytes = await fetch("/testing/sample/audio.mp3").then((r) =>
          r.arrayBuffer()
        );
        const transfer = new DataTransfer();
        transfer.items.add(
          new File([bytes], "Mr. Sandman.mp3", { type: "audio/mpeg" }),
        );

        input.files = transfer.files;
        input.dispatchEvent(new Event("change", { bubbles: true }));
      });

      const uploaded = await until(async () => {
        if (server.files.size === 0) return undefined;
        return await page.evaluate(async () => {
          const { default: foundation } = await import(
            "~/common/foundation.js"
          );
          const Output = await import("~/common/output.js");
          const output = await foundation.orchestrator.output();
          const tracks = await Output.data(output.tracks);
          const remote = tracks.find((track) =>
            track.uri.startsWith("webdav://") && track.kind !== "placeholder"
          );
          if (!remote?.tags || !remote?.stats) return undefined;
          return {
            title: remote.tags.title ?? null,
            bitrate: remote.stats.bitrate ?? null,
            localCount: tracks.filter((track) =>
              track.uri.startsWith("ephemeral+cache://")
            ).length,
          };
        });
      }, 1_500);

      expect([...server.files].length).toBe(1);
      expect(uploaded.title).toBe("Mr. Sandman");
      expect(uploaded.bitrate).toBe(143320);
      expect(uploaded.localCount).toBe(0);
    } finally {
      await page.close();
      await server.http.shutdown();
    }
  });

  it("does not offer a new-source form when Firkin already has one", async () => {
    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);
      await page.evaluate(waitForInitialProcessing);

      await page.evaluate(seedFirkinSource);
      await until(() => page.evaluate(hasFirkinSource));

      const dialog = await page.evaluate(inspectFirkinDialog);

      expect(dialog.source).toBe("Firkin");
      expect(dialog.offersNewSource).toBe(false);
      expect(dialog.captionHidden).toBe(true);
      expect(dialog.submitHidden).toBe(true);
    } finally {
      await page.close();
    }
  });

  it("offers the Firkin account as a source when none is stored", async () => {
    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      const dialog = await page.evaluate(tryFirkinSource);

      // The dialog is usable without a stored placeholder; without a session
      // the uploader reports what to do instead of failing silently.
      expect(dialog.existingHidden).toBe(true);
      expect(dialog.captionHidden).toBe(false);
      expect(dialog.submitHidden).toBe(false);
      expect(dialog.error).toContain("Firkin is not connected");
    } finally {
      await page.close();
    }
  });

  it("shows atproto space tracks when Atmosphere sync is enabled", async () => {
    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      await page.evaluate(async () => {
        const { default: foundation } = await import("~/common/foundation.js");
        const Output = await import("~/common/output.js");
        const { set } = await import("idb-keyval");

        const output = await foundation.orchestrator.output();
        const tracks = await Output.data(output.tracks);
        const uri =
          "at:space/did:plc:abc123/sh.diffuse.output.library/self/did:plc:abc123/sh.diffuse.output.audioFile/bafkreitest";

        await output.tracks.save([
          ...tracks.filter((track) => track.id !== "atproto-tagged"),
          {
            $type: "sh.diffuse.output.track",
            id: "atproto-tagged",
            uri,
            tags: { artist: "Space Artist", title: "Space Title" },
          },
        ]);

        await set("file-manager:sync-scheme", "at");
        location.reload();
      }).catch(() => {
        // The reload tears down the evaluation context.
      });

      await waitForPage(page);

      const names = await until(async () => {
        const value = await page.evaluate(remoteNames);
        return value.includes("Space Artist - Space Title") ? value : undefined;
      });

      expect(names).toContain("Space Artist - Space Title");
    } finally {
      await page.close();
    }
  });

  it("shows synced track tags instead of the CID", async () => {
    await using browser = await launch();
    const page = await browser.newPage(FILE_MANAGER_URL, NAVIGATE);

    try {
      await waitForPage(page);

      await page.evaluate(async () => {
        const { cidForBytes } = await import("~/vendor/firkin/index.js");
        const { buildBlobURI } = await import("~/common/firkin/files.js");
        const { default: foundation } = await import("~/common/foundation.js");
        const Output = await import("~/common/output.js");
        const { set } = await import("idb-keyval");

        const output = await foundation.orchestrator.output();
        const tracks = await Output.data(output.tracks);
        const cid = cidForBytes(new Uint8Array([7]), { codec: 0x55 });
        const uri = buildBlobURI({
          host: "firkin.test",
          cid,
          name: "cloud.mp3",
        });

        await output.tracks.save([
          ...tracks.filter((track) => track.id !== "tagged"),
          {
            $type: "sh.diffuse.output.track",
            id: "tagged",
            uri,
            tags: { artist: "Artist", title: "Title" },
          },
        ]);

        await set("file-manager:sync-scheme", "firkin");
        location.reload();
      }).catch(() => {
        // The reload tears down the evaluation context.
      });

      await waitForPage(page);

      const names = await until(async () => {
        const value = await page.evaluate(remoteNames);
        return value.includes("Artist - Title") ? value : undefined;
      });

      expect(names).toContain("Artist - Title");
    } finally {
      await page.close();
    }
  });
});
