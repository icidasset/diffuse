import {
  canParse,
  greaterThan,
  parse as parseSemver,
  satisfies,
  tryParseRange,
} from "@std/semver";
import { html, render } from "lit-html";
import { unsafeHTML } from "lit-html/directives/unsafe-html.js";

import { getChangelogBetween, isMajorUpgrade } from "~/common/changelog.js";

/**
 * Given the current URL segment and the latest known artifact, returns whether
 * the user is already on the latest version.
 *
 * @param {string} versionOrCid - The first path segment of the current URL
 * @param {{ cid: string, version: string } | null} lastArtifact - The latest artifact
 * @returns {boolean}
 *
 * @example No artifact means always latest
 * ```js
 * import { checkIsLatest } from "~/common/pages/version-upgrade.js";
 *
 * if (!checkIsLatest("4.0.0", null)) throw new Error("no artifact should be latest");
 * ```
 *
 * @example CID comparison
 * ```js
 * import { checkIsLatest } from "~/common/pages/version-upgrade.js";
 *
 * const artifact = { cid: "bafyabc", version: "4.0.0" };
 * if (!checkIsLatest("bafyabc", artifact)) throw new Error("matching CID should be latest");
 * if (checkIsLatest("bafyxyz", artifact)) throw new Error("different CID should not be latest");
 * ```
 *
 * @example Exact version comparison
 * ```js
 * import { checkIsLatest } from "~/common/pages/version-upgrade.js";
 *
 * const artifact = { cid: "bafyabc", version: "4.0.0" };
 * if (!checkIsLatest("4.0.0", artifact)) throw new Error("matching version should be latest");
 * if (checkIsLatest("3.9.0", artifact)) throw new Error("older version should not be latest");
 * ```
 *
 * @example Version range (e.g. 4.0.x)
 * ```js
 * import { checkIsLatest } from "~/common/pages/version-upgrade.js";
 *
 * const artifact = { cid: "bafyabc", version: "4.0.5" };
 * if (!checkIsLatest("4.0.x", artifact)) throw new Error("latest within range should be latest");
 * if (checkIsLatest("3.x", artifact)) throw new Error("latest outside range should not be latest");
 * ```
 *
 * @example Caret and tilde ranges
 * ```js
 * import { checkIsLatest } from "~/common/pages/version-upgrade.js";
 *
 * const artifact = { cid: "bafyabc", version: "4.1.0" };
 * if (!checkIsLatest("^4.0.1", artifact)) throw new Error("^4.0.1 should match 4.1.0");
 * if (checkIsLatest("~4.0.1", artifact)) throw new Error("~4.0.1 should not match 4.1.0");
 * ```
 *
 * @example Partial versions are filled in with zeros (>=4 is equivalent to >=4.0.0)
 * ```js
 * import { checkIsLatest } from "~/common/pages/version-upgrade.js";
 *
 * const artifact = { cid: "bafyabc", version: "4.1.0" };
 * if (!checkIsLatest(">=4", artifact)) throw new Error(">=4 should match 4.1.0");
 * if (checkIsLatest(">=5", artifact)) throw new Error(">=5 should not match 4.1.0");
 * ```
 *
 * @example Non-semver, non-range slugs are always latest
 * ```js
 * import { checkIsLatest } from "~/common/pages/version-upgrade.js";
 *
 * const artifact = { cid: "bafyabc", version: "4.0.0" };
 * if (!checkIsLatest("some-branch", artifact)) throw new Error("non-semver slug should be latest");
 * ```
 */
export function checkIsLatest(versionOrCid, lastArtifact) {
  if (!lastArtifact) return true;
  const usesCid = versionOrCid.startsWith("bafy");
  if (usesCid) return versionOrCid === lastArtifact.cid;
  if (canParse(versionOrCid)) return versionOrCid === lastArtifact.version;
  const versionRange = tryParseRange(versionOrCid);
  if (versionRange) {
    return satisfies(parseSemver(lastArtifact.version), versionRange);
  }
  return true;
}

/**
 * Coerce a version string that may contain `x` wildcards (e.g. `4.x-nightly`)
 * into a parseable semver string (e.g. `4.99.0-nightly`). Returns the original
 * string if it's already parseable, or `null` if coercion fails.
 *
 * @param {string} version
 * @returns {string | null}
 */
function tryCoerceVersion(version) {
  if (canParse(version)) return version;
  const coerced = version.replace(/[xX]/g, "99");
  if (canParse(coerced)) return coerced;
  // Fill in missing patch segment (e.g., "4.99-nightly" -> "4.99.0-nightly")
  const withPatch = coerced.replace(
    /^(\d+\.\d+)([+-]|$)/,
    "$1.0$2",
  );
  if (canParse(withPatch)) return withPatch;
  return null;
}

/**
 * Whether a coerced version string refers to a rolling nightly build rather
 * than a tagged release. Nightlies are never candidates for the `latest` alias.
 *
 * @param {string} comparable - A coerced, parseable semver string
 * @returns {boolean}
 */
function isNightly(comparable) {
  return parseSemver(comparable).prerelease?.includes("nightly") ?? false;
}

/**
 * @param {Record<string, { version: string, cid: string }>} artifacts
 * @param {{ includePrerelease?: boolean, excludeNightlies?: boolean }} [options]
 * @returns {{ version: string, cid: string } | null}
 *
 * @example Returns null for an empty artifact list
 * ```js
 * import { getLatestArtifact } from "~/common/pages/version-upgrade.js";
 *
 * if (getLatestArtifact({}) !== null) throw new Error("empty artifacts should return null");
 * ```
 *
 * @example Returns the highest semver artifact
 * ```js
 * import { getLatestArtifact } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { cid: "a", version: "4.0.0" },
 *   b: { cid: "b", version: "4.1.0" },
 *   c: { cid: "c", version: "3.9.0" },
 * };
 * if (getLatestArtifact(artifacts)?.cid !== "b") throw new Error("should return highest version");
 * ```
 *
 * @example Ignores non-semver versions
 * ```js
 * import { getLatestArtifact } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { cid: "a", version: "4.0.0" },
 *   b: { cid: "b", version: "some-branch" },
 * };
 * if (getLatestArtifact(artifacts)?.cid !== "a") throw new Error("should ignore non-semver versions");
 * ```
 *
 * @example Coerces x-wildcard prerelease (4.x-nightly beats 3.5.0)
 * ```js
 * import { getLatestArtifact } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { cid: "a", version: "3.5.0" },
 *   b: { cid: "b", version: "4.x-nightly" },
 * };
 * if (getLatestArtifact(artifacts)?.cid !== "b") {
 *   throw new Error("4.x-nightly should be latest");
 * }
 * ```
 *
 * @example Coerced x-wildcard with prerelease beats higher stable of same major
 * ```js
 * import { getLatestArtifact } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { cid: "a", version: "4.5.1" },
 *   b: { cid: "b", version: "4.x-nightly" },
 * };
 * if (getLatestArtifact(artifacts, { includePrerelease: true })?.cid !== "b") {
 *   throw new Error("4.x-nightly should beat 4.5.1 when includePrerelease is true");
 * }
 * ```
 *
 * @example Excludes prerelease artifacts when includePrerelease is false
 * ```js
 * import { getLatestArtifact } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { cid: "a", version: "4.1.0" },
 *   b: { cid: "b", version: "4.2.0-nightly.1" },
 * };
 * if (getLatestArtifact(artifacts, { includePrerelease: false })?.cid !== "a") {
 *   throw new Error("should exclude prerelease artifacts");
 * }
 * if (getLatestArtifact(artifacts, { includePrerelease: true })?.cid !== "b") {
 *   throw new Error("should include prerelease artifacts when opted in");
 * }
 * ```
 */

export function getLatestArtifact(
  artifacts,
  { includePrerelease = true, excludeNightlies = false } = {},
) {
  return Object.values(artifacts).reduce(
    /** @param {{ version: string, cid: string } | null} max */
    (max, artifact) => {
      const comparable = tryCoerceVersion(artifact.version);
      if (!comparable) return max;
      if (
        !includePrerelease && parseSemver(comparable).prerelease?.length
      ) return max;
      if (excludeNightlies && isNightly(comparable)) return max;
      if (!max) return artifact;
      return greaterThan(
          parseSemver(comparable),
          parseSemver(tryCoerceVersion(max.version) ?? max.version),
        )
        ? artifact
        : max;
    },
    /** @type {{ version: string, cid: string } | null} */ (null),
  );
}

/**
 * Resolve the version label to display for the current URL segment.
 *
 * @param {string} versionOrCid - The first path segment of the current URL
 * @param {Record<string, { version: string, cid: string }>} artifacts
 * @returns {string | null} The version to display, or `null` to show nothing
 *
 * @example Empty URL segment (root) shows nothing
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * if (getVersionLabel("", {}) !== null) throw new Error("no version at root");
 * ```
 *
 * @example Semver slugs are shown as-is
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * if (getVersionLabel("4.0.0", {}) !== "4.0.0") throw new Error("semver passes through");
 * ```
 *
 * @example Non-semver slugs (e.g. nightlies) are shown as-is
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * if (getVersionLabel("4.x-nightly", {}) !== "4.x-nightly") throw new Error("slug passes through");
 * ```
 *
 * @example `latest` resolves to the newest released version (nightlies excluded)
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { version: "4.0.0", cid: "bafya" },
 *   b: { version: "4.1.0", cid: "bafyb" },
 * };
 * if (getVersionLabel("latest", artifacts) !== "4.1.0") throw new Error("latest resolves");
 * ```
 *
 * @example A prerelease release (alpha) beats a nightly build
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { version: "4.0.0-alpha.1", cid: "bafya" },
 *   b: { version: "4.x-nightly", cid: "bafyb" },
 * };
 * if (getVersionLabel("latest", artifacts) !== "4.0.0-alpha.1") {
 *   throw new Error("latest should resolve to the most stable release, not a nightly");
 * }
 * ```
 *
 * @example `latest` falls back to the literal segment when no artifacts are known
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * if (getVersionLabel("latest", {}) !== "latest") throw new Error("latest fallback");
 * ```
 *
 * @example A CID resolves to its version when present in the artifacts
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * const artifacts = {
 *   a: { version: "4.0.0", cid: "bafya" },
 * };
 * if (getVersionLabel("bafya", artifacts) !== "4.0.0") throw new Error("CID resolves");
 * ```
 *
 * @example An unknown CID shows nothing
 * ```js
 * import { getVersionLabel } from "~/common/pages/version-upgrade.js";
 *
 * if (getVersionLabel("bafyunknown", {}) !== null) throw new Error("unknown CID hidden");
 * ```
 */
export function getVersionLabel(versionOrCid, artifacts) {
  if (!versionOrCid) return null;
  if (versionOrCid === "latest") {
    // The `latest` alias points at the most stable released artifact: never a
    // rolling nightly, but alpha/beta release candidates still qualify.
    return getLatestArtifact(artifacts, { excludeNightlies: true })?.version
      ?? "latest";
  }
  if (versionOrCid.startsWith("bafy")) {
    const artifact = Object.values(artifacts).find(
      ({ cid }) => cid === versionOrCid,
    );
    return artifact?.version ?? null;
  }
  return versionOrCid;
}

/** @param {Element} status */
function removeLoadingAnimation(status) {
  status.querySelectorAll(".ph-spinner").forEach((icon) => {
    icon.parentElement?.classList.add("hidden");

    setTimeout(() => {
      icon.parentElement?.classList.remove("animate-spin");
      icon.classList.remove("ph-spinner");
      icon.classList.add("ph-arrow-fat-lines-up");
    }, 500);
  });
}

/**
 * @param {Element} status
 * @param {{
 *   usesCid: boolean,
 *   isLatest: boolean,
 *   targetVersion: string | null,
 *   onUpgrade: (href: string) => void,
 * }} options
 */
function updateUpgradeLink(
  status,
  { usesCid, isLatest, targetVersion, onUpgrade },
) {
  status.querySelectorAll("[data-upgrade-link]").forEach((element) => {
    const a = /** @type {HTMLAnchorElement} */ (element);

    if (usesCid) a.setAttribute("href", "/latest/hash/");
    if (targetVersion) a.title = `Upgrade to v${targetVersion}`;

    if (!isLatest) {
      setTimeout(() => a.classList.remove("hidden"), 750);

      a.addEventListener("click", (event) => {
        if (
          event.metaKey || event.ctrlKey || event.shiftKey || event.altKey
        ) {
          return;
        }

        event.preventDefault();
        onUpgrade(a.href);
      });
    }
  });
}

////////////////////////////////////////////
// UPGRADE DIALOG
////////////////////////////////////////////

/**
 * @typedef {{ text: string, html?: string, breaking: boolean }} ChangelogItem
 * @typedef {{ version: string, items: ChangelogItem[] }} ChangelogEntry
 *
 * @typedef {Object} UpgradeContext
 * @property {string} currentVersion
 * @property {string | null} currentLabel
 * @property {string | null} targetLabel
 * @property {string} upgradeHref
 */

/** @type {HTMLDialogElement | null} */
let upgradeDialog = null;

/** @type {Promise<ChangelogEntry[]> | null} */
let changelogPromise = null;

function closeUpgradeDialog() {
  upgradeDialog?.close();
}

/**
 * @returns {HTMLDialogElement}
 */
function ensureUpgradeDialog() {
  if (upgradeDialog) return upgradeDialog;

  const dialog = document.createElement("dialog");
  dialog.id = "upgrade-dialog";
  dialog.className = "upgrade-dialog";
  dialog.setAttribute("aria-label", "Upgrade Diffuse");
  dialog.addEventListener("click", (event) => {
    if (event.target === dialog) dialog.close();
  });

  document.body.appendChild(dialog);
  upgradeDialog = dialog;

  return dialog;
}

/**
 * @param {unknown} value
 * @returns {value is ChangelogEntry}
 */
function isChangelogEntry(value) {
  return Boolean(
    value &&
      typeof value === "object" &&
      typeof Reflect.get(value, "version") === "string" &&
      Array.isArray(Reflect.get(value, "items")),
  );
}

/**
 * @param {unknown} data
 * @returns {ChangelogEntry[]}
 */
function changelogEntriesFrom(data) {
  if (Array.isArray(data)) return data.filter(isChangelogEntry);

  if (data && typeof data === "object") {
    const entries = Reflect.get(data, "entries");
    if (Array.isArray(entries)) return entries.filter(isChangelogEntry);
  }

  return [];
}

/**
 * @param {URL} url
 * @returns {Promise<ChangelogEntry[]>}
 */
async function fetchChangelog(url) {
  const response = await fetch(url, { cache: "no-cache" });
  if (!response.ok) throw new Error(`${response.status}`);
  return changelogEntriesFrom(await response.json());
}

/**
 * Load the changelog from the latest deployment, falling back to this
 * version's copy. Resolves to an empty list when neither is available.
 *
 * @returns {Promise<ChangelogEntry[]>}
 */
function loadChangelog() {
  if (changelogPromise) return changelogPromise;

  changelogPromise = fetchChangelog(
    new URL("/latest/changelog.json", location.origin),
  )
    .catch(() => fetchChangelog(new URL("changelog.json", document.baseURI)))
    .catch(() => []);

  return changelogPromise;
}

/**
 * @param {UpgradeContext} context
 */
function upgradeDialogFooter(context) {
  const current = context.currentLabel
    ? `v${context.currentLabel}`
    : "this version";

  return html`
    <footer class="upgrade-dialog__footer">
      <button
        type="button"
        class="button button--subtle"
        @click=${closeUpgradeDialog}
      >
        Stay on ${current}
      </button>
      <a class="button button--bg-accent" href=${context.upgradeHref}>
        Upgrade
      </a>
    </footer>
  `;
}

/**
 * @param {ChangelogItem} item
 */
function changelogItemContent(item) {
  return item.html ? unsafeHTML(item.html) : item.text;
}

/**
 * Open the upgrade dialog, show the changes since the current version, and let
 * the user confirm the upgrade.
 *
 * @param {{
 *   currentVersion: string,
 *   currentLabel: string | null,
 *   targetLabel: string | null,
 *   upgradeHref: string,
 * }} options
 */
async function openUpgradeDialog(options) {
  /** @type {UpgradeContext} */
  const context = { ...options };

  const dialog = ensureUpgradeDialog();

  render(
    html`
      <div class="upgrade-dialog__layout">
        <div class="upgrade-dialog__body">
          <p class="with-icon" style="font-size: var(--fs-sm)">
            <i class="ph-bold ph-spinner animate-spin"></i>
            Loading changes…
          </p>
        </div>
        ${upgradeDialogFooter(context)}
      </div>
    `,
    dialog,
  );

  if (!dialog.open) dialog.showModal();

  const entries = await loadChangelog();
  const changes = getChangelogBetween(
    entries,
    options.currentVersion,
    options.targetLabel,
  );
  const majorUpgrade = isMajorUpgrade(
    options.currentVersion,
    options.targetLabel,
  );

  const breaking = changes.flatMap((entry) =>
    entry.items.filter((item) => item.breaking)
  );

  const remaining = changes
    .map((entry) => ({
      ...entry,
      items: entry.items.filter((item) => !item.breaking),
    }))
    .filter((entry) => entry.items.length > 0);

  render(
    html`
      <div class="upgrade-dialog__layout">
        <div class="upgrade-dialog__body">
          ${breaking.length > 0
            ? html`
              <section class="upgrade-dialog__breaking">
                <h3>
                  <i class="ph-fill ph-warning"></i>
                  Breaking changes
                </h3>
                <ul>
                  ${breaking.map((item) => html`
                    <li>${changelogItemContent(item)}</li>
                  `)}
                </ul>
              </section>
            `
            : majorUpgrade
            ? html`
              <p class="upgrade-dialog__warning">
                <i class="ph-fill ph-warning"></i>
                <span>
                  This upgrade crosses a major version. Some things may work
                  differently, so review the changes before upgrading.
                </span>
              </p>
            `
            : null}

          ${remaining.length > 0
            ? remaining.map((entry) => html`
              <div class="upgrade-dialog__release">
                <h4>${entry.version}</h4>
                <ul>
                  ${entry.items.map((item) => html`
                    <li>${changelogItemContent(item)}</li>
                  `)}
                </ul>
              </div>
            `)
            : changes.length === 0
            ? html`
              <p class="upgrade-dialog__empty">
                No release notes are available for this upgrade yet.
              </p>
            `
            : null}
        </div>
        ${upgradeDialogFooter(context)}
      </div>
    `,
    dialog,
  );
}

const VERSION_STORAGE_KEY = "diffuse/last-version-used";

/**
 * Record the version of Diffuse currently in use, so later visits (and other
 * pages on the same origin) can tell which version the user last ran.
 *
 * @param {string} version
 */
function recordVersion(version) {
  try {
    localStorage.setItem(VERSION_STORAGE_KEY, version);
  } catch {
    // Storage can be unavailable (eg. private mode); recording is optional.
  }
}

/**
 * Hide the status links that only work on versioned artifact deployments, and
 * show the build-time version instead.
 */
function hideArtifactStatus() {
  document.querySelectorAll("#status a[data-artifacts-link]").forEach((el) => {
    el.classList.add("hidden");
  });

  document.querySelectorAll("#version").forEach((version) => {
    version.textContent = `v${version.getAttribute("data-fallback")}`;
  });
}

/**
 * Setup version upgrade (only works with `diffuse-artifacts` deployments)
 */
export async function versionUpgrade() {
  const isDiffuseDomain = document.location.hostname.endsWith("diffuse.sh");
  const versionOrCid =
    document.location.pathname.slice(1).split("/")[0]?.toLowerCase() ?? "";
  const usesCid = versionOrCid.startsWith("bafy");

  // Avoid probing for an artifact manifest on ordinary unversioned local dev
  // pages (e.g. `/dashboard/`). On `diffuse.sh` we always try, because `/` and
  // version aliases don't look like releases.
  const looksVersioned = /^(bafy|\d|latest$)/.test(versionOrCid);
  if (!isDiffuseDomain && !looksVersioned) {
    hideArtifactStatus();
    return;
  }

  const { default: artifacts } = await import(
    `${document.location.origin}/artifacts.json`,
    { with: { type: "json" } }
  ).catch(() => ({ default: {} }));

  // A non-empty artifact manifest means version upgrades are available. This
  // is what `diffuse.sh` provides, and it also enables the local
  // `deno task serve:upgrade` demo, which serves a versioned URL.
  const hasArtifacts = Object.keys(artifacts).length > 0;
  if (!isDiffuseDomain && !hasArtifacts) {
    hideArtifactStatus();
    return;
  }

  const currentIsStable = canParse(versionOrCid) &&
    !parseSemver(versionOrCid).prerelease?.length;
  const lastArtifact = getLatestArtifact(artifacts, {
    includePrerelease: !currentIsStable,
    // Nightlies are rolling builds and never upgrade candidates: a coerced
    // `4.x-nightly` (4.99.0-nightly) would otherwise outrank every release of
    // the same major and flag prerelease or CID pages as outdated, even
    // though the `/latest/` target never resolves to a nightly. The
    // `4.x-nightly` page itself is a non-semver slug, so checkIsLatest keeps
    // treating it as latest regardless.
    excludeNightlies: true,
  });
  const isLatest = checkIsLatest(versionOrCid, lastArtifact);
  const versionLabel = getVersionLabel(versionOrCid, artifacts);
  const targetVersion = lastArtifact?.version ?? null;

  document.querySelectorAll("#status").forEach((status) => {
    removeLoadingAnimation(status);
    updateUpgradeLink(status, {
      usesCid,
      isLatest,
      targetVersion,
      onUpgrade: (upgradeHref) => {
        void openUpgradeDialog({
          currentVersion: versionLabel ?? versionOrCid,
          currentLabel: versionLabel,
          targetLabel: targetVersion,
          upgradeHref,
        });
      },
    });
  });

  if (versionOrCid) recordVersion(versionOrCid);

  document.querySelectorAll("#version").forEach((version) => {
    if (versionLabel) version.textContent = `v${versionLabel}`;
  });
}
