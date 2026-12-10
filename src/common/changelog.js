import { canParse, greaterThan, parse as parseSemver } from "@std/semver";

/**
 * @typedef {Object} ChangelogItem
 * @property {string} text - The change, as Markdown, without the breaking marker.
 * @property {boolean} breaking - Whether the change is marked as breaking.
 *
 * @typedef {Object} ChangelogEntry
 * @property {string} version - Release version, e.g. `4.0.0`.
 * @property {ChangelogItem[]} items - Changes in this release, in file order.
 * @property {boolean} [breaking] - Whether any item in this release is breaking.
 */

/**
 * Matches a release heading, e.g. `## 4.0.0`. The leading hash of the document
 * title (`# Changelog`) is intentionally not a release heading.
 */
const RELEASE_HEADING = /^##\s+([^\s#].*?)\s*$/;

/** Matches a section heading inside a release, e.g. `### Breaking changes`. */
const SECTION_HEADING = /^#{3,}\s+(.+?)\s*$/;

/** Matches a list item, e.g. `- Added a thing.` */
const LIST_ITEM = /^\s{0,3}[-*+]\s+(.+)$/;

/**
 * Markers that flag a single item as breaking. Both `**Breaking:** ...` and a
 * plain `Breaking: ...` are accepted, with optional "change"/"changes".
 */
const BREAKING_MARKERS = [
  /^\*\*breaking(?:\s+changes?)?:?\*\*:?\s*/i,
  /^breaking(?:\s+changes?)?:?\s*/i,
];

/**
 * @param {string} text
 * @returns {{ text: string, breaking: boolean }}
 */
function takeBreakingMarker(text) {
  for (const marker of BREAKING_MARKERS) {
    if (marker.test(text)) {
      return { text: text.replace(marker, "").trim(), breaking: true };
    }
  }

  return { text, breaking: false };
}

/**
 * Parse `CHANGELOG.md` into structured, newest-first release entries.
 *
 * Conventions:
 * - `## <version>` starts a release.
 * - `- ...` lines are changes. Indented/wrapped lines continue the previous
 *   change, and plain paragraphs count as changes too.
 * - `### Breaking changes` flags every following item in that section as
 *   breaking, until the next section heading.
 * - An individual item can also be flagged with `**Breaking:**` (the marker is
 *   removed from the resulting text).
 *
 * @param {string} markdown
 * @returns {ChangelogEntry[]}
 *
 * @example Parses releases and list items, newest first
 * ```js
 * import { parseChangelog } from "~/common/changelog.js";
 *
 * const entries = parseChangelog([
 *   "# Changelog",
 *   "",
 *   "## 4.0.0",
 *   "",
 *   "- Added a thing.",
 *   "- Fixed another thing.",
 *   "",
 *   "## 3.5.0",
 *   "",
 *   "- An older change.",
 * ].join("\n"));
 *
 * if (entries.length !== 2) throw new Error("expected two releases");
 * if (entries[0].version !== "4.0.0") throw new Error("expected newest release first");
 * if (entries[0].items.length !== 2) throw new Error("expected two changes");
 * if (entries[0].items[1].text !== "Fixed another thing.") {
 *   throw new Error("expected list items to be parsed");
 * }
 * ```
 *
 * @example Joins wrapped list items and keeps paragraphs
 * ```js
 * import { parseChangelog } from "~/common/changelog.js";
 *
 * const entries = parseChangelog([
 *   "## 4.0.0",
 *   "",
 *   "- A change that",
 *   "  wraps onto another line.",
 *   "",
 *   "A standalone paragraph.",
 * ].join("\n"));
 *
 * if (entries[0].items.length !== 2) throw new Error("expected two changes");
 * if (entries[0].items[0].text !== "A change that wraps onto another line.") {
 *   throw new Error("expected wrapped lines to be joined");
 * }
 * if (entries[0].items[1].text !== "A standalone paragraph.") {
 *   throw new Error("expected paragraphs to be parsed");
 * }
 * ```
 *
 * @example Recognises breaking sections and inline breaking markers
 * ```js
 * import { parseChangelog } from "~/common/changelog.js";
 *
 * const entries = parseChangelog([
 *   "## 4.0.0",
 *   "",
 *   "### Breaking changes",
 *   "",
 *   "- Removed BTFS.",
 *   "",
 *   "### Other",
 *   "",
 *   "- Added folders.",
 *   "- **Breaking:** Changed the data format.",
 * ].join("\n"));
 *
 * const items = entries[0].items;
 * if (!items[0].breaking) throw new Error("section items should be breaking");
 * if (items[1].breaking) throw new Error("items outside the section should not be breaking");
 * if (!items[2].breaking) throw new Error("inline marker should be breaking");
 * if (items[2].text !== "Changed the data format.") {
 *   throw new Error("expected the inline marker to be stripped");
 * }
 * if (!entries[0].breaking) throw new Error("release should report breaking changes");
 * ```
 */
export function parseChangelog(markdown) {
  /** @type {ChangelogEntry[]} */
  const entries = [];

  /** @type {ChangelogEntry | null} */
  let entry = null;

  /** @type {{ text: string, breaking: boolean } | null} */
  let current = null;

  let breakingSection = false;

  const flush = () => {
    if (!entry || !current) return;

    const item = current;
    current = null;

    const raw = item.text.trim();
    if (!raw) return;

    const marked = takeBreakingMarker(raw);
    entry.items.push({
      text: marked.text || raw,
      breaking: item.breaking || marked.breaking,
    });
  };

  const lines = markdown.replace(/\r\n?/g, "\n").split("\n");

  for (const rawLine of lines) {
    const line = rawLine.trimEnd();

    const releaseMatch = RELEASE_HEADING.exec(line);
    if (releaseMatch) {
      flush();
      entry = { version: releaseMatch[1].trim(), items: [], breaking: false };
      entries.push(entry);
      breakingSection = false;
      continue;
    }

    if (!entry) continue;

    const sectionMatch = SECTION_HEADING.exec(line);
    if (sectionMatch) {
      flush();
      breakingSection = /breaking/i.test(sectionMatch[1]);
      continue;
    }

    if (!line.trim()) {
      flush();
      continue;
    }

    const itemMatch = LIST_ITEM.exec(line);
    if (itemMatch) {
      flush();
      current = { text: itemMatch[1], breaking: breakingSection };
      continue;
    }

    if (current) {
      current.text += ` ${line.trim()}`;
    } else {
      current = { text: line.trim(), breaking: breakingSection };
    }
  }

  flush();

  return entries
    .filter((item) => item.items.length > 0)
    .map((item) => ({
      ...item,
      breaking: item.items.some((change) => change.breaking),
    }));
}

/**
 * Select the changelog entries that belong to an upgrade from one version to
 * another. Returns entries in the input order (newest first).
 *
 * When the target is a prerelease and the current version belongs to an older
 * release line, the target's base version is used as the upper bound. This
 * includes the release notes for the upcoming stable version (e.g. going from
 * `3.5.0` to `4.0.0-alpha.7` shows the `4.0.0` notes). Moving within the same
 * prerelease line (e.g. `4.0.0-alpha.7` to `4.0.0-alpha.8`) only includes the
 * target itself, not the unreleased `4.0.0` notes. When the current version
 * can't be parsed (e.g. an unknown CID), only entries up to the target are
 * returned.
 *
 * @param {ChangelogEntry[]} entries
 * @param {string | null | undefined} fromVersion
 * @param {string | null | undefined} toVersion
 * @returns {ChangelogEntry[]}
 *
 * @example Includes releases after the current version up to the target
 * ```js
 * import { getChangelogBetween } from "~/common/changelog.js";
 *
 * const entries = [
 *   { version: "4.1.0", items: [], breaking: false },
 *   { version: "4.0.0", items: [], breaking: false },
 *   { version: "3.5.0", items: [], breaking: false },
 * ];
 *
 * const changes = getChangelogBetween(entries, "3.5.0", "4.0.0");
 * if (changes.length !== 1) throw new Error("expected one release");
 * if (changes[0].version !== "4.0.0") throw new Error("expected 4.0.0");
 * ```
 *
 * @example Prerelease targets include their base version's notes when entering a new release line
 * ```js
 * import { getChangelogBetween } from "~/common/changelog.js";
 *
 * const entries = [
 *   { version: "4.0.0", items: [], breaking: false },
 *   { version: "3.5.0", items: [], breaking: false },
 * ];
 *
 * const changes = getChangelogBetween(entries, "3.5.0", "4.0.0-alpha.7");
 * if (changes.length !== 1 || changes[0].version !== "4.0.0") {
 *   throw new Error("expected the 4.0.0 release notes");
 * }
 * ```
 *
 * @example Prerelease-to-prerelease upgrades exclude the base release notes
 * ```js
 * import { getChangelogBetween } from "~/common/changelog.js";
 *
 * const entries = [
 *   { version: "4.0.0-alpha.8", items: [], breaking: false },
 *   { version: "4.0.0", items: [], breaking: false },
 *   { version: "4.0.0-alpha.7", items: [], breaking: false },
 * ];
 *
 * const changes = getChangelogBetween(
 *   entries,
 *   "4.0.0-alpha.7",
 *   "4.0.0-alpha.8",
 * );
 * if (changes.length !== 1 || changes[0].version !== "4.0.0-alpha.8") {
 *   throw new Error("expected only the alpha.8 release notes");
 * }
 * ```
 *
 * @example Unknown current versions show every entry up to the target
 * ```js
 * import { getChangelogBetween } from "~/common/changelog.js";
 *
 * const entries = [
 *   { version: "4.1.0", items: [], breaking: false },
 *   { version: "4.0.0", items: [], breaking: false },
 * ];
 *
 * const changes = getChangelogBetween(entries, "bafyunknown", "4.1.0");
 * if (changes.length !== 2) throw new Error("expected all entries");
 * ```
 *
 * @example Unparseable targets return nothing
 * ```js
 * import { getChangelogBetween } from "~/common/changelog.js";
 *
 * const entries = [{ version: "4.0.0", items: [], breaking: false }];
 * if (getChangelogBetween(entries, "3.5.0", "some-branch").length) {
 *   throw new Error("expected no entries");
 * }
 * ```
 */
export function getChangelogBetween(entries, fromVersion, toVersion) {
  if (!toVersion || !canParse(toVersion)) return [];

  const target = parseSemver(toVersion);
  const targetBase = parseSemver(
    `${target.major}.${target.minor}.${target.patch}`,
  );
  const from = fromVersion && canParse(fromVersion)
    ? parseSemver(fromVersion)
    : null;

  const sameReleaseLine = from !== null &&
    from.major === target.major &&
    from.minor === target.minor &&
    from.patch === target.patch;

  // Within the same prerelease line (e.g. alpha.7 → alpha.8), don't show the
  // base release (4.0.0) until it actually exists. When entering a new release
  // line from an older version, include the base release's notes.
  const upperBound = target.prerelease?.length && (!from || sameReleaseLine)
    ? target
    : targetBase;

  return entries.filter((entry) => {
    if (!canParse(entry.version)) return false;

    const version = parseSemver(entry.version);
    if (from && !greaterThan(version, from)) return false;
    return !greaterThan(version, upperBound);
  });
}

/**
 * Whether upgrading from one version to another crosses a major version.
 *
 * @param {string | null | undefined} fromVersion
 * @param {string | null | undefined} toVersion
 * @returns {boolean}
 *
 * @example Major version boundaries
 * ```js
 * import { isMajorUpgrade } from "~/common/changelog.js";
 *
 * if (!isMajorUpgrade("3.5.0", "4.0.0")) throw new Error("3.x to 4.x is major");
 * if (isMajorUpgrade("4.0.0-alpha.1", "4.0.0")) throw new Error("a stable release is not major");
 * if (isMajorUpgrade("4.0.0", "4.1.0")) throw new Error("a minor bump is not major");
 * ```
 *
 * @example Unparseable versions are not major upgrades
 * ```js
 * import { isMajorUpgrade } from "~/common/changelog.js";
 *
 * if (isMajorUpgrade("bafyunknown", "4.0.0")) throw new Error("unknown versions can't be compared");
 * if (isMajorUpgrade("3.5.0", null)) throw new Error("missing targets can't be compared");
 * ```
 */
export function isMajorUpgrade(fromVersion, toVersion) {
  if (!fromVersion || !toVersion) return false;
  if (!canParse(fromVersion) || !canParse(toVersion)) return false;

  return parseSemver(toVersion).major > parseSemver(fromVersion).major;
}
