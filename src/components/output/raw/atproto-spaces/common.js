/**
 * Pure helpers for the AT Protocol Spaces output.
 *
 * The output stores one record per item. `id` is the stable identity; the
 * record key is the id when it is already a valid AT Protocol record key and a
 * SHA-256 hash otherwise. Change detection uses a stable SHA-256 of the
 * normalized record, so a save only writes records that actually changed.
 */

import { sha256 } from "@noble/hashes/sha2.js";
import { bytesToHex, utf8ToBytes } from "@noble/hashes/utils.js";

import { bundle, byField, byUriScheme } from "~/common/bundles.js";
import { isEphemeral } from "~/common/ephemeral.js";

import {
  COLLECTIONS,
  PLAYLIST_ITEM_BUNDLE,
  TRACK_BUNDLE,
} from "./constants.js";

/** @typedef {keyof typeof COLLECTIONS} CollectionName */

/** Valid AT Protocol record keys: 1–512 ASCII characters, no slash. */
const RECORD_KEY = /^[A-Za-z0-9._~:-]{1,512}$/;

/**
 * Serialize a JSON value with object keys sorted, so equal records written in
 * a different order produce the same string (and therefore the same hash).
 *
 * `undefined` members are skipped like `JSON.stringify` would, and values JSON
 * cannot represent (functions, `NaN`, …) fall back to `null`.
 *
 * @param {unknown} value
 * @returns {string}
 *
 * @example Object key order does not matter
 * ```js
 * import { stableStringify } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * const a = stableStringify({ b: 1, a: 2 });
 * const b = stableStringify({ a: 2, b: 1 });
 *
 * if (a !== b) throw new Error("expected the same string for reordered keys");
 * if (a !== '{"a":2,"b":1}') throw new Error(`unexpected output: ${a}`);
 * ```
 *
 * @example Undefined members are skipped
 * ```js
 * import { stableStringify } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * const value = stableStringify({ a: 1, b: undefined });
 * if (value !== '{"a":1}') throw new Error(`unexpected output: ${value}`);
 * ```
 */
export function stableStringify(value) {
  if (value === null || typeof value !== "object") {
    return JSON.stringify(value) ?? "null";
  }

  if (Array.isArray(value)) {
    return `[${value.map((item) => stableStringify(item)).join(",")}]`;
  }

  /** @type {string[]} */
  const members = [];

  for (const key of Object.keys(value).sort()) {
    const member = /** @type {Record<string, unknown>} */ (value)[key];
    if (member === undefined) continue;
    members.push(`${JSON.stringify(key)}:${stableStringify(member)}`);
  }

  return `{${members.join(",")}}`;
}

/**
 * The record key for an item id.
 *
 * Ids that already satisfy the AT Protocol record-key syntax are used as-is, so
 * the stored rkeys stay readable. Ids with a slash (collaborator-scoped ids,
 * URIs) or other invalid characters become a stable lowercase SHA-256 hex key.
 *
 * @param {string} id
 * @returns {string}
 *
 * @example Keeps valid ids readable
 * ```js
 * import { recordKey } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * if (recordKey("3kbcq3p7ad42b") !== "3kbcq3p7ad42b") {
 *   throw new Error("expected a valid rkey to pass through");
 * }
 * ```
 *
 * @example Hashes invalid ids deterministically
 * ```js
 * import { recordKey } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * const a = recordKey("did:plc:alice/a");
 * const b = recordKey("did:plc:alice/a");
 *
 * if (a !== b) throw new Error("expected a stable rkey");
 * if (!/^[0-9a-f]{64}$/.test(a)) throw new Error(`unexpected rkey: ${a}`);
 * ```
 */
export function recordKey(id) {
  if (RECORD_KEY.test(id)) return id;
  return bytesToHex(sha256(utf8ToBytes(id)));
}

/**
 * A stable content hash of a record, used to decide whether it changed.
 *
 * SHA-256 over {@link stableStringify}. The hash is local-only; it never needs
 * to match a CID on the PDS.
 *
 * @param {Record<string, any>} record
 * @returns {string}
 *
 * @example Equal records with reordered keys hash equally
 * ```js
 * import { recordHash } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * if (recordHash({ b: 1, a: 2 }) !== recordHash({ a: 2, b: 1 })) {
 *   throw new Error("expected equal hashes");
 * }
 * if (recordHash({ a: 1 }) === recordHash({ a: 2 })) {
 *   throw new Error("expected different hashes");
 * }
 * ```
 */
export function recordHash(record) {
  return bytesToHex(sha256(utf8ToBytes(stableStringify(record))));
}

/**
 * Normalize a record before writing it to a Space.
 *
 * - Removes `undefined` top-level fields.
 * - Removes app-internal top-level `$…` fields such as `$owner`, `$sourceId`
 *   and `$ownerLabel`, which are added when remote playlist items are merged.
 * - Forces `$type` to the target collection NSID.
 *
 * Nested values, including union `$type` fields and byte arrays, are preserved.
 *
 * @param {Record<string, any>} record
 * @param {string} collection
 * @returns {Record<string, any>}
 *
 * @example Strips internal fields and sets the collection type
 * ```js
 * import { sanitizeRecord } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * const record = sanitizeRecord(
 *   { id: "a", $owner: "did:plc:alice", $type: "wrong", name: "x" },
 *   "sh.diffuse.output.facet",
 * );
 *
 * if ("$owner" in record) throw new Error("expected $owner to be stripped");
 * if (record.$type !== "sh.diffuse.output.facet") {
 *   throw new Error("expected the collection type");
 * }
 * if (record.name !== "x") throw new Error("expected ordinary fields to stay");
 * ```
 */
export function sanitizeRecord(record, collection) {
  /** @type {Record<string, any>} */
  const out = {};

  for (const [key, value] of Object.entries(record)) {
    if (value === undefined) continue;
    if (key !== "$type" && key.startsWith("$")) continue;
    out[key] = value;
  }

  out.$type = collection;
  return out;
}

/**
 * Whether a record should be omitted from the Space.
 *
 * Tracks and playlist items marked `ephemeral` are derived records and are
 * never persisted. Settings, including scrobbler sessions, are ordinary durable
 * data; encryption protects their `value` fields when it is enabled.
 *
 * @param {CollectionName} name
 * @param {Record<string, any>} value
 * @returns {boolean}
 *
 * @example Skips only ephemeral items
 * ```js
 * import { isSkippedRecord } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * if (!isSkippedRecord("tracks", { ephemeral: true })) {
 *   throw new Error("expected an ephemeral track to be skipped");
 * }
 * if (isSkippedRecord("tracks", { id: "a" })) {
 *   throw new Error("expected a durable track to be kept");
 * }
 * if (isSkippedRecord("settings", { key: "diffuse/supplement/last.fm/session" })) {
 *   throw new Error("expected settings to be durable");
 * }
 * ```
 */
export function isSkippedRecord(name, value) {
  if (name === "tracks" || name === "playlistItems") {
    return isEphemeral(value);
  }

  return false;
}

/**
 * Build the desired record map for a collection.
 *
 * Returns a map of record key to `{ record, hash }`. Duplicate ids keep the last
 * record. Items without a string `id` cannot be addressed and are skipped.
 *
 * @param {CollectionName} name
 * @param {any[]} values
 * @returns {Map<string, { record: Record<string, any>; hash: string }>}
 *
 * @example Skips ephemeral items and normalizes types
 * ```js
 * import { desiredRecords } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * const desired = desiredRecords("tracks", [
 *   { id: "a", uri: "https://example.com/a.mp3" },
 *   { id: "b", uri: "https://example.com/b.mp3", ephemeral: true },
 * ]);
 *
 * if (desired.size !== 1) throw new Error("expected one durable track");
 * const a = desired.get("a");
 * if (!a) throw new Error("expected track a");
 * if (a.record.$type !== "sh.diffuse.output.track") {
 *   throw new Error("expected the collection type");
 * }
 * ```
 */
export function desiredRecords(name, values) {
  const collection = COLLECTIONS[name];
  /** @type {Map<string, { record: Record<string, any>; hash: string }>} */
  const desired = new Map();

  for (const value of values ?? []) {
    if (!value || typeof value !== "object") continue;
    if (isSkippedRecord(name, value)) continue;
    if (typeof value.id !== "string" || value.id.length === 0) continue;

    const record = sanitizeRecord(value, collection);
    desired.set(recordKey(value.id), { record, hash: recordHash(record) });
  }

  return desired;
}

/**
 * Bundle playlist items by playlist name.
 *
 * @param {any[]} values
 * @returns {import("~/common/bundles.d.ts").Bundle<any>[]}
 *
 * @example Groups items and skips ephemeral ones
 * ```js
 * import { bundlePlaylistItems } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * const bundles = bundlePlaylistItems([
 *   { id: "a", playlist: "Mix" },
 *   { id: "b", playlist: "Mix", ephemeral: true },
 * ]);
 *
 * if (bundles.length !== 1) throw new Error("expected one playlist bundle");
 * if (bundles[0].items.length !== 1) throw new Error("expected the ephemeral item to be skipped");
 * ```
 */
export function bundlePlaylistItems(values) {
  return bundle(values ?? [], { by: byField("playlist"), skip: isEphemeral });
}

/**
 * Bundle tracks by URI scheme.
 *
 * @param {any[]} values
 * @returns {import("~/common/bundles.d.ts").Bundle<any>[]}
 *
 * @example Groups by scheme and skips ephemeral tracks
 * ```js
 * import { bundleTracks } from "~/components/output/raw/atproto-spaces/common.js";
 *
 * const bundles = bundleTracks([
 *   { id: "a", uri: "https://example.com/a.mp3" },
 *   { id: "b", uri: "s3://bucket/b.flac" },
 *   { id: "c", uri: "https://example.com/c.mp3", ephemeral: true },
 * ]);
 *
 * if (bundles.map((b) => b.key).join(",") !== "https,s3") {
 *   throw new Error(`unexpected bundles: ${bundles.map((b) => b.key)}`);
 * }
 * ```
 */
export function bundleTracks(values) {
  const scheme = byUriScheme();

  return bundle(values ?? [], {
    // Scheme-less URIs still need a home; otherwise a placeholder track would
    // silently disappear on save.
    by: (item) => scheme(item) ?? "misc",
    skip: isEphemeral,
  });
}

/**
 * The bundle record collection for a logical collection, if it is bundled.
 *
 * @param {CollectionName} name
 * @returns {string | undefined}
 */
export function bundleCollection(name) {
  if (name === "tracks") return TRACK_BUNDLE;
  if (name === "playlistItems") return PLAYLIST_ITEM_BUNDLE;
  return undefined;
}

/**
 * A stable hash of the plaintext items in a bundle.
 *
 * Items are sorted first so reordering a collection (for example, after a
 * merged shared-library read) does not look like a content change.
 *
 * @param {any[]} items
 * @returns {string}
 */
export function bundleHash(items) {
  const sorted = [...(items ?? [])].sort((a, b) => {
    const aid = typeof a?.id === "string" ? a.id : "";
    const bid = typeof b?.id === "string" ? b.id : "";
    if (aid !== bid) return aid < bid ? -1 : 1;

    const astr = stableStringify(a);
    const bstr = stableStringify(b);
    return astr < bstr ? -1 : astr > bstr ? 1 : 0;
  });

  return recordHash({ items: sorted });
}

/**
 * The CID of a record's `data` blob, if it has one.
 *
 * @param {Record<string, any>} record
 * @returns {string | undefined}
 */
export function extractBlobCid(record) {
  const data = record?.data;
  const cid = data?.ref?.$link ??
    (typeof data?.ref === "string" ? data.ref : undefined);
  return typeof cid === "string" ? cid : undefined;
}
