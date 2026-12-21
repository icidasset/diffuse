/**
 * Per-account suppression of records in a shared library.
 *
 * A member cannot delete another member's record: space records live in their
 * author's repo, and only that author's session may delete them. What "delete"
 * means for a foreign item is therefore "remove it from my view". That hide is
 * stored as a record in the account's own repo inside the shared space, so it
 * follows the account across devices, and deleting that record restores the
 * item.
 *
 * Suppressions are keyed by the item's stable identity:
 *
 * - records (facets, collaborations): `repo|collection|rkey`
 * - tracks: `repo|collection|uri:<track uri>`
 * - audio files: `repo|sh.diffuse.output.audioFile|rkey:<rkey>`; track
 *   entries pointing at an audio file resolve to the same key so hiding a file
 *   also hides its track view
 * - playlist items: `repo|collection|id:<item id>`
 *
 * The record key is a hash of that key, so hiding the same item twice updates
 * one record instead of stacking duplicates.
 */

import { sha256 } from "@noble/hashes/sha2.js";
import { utf8 } from "iso-base/utf8";

import { AUDIO_FILE_COLLECTION, COLLECTIONS } from "./constants.js";
import { base32Encode } from "./crypto.js";
import { parseFileURI } from "./files.js";

/**
 * The stable identity of a foreign item, or `null` when it cannot be derived.
 *
 * Records and playlist items key on their `id`, which is namespaced with the
 * author's repo when merged (so it survives an app that drops the `$repo` tag).
 * Tracks key on `uri` plus the repo, because two members may add the same track;
 * track entries pointing at an audio file share the audio file's key.
 *
 * @param {string} name Collection name.
 * @param {any} value Record or bundle item, carrying `$repo` when foreign.
 * @returns {string | null}
 *
 * @example Keys records by their namespaced id
 * ```js
 * import { suppressionKey } from "~/components/output/raw/atproto-spaces/hidden.js";
 *
 * const key = suppressionKey("facets", { $repo: "did:plc:a", id: "did:plc:a/f1" });
 * if (key !== `sh.diffuse.output.facet|id:did:plc:a/f1`) {
 *   throw new Error(`unexpected key: ${key}`);
 * }
 * ```
 */
export function suppressionKey(name, value) {
  if (name === "tracks") {
    const repo = value?.$repo;
    const uri = value?.uri;
    if (typeof repo !== "string" || typeof uri !== "string") return null;

    const file = parseFileURI(uri);
    if (file && file.repo === repo) {
      return audioFileSuppressionKey(repo, file.rkey);
    }

    return `${repo}|${COLLECTIONS.tracks}|uri:${uri}`;
  }

  const id = value?.id;
  return typeof id === "string"
    ? `${
      COLLECTIONS[
        /** @type {keyof typeof COLLECTIONS} */ (name)
      ]
    }|id:${id}`
    : null;
}

/**
 * Stable identity of an audio file owned by a space member.
 *
 * @param {string} repo
 * @param {string} rkey
 * @returns {string}
 */
export function audioFileSuppressionKey(repo, rkey) {
  return `${repo}|${AUDIO_FILE_COLLECTION}|rkey:${rkey}`;
}

/**
 * Whether a suppression key identifies an audio file.
 *
 * @param {string} key
 * @returns {boolean}
 */
export function isAudioFileSuppressionKey(key) {
  return typeof key === "string" &&
    key.includes(`|${AUDIO_FILE_COLLECTION}|rkey:`);
}

/**
 * The record key for a suppression.
 *
 * @param {string} key
 * @returns {string}
 */
export function suppressionRkey(key) {
  return base32Encode(sha256(utf8.decode(key))).toLowerCase();
}

/**
 * A readable label for a hidden item, stored at hide time so the restore list
 * does not have to fetch the (possibly inaccessible) record again.
 *
 * @param {string} name
 * @param {any} value
 * @returns {string}
 */
export function suppressionLabel(name, value) {
  /** @type {(string | null | undefined)[]} */
  let candidates;

  if (name === "tracks") {
    candidates = [
      value.artist && value.title ? `${value.artist} — ${value.title}` : null,
      value.title,
      value.uri,
    ];
  } else if (name === "playlistItems") {
    candidates = [value.playlist, value.id];
  } else {
    candidates = [value.name, value.title, value.id];
  }

  const label = candidates.find((candidate) =>
    typeof candidate === "string" && candidate.length > 0
  );

  return label ?? suppressionKey(name, value) ?? "Hidden item";
}
