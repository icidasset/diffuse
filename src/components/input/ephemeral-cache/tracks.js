import * as IDB from "idb-keyval";

import { CACHE_KEY_PREFIX, SCHEME } from "./constants.js";

/**
 * @import {Track} from "~/definitions/types.d.ts"
 */

/**
 * Rebuild track records for the local files still in the ephemeral cache.
 *
 * The cache is the source of truth for these ephemeral records: they are
 * rebuilt on load and never stored by the output. The cache stores every
 * cached URI under its prefix, including offline copies of durable tracks.
 * Only `ephemeral+cache://` entries describe local files.
 *
 * @example Rebuilds only ephemeral cache tracks
 * ```js
 * import { cachedTracks } from "~/components/input/ephemeral-cache/tracks.js";
 *
 * const tracks = cachedTracks([
 *   "ephemeral+cache://bafyone",
 *   "https://example.com/cached.mp3",
 * ]);
 *
 * if (tracks.length !== 1) throw new Error("expected one track");
 * if (!tracks[0].ephemeral) throw new Error("expected an ephemeral track");
 * if (tracks[0].uri !== "ephemeral+cache://bafyone") {
 *   throw new Error("unexpected uri");
 * }
 * ```
 *
 * @param {string[]} uris
 * @returns {Track[]}
 */
export function cachedTracks(uris) {
  const now = new Date().toISOString();

  return uris
    .filter((uri) => uri.startsWith(`${SCHEME}://`))
    .map((uri) => /** @type {Track} */ ({
      $type: "sh.diffuse.output.track",
      id: uri,
      createdAt: now,
      updatedAt: now,
      ephemeral: true,
      uri,
    }));
}

/**
 * Load the ephemeral track records for the local files currently in the cache.
 *
 * @returns {Promise<Track[]>}
 */
export async function loadCachedTracks() {
  const keys = /** @type {string[]} */ (
    (await IDB.keys()).filter((key) =>
      typeof key === "string" && key.startsWith(CACHE_KEY_PREFIX)
    )
  );

  return cachedTracks(keys.map((key) => key.slice(CACHE_KEY_PREFIX.length)));
}
