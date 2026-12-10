import { ostiary, rpc } from "~/common/worker.js";

/**
 * @import {Actions} from "@specs/components/artwork/types.d.ts"
 */

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

const LASTFM_API_URL = "https://ws.audioscrobbler.com/2.0/";
const LASTFM_API_KEY = "4f0fe85b67baef8bb7d008a8754a95e5";

/**
 * Time budget for this provider's own HTTP requests. Once exceeded, in-flight
 * fetches are aborted so a slow/cancelled request doesn't keep occupying server
 * resources (and hold up the caller).
 */
const PROVIDER_TIMEOUT_MS = 60_000;

/**
 * Last.fm answers `error 33` ("Pro Required") when the API key's owner has no
 * active Pro subscription. That won't change for the lifetime of this worker,
 * so stop asking after seeing it — a reload picks up a new key/subscription.
 */
let disabled = false;

/**
 * @type {Actions['get']}
 */
export async function get(track) {
  if (disabled) return null;
  if (!navigator.onLine) return null;

  const artist = track.tags?.artist;
  const album = track.tags?.album;
  if (!artist || !album) return null;

  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), PROVIDER_TIMEOUT_MS);
  const signal = controller.signal;

  try {
    const url = new URL(LASTFM_API_URL);
    url.search = new URLSearchParams({
      method: "album.getinfo",
      artist,
      album,
      api_key: LASTFM_API_KEY,
      format: "json",
    }).toString();

    const info = await fetch(url, { signal }).then((r) => r.json());

    // Last.fm reports failures (unknown album, rate limit, unusable key) as
    // an `{ error, message }` payload with no album data. Treat those as
    // "no artwork" so the provider chain moves on instead of crashing.
    if (info?.error) {
      if (info.error === 33) disabled = true;
      return null;
    }

    return await findCover(info?.album?.image, signal);
  } finally {
    clearTimeout(timer);
  }
}

////////////////////////////////////////////
// ⚡️
////////////////////////////////////////////

ostiary((context) => {
  rpc(context, { get });
});

////////////////////////////////////////////
// 🛠️
////////////////////////////////////////////

/**
 * @param {{ "#text"?: string }[] | undefined} images Last.fm orders these
 *   smallest → largest.
 * @param {AbortSignal} signal
 * @returns {Promise<Uint8Array | null>}
 */
async function findCover(images, signal) {
  for (let i = (images?.length ?? 0) - 1; i >= 0; i--) {
    const url = images?.[i]?.["#text"];
    if (!url) continue;

    try {
      const response = await fetch(url, { signal });

      // Error pages and rate-limit responses must not be treated as artwork —
      // undecodable bytes would get cached and rendered as a broken image
      // forever.
      if (!response.ok) continue;
      if (!response.headers.get("content-type")?.startsWith("image/")) {
        continue;
      }

      return new Uint8Array(await response.arrayBuffer());
    } catch (error) {
      // Try the next (smaller) size, but let an abort take down the whole
      // provider call so the caller's timeout/circuit breaker still applies.
      if (signal.aborted) throw error;
    }
  }

  return null;
}
