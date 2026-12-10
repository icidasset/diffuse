import { ostiary, rpc } from "~/common/worker.js";

/**
 * @import {Actions} from "@specs/components/artwork/types.d.ts"
 */

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * Time budget for this provider's own HTTP requests. Once exceeded, in-flight
 * fetches are aborted so a slow/cancelled request doesn't keep occupying server
 * resources (and hold up the caller).
 */
const PROVIDER_TIMEOUT_MS = 60_000;

/**
 * The Search API is keyless but rate-limited (roughly 20 calls per minute),
 * so only ask for as many results as we need to find the album.
 */
const MAX_RESULTS = 10;

/**
 * @type {Actions['get']}
 */
export async function get(track) {
  if (!navigator.onLine) return null;

  const artist = track.tags?.artist;
  const album = track.tags?.album;
  if (!artist || !album) return null;

  const controller = new AbortController();
  const timer = setTimeout(() => controller.abort(), PROVIDER_TIMEOUT_MS);
  const signal = controller.signal;

  try {
    const artworkUrl = await search({ artist, album, signal });
    if (!artworkUrl) return null;
    return await fetchCover(artworkUrl, signal);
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
 * Apple's album search ranks poorly (it misses even well-known albums), but a
 * song result carries its album (`collectionName`) and artwork, and matching
 * "<artist> <album>" against songs works reliably.
 *
 * @param {{ artist: string; album: string; signal: AbortSignal }} args
 * @returns {Promise<string | null>}
 */
async function search({ artist, album, signal }) {
  const url = new URL("https://itunes.apple.com/search");
  url.search = new URLSearchParams({
    term: `${artist} ${album}`,
    media: "music",
    entity: "song",
    country: "US",
    limit: String(MAX_RESULTS),
  }).toString();

  const data = await fetch(url, { signal }).then((r) => r.json());
  const results = Array.isArray(data?.results) ? data.results : [];

  const wantedArtist = normalize(artist);
  const wantedAlbum = normalize(album);

  for (const result of results) {
    const resultArtist = normalize(String(result?.artistName ?? ""));
    const resultAlbum = normalize(String(result?.collectionName ?? ""));

    if (!artistsMatch(wantedArtist, resultArtist)) continue;
    if (!albumsMatch(wantedAlbum, resultAlbum)) continue;

    const artworkUrl = result?.artworkUrl100;
    if (!artworkUrl) continue;

    // The API only returns 100x100 URLs; the same asset is available at any
    // size (e.g. 600x600bb), so swap it before downloading.
    return String(artworkUrl).replace("100x100bb", "600x600bb");
  }

  return null;
}

/**
 * @param {string} url
 * @param {AbortSignal} signal
 * @returns {Promise<Uint8Array | null>}
 */
async function fetchCover(url, signal) {
  const response = await fetch(url, { signal });

  // Error pages and rate-limit responses must not be treated as artwork —
  // undecodable bytes would get cached and rendered as a broken image forever.
  if (!response.ok) return null;
  if (!response.headers.get("content-type")?.startsWith("image/")) return null;

  return new Uint8Array(await response.arrayBuffer());
}

/**
 * @param {string} value
 */
function normalize(value) {
  return value
    .normalize("NFKD")
    .replace(/[\u0300-\u036f]/g, "")
    .toLowerCase()
    .replace(/&/g, " and ")
    .replace(/[^a-z0-9]+/g, " ")
    .trim()
    .replace(/^the /, "");
}

/**
 * Album editions append "Remastered", "Deluxe Edition", etc. so an exact
 * match is too strict, but a shared prefix would over-trim.
 * @param {string} want
 * @param {string} got
 */
function albumsMatch(want, got) {
  return got === want || got.startsWith(`${want} `) ||
    want.startsWith(`${got} `);
}

/**
 * Accept featured-artist variants ("Daft Punk feat. …"), but not a different
 * artist merely containing the wanted name.
 * @param {string} want
 * @param {string} got
 */
function artistsMatch(want, got) {
  return got === want || got.startsWith(`${want} `);
}
