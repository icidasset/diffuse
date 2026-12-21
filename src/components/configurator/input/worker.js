import * as IDB from "idb-keyval";
import * as URI from "fast-uri";
import * as Cid from "~/common/cid.js";

import {
  CACHE_KEY_PREFIX,
  SCHEME as CACHE_SCHEME,
} from "~/components/input/ephemeral-cache/constants.js";

import { groupTracksPerScheme, groupUrisPerScheme } from "~/common/utils.js";
import { ostiary, rpc, workerProxy } from "~/common/worker.js";

/**
 * @import {Track} from "~/definitions/types.d.ts";
 * @import {GroupConsult, InputActions, ResolvedUri} from "@specs/components/input/types.d.ts"
 * @import {ActionsWithTunnel, ProxiedActions} from "~/common/worker.d.ts"
 * @import {Actions} from "@specs/components/configurator/input/types.d.ts"
 */

////////////////////////////////////////////
// INPUT ACTIONS
////////////////////////////////////////////

/**
 * @type {ActionsWithTunnel<Actions>['artwork']}
 */
export async function artwork({ data, ports }) {
  const uri = data;
  const scheme = uri.split(":", 1)[0];
  const input = grabInput(scheme, ports);
  if (!input) return null;

  return await input.artwork(uri);
}

/**
 * @type {ActionsWithTunnel<Actions>['consult']}
 */
export async function consult({ data, ports }) {
  const fileUriOrScheme = data;
  const scheme = fileUriOrScheme.includes(":")
    ? URI.parse(fileUriOrScheme).scheme || fileUriOrScheme
    : fileUriOrScheme;

  const input = grabInput(scheme, ports);

  if (!input) {
    return { supported: false, reason: "Unsupported scheme" };
  }

  return await input.consult(fileUriOrScheme);
}

/**
 * @type {ActionsWithTunnel<Actions>['detach']}
 */
export async function detach({ data, ports }) {
  const currentTracks = data.tracks;
  const groups = groupTracks(currentTracks, ports);
  const fileUriOrScheme = data.fileUriOrScheme;
  const scheme = fileUriOrScheme.includes(":")
    ? URI.parse(fileUriOrScheme).scheme || fileUriOrScheme
    : fileUriOrScheme;

  const promises = Object.entries(groups).map(
    async ([groupScheme, tracksGroup]) => {
      const input = grabInput(groupScheme, ports);
      if (!input || tracksGroup.length === 0) return tracksGroup;
      if (groupScheme !== scheme) return tracksGroup;

      return await input.detach({
        fileUriOrScheme,
        tracks: tracksGroup,
      });
    },
  );

  const nested = await Promise.all(promises);
  const tracks = nested.flat(1);

  return tracks;
}

/**
 * @type {ActionsWithTunnel<Actions>['groupConsult']}
 */
export async function groupConsult({ data, ports }) {
  const uris = data;
  const groups = groupUrisPerScheme(uris);

  /** @type {GroupConsult[]} */
  const consultations = await Promise.all(
    Object.keys(groups).map(async (scheme) => {
      const input = grabInput(scheme, ports);

      if (!input) {
        return {
          [scheme]: {
            available: "no",
            reason: "Unsupported scheme",
            scheme,
            uris: groups[scheme] ?? [],
          },
        };
      }

      return await input.groupConsult(groups[scheme] ?? []);
    }),
  );

  return consultations.reduce((acc, c) => {
    return Object.assign(acc, c);
  }, {});
}

/**
 * @type {ActionsWithTunnel<Actions>['list']}
 */
export async function list({ data, ports }) {
  const tracks = data;
  const uris = tracks.map((/** @type {Track} */ t) => t.uri);

  /** @type {Map<string, Track>} */
  const tracksByUri = new Map(
    tracks.map((/** @type {Track} */ t) => [t.uri, t]),
  );

  const groups = await groupConsult({ data: uris, ports });

  const promises = Object.values(groups).map(
    async ({ available, scheme, uris }) => {
      const groupTracks = uris
        .map((uri) => tracksByUri.get(uri))
        .filter((/** @type {Track | undefined} */ t) => t !== undefined);

      if (!available) return groupTracks;

      const input = grabInput(scheme, ports);
      if (!input) return groupTracks;
      return await input.list(groupTracks);
    },
  );

  const nested = await Promise.all(promises);
  return nested.flat(1);
}

/**
 * @type {ActionsWithTunnel<Actions>['resolve']}
 */
export async function resolve({ data, ports }) {
  const uri = data.uri;

  const cachedBlob = await readCachedBlob(uri);
  if (cachedBlob) return cachedResolution(uri, cachedBlob);

  const resolved = await resolveWithInput(data, ports);
  if (!resolved) return resolved;

  if (
    data.method !== "HEAD" &&
    "url" in resolved &&
    resolved.cacheRequired &&
    !resolved.url.startsWith("blob:")
  ) {
    const blob = await downloadIntoCache(uri, resolved);
    if (blob) return cachedResolution(uri, blob);
  }

  return resolved;
}

/**
 * @param {{ method?: string; uri: string }} data
 * @param {Record<string, MessagePort>} ports
 * @returns {Promise<ResolvedUri>}
 */
async function resolveWithInput(data, ports) {
  const scheme = data.uri.split(":", 1)[0];
  const input = grabInput(scheme, ports);
  if (!input) return undefined;

  return await input.resolve(data);
}

////////////////////////////////////////////
// ADDITIONAL ACTIONS
////////////////////////////////////////////

/**
 * Time budget for downloading a file into the offline cache. Generous because
 * these are full audio files, possibly over slow links — but bounded so a peer
 * that goes unreachable mid-download (e.g. a laptop that sleeps or roams while
 * connected over Tailscale) can't leave a request pending forever while
 * holding one of the browser's few connections to that origin.
 */
const CACHE_FETCH_TIMEOUT_MS = 5 * 60_000;

/** @type {Map<string, string>} */
const blobUrls = new Map();

/** @type {Map<string, Promise<Blob | null>>} */
const cacheDownloads = new Map();

/**
 * @param {string} uri
 * @returns {Promise<Blob | null>}
 */
async function readCachedBlob(uri) {
  const blob = /** @type {Blob | undefined} */ (
    await IDB.get(CACHE_KEY_PREFIX + uri)
  );
  return blob ?? null;
}

/**
 * @param {string} uri
 * @param {Blob} blob
 * @returns {ResolvedUri}
 */
function cachedResolution(uri, blob) {
  let url = blobUrls.get(uri);
  if (!url) {
    url = URL.createObjectURL(blob);
    blobUrls.set(uri, url);
  }

  return {
    url,
    expiresAt: Infinity,
    ...(blob.type ? { mimeType: blob.type } : {}),
    size: blob.size,
  };
}

/** @param {string} uri */
function revokeCachedBlobURL(uri) {
  const url = blobUrls.get(uri);
  if (!url) return;
  URL.revokeObjectURL(url);
  blobUrls.delete(uri);
}

/**
 * @param {Blob} blob
 * @param {string} [mimeType]
 * @returns {Blob}
 */
function withMimeType(blob, mimeType) {
  if (!mimeType || blob.type === mimeType) return blob;
  if (blob.type && blob.type !== "application/octet-stream") return blob;
  return new Blob([blob], { type: mimeType });
}

/**
 * Fetch a resolved URL once and store its Blob in the cache.
 *
 * @param {string} uri
 * @param {{ url: string; mimeType?: string }} resolved
 * @returns {Promise<Blob | null>}
 */
function downloadIntoCache(uri, resolved) {
  const pending = cacheDownloads.get(uri);
  if (pending) return pending;

  const download = (async () => {
    const controller = new AbortController();
    const timeoutId = setTimeout(
      () => controller.abort(),
      CACHE_FETCH_TIMEOUT_MS,
    );

    let response;
    try {
      response = await fetch(resolved.url, { signal: controller.signal });
    } finally {
      clearTimeout(timeoutId);
    }

    if (!response.ok) return null;

    const blob = withMimeType(await response.blob(), resolved.mimeType);
    if (blob.size === 0) return null;

    await IDB.set(CACHE_KEY_PREFIX + uri, blob);
    revokeCachedBlobURL(uri);
    return blob;
  })().catch(() => null).finally(() => {
    cacheDownloads.delete(uri);
  });

  cacheDownloads.set(uri, download);
  return download;
}

/**
 * @type {ActionsWithTunnel<Actions>['cache']}
 */
export async function cache({ data, ports }) {
  const uris = data;

  await Promise.all(uris.map(async (uri) => {
    try {
      if (await readCachedBlob(uri)) return;

      const resolved = await resolveWithInput({ uri }, ports);
      if (!resolved || !("url" in resolved)) return;

      await downloadIntoCache(uri, resolved);
    } catch {
      // Unreachable source / aborted download: skip this uri and keep
      // caching the rest rather than failing the whole batch.
    }
  }));
}

/**
 * @type {ActionsWithTunnel<Actions>['listCached']}
 */
export async function listCached() {
  const keys = /** @type {string[]} */ (await IDB.keys());
  return keys
    .filter((k) => k.startsWith(CACHE_KEY_PREFIX))
    .map((k) => k.slice(CACHE_KEY_PREFIX.length));
}

/**
 * @type {ActionsWithTunnel<Actions>['removeFromCache']}
 */
export async function removeFromCache({ data }) {
  const uris = data;

  await Promise.all(uris.map(async (uri) => {
    revokeCachedBlobURL(uri);
    await IDB.del(CACHE_KEY_PREFIX + uri);
  }));
}

/**
 * @type {ActionsWithTunnel<Actions>['copyCachedBlobs']}
 */
export async function copyCachedBlobs({ data }) {
  await Promise.all(data.map(async ({ fromUri, toUri }) => {
    const blob = await readCachedBlob(fromUri);
    if (!blob) return;

    await IDB.set(CACHE_KEY_PREFIX + toUri, blob);
    revokeCachedBlobURL(toUri);
  }));
}

/**
 * @type {ActionsWithTunnel<Actions>['cacheBlob']}
 */
export async function cacheBlob({ data }) {
  const blob = data;
  const buffer = await blob.arrayBuffer();
  const bytes = new Uint8Array(buffer);
  const cid = await Cid.create(0x55, bytes);
  const uri = `${CACHE_SCHEME}://${cid}`;
  if (await IDB.get(CACHE_KEY_PREFIX + uri) === undefined) {
    await IDB.set(CACHE_KEY_PREFIX + uri, blob);
  }
  return uri;
}

////////////////////////////////////////////
// ⚡️
////////////////////////////////////////////

ostiary((context) => {
  rpc(context, {
    artwork,
    consult,
    detach,
    groupConsult,
    list,
    resolve,

    cache,
    cacheBlob,
    copyCachedBlobs,
    listCached,
    removeFromCache,
  });
});

////////////////////////////////////////////
// 🛠️
////////////////////////////////////////////

/**
 * @param {string} scheme
 * @param {Record<string, MessagePort>} ports
 * @returns {ProxiedActions<InputActions> | null}
 */
function grabInput(scheme, ports) {
  const port = ports[scheme];
  if (!port) return null;

  return workerProxy(() => {
    port.start();
    return port;
  });
}

/**
 * @param {Track[]} tracks
 * @param {Record<string, MessagePort>} ports
 */
function groupTracks(tracks, ports) {
  const grouped = groupTracksPerScheme(
    tracks,
    Object.fromEntries(
      Object.keys(ports).map((k) => {
        return [k, []];
      }),
    ),
  );

  return grouped;
}
