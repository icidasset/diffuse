/// <reference lib="webworker" />

import { isAudioFile } from "~/components/input/common.js";
import { parseAuthProxyURL } from "~/common/auth-proxy.js";
import { create as createCid } from "./common/cid.js";

/** @type {Record<string, string>} */
const FILE_TREE = JSON.parse("__FILE_TREE__");

/**
 * Identifier for the current build, injected at build time. Used to version
 * the offline caches so a new deploy never reads cache entries written by a
 * previous build (which may hold stale or poisoned bodies, e.g. a cached 404
 * for a file that only recently started existing).
 */
const BUILD_ID = "__BUILD_ID__";

/** Media content types to ignore */
const MEDIA_CONTENT_TYPE = /^(audio|video)\//;

/** Multicodec code for raw binary content. */
const RAW_CODEC = 0x55;

const { searchParams } = new URL(location.href);
const CACHE_NAME = searchParams.get("cache-name") ?? "diffuse-offline";

/**
 * All caches created by this worker are prefixed with this value plus the
 * build id, so each build gets its own isolated set of caches.
 */
const CACHE_PREFIX = `${CACHE_NAME}@${BUILD_ID}`;

const thyself =
  /** @type {ServiceWorkerGlobalScope & typeof globalThis} */ (/** @type {unknown} */ (self));

////////////////////////////////////////////
// INSTALL
////////////////////////////////////////////

self.addEventListener("install", (_event) => {
  // Activate immediately without waiting for existing clients to close.
  /** @type {ExtendableEvent} */ (_event).waitUntil(thyself.skipWaiting());
});

////////////////////////////////////////////
// ACTIVATE
////////////////////////////////////////////

self.addEventListener("activate", (event) => {
  // Delete caches belonging to previous builds so stale content is never
  // served after a deploy. Caches from the current build share `CACHE_PREFIX`
  // and are kept; anything else this worker created (older builds, or the
  // unversioned `diffuse-offline:*` caches from before versioning existed)
  // is removed.
  const dropStaleCaches = caches.keys().then((keys) =>
    Promise.all(
      keys
        .filter((key) =>
          key === CACHE_NAME || key.startsWith(`${CACHE_NAME}:`) ||
          key.startsWith(`${CACHE_NAME}@`)
        )
        .filter((key) => !key.startsWith(CACHE_PREFIX))
        .map((key) => caches.delete(key)),
    ),
  );

  // Claim clients, then signal each window to reload so no old code stays
  // active after the new SW takes over. Signalling via postMessage (rather
  // than client.navigate) lets the page debounce the reload and break the
  // loop that would otherwise occur when the SW script itself changes between
  // reloads (e.g. esbuild chunk-hash churn during development).
  /** @type {ExtendableEvent} */ (event).waitUntil(
    dropStaleCaches.then(() =>
      thyself.clients.claim().then(() =>
        thyself.clients.matchAll({ type: "window" }).then((clients) => {
          for (const client of clients) {
            client.postMessage({ type: "sw-activated" });
          }
        }),
      )
    ),
  );
});

////////////////////////////////////////////
// FETCH
////////////////////////////////////////////

self.addEventListener("fetch", (_event) => {
  const event = /** @type {FetchEvent} */ (_event);
  const { request } = event;

  if (!request.url.startsWith("http")) return;

  // Intercept authenticated requests before the media/range skips and the
  // offline cache (any method).
  const intercepted = interceptAuthenticatedRequest(request);
  if (intercepted) {
    event.respondWith(intercepted);
    return;
  }

  // Only cache GET requests.
  if (request.method !== "GET") return;

  // Media elements use their own resource loader, which issues range requests
  // and keeps the response open for the lifetime of playback. Let the browser
  // own those requests instead of routing them through this worker: an
  // intercepted media request would be fetched and buffered again here,
  // holding a second connection to the audio server.
  if (request.destination === "audio" || request.destination === "video") {
    return;
  }

  // Skip partial content and anything that looks like an audio/video file.
  const pathname = new URL(request.url).pathname;

  if (request.headers.get("range")) return;
  if (isAudioFile(pathname)) return;

  // ⚙️
  event.respondWith(handleFetch(request));
});

////////////////////////////////////////////
// AUTHENTICATED REQUESTS
////////////////////////////////////////////

/**
 * Re-issue an authenticated request with credentials where the browser or media
 * element couldn't put them.
 *
 * - Same-origin `__diffuse/proxy` URLs carry an upstream target URL and header
 *   map in query parameters.
 * - `diffuse:basic-auth` (base64 Basic credentials) and the legacy
 *   `user:pass@host` form are converted into an Authorization header.
 *
 * Returns a Promise<Response> when the request should be intercepted, or null
 * to fall through.
 *
 * @param {Request} request
 * @returns {Promise<Response> | null}
 */
function interceptAuthenticatedRequest(request) {
  const target = parseAuthProxyURL(request.url);
  if (target) return fetchProxied(request, target);

  const url = new URL(request.url);

  if (url.username) {
    const credentials = `${decodeURIComponent(url.username)}:${
      decodeURIComponent(url.password)
    }`;
    url.username = "";
    url.password = "";
    const headers = new Headers(request.headers);
    headers.set(
      "Authorization",
      `Basic ${btoa(unescape(encodeURIComponent(credentials)))}`,
    );
    return fetch(url.href, {
      method: request.method,
      headers,
      signal: request.signal,
    });
  }

  const auth = url.searchParams.get("diffuse:basic-auth");
  if (!auth) return null;

  url.searchParams.delete("diffuse:basic-auth");
  const headers = new Headers(request.headers);
  headers.set("Authorization", `Basic ${auth}`);
  return fetch(url.href, {
    method: request.method,
    headers,
    signal: request.signal,
  });
}

/**
 * @param {Request} request
 * @param {{ url: string; headers: Record<string, string>; size?: number }} target
 * @returns {Promise<Response>}
 */
function fetchProxied(request, target) {
  const range = request.headers.get("range");
  const ifRange = request.headers.get("if-range");
  const headers = new Headers(target.headers);

  if (range) headers.set("Range", range);
  if (ifRange) headers.set("If-Range", ifRange);

  return fetch(target.url, {
    method: request.method,
    headers,
    signal: request.signal,
  }).then((response) => normalizeRangeResponse(response, range, target.size));
}

/**
 * Some servers honour Range without exposing `Content-Range` through CORS. We
 * know the requested range and the total size (when provided), so reconstruct
 * the header for the media element and the range tokenizer.
 *
 * @param {Response} response
 * @param {string | null} range
 * @param {number | undefined} size
 * @returns {Response}
 */
function normalizeRangeResponse(response, range, size) {
  if (response.status !== 206) return response;

  const headers = new Headers(response.headers);
  headers.set("Accept-Ranges", "bytes");

  if (!headers.has("Content-Range") && range) {
    const match = /^bytes=(\d+)-(\d*)$/.exec(range.trim());
    const length = Number(headers.get("content-length"));
    if (match && Number.isFinite(length) && length > 0) {
      const start = Number(match[1]);
      const end = start + length - 1;
      headers.set("Content-Range", `bytes ${start}-${end}/${size ?? "*"}`);
    }
  }

  return new Response(response.body, {
    status: response.status,
    statusText: response.statusText,
    headers,
  });
}

////////////////////////////////////////////
// CONTENT-ADDRESSED CACHE
////////////////////////////////////////////

/**
 * @param {string} cid
 */
function cidUrl(cid) {
  return `https://diffuse.offline.worker/${cid}`;
}

/**
 * Opens the two caches used for content-addressed storage.
 *
 * - `<prefix>:index`   maps original request URL → CID string (text/plain)
 * - `<prefix>:content` maps `https://diffuse.offline.worker/<cid>` → full response (deduplicated)
 */
async function openCaches() {
  const [index, content] = await Promise.all([
    caches.open(CACHE_PREFIX + ":index"),
    caches.open(CACHE_PREFIX + ":content"),
  ]);
  return { index, content };
}

/**
 * Looks up a pathname in the embedded file tree and returns its CID, or
 * `undefined` if the entry is absent.
 *
 * @param {string} pathname - e.g. "/components/foo.js"
 * @returns {string | undefined}
 */
function cidFromTree(pathname) {
  const key = pathname.replace(/^\//, "");
  return FILE_TREE[key];
}

/**
 * Computes the CID of `response`'s body and writes it into the two-level cache.
 * The same content is stored only once, regardless of how many URLs reference it.
 *
 * The CID is always derived from the actual response bytes so the cache key
 * is guaranteed to match the stored content — we never trust the pre-built
 * file tree here because the response may have been served from the browser's
 * HTTP cache and could be stale.
 *
 * @param {Request} request
 * @param {Response} response - a clone; its body is fully consumed here
 */
async function store(request, response) {
  const cid = await createCid(
    RAW_CODEC,
    new Uint8Array(await response.clone().arrayBuffer()),
  );
  const cidKey = cidUrl(cid);

  const caches = await openCaches();

  // Only store the content if we haven't seen this CID before
  if (!(await caches.content.match(cidKey))) {
    await caches.content.put(new Request(cidKey), response);
  }

  // Update the URL → CID map
  await caches.index.put(
    new Request(request.url),
    new Response(cid, { headers: { "content-type": "text/plain" } }),
  );
}

/**
 * Resolves the cached response for a request via the URL → CID index.
 *
 * @param {Request} request
 * @returns {Promise<Response | undefined>}
 */
async function lookup(request) {
  const caches = await openCaches();

  const indexEntry = await caches.index.match(request);
  if (!indexEntry) return undefined;

  const cid = await indexEntry.text();
  return caches.content.match(cidUrl(cid));
}

////////////////////////////////////////////
// HANDLER
////////////////////////////////////////////

/**
 * Cache-first for file-tree entries, network-first for everything else.
 *
 * Online + in file tree  → serve from cache if present, otherwise fetch and store.
 * Online + not in tree   → fetch from network, store response by CID, return it.
 * Offline                → resolve the URL through the index, serve by CID from the content cache.
 *
 * Partial responses (206) are passed through without caching so that
 * range requests for audio streaming work as normal.
 *
 * @param {Request} request
 * @returns {Promise<Response>}
 */
async function handleFetch(request) {
  if (navigator.onLine) {
    const { pathname } = new URL(request.url);
    const cid = cidFromTree(pathname);
    if (cid !== undefined) {
      const { content } = await openCaches();
      const cached = await content.match(cidUrl(cid));
      if (cached) return cached;
    }

    try {
      const response = await fetchAndStore(request);
      if (response.status !== 404) return response;
      if (cid === undefined) return response;
    } catch {
      if (cid === undefined) {
        return new Response(null, {
          status: 503,
          statusText: "Unavailable asset, not cached",
        });
      }
    }
  }

  const cached = await lookup(request);
  if (cached) return cached;

  return new Response(null, {
    status: 503,
    statusText: "Unavailable asset, not cached",
  });
}

/**
 * @param {Request} request
 */
async function fetchAndStore(request) {
  // Validate with the server so the browser's HTTP cache never serves stale
  // content to the offline cache.  (The first request after a deploy would
  // otherwise return the old page from the HTTP cache, and store() would
  // permanently slot it under the new CID.)
  const response = await fetch(request, { cache: "no-cache" });

  // Partial content (range requests) — return as-is, do not cache.
  if (response.status === 206) return response;

  // Skip caching audio/video.
  const contentType = response.headers.get("content-type") ?? "";
  if (MEDIA_CONTENT_TYPE.test(contentType)) return response;

  // Cache full successful responses, including opaque cross-origin ones.
  if (response.status === 200 || response.type === "opaque") {
    store(request, response.clone()).catch(() => {});
  }

  return response;
}

////////////////////////////////////////////
// NOTIFICATIONS
////////////////////////////////////////////

self.addEventListener("notificationclick", (event) => {
  const notificationEvent = /** @type {NotificationEvent} */ (event);
  const notification = notificationEvent.notification;
  notification.close();

  const href = /** @type {{ href?: string } | undefined} */ (notification.data)
    ?.href;
  const target = href ? new URL(href, self.location.href).href : undefined;

  notificationEvent.waitUntil(
    (async () => {
      const clients = await thyself.clients.matchAll({
        type: "window",
        includeUncontrolled: true,
      });

      for (const client of clients) {
        if (!("focus" in client)) continue;

        try {
          await client.focus();
          if (target) await client.navigate(target);
          return;
        } catch {
          // Try the next client if this one can't be focused or navigated.
        }
      }

      if (target) await thyself.clients.openWindow(target);
    })(),
  );
});
