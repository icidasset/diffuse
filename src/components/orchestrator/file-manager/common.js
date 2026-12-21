import { CID } from "multiformats/cid";

import { safeDecodeURIComponent } from "~/common/utils.js";

/**
 * @import {Track} from "~/definitions/types.d.ts"
 */

/** Human-readable labels for upload component schemes. */
/** @type {Record<string, string>} */
export const SCHEME_LABELS = {
  at: "Atmosphere",
  dropbox: "Dropbox",
  firkin: "Firkin",
  s3: "S3",
  webdav: "WebDAV",
};

/** Directory in the cloud where uploaded files are stored. */
export const UPLOAD_DIRECTORY = "/Diffuse";

/** IDB key for persisting the sync scheme across sessions. */
export const SYNC_SCHEME_KEY = "file-manager:sync-scheme";

/** IDB key for storing a pending delete path (retried after reconnection). */
export const PENDING_DELETE_KEY = "file-manager:pending-delete";

/** IDB key for a persisted map of CID → original filename, so the
 * "Artist - Title" label survives upload (remote tracks) and reloads. */
export const CID_NAMES_KEY = "file-manager:cid-names";

/**
 * Builds an "Artist - Title" label from a track's tags, if either is present.
 *
 * @param {Track} track
 * @returns {string | undefined}
 */
export function metadataLabel(track) {
  const rawTitle = track.tags?.title;
  // Ignore the synthetic blob URL that the metadata fallback uses when a file
  // has no readable tags, so the filename fallback can still be used.
  const title = rawTitle && !rawTitle.startsWith("blob:")
    ? rawTitle
    : undefined;
  const artist = track.tags?.artist ??
    (track.tags?.artists?.length ? track.tags.artists.join(", ") : undefined);

  return title || artist
    ? [artist, title].filter(Boolean).join(" - ")
    : undefined;
}

/**
 * Extracts a human-readable label from a track URI (the last path segment,
 * URL-decoded).
 *
 * @param {string} uri
 * @returns {string}
 */
export function trackLabel(uri) {
  const query = uri.indexOf("?");
  if (query >= 0) {
    const name = new URLSearchParams(uri.slice(query)).get("name");
    if (name) return name;
  }

  const withoutQuery = uri.split("?")[0];
  const parts = withoutQuery.split("/");
  const last = parts[parts.length - 1];
  return last ? safeDecodeURIComponent(last) : uri;
}

/**
 * Extracts the file extension (without the dot) from a filename, or "" if it
 * has none. Used to build the cloud filename as `<CID>.<ext>`.
 *
 * @param {string} name
 * @returns {string}
 */
export function extOf(name) {
  const slash = Math.max(name.lastIndexOf("/"), name.lastIndexOf("\\"));
  const base = slash >= 0 ? name.slice(slash + 1) : name;
  const dot = base.lastIndexOf(".");
  return dot > 0 ? base.slice(dot + 1) : "";
}

/**
 * Returns the filename without its extension — the "Artist - Title" part of
 * "Artist - Title.mp3".
 *
 * @param {string} name
 * @returns {string}
 */
export function stemOf(name) {
  const slash = Math.max(name.lastIndexOf("/"), name.lastIndexOf("\\"));
  const base = slash >= 0 ? name.slice(slash + 1) : name;
  const dot = base.lastIndexOf(".");
  return dot > 0 ? base.slice(0, dot) : base;
}

/**
 * @param {string} segment
 * @returns {boolean}
 */
function isCid(segment) {
  if (segment.length < 8) return false;

  try {
    CID.parse(segment);
    return true;
  } catch {
    return false;
  }
}

/**
 * Extracts the content CID from a track URI. Content-addressed URIs carry the
 * CID as a path segment, sometimes followed by a display name; for other
 * remote tracks the last path segment is the uploaded file `<cid>.<ext>`.
 *
 * @param {string} uri
 * @returns {string}
 */
export function cidFromUri(uri) {
  const withoutQuery = uri.split("?")[0];

  for (const segment of withoutQuery.split("/")) {
    if (isCid(segment)) return segment;
  }

  const schemeSep = withoutQuery.indexOf("://");
  if (schemeSep < 0) return "";
  const rest = withoutQuery.slice(schemeSep + 3);
  const slash = rest.lastIndexOf("/");
  const file = slash >= 0 ? rest.slice(slash + 1) : rest;
  const dot = file.lastIndexOf(".");
  return dot > 0 ? file.slice(0, dot) : file;
}

/**
 * @param {string} uri
 * @returns {string}
 */
export function uriScheme(uri) {
  const colon = uri.indexOf(":");
  return colon > 0 ? uri.slice(0, colon) : "";
}

/**
 * Strips a source URI's query string, leaving the prefix shared by the source
 * and all of its tracks. Used when a URI prefix is needed (e.g. the process
 * orchestrator matches tracks by prefix).
 *
 * @param {string} uri
 * @returns {string}
 */
export function sourcePrefix(uri) {
  const query = uri.indexOf("?");
  return query === -1 ? uri : uri.slice(0, query);
}

/**
 * A hierarchical source's identity: its scheme + authority + query string.
 * Track URIs put their path before the query, so this is what stays equal
 * between a source and its tracks. It also keeps sources apart that differ
 * only in the query (e.g. two S3 buckets on the same host, or two Dropbox
 * directories in the same account) — unlike a plain URI prefix.
 *
 * Opaque path-style URIs without an authority are returned unchanged.
 *
 * @param {string} uri
 * @returns {string}
 */
export function sourceIdentity(uri) {
  const schemeEnd = uri.indexOf("://");
  if (schemeEnd < 0) return uri;

  const authorityStart = schemeEnd + 3;
  const slash = uri.indexOf("/", authorityStart);
  const query = uri.indexOf("?", authorityStart);

  const authorityEnd = Math.min(
    ...[slash, query, uri.length].filter((index) => index >= 0),
  );

  return `${uri.slice(0, authorityEnd)}?${
    query >= 0 ? uri.slice(query + 1) : ""
  }`;
}

/**
 * Whether a track URI belongs to a source URI.
 *
 * Hierarchical URIs match by scheme, authority and query. Opaque path-style
 * URIs (e.g. `at:space/...`) have no authority, so the source URI is matched as
 * a path prefix instead: a track is the source itself or a descendant of it.
 *
 * @param {string} uri
 * @param {string} sourceUri
 * @returns {boolean}
 */
export function belongsToSource(uri, sourceUri) {
  if (uri === sourceUri) return true;
  if (!sourceUri.includes("://")) return uri.startsWith(`${sourceUri}/`);

  return sourceIdentity(uri) === sourceIdentity(sourceUri);
}

/**
 * Copy tags/stats from local ephemeral tracks onto the remote tracks that
 * replaced them after upload. Uploaded files return the remote URI, and
 * listings normally produce the same URI; match by CID as a fallback for
 * inputs that normalize paths.
 *
 * @param {Track[]} tracks
 * @param {ReadonlyArray<{ uri: string; track: Track }>} uploads
 * @returns {Track[]}
 */
export function withUploadedMetadata(tracks, uploads) {
  if (uploads.length === 0) return tracks;

  /** @type {Map<string, Track>} */
  const byUri = new Map();
  /** @type {Map<string, Track>} */
  const byCid = new Map();

  for (const { uri, track } of uploads) {
    if (!track.tags && !track.stats) continue;
    byUri.set(uri, track);
    const cid = cidFromUri(uri);
    if (cid) byCid.set(cid, track);
  }

  if (byUri.size === 0) return tracks;

  return tracks.map((track) => {
    const local = byUri.get(track.uri) ??
      byCid.get(cidFromUri(track.uri));
    if (!local) return track;

    return {
      ...track,
      ...(local.stats ? { stats: local.stats } : {}),
      ...(local.tags ? { tags: local.tags } : {}),
    };
  });
}
