import {
  parseBuffer,
  parseFromTokenizer,
  parseWebStream,
} from "music-metadata";
import * as URI from "fast-uri";
import { HttpClient } from "@tokenizer/http";
import { tokenizer as rangeTokenizer } from "@tokenizer/range";

import { removeUndefinedValuesFromRecord } from "~/common/utils.js";

/**
 * @import { TrackStats, TrackTags } from "~/definitions/types.d.ts";
 * @import { Extraction, Urls } from "@specs/components/metadata/audio-file/types.d.ts";
 */

// 🛠️

/**
 * Maps audio MIME types to extensions `music-metadata`'s loaders recognize,
 * so the parser can be picked by extension when MIME lookup is unavailable
 * (e.g. blob URLs with generic types). Values must match the loader's own
 * extension list; a few loaders list an extension without its leading dot
 * upstream, so map those to a sibling extension from the same loader.
 *
 * @type {Record<string, string>}
 */
const MIME_TO_EXT = {
  "audio/mpeg": "mp3",
  "audio/mp3": "mp3",
  "audio/aac": "aac",
  "audio/x-aac": "aac",
  "audio/aacp": "aac",
  "audio/mp4": "m4a",
  "audio/m4a": "m4a",
  "audio/x-m4a": "m4a",
  "audio/ogg": "ogg",
  "audio/x-ogg": "ogg",
  "application/ogg": "ogg",
  "audio/opus": "opus",
  "audio/speex": "spx",
  "audio/flac": "flac",
  "audio/x-flac": "flac",
  "audio/aiff": "aif",
  "audio/x-aiff": "aif",
  "audio/aif": "aif",
  "audio/aifc": "aif",
  "audio/wav": "wav",
  "audio/wave": "wav",
  "audio/vnd.wave": "wav",
  "audio/x-wav": "wav",
  // The matroska loader lists `webm` without the leading dot, which
  // `findLoaderForExtension` never matches; `.mka` selects the same parser.
  "audio/webm": "mka",
  "audio/matroska": "mka",
  "audio/x-matroska": "mka",
  "audio/ape": "ape",
  "audio/monkeys-audio": "ape",
  "audio/musepack": "mpc",
  "audio/wavpack": "wv",
  "audio/asf": "asf",
  "audio/ms-asf": "asf",
  "audio/x-ms-asf": "asf",
  "audio/vnd.ms-asf": "asf",
  "application/vnd.ms-asf": "asf",
  "audio/ms-wma": "wma",
  "audio/wma": "wma",
  "audio/x-ms-wma": "wma",
  "audio/dsf": "dsf",
  "audio/x-dsf": "dsf",
  "audio/dsd": "dff",
};

const AUDIO_EXTENSIONS = new Set(Object.values(MIME_TO_EXT));

/**
 * @param {string | undefined} mimeType
 * @returns {string | undefined}
 */
function mimeTypeToPath(mimeType) {
  const normalized = mimeType?.split(";", 1)[0].trim().toLowerCase();
  const ext = normalized && MIME_TO_EXT[normalized];
  return ext ? `file.${ext}` : undefined;
}

/**
 * @param {string | undefined} value
 * @returns {string | undefined}
 */
function normalizeMimeType(value) {
  const normalized = value?.split(";", 1)[0].trim().toLowerCase();
  return normalized || undefined;
}

/**
 * @param {string | undefined} hint
 * @param {string | undefined} header
 * @returns {string | undefined}
 */
function preferredMimeType(hint, header) {
  const normalizedHint = normalizeMimeType(hint);
  const normalizedHeader = normalizeMimeType(header);

  if (normalizedHint && normalizedHint !== "application/octet-stream") {
    return normalizedHint;
  }
  if (normalizedHeader && normalizedHeader !== "application/octet-stream") {
    return normalizedHeader;
  }
  return normalizedHint ?? normalizedHeader;
}

/**
 * Only accept filenames with a recognised audio extension. Track URIs may end
 * in an opaque rkey (Atmosphere) or a URL endpoint name
 * (`com.atproto.sync.getBlob`), neither of which identifies the parser.
 *
 * @param {string | undefined} name
 * @returns {string | undefined}
 */
function audioPathHint(name) {
  if (!name) return undefined;
  const clean = name.split(/[?#]/, 1)[0];
  const dot = clean.lastIndexOf(".");
  if (dot <= 0) return undefined;
  const ext = clean.slice(dot + 1).toLowerCase();
  return AUDIO_EXTENSIONS.has(ext) ? clean : undefined;
}

/**
 * @param {unknown} err
 * @returns {boolean}
 */
function isRangeUnsupportedError(err) {
  return err instanceof Error &&
    (err.message === "Server does not accept partial requests" ||
      err.message === "Failed to resolve content range (file size)" ||
      err.message === "Could not determine file-size from HTTP response");
}

/**
 * Some servers honour `Range` without advertising `Accept-Ranges: bytes` on
 * HEAD (notably AT Protocol PDS blob responses). Probe with a one-byte range
 * request before giving up on partial reads.
 *
 * @param {string} url
 * @param {AbortSignal} [signal]
 * @returns {Promise<{ size?: number; mimeType?: string } | null>}
 */
async function probeRangeSupport(url, signal) {
  try {
    const response = await fetch(url, {
      method: "GET",
      headers: { Range: "bytes=0-0" },
      signal,
    });
    const contentRange = response.headers.get("content-range");
    const mimeType = response.headers.get("content-type") ?? undefined;
    response.body?.cancel().catch(() => {});

    if (response.status !== 206 || !contentRange) return null;

    const match = /^bytes \d+-\d+\/(\d+)$/i.exec(contentRange.trim());
    return {
      size: match ? Number.parseInt(match[1], 10) : undefined,
      mimeType,
    };
  } catch {
    return null;
  }
}

/**
 * Extract metadata from a URL that doesn't support Range requests with one
 * streaming GET.
 *
 * @param {string} url
 * @param {{ filename?: string; urlFilename?: string; mimeType?: string; size?: number; includeArtwork?: boolean; signal?: AbortSignal }} options
 * @returns {Promise<any>}
 */
async function parseUrlStream(url, options) {
  const response = await fetch(url, { signal: options.signal });
  if (!response.ok) {
    throw new Error(`Metadata request failed with HTTP ${response.status}`);
  }

  const mimeType = preferredMimeType(
    options.mimeType,
    response.headers.get("content-type") ?? undefined,
  );
  const path = audioPathHint(options.filename) ||
    audioPathHint(options.urlFilename) || mimeTypeToPath(mimeType);
  const length = response.headers.get("content-length");
  const headerSize = length !== null && /^\d+$/.test(length)
    ? Number.parseInt(length, 10)
    : undefined;
  const size = options.size ?? headerSize;

  return await parseWebStream(
    /** @type {ReadableStream} */ (response.body),
    {
      ...(mimeType ? { mimeType } : {}),
      ...(path ? { path } : {}),
      ...(size !== undefined ? { size } : {}),
    },
    { skipCovers: !options.includeArtwork },
  );
}

/**
 * Parse metadata from a Blob URL by reading the blob into memory.
 *
 * @param {string} url
 * @param {{ includeArtwork?: boolean; signal?: AbortSignal }} options
 * @returns {Promise<any>}
 */
async function parseBlobUrl(url, { includeArtwork, signal }) {
  const blob = await fetch(url, { signal }).then((r) => r.blob());
  // Blob URLs carry no filename, so the URL path is just the blob's UUID.
  // Pass both the MIME type and an extension-derived filename so the parser
  // can still be selected if either lookup is unavailable.
  const mimeType = normalizeMimeType(blob.type);
  const ext = MIME_TO_EXT[blob.type];
  const buffer = new Uint8Array(await blob.arrayBuffer());
  return await parseBuffer(
    buffer,
    {
      ...(mimeType && mimeType !== "application/octet-stream"
        ? { mimeType }
        : {}),
      ...(ext ? { path: `file.${ext}` } : {}),
    },
    { skipCovers: !includeArtwork },
  );
}

/**
 * @param {{
 *   includeArtwork?: boolean;
 *   filename?: string;
 *   mimeType?: string;
 *   size?: number;
 *   stream?: ReadableStream;
 *   urls?: Urls;
 *   signal?: AbortSignal;
 * }} _
 * @returns {Promise<Extraction>}
 */
export async function musicMetadataTags({
  includeArtwork,
  filename,
  mimeType,
  size,
  stream,
  urls,
  signal,
}) {
  const uri = urls ? URI.parse(urls.get) : undefined;
  const pathParts = uri?.path?.split("/");
  const urlFilename = pathParts?.[pathParts.length - 1];

  let meta;

  if (urls?.get.startsWith("blob:")) {
    meta = await parseBlobUrl(urls.get, { includeArtwork, signal });
  } else if (urls) {
    const httpClient = new HttpClient(urls.head, {
      resolveUrl: false,
    });
    httpClient.resolvedUrl = urls.get;

    // Link the caller's abort signal to the range-reading HttpClient so an
    // artwork timeout can cancel the underlying HTTP request (instead of
    // leaving it running and consuming server resources).
    const onAbort = () => httpClient.abort();
    signal?.addEventListener("abort", onAbort, { once: true });

    // Preserve the real `acceptPartialRequests` from the server's HEAD response
    // instead of forcing it true. `@tokenizer/http` already parses
    // `Accept-Ranges`/`Content-Range` and reports partial support correctly;
    // overriding it to `true` on a server that does NOT actually support ranges
    // makes `@tokenizer/range` read the whole stream to locate metadata/artwork,
    // which turns a one-millisecond tail read into a minutes-long full download
    // (stalling cover art behind it). Only trust a successful HEAD: some PDSes
    // only support GET on blob endpoints, and a failed HEAD body length must
    // not be mistaken for the file size. If HEAD does not advertise range
    // support, probe with a ranged GET because some servers (e.g. proxied space
    // blobs) honour Range without setting `Accept-Ranges` on HEAD.
    /** @type {any} */ (httpClient).getHeadInfo = async () => {
      /** @type {number | undefined} */
      let size;
      /** @type {string | undefined} */
      let mimeType;
      let acceptPartialRequests = false;

      try {
        const response = await fetch(urls.head, { method: "HEAD", signal });
        if (response.ok) {
          const length = response.headers.get("content-length");
          size = length !== null && /^\d+$/.test(length)
            ? Number.parseInt(length, 10)
            : undefined;
          mimeType = response.headers.get("content-type") ?? undefined;
          acceptPartialRequests =
            (response.headers.get("accept-ranges") ?? "").trim()
              .toLowerCase() === "bytes";
        }
      } catch {
        // HEAD may not be implemented; probe with a ranged GET below.
      }

      if (acceptPartialRequests && size !== undefined) {
        return { size, mimeType, acceptPartialRequests: true };
      }

      const probe = await probeRangeSupport(urls.get, signal);
      if (probe) {
        return {
          size: probe.size ?? size,
          mimeType: probe.mimeType ?? mimeType,
          acceptPartialRequests: true,
        };
      }

      return { size, mimeType, acceptPartialRequests: false };
    };

    try {
      try {
        /** @type {any} */
        const tokenizer = await rangeTokenizer(httpClient);
        // The range tokenizer's fileInfo comes from the HEAD response, which
        // only has size/mimeType — no path. Without a path or a recognised
        // MIME-type, music-metadata falls back to content-sniffing, which
        // rejects some files (e.g. `audio/x-m4a`, or servers returning
        // `application/octet-stream`). Provide the filename so it can pick a
        // parser by extension instead. Fall back to the URL path, then to the
        // response MIME type, then to the resolve() MIME hint.
        const path = audioPathHint(filename) || audioPathHint(urlFilename) ||
          mimeTypeToPath(tokenizer.fileInfo?.mimeType) ||
          mimeTypeToPath(mimeType);
        if (path) {
          tokenizer.fileInfo = {
            ...tokenizer.fileInfo,
            path,
            ...(mimeType ? { mimeType } : {}),
          };
        }
        meta = await parseFromTokenizer(tokenizer, {
          skipCovers: !includeArtwork,
        });
      } catch (err) {
        if (signal?.aborted || !isRangeUnsupportedError(err)) throw err;
        // A server without Range support (notably Atmosphere PDS blob
        // endpoints) can still be parsed in one streaming GET; pass the
        // response body to the parser as a ReadableStream. This is slower than
        // partial reads and requires reading the whole stream, but avoids
        // failing metadata and artwork extraction outright.
        meta = await parseUrlStream(urls.get, {
          filename,
          urlFilename,
          mimeType,
          size,
          includeArtwork,
          signal,
        });
      }
    } finally {
      signal?.removeEventListener("abort", onAbort);
    }
  } else if (stream) {
    const path = audioPathHint(filename) || audioPathHint(urlFilename) ||
      mimeTypeToPath(mimeType);
    meta = await parseWebStream(stream, {
      ...(mimeType ? { mimeType } : {}),
      ...(path ? { path } : {}),
      ...(size !== undefined ? { size } : {}),
    }, { skipCovers: !includeArtwork });
  } else {
    throw new Error("Missing args, need either some urls or a stream.");
  }

  /** @type {TrackStats} */
  const statsFull = {
    albumGain: maybeRound(meta.format.albumGain),
    bitrate: maybeRound(meta.format.bitrate),
    bitsPerSample: maybeRound(meta.format.bitsPerSample),
    codec: meta.format.codec,
    container: meta.format.container,
    duration: meta.format.duration != null
      ? Math.round(meta.format.duration * 1000)
      : undefined,
    lossless: meta.format.lossless,
    numberOfChannels: maybeRound(meta.format.numberOfChannels),
    sampleRate: maybeRound(meta.format.sampleRate),
    trackGain: maybeRound(meta.format.trackGain),
  };

  /** @type {TrackTags} */
  const tagsFull = {
    album: meta.common.album,
    albumartist: meta.common.albumartist,
    albumartists: Array.isArray(meta.common.albumartist)
      ? meta.common.albumartist
      : (meta.common.albumartist ? [meta.common.albumartist] : undefined),
    albumartistsort: meta.common.albumartistsort,
    albumsort: meta.common.albumsort,
    arranger: meta.common.arranger,
    artist: meta.common.artist,
    artists: meta.common.artists ??
      (meta.common.artist ? [meta.common.artist] : []),
    artistsort: meta.common.artistsort,
    asin: meta.common.asin,
    averageLevel: meta.common.averageLevel,
    barcode: meta.common.barcode,
    bpm: meta.common.bpm,
    catalognumbers: meta.common.catalognumber,
    compilation: meta.common.compilation,
    composers: meta.common.composer,
    composersort: meta.common.composersort,
    conductors: meta.common.conductor,
    date: meta.common.date,
    disc: {
      no: meta.common.disk.no || 1,
      ...(meta.common.disk.of && { of: meta.common.disk.of }),
    },
    djmixers: meta.common.djmixer,
    engineers: meta.common.engineer,
    gapless: meta.common.gapless,
    genres: Array.isArray(meta.common.genre)
      ? meta.common.genre
      : meta.common.genre
      ? [meta.common.genre]
      : undefined,
    isrc: meta.common.isrc,
    labels: meta.common.label,
    lyricists: meta.common.lyricist,
    media: meta.common.media,
    mixers: meta.common.mixer,
    moods: Array.isArray(meta.common.mood)
      ? meta.common.mood
      : meta.common.mood
      ? [meta.common.mood]
      : undefined,
    originaldate: meta.common.originaldate,
    originalyear: meta.common.originalyear,
    peakLevel: meta.common.peakLevel,
    producers: meta.common.producer,
    publishers: meta.common.publisher,
    releasecountry: meta.common.releasecountry,
    releasedate: meta.common.releasedate,
    releasestatus: meta.common.releasestatus,
    releasetypes: meta.common.releasetype,
    remixers: meta.common.remixer,
    technicians: meta.common.technician,
    title: meta.common.title || filename || urls?.head || "Unknown",
    titlesort: meta.common.titlesort,
    track: {
      no: meta.common.track.no || 1,
      ...(meta.common.track.of && { of: meta.common.track.of }),
    },
    work: meta.common.work,
    writers: meta.common.writer,
    year: meta.common.year,
  };

  const stats = removeUndefinedValuesFromRecord(statsFull);
  const tags = removeUndefinedValuesFromRecord(tagsFull);

  return {
    artwork: includeArtwork ? meta.common.picture : undefined,
    stats,
    tags,
  };
}

/**
 * @param {number | undefined} value
 * @returns {number | undefined}
 */
function maybeRound(value) {
  return typeof value === "number" ? Math.round(value) : value;
}
