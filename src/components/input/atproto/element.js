import * as TID from "@atcute/tid";

import { defineElement, DiffuseElement } from "~/common/element.js";
import { rpc } from "~/common/worker.js";
import { isAudioFile } from "~/components/input/common.js";
import {
  buildFileURI,
  buildSpaceURI,
  getATProtoSpacesOutput,
  isOwnSpace,
  mimeType,
  parseFileURI,
  parseSourceURI,
  SCHEME,
} from "~/common/atproto/files.js";
import { getStoredDid } from "~/components/output/raw/atproto-spaces/oauth.js";

/**
 * @import {InputActions, InputElement, Source} from "@specs/components/input/types.d.ts"
 * @import {Track} from "~/definitions/types.d.ts"
 */

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * @type {InputActions["artwork"]}
 */
export async function artwork(_uri) {
  return null;
}

/**
 * @type {InputActions["consult"]}
 */
export async function consult(uriOrScheme) {
  if (uriOrScheme === SCHEME) {
    return { supported: true, consult: "undetermined" };
  }

  const source = parseSourceURI(uriOrScheme);
  const file = parseFileURI(uriOrScheme);
  if (!source && !file) {
    return { supported: true, consult: "undetermined" };
  }

  try {
    const out = await getATProtoSpacesOutput();
    await out.whenRestored();

    const did = out.did();
    const space = out.space() ?? (did ? buildSpaceURI(did) : null);
    const available = Boolean(did) && Boolean(space) && out.ready() &&
      (source ? source.space === space : file ? file.space === space : false);

    return { supported: true, consult: available ? "yes" : "no" };
  } catch {
    return { supported: true, consult: "unsure" };
  }
}

/**
 * @type {InputActions["detach"]}
 */
export async function detach({ fileUriOrScheme, tracks }) {
  const source = parseSourceURI(fileUriOrScheme);
  const file = parseFileURI(fileUriOrScheme);

  if (source) {
    return tracks.filter((track) => {
      const s = parseSourceURI(track.uri);
      const f = parseFileURI(track.uri);
      return (s?.space ?? f?.space) !== source.space;
    });
  }

  if (file) {
    return tracks.filter((track) => track.uri !== fileUriOrScheme);
  }

  if (fileUriOrScheme === SCHEME) {
    return [];
  }

  return tracks;
}

/**
 * @type {InputActions["groupConsult"]}
 */
export async function groupConsult(uris) {
  try {
    const out = await getATProtoSpacesOutput();
    await out.whenRestored();

    const available = Boolean(out.did()) && out.ready() ? "yes" : "no";

    return {
      [SCHEME]: available === "yes" ? { available, scheme: SCHEME, uris } : {
        available,
        reason: "Atmosphere is not connected",
        scheme: SCHEME,
        uris,
      },
    };
  } catch {
    return {
      [SCHEME]: {
        available: "unsure",
        reason: "Atmosphere is not ready",
        scheme: SCHEME,
        uris,
      },
    };
  }
}

/**
 * @type {InputActions["list"]}
 */
export async function list(cachedTracks = []) {
  let out;
  try {
    out = await getATProtoSpacesOutput();
    await out.whenRestored();
  } catch {
    return cachedTracks;
  }

  const did = out.did();
  if (!did || !out.ready()) return cachedTracks;

  const space = out.space() ?? buildSpaceURI(did);

  const requestedSpaces = new Set();
  for (const track of cachedTracks) {
    const source = parseSourceURI(track.uri);
    const file = parseFileURI(track.uri);
    const trackSpace = source?.space ?? file?.space;
    if (trackSpace) requestedSpaces.add(trackSpace);
  }

  if (requestedSpaces.size > 0 && !requestedSpaces.has(space)) {
    return cachedTracks;
  }

  let files;
  try {
    files = await out.listAudioFiles();
  } catch {
    return cachedTracks;
  }

  const now = new Date().toISOString();
  const cachedByUri = new Map(cachedTracks.map((track) => [track.uri, track]));

  /** @type {Track[]} */
  const tracks = files
    .filter((file) => isAudioFile(file.name))
    .map((file) => {
      const uri = buildFileURI({ space, repo: did, rkey: file.rkey });
      const previous = cachedByUri.get(uri);

      /** @type {Track} */
      return {
        $type: "sh.diffuse.output.track",
        id: previous?.id ?? TID.now(),
        createdAt: previous?.createdAt ?? file.createdAt ?? now,
        updatedAt: previous?.updatedAt ?? file.updatedAt ?? now,
        stats: previous?.stats,
        tags: previous?.tags,
        uri,
      };
    });

  const listedUris = new Set(tracks.map((track) => track.uri));
  const otherTracks = cachedTracks.filter((track) => {
    if (listedUris.has(track.uri)) return false;

    const file = parseFileURI(track.uri);
    if (file && file.space === space) {
      // Keep files from other space members; this device only lists and
      // replaces its own repo's files.
      return file.repo !== did;
    }

    const source = parseSourceURI(track.uri);
    if (source && source.space === space) return false;

    return true;
  });

  const sourceUri = space;
  const cachedSource = cachedTracks.find((track) =>
    track.kind === "placeholder" &&
    parseSourceURI(track.uri)?.space === sourceUri
  );

  /** @type {Track} */
  const sourceTrack = cachedSource ?? {
    $type: "sh.diffuse.output.track",
    id: TID.now(),
    createdAt: now,
    updatedAt: now,
    kind: "placeholder",
    uri: sourceUri,
  };

  return [...tracks, ...otherTracks, sourceTrack];
}

/** @type {Map<string, Promise<string>>} */
const wholeFileURLs = new Map();
const WHOLE_FILE_CACHE_LIMIT = 4;
const WHOLE_FILE_REVOKE_DELAY_MS = 120_000;

/**
 * Download a whole blob once and hand out a Blob URL for parsing.
 *
 * @param {import("@specs/components/output/raw/atproto-spaces/types.d.ts").ATProtoSpacesOutputElement} out
 * @param {string} key
 * @param {{ cid: string }} record
 * @param {string} repo
 * @param {string} type
 * @returns {Promise<string>}
 */
async function wholeFileURL(out, key, record, repo, type) {
  const cached = wholeFileURLs.get(key);
  if (cached) {
    wholeFileURLs.delete(key);
    wholeFileURLs.set(key, cached);
    return await cached;
  }

  const promise = (async () => {
    const bytes = await out.getAudioFileBytes(record.cid, repo);
    const blob = new Blob(
      [/** @type {BlobPart} */ (/** @type {unknown} */ (bytes))],
      { type },
    );
    return URL.createObjectURL(blob);
  })();

  wholeFileURLs.set(key, promise);
  promise.catch(() => {
    if (wholeFileURLs.get(key) === promise) {
      wholeFileURLs.delete(key);
    }
  });

  while (wholeFileURLs.size > WHOLE_FILE_CACHE_LIMIT) {
    const oldestKey = wholeFileURLs.keys().next().value;
    if (oldestKey === undefined) break;
    const oldest = wholeFileURLs.get(oldestKey);
    wholeFileURLs.delete(oldestKey);
    oldest?.then((url) => {
      setTimeout(() => URL.revokeObjectURL(url), WHOLE_FILE_REVOKE_DELAY_MS);
    }).catch(() => {});
  }

  return await promise;
}

/**
 * @type {InputActions["resolve"]}
 */
export async function resolve({ uri, wholeFile = false }) {
  const file = parseFileURI(uri);
  if (!file) return undefined;

  try {
    const out = await getATProtoSpacesOutput();
    await out.whenRestored();

    const did = out.did();
    const space = out.space() ?? (did ? buildSpaceURI(did) : null);
    if (!did || !space || file.space !== space) return undefined;

    const record = await out.getAudioFileRecord(file.rkey, file.repo);
    const type = record.mimeType || mimeType(record.name);

    // Metadata/artwork parsers need the whole file locally (e.g. ID3v1/APEv2
    // tags at the end of an MP3). Spaces only expose blobs through the
    // authenticated endpoint, so fetch the whole blob here and expose a Blob
    // URL instead of making the generic URL-stream fallback buffer the file.
    if (wholeFile) {
      const url = await wholeFileURL(
        out,
        `${file.repo}/${file.rkey}`,
        record,
        file.repo,
        type,
      );
      return { url, expiresAt: Infinity, mimeType: type };
    }

    const resolved = await out.getAudioFileURL(
      record.cid,
      file.repo,
      record.size,
    );
    return {
      url: resolved.url,
      expiresAt: resolved.expiresAt,
      mimeType: type,
    };
  } catch {
    return undefined;
  }
}

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Audio input for files stored in the user's Atmosphere library Space. The
 * actions run on the main thread so they can use the Atmosphere output's
 * OAuth session.
 *
 * @implements {InputElement}
 */
class ATProtoInput extends DiffuseElement {
  static NAME = "diffuse/input/atproto";

  SCHEME = SCHEME;

  constructor() {
    super();

    this.artwork = artwork;
    this.consult = consult;
    this.detach = detach;
    this.groupConsult = groupConsult;
    this.list = list;
    this.resolve = resolve;
  }

  /**
   * @override
   */
  workerTunnel() {
    const channel = new MessageChannel();
    const service = rpc(channel.port2, {
      artwork,
      consult,
      detach,
      groupConsult,
      list,
      resolve,
    });
    channel.port2.start();

    return {
      disconnect: () => {
        service.destroy();
        channel.port1.close();
      },
      port: channel.port1,
    };
  }

  /**
   * @param {Track[]} tracks
   * @returns {Source[]}
   */
  sources(tracks) {
    const ownDid = getStoredDid();

    /** @type {Map<string, Source>} */
    const sources = new Map();

    for (const track of tracks) {
      const source = parseSourceURI(track.uri);
      const file = parseFileURI(track.uri);
      const space = source?.space ?? file?.space;
      if (!space) continue;

      const isOwn = ownDid
        ? (isOwnSpace(space, ownDid) ||
          Boolean(file && file.repo === ownDid))
        : false;
      const existing = sources.get(space);

      if (!existing) {
        sources.set(space, {
          label: isOwn ? "File manager" : "Atmosphere",
          uri: space,
          canSync: isOwn,
        });
      } else if (isOwn && !existing.canSync) {
        existing.label = "File manager";
        existing.canSync = true;
      }
    }

    if (ownDid && sources.size === 0) {
      const uri = buildSpaceURI(ownDid);
      sources.set(uri, {
        label: "File manager",
        uri,
        canSync: true,
      });
    }

    const list = [...sources.values()];
    list.sort(
      (a, b) => Number(b.canSync === true) - Number(a.canSync === true),
    );
    return list;
  }
}

export default ATProtoInput;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ATProtoInput;
export const NAME = "di-atproto";

defineElement(NAME, CLASS);
