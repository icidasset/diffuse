import * as TID from "@atcute/tid";

import { ostiary, rpc } from "~/common/worker.js";
import { isAudioFile } from "~/components/input/common.js";
import {
  accountSourceURI,
  blobURL,
  buildFileURI,
  FILE_URL_TTL_SECONDS,
  hostFromApiBase,
  listFiles,
  parseBlobURI,
  parseSourceURI,
  SCHEME,
} from "~/common/firkin/files.js";
import { getSessionClient } from "~/common/firkin/session.js";

/**
 * @import { Track } from "~/definitions/types.d.ts"
 * @import { InputActions as Actions, ConsultGrouping } from "@specs/components/input/types.d.ts"
 */

////////////////////////////////////////////
// SETUP
////////////////////////////////////////////

/** Cache a *definitive* status for a moment; a timeout is retried. */
const STATUS_TTL = 5_000;
/** @type {{ connected: boolean; did?: string; apiBase?: string } | undefined} */
let lastStatus;
let lastStatusAt = 0;

/** @returns {Promise<{ connected: boolean; did?: string; apiBase?: string } | undefined>} */
async function storageStatus() {
  if (lastStatus && Date.now() - lastStatusAt < STATUS_TTL) return lastStatus;

  try {
    const client = await getSessionClient();
    lastStatus = client
      ? {
        connected: true,
        did: client.session.did,
        apiBase: client.session.apiBase,
      }
      : { connected: false };
  } catch {
    // No session yet, or IndexedDB is unavailable. Don't cache: sign-in may
    // complete while this worker is alive.
    lastStatus = undefined;
  }

  lastStatusAt = Date.now();
  return lastStatus;
}

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * @type {Actions['artwork']}
 */
export async function artwork(_uri) {
  return null;
}

/**
 * @type {Actions['consult']}
 */
export async function consult(uriOrScheme) {
  if (!uriOrScheme.includes("://")) {
    return { supported: true, consult: "undetermined" };
  }

  // Generic CID-addressed blobs need no session: RASL is anonymous by
  // default, and an optional token is carried by the URI itself.
  if (parseBlobURI(uriOrScheme)) {
    return { supported: true, consult: "yes" };
  }

  const status = await storageStatus();
  if (!status) return { supported: true, consult: "unsure" };

  return { supported: true, consult: status.connected ? "yes" : "no" };
}

/**
 * @type {Actions['detach']}
 */
export function detach({ tracks }) {
  return Promise.resolve(
    tracks.filter((t) => !t.uri.startsWith(`${SCHEME}://`)),
  );
}

/**
 * @type {Actions['groupConsult']}
 */
export async function groupConsult(uris) {
  // A group containing generic CID sources is usable without the account
  // session; only an account-only group follows the session state.
  if (uris.some((uri) => parseBlobURI(uri) !== null)) {
    return { [SCHEME]: { available: "yes", scheme: SCHEME, uris } };
  }

  const status = await storageStatus();
  const available = !status ? "unsure" : status.connected ? "yes" : "no";

  /** @type {ConsultGrouping} */
  const grouping = available === "no"
    ? {
      available,
      reason: "Firkin is not connected",
      scheme: SCHEME,
      uris,
    }
    : { available, scheme: SCHEME, uris };

  return { [SCHEME]: grouping };
}

/**
 * The account source URI, or null when this device has no Firkin session.
 *
 * The host-addressed URI lets the File Manager tell this device's account
 * apart from generic blob sources on other hosts — including a shared
 * library's Firkin files.
 *
 * @returns {Promise<string | null>}
 */
export async function sourceUri() {
  const status = await storageStatus();
  if (!status?.connected || !status.apiBase) return null;

  return accountSourceURI(status.apiBase);
}

/**
 * Whether a Firkin URI is still addressable: a host source or a CID blob.
 * Tracks written with the removed account-file URI form are not.
 *
 * @param {string} uri
 */
function isAddressable(uri) {
  return parseSourceURI(uri) !== null || parseBlobURI(uri) !== null;
}

/**
 * @type {Actions['list']}
 */
export async function list(cachedTracks = []) {
  // Drop unusable account-file URIs during a re-list. They cannot be played or
  // resolved, and keeping them would keep a dead source/track rows around.
  const usableCached = cachedTracks.filter((track) =>
    !track.uri.startsWith(`${SCHEME}://`) || isAddressable(track.uri)
  );

  let client;
  try {
    client = await getSessionClient();
  } catch {
    // IndexedDB/session access failed. Keep the cached tracks rather than
    // dropping the user's library.
    return usableCached;
  }

  if (!client) return usableCached;

  const apiBase = client.session.apiBase;
  const host = hostFromApiBase(apiBase);
  const source = accountSourceURI(apiBase);

  // The caller may be refreshing a single generic blob source on another
  // host. Those are independent of the account registry; leave them as-is.
  const listsAccount = usableCached.length === 0 ||
    usableCached.some((track) => {
      if (track.uri === source) return true;
      return parseBlobURI(track.uri)?.host === host;
    });

  if (!listsAccount) return usableCached;

  let files;
  try {
    files = (await listFiles(client.rb)).filter((file) =>
      isAudioFile(file.name)
    );
  } catch {
    // The session became unusable (expired, revoked, offline). Keep the
    // cached tracks rather than dropping the user's library.
    return usableCached;
  }

  const now = new Date().toISOString();
  const cached = new Map(usableCached.map((track) => [track.uri, track]));

  /** @type {Track[]} */
  const tracks = files.map((file) => {
    // Account files are addressed by CID so any space member can resolve
    // them through RASL; the registry is only the owner-side index.
    const uri = buildFileURI(apiBase, file);
    const previous = cached.get(uri);

    /** @type {Track} */
    return {
      $type: "sh.diffuse.output.track",
      id: previous?.id ?? TID.now(),
      createdAt: previous?.createdAt ?? now,
      updatedAt: previous?.updatedAt ?? now,
      stats: previous?.stats,
      tags: previous?.tags,
      uri,
    };
  });

  // Keep generic blobs that belong to other instances, token-addressed private
  // blobs, and manually added no-name blobs on the account host. Account-host
  // entries with a name are the registry listing, so one that disappeared from
  // the registry was deleted, not merely cached.
  const listedUris = new Set(tracks.map((track) => track.uri));
  const genericTracks = usableCached.filter((track) => {
    const blob = parseBlobURI(track.uri);
    if (!blob || listedUris.has(track.uri)) return false;

    return blob.host !== host || Boolean(blob.token) || blob.name === blob.cid;
  });

  // Keep the source discoverable while the registry is empty.
  const cachedSource = usableCached.find((track) =>
    track.kind === "placeholder" && track.uri === source
  );

  /** @type {Track} */
  const sourceTrack = cachedSource ?? {
    $type: "sh.diffuse.output.track",
    id: TID.now(),
    createdAt: now,
    updatedAt: now,
    kind: "placeholder",
    uri: source,
  };

  return [...tracks, ...genericTracks, sourceTrack];
}

/**
 * @type {Actions['resolve']}
 */
export async function resolve({ uri }) {
  const blob = parseBlobURI(uri);
  if (!blob) return undefined;

  // The owner's own account can read a private blob through the shared
  // session without relying on RASL. Prefer that on the account's host so
  // playback works on instances that do not enable anonymous reads (and on
  // plain-HTTP instances, where the RASL URL's HTTPS prefix would not match).
  if (!blob.token) {
    try {
      const client = await getSessionClient();
      if (client) {
        const host = hostFromApiBase(client.session.apiBase);
        if (blob.host === host) {
          const url = await client.rb.readUrl(blob.cid, {
            expireIn: FILE_URL_TTL_SECONDS,
          });

          return {
            url,
            expiresAt: Math.round(Date.now() / 1000) + FILE_URL_TTL_SECONDS,
          };
        }
      }
    } catch {
      // Fall through to the anonymous/token URL.
    }
  }

  // Other accounts (or a signed-out device) use RASL or the embedded token.
  return { url: blobURL(blob), expiresAt: Infinity };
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
    sourceUri,
  });
});
