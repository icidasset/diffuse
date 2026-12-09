import { CID } from "multiformats/cid";

/**
 * @import { Firkin } from "@tokono.ma/firkin"
 */

/**
 * Files stored on Firkin, listed from the account's namespaced registry, plus
 * generic CID-addressed blobs.
 *
 * Account files are raw Firkin blobs registered under a hex-encoded file name.
 * Their tracks use the generic CID-addressed form with the file name in the
 * path (`firkin://<host>/blob/<cid>/<name>`), so any account can resolve them
 * when the instance serves RASL (or the URI carries a read token) — not just
 * the owner whose session can read the registry. The registry remains the
 * account-side index used for listing, upload and delete.
 *
 * Generic blobs use `firkin://<host>/blob/<cid>` and resolve anonymously via
 * RASL (`https://<host>/.well-known/rasl/<cid>`) by default; the instance must
 * have `RASL=true`. A `?token=` query parameter opts into an authenticated
 * `/v1/blob/<cid>?token=` read instead (for private blobs or deployments with
 * RASL disabled). Tokens are bearer secrets and are not refreshed
 * automatically, so prefer RASL or account mode when possible.
 */

/** Path segment for a generic, CID-addressed blob. */
const BLOB_DIR = "blob";

/** URI scheme for files stored on Firkin. */
export const SCHEME = "firkin";

/**
 * The host authority of a Firkin API base.
 *
 * @param {string} apiBase
 */
export function hostFromApiBase(apiBase) {
  return new URL(apiBase).host;
}

/**
 * The source URI for the account on a Firkin instance.
 *
 * The host makes the source meaningful to every device and to other members
 * of a shared library.
 *
 * @param {string} apiBase
 */
export function accountSourceURI(apiBase) {
  return `${SCHEME}://${hostFromApiBase(apiBase)}`;
}

/**
 * Parse a host-only source URI (`firkin://<host>`).
 *
 * @param {string} uri
 * @returns {{ host: string } | null}
 */
export function parseSourceURI(uri) {
  const match = /^firkin:\/\/([^/?#]+)\/?$/.exec(uri);
  if (!match) return null;

  const host = match[1];
  if (!host || host === "me" || /\s/.test(host)) return null;

  return { host };
}

/** Registry namespace holding `encoded-file-name → blob CID`. */
export const FILES_NAMESPACE = "diffuse.files";

/** Firkin's maximum registry-name length. */
const MAX_REGISTRY_NAME_LENGTH = 512;

/**
 * How long a CID-scoped Firkin read URL stays valid.
 *
 * The queue-audio orchestrator re-resolves and reloads a URL shortly before
 * it lapses, so this is a ceiling rather than the expected link lifetime —
 * a leaked URL stays a usable bearer capability for at most this long.
 */
export const FILE_URL_TTL_SECONDS = 6 * 60 * 60;

/**
 * @typedef {Object} StorageFile
 * @property {string} name
 * @property {string} cid - Raw Firkin blob CID.
 */

/**
 * Encode a name as a registry name.
 *
 * A registry name is part of the UCAN command string a request is authorised
 * with — `/firkin/registry/read/<namespace>/<name>` — and the server requires
 * commands to be lowercase, so base64url (which has uppercase) can't be used.
 * Hex is injective and case-free, and keeps arbitrary (Unicode, spaces,
 * punctuation) names addressable.
 *
 * @param {string} name
 */
export function encodeFileName(name) {
  const encoded = [...new TextEncoder().encode(name)]
    .map((byte) => byte.toString(16).padStart(2, "0"))
    .join("");

  if (encoded.length > MAX_REGISTRY_NAME_LENGTH) {
    throw new Error(`File name is too long for Firkin: ${name}`);
  }

  return encoded;
}

/**
 * @param {string} encoded
 */
export function decodeFileName(encoded) {
  if (encoded.length % 2 !== 0 || /[^0-9a-f]/i.test(encoded)) {
    throw new Error(`Not a hex-encoded name: ${encoded}`);
  }

  /** @type {number[]} */
  const bytes = [];

  for (let index = 0; index < encoded.length; index += 2) {
    bytes.push(parseInt(encoded.slice(index, index + 2), 16));
  }

  return new TextDecoder().decode(new Uint8Array(bytes));
}

/**
 * @typedef {Object} BlobURI
 * @property {string} host - Firkin API host (and optional port).
 * @property {string} cid
 * @property {string} name - Display name, defaults to the CID.
 * @property {string} [token] - Optional authenticated read token.
 */

/**
 * Build a generic CID-addressed blob URI.
 *
 * The display name goes in the path, keeping the query for read tokens only.
 * That leaves the source identity (`scheme://authority?query`) constant for
 * every account file, so the file manager can scope listings and deletes to
 * the account source again.
 *
 * @param {{ host: string; cid: string; name?: string; token?: string }} blob
 */
export function buildBlobURI({ host, cid, name, token }) {
  const params = new URLSearchParams();
  if (token) params.set("token", token);

  const path = name && name !== cid
    ? `${BLOB_DIR}/${cid}/${encodeURIComponent(name)}`
    : `${BLOB_DIR}/${cid}`;
  const query = params.toString();

  return `${SCHEME}://${host}/${path}${query ? `?${query}` : ""}`;
}

/**
 * URI for a file in the account, addressed by its blob CID.
 *
 * Because the CID is the address, the track resolves through RASL (or an
 * embedded read token) instead of the owner's registry session. That is what
 * lets the whole space play an account file.
 *
 * @param {string} apiBase
 * @param {{ cid: string; name: string }} file
 */
export function buildFileURI(apiBase, { cid, name }) {
  return buildBlobURI({ host: hostFromApiBase(apiBase), cid, name });
}

/**
 * Parse a generic `firkin://<host>/blob/<cid>[/<name>]` URI. The display name
 * may be a path segment or a legacy `?name=` parameter. Returns null for other
 * schemes and malformed CIDs.
 *
 * @param {string} uri
 * @returns {BlobURI | null}
 */
export function parseBlobURI(uri) {
  // Parse the authority/path ourselves: browsers and Deno disagree on how
  // `new URL` handles the authority of a non-special scheme like `firkin:`.
  const match =
    /^firkin:\/\/([^/?#]+)\/blob\/([^/?#]+)(?:\/([^/?#]+))?(?:\?([^#]*))?(?:#.*)?$/
      .exec(uri);
  if (!match) return null;

  const host = match[1];
  if (!host || host === "me" || /\s/.test(host)) return null;

  const cid = match[2];
  try {
    CID.parse(cid);
  } catch {
    return null;
  }

  const params = new URLSearchParams(match[4] ?? "");

  /** @type {string} */
  let name = params.get("name") || cid;

  if (match[3]) {
    try {
      name = decodeURIComponent(match[3]);
    } catch {
      // Keep the CID when the path segment is not valid percent-encoding.
    }
  }

  return {
    host,
    cid,
    name,
    token: params.get("token") || undefined,
  };
}

/**
 * Media URL for a generic blob.
 *
 * RASL is the default: it is anonymous, stateless, cacheable and
 * content-addressed. A `token` in the URI switches to the authenticated blob
 * route, which is needed for private blobs or deployments with RASL disabled.
 *
 * @param {BlobURI} blob
 */
export function blobURL(blob) {
  const origin = `https://${blob.host}`;

  if (blob.token) {
    return `${origin}/v1/blob/${blob.cid}?token=${
      encodeURIComponent(blob.token)
    }`;
  }

  return `${origin}/.well-known/rasl/${blob.cid}`;
}

/** @type {Record<string, string>} */
const MIME_TYPES = {
  aac: "audio/aac",
  aiff: "audio/aiff",
  alac: "audio/mp4",
  flac: "audio/flac",
  m4a: "audio/mp4",
  m4b: "audio/mp4",
  mp3: "audio/mpeg",
  mp4: "audio/mp4",
  oga: "audio/ogg",
  ogg: "audio/ogg",
  opus: "audio/ogg",
  wav: "audio/wav",
  webm: "audio/webm",
  wma: "audio/x-ms-wma",
};

/**
 * @param {string} name
 */
export function mimeType(name) {
  const ext = name.slice(name.lastIndexOf(".") + 1).toLowerCase();
  return MIME_TYPES[ext] ?? "application/octet-stream";
}

/**
 * Strip path/control characters from a browser-provided file name.
 *
 * @param {string} name
 */
export function safeFileName(name) {
  const base = name.split("/").pop() ?? "";
  const cleaned = base.replace(/[\u0000-\u001f]/g, "").trim();
  return cleaned.length > 0 ? cleaned : "audio";
}

/**
 * Every file in the account's file registry.
 *
 * @param {Firkin} rb
 * @returns {Promise<StorageFile[]>}
 */
export async function listFiles(rb) {
  const names = await rb.registryNames(FILES_NAMESPACE);
  if (!names) return [];

  /** @type {StorageFile[]} */
  const files = [];

  for (const [encoded, cid] of Object.entries(names)) {
    try {
      files.push({ name: decodeFileName(encoded), cid });
    } catch {
      // Ignore entries that were not written by encodeFileName.
    }
  }

  return files;
}

/**
 * Resolve one file pointer, or `undefined` when it is not registered.
 *
 * @param {Firkin} rb
 * @param {string} name
 * @returns {Promise<StorageFile | undefined>}
 */
export async function getFile(rb, name) {
  const cid = await rb.registryGet(FILES_NAMESPACE, encodeFileName(name));
  return cid ? { name, cid } : undefined;
}

/**
 * Read a file's bytes.
 *
 * @param {Firkin} rb
 * @param {string} name
 * @returns {Promise<Uint8Array>}
 */
export async function readFile(rb, name) {
  const file = await getFile(rb, name);
  if (!file) throw new Error(`File not found on Firkin: ${name}`);

  return await rb.get(file.cid);
}

/**
 * A CID-scoped, range-capable Firkin URL for a file — what media elements and
 * the metadata workers use.
 *
 * @param {Firkin} rb
 * @param {string} name
 * @param {number} [expireIn]
 * @returns {Promise<string>}
 */
export async function fileURL(rb, name, expireIn) {
  const file = await getFile(rb, name);
  if (!file) throw new Error(`File not found on Firkin: ${name}`);

  return await rb.readUrl(file.cid, {
    expireIn: expireIn ?? FILE_URL_TTL_SECONDS,
  });
}

/**
 * Upload the bytes as a raw Firkin blob and point the file name at it.
 *
 * @param {Firkin} rb
 * @param {string} name
 * @param {Uint8Array} bytes
 * @returns {Promise<{ cid: string }>}
 */
export async function uploadFile(rb, name, bytes) {
  const registryName = encodeFileName(name);
  const previous = await rb.registryGet(FILES_NAMESPACE, registryName);

  // Audio bytes stay in Firkin; the registry only holds the pointer.
  const { cid } = await rb.upload(bytes, { codec: 0x55 });
  await rb.registrySet(FILES_NAMESPACE, registryName, cid);

  if (previous && previous !== cid) {
    await deleteIfUnreferenced(rb, previous);
  }

  return { cid };
}

/**
 * Remove a file's registry pointer and detach the blob's account claim when
 * no other file name references it.
 *
 * @param {Firkin} rb
 * @param {string} name
 */
export async function deleteFile(rb, name) {
  const registryName = encodeFileName(name);
  const cid = await rb.registryGet(FILES_NAMESPACE, registryName);
  if (!cid) return;

  await rb.registryDelete(FILES_NAMESPACE, registryName);
  await deleteIfUnreferenced(rb, cid);
}

/**
 * @param {Firkin} rb
 * @param {string} cid
 */
async function deleteIfUnreferenced(rb, cid) {
  const names = await rb.registryNames(FILES_NAMESPACE);
  const referenced = names !== null &&
    Object.values(names).some((value) => value === cid);

  if (!referenced) {
    await rb.delete(cid).catch(() => {});
  }
}
