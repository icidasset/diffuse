import { parseSpaceRecordUri, parseSpaceRef } from "@atcute/lexicons/syntax";

import {
  AUDIO_FILE_COLLECTION,
  SPACE_KEY,
  SPACE_TYPE,
  TARGET_PREFIX,
} from "~/components/output/raw/atproto-spaces/constants.js";

/**
 * @import {ATProtoSpacesOutputElement} from "@specs/components/output/raw/atproto-spaces/types.d.ts"
 */

/** URI scheme shared by official SpaceRef and SpaceRecordUri values (`at:`). */
export const SCHEME = "at";

/**
 * Build the official SpaceRef for a personal library Space.
 *
 * @param {string} spaceDid
 * @returns {string}
 */
export function buildSpaceURI(spaceDid) {
  return `at:space/${spaceDid}/${SPACE_TYPE}/${SPACE_KEY}`;
}

/**
 * Build an official SpaceRecordUri for one uploaded audio file.
 *
 * @param {{ space: string; repo: string; rkey: string }} file
 * @returns {string}
 */
export function buildFileURI({ space, repo, rkey }) {
  return `${space}/${repo}/${AUDIO_FILE_COLLECTION}/${rkey}`;
}

/**
 * Build an unauthenticated PDS URL for streaming one audio file blob.
 *
 * `com.atproto.sync.getBlob` is public, so the audio element can play and seek
 * directly with HTTP Range requests.
 *
 * @param {string} pds PDS origin (e.g. `https://pds.example`).
 * @param {{ repo: string; cid: string }} file
 * @returns {string}
 */
export function buildBlobURL(pds, { repo, cid }) {
  const url = new URL("/xrpc/com.atproto.sync.getBlob", pds);
  url.searchParams.set("did", repo);
  url.searchParams.set("cid", cid);
  return url.href;
}

/**
 * Parse an official SpaceRef used as the input/source URI.
 *
 * @param {string} uri
 * @returns {{ space: string; spaceDid: string; spaceType: string; skey: string } | null}
 */
export function parseSourceURI(uri) {
  try {
    const parsed = parseSpaceRef(uri);
    return { ...parsed, space: uri };
  } catch {
    return null;
  }
}

/**
 * Parse an official SpaceRecordUri for an uploaded audio file.
 *
 * @param {string} uri
 * @returns {{
 *   space: string;
 *   spaceDid: string;
 *   spaceType: string;
 *   skey: string;
 *   repo: string;
 *   collection: string;
 *   rkey: string;
 * } | null}
 */
export function parseFileURI(uri) {
  try {
    const parsed = parseSpaceRecordUri(uri);
    if (parsed.collection !== AUDIO_FILE_COLLECTION) return null;

    return {
      ...parsed,
      space: `at:space/${parsed.spaceDid}/${parsed.spaceType}/${parsed.skey}`,
    };
  } catch {
    return null;
  }
}

/**
 * Whether a SpaceRef is the library Space of the signed-in account (either its
 * personal Space, or a shared Space it has joined).
 *
 * @param {string} space
 * @param {string | null} did
 * @returns {boolean}
 */
export function isOwnSpace(space, did) {
  if (!did) return false;
  if (space === buildSpaceURI(did)) return true;

  try {
    return localStorage.getItem(`${TARGET_PREFIX}/${did}`) === space;
  } catch {
    return false;
  }
}

/** @type {Record<string, string>} */
const MIME_TYPES = {
  aac: "audio/aac",
  aif: "audio/aiff",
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

/** Audio MIME types the uploader can send, as requested by OAuth blob scopes. */
export const AUDIO_MIME_TYPES = [...new Set(Object.values(MIME_TYPES))];

/**
 * @param {string} name
 * @returns {string}
 */
export function mimeType(name) {
  const slash = Math.max(name.lastIndexOf("/"), name.lastIndexOf("\\"));
  const base = slash >= 0 ? name.slice(slash + 1) : name;
  const dot = base.lastIndexOf(".");
  const ext = dot > 0 ? base.slice(dot + 1).toLowerCase() : "";
  return MIME_TYPES[ext] ?? "application/octet-stream";
}

/**
 * Find the Atmosphere output element, creating the output orchestrator if this
 * page hasn't done so yet. Upload/input elements run on the main thread so
 * they can use the output element's OAuth session and library key.
 *
 * @returns {Promise<ATProtoSpacesOutputElement>}
 */
export async function getATProtoSpacesOutput() {
  let element = document.querySelector("dor-atproto-spaces");

  if (!element) {
    const { default: foundation } = await import("~/common/foundation.js");
    const orchestrator = await foundation.orchestrator.output();
    await customElements.whenDefined(orchestrator.localName);
    await Promise.resolve();
    element = orchestrator.root().querySelector("dor-atproto-spaces") ??
      document.querySelector("dor-atproto-spaces");
  }

  if (!element) {
    throw new Error("Atmosphere storage is not available.");
  }

  await customElements.whenDefined(element.localName);

  return /** @type {ATProtoSpacesOutputElement} */ (
    /** @type {unknown} */ (element)
  );
}
