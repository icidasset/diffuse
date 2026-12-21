import * as TID from "@atcute/tid";

import { defineElement, DiffuseElement } from "~/common/element.js";
import { rpc } from "~/common/worker.js";
import {
  buildFileURI,
  getATProtoSpacesOutput,
  ownSpaceURI,
  parseFileURI,
  parseSourceURI,
  SCHEME,
} from "~/components/output/raw/atproto-spaces/files.js";

/**
 * @import {UploadActions, UploadElement} from "@specs/components/upload/types.d.ts"
 * @import {ATProtoSpacesOutputElement} from "@specs/components/output/raw/atproto-spaces/types.d.ts"
 * @import {Track} from "~/definitions/types.d.ts"
 */

////////////////////////////////////////////
// HELPERS
////////////////////////////////////////////

/**
 * @param {ATProtoSpacesOutputElement} out
 * @returns {{ did: string; space: string }}
 */
function activeSpace(out) {
  const did = out.did();
  if (!did) {
    throw new Error(
      "Atmosphere is not connected. Sign in on the Setup sync or Atmosphere page first.",
    );
  }

  if (!out.ready()) {
    throw new Error(
      "Atmosphere is not ready. Check your connection and try again.",
    );
  }

  return { did, space: out.space() ?? ownSpaceURI(did) };
}

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * @type {UploadActions["consult"]}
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
    const space = out.space() ?? (did ? ownSpaceURI(did) : null);
    const available = Boolean(did) && Boolean(space) && out.ready() &&
      (source
        ? source.space === space
        : file
        ? file.space === space && file.repo === did
        : false);

    return { supported: true, consult: available ? "yes" : "no" };
  } catch {
    return { supported: true, consult: "unsure" };
  }
}

/**
 * @type {UploadActions["upload"]}
 */
export async function upload({ file, uri }) {
  const source = parseSourceURI(uri);
  const fileUri = parseFileURI(uri);
  if (!source && !fileUri) {
    throw new Error(`Invalid Atmosphere source URI: ${uri}`);
  }

  const out = await getATProtoSpacesOutput();
  await out.whenRestored();
  const { did, space } = activeSpace(out);

  const targetSpace = source?.space ?? fileUri?.space;
  if (targetSpace && targetSpace !== space) {
    throw new Error("This source belongs to a different Atmosphere Space.");
  }

  if (fileUri && fileUri.repo !== did) {
    throw new Error("This source belongs to a different Atmosphere account.");
  }

  const record = await out.uploadAudioFile(file);
  return buildFileURI({ space, repo: did, rkey: record.rkey });
}

/**
 * @type {UploadActions["delete"]}
 */
export async function deleteFn(uri) {
  const file = parseFileURI(uri);
  if (!file) throw new Error(`Invalid Atmosphere file URI: ${uri}`);

  const out = await getATProtoSpacesOutput();
  await out.whenRestored();
  const { did, space } = activeSpace(out);

  if (file.repo !== did) {
    throw new Error("This file belongs to a different Atmosphere account.");
  }

  if (file.space !== space) {
    throw new Error("This file belongs to a different Atmosphere Space.");
  }

  await out.deleteAudioFile(file.rkey);
}

/**
 * @type {UploadActions["createSource"]}
 */
export async function createSource(_args) {
  const out = await getATProtoSpacesOutput();
  await out.whenRestored();
  const { space } = activeSpace(out);

  const now = new Date().toISOString();

  /** @type {Track} */
  return {
    $type: "sh.diffuse.output.track",
    id: TID.now(),
    createdAt: now,
    updatedAt: now,
    kind: "placeholder",
    uri: space,
  };
}

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Uploader for the user's Atmosphere library Space. Files are stored as PDS
 * blobs plus an audioFile record. The actions run on the main thread so they
 * can use the output element's OAuth session.
 *
 * @implements {UploadElement}
 */
class ATProtoUpload extends DiffuseElement {
  static NAME = "diffuse/upload/atproto";

  SCHEME = SCHEME;

  /** Where an Atmosphere account is connected. */
  CONNECT_PATH = "facets/setup-sync/index.tile";

  /** PDS blobs need a full local copy to seek. */
  CACHE_UPLOADS = true;

  constructor() {
    super();

    this.consult = consult;
    this.upload = upload;
    this.delete = deleteFn;
    this.createSource = createSource;
  }

  /**
   * @override
   */
  workerTunnel() {
    const channel = new MessageChannel();
    const service = rpc(channel.port2, {
      consult,
      upload,
      delete: deleteFn,
      createSource,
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
}

export default ATProtoUpload;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ATProtoUpload;
export const NAME = "du-atproto";

defineElement(NAME, CLASS);
