import * as TID from "@atcute/tid";

import { ostiary, rpc } from "~/common/worker.js";
import {
  accountSourceURI,
  buildBlobURI,
  deleteFile,
  hostFromApiBase,
  listFiles,
  parseBlobURI,
  parseSourceURI,
  safeFileName,
  uploadFile,
} from "~/common/firkin/files.js";
import { getSessionClient } from "~/common/firkin/session.js";

/**
 * @import { UploadActions as Actions } from "@specs/components/upload/types.d.ts"
 * @import { Track } from "~/definitions/types.d.ts"
 */

const NOT_CONNECTED =
  "Firkin is not connected. Sign in on the Connect → Firkin page first.";

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * @type {Actions['consult']}
 */
export async function consult(uriOrScheme) {
  if (!uriOrScheme.includes("://")) {
    return { supported: true, consult: "undetermined" };
  }

  try {
    const client = await getSessionClient();
    return { supported: true, consult: client ? "yes" : "no" };
  } catch {
    return { supported: true, consult: "unsure" };
  }
}

/**
 * @type {Actions['upload']}
 */
export async function upload({ file, uri }) {
  const source = parseSourceURI(uri);

  const client = await getSessionClient();
  if (!client) throw new Error(NOT_CONNECTED);

  const host = hostFromApiBase(client.session.apiBase);

  // Generic blob sources can be read-only (another account's files); only the
  // account's own source is an upload destination.
  if (!source || source.host !== host) {
    throw new Error("This source belongs to a different Firkin account.");
  }

  const name = safeFileName(file.name);
  const bytes = new Uint8Array(await file.arrayBuffer());
  const { cid } = await uploadFile(client.rb, name, bytes);

  // Address the new track by CID so it works for every space member, not just
  // this account's registry session.
  return buildBlobURI({ host, cid, name });
}

/**
 * @type {Actions['delete']}
 */
export async function deleteFn(uri) {
  const blob = parseBlobURI(uri);
  if (!blob) return;

  const client = await getSessionClient();
  if (!client) throw new Error(NOT_CONNECTED);

  const host = hostFromApiBase(client.session.apiBase);
  if (blob.host !== host) return;

  // Account files carry their registry name in the path. A name equal to the
  // CID means it was omitted, so resolve the pointer by CID instead.
  let name = blob.name;
  if (name === blob.cid) {
    const files = await listFiles(client.rb);
    name = files.find((file) => file.cid === blob.cid)?.name ?? "";
  }

  if (name) await deleteFile(client.rb, name);
}

/**
 * @type {Actions['createSource']}
 */
export async function createSource(_args) {
  const client = await getSessionClient();
  if (!client) throw new Error(NOT_CONNECTED);

  const now = new Date().toISOString();

  // The account is the source; the File Manager stores this placeholder so
  // the input can list its files and the sync destination stays selectable.
  /** @type {Track} */
  return {
    $type: "sh.diffuse.output.track",
    id: TID.now(),
    createdAt: now,
    updatedAt: now,
    kind: "placeholder",
    uri: accountSourceURI(client.session.apiBase),
  };
}

////////////////////////////////////////////
// ⚡️
////////////////////////////////////////////

ostiary((context) => {
  rpc(context, {
    consult,
    upload,
    delete: deleteFn,
    createSource,
  });
});
