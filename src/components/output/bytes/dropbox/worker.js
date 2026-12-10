import { ostiary, rpc } from "~/common/worker.js";

import { getFile, putFile } from "./common.js";
import { problemFromDropboxError } from "./problem.js";

/**
 * @import {DropboxOutputWorkerActions} from "@specs/components/output/bytes/dropbox/types.d.ts"
 */

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * @type {DropboxOutputWorkerActions["get"]}
 */
export async function get({ refreshToken, name }) {
  try {
    return { ok: true, data: await getFile(refreshToken, name) };
  } catch (err) {
    console.warn("Failed to get Dropbox file:", err);
    return { ok: false, problem: problemFromDropboxError(err) };
  }
}

/**
 * @type {DropboxOutputWorkerActions["put"]}
 */
export async function put({ refreshToken, data, name }) {
  try {
    await putFile(refreshToken, name, data);
    return { ok: true, data: undefined };
  } catch (err) {
    console.warn("Failed to put Dropbox file:", err);
    return { ok: false, problem: problemFromDropboxError(err) };
  }
}

////////////////////////////////////////////
// ⚡️
////////////////////////////////////////////

ostiary((context) => {
  rpc(context, {
    get,
    put,
  });
});
