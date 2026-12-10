import { createClient } from "~/components/input/s3/common.js";
import { ostiary, rpc } from "~/common/worker.js";

import { OBJECT_PREFIX } from "./constants.js";
import { classifyS3Error, isMissingS3Error } from "./problem.js";

/**
 * @import {S3OutputWorkerActions} from "@specs/components/output/bytes/s3/types.d.ts"
 */

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * @type {S3OutputWorkerActions["get"]}
 */
export async function get({ bucket, name }) {
  try {
    const client = createClient(bucket);
    const path = bucket.path.replace(/(^\/+|\/+$)/g, "");
    const key = path
      ? `${path}/${OBJECT_PREFIX}${name}`
      : `${OBJECT_PREFIX}${name}`;

    const response = await client.getObject(key);
    const buffer = await response.arrayBuffer();
    return { ok: true, data: new Uint8Array(buffer) };
  } catch (err) {
    // A key that doesn't exist yet is a normal first sync, not a failure.
    if (isMissingS3Error(err)) return { ok: true, data: undefined };

    console.warn("Failed to get S3 object:", err);
    return { ok: false, problem: classifyS3Error(err) };
  }
}

/**
 * @type {S3OutputWorkerActions["put"]}
 */
export async function put({ bucket, data, name }) {
  try {
    const client = createClient(bucket);
    const path = bucket.path.replace(/(^\/+|\/+$)/g, "");
    const key = path
      ? `${path}/${OBJECT_PREFIX}${name}`
      : `${OBJECT_PREFIX}${name}`;

    await client.putObject(key, data);
    return { ok: true, data: undefined };
  } catch (err) {
    console.warn("Failed to put S3 object:", err);
    return { ok: false, problem: classifyS3Error(err) };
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
