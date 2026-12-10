import {
  getAccessTokenResult,
  invalidateAccessToken,
} from "~/components/input/dropbox/common.js";

import { APP_KEY } from "./constants.js";
import {
  DropboxOutputError,
  classifyDropboxResponse,
} from "./problem.js";

/**
 * Dropbox API paths must be absolute (start with `/`) or empty for the app
 * folder root. The output element builds keys like `"facets"` or
 * `"namespace/facets"` (no leading slash, which is fine for S3 keys but
 * rejected by Dropbox), so normalize them here at the API boundary.
 *
 * @param {string} filePath
 */
function normalizePath(filePath) {
  if (!filePath) return "";
  return filePath.startsWith("/") ? filePath : "/" + filePath;
}

/**
 * Download a file from the Dropbox app folder as raw bytes.
 *
 * A 401 from a cached access token is retried once with a fresh token: the
 * cache may hold a token Dropbox has already rotated out.
 *
 * @param {string} refreshToken - Long-lived refresh token for the output app.
 * @param {string} filePath - Path relative to the app folder root (e.g. "/tracks").
 * @param {number} [retried]
 * @returns {Promise<Uint8Array | undefined>} The file bytes, or undefined if the file doesn't exist.
 */
export async function getFile(refreshToken, filePath, retried = 0) {
  const path = normalizePath(filePath);
  const token = await getAccessTokenResult(refreshToken, APP_KEY);
  if ("problem" in token) throw new DropboxOutputError(token.problem);

  const resp = await fetch(
    "https://content.dropboxapi.com/2/files/download",
    {
      method: "POST",
      headers: {
        "Authorization": `Bearer ${token.accessToken}`,
        "Dropbox-API-Arg": JSON.stringify({ path }),
      },
    },
  );

  if (resp.ok) {
    const buffer = await resp.arrayBuffer();
    return new Uint8Array(buffer);
  }

  if (resp.status === 401 && retried === 0) {
    invalidateAccessToken(refreshToken);
    return await getFile(refreshToken, filePath, 1);
  }

  const result = await classifyDropboxResponse(
    resp,
    `Could not read "${filePath}" from Dropbox.`,
  );

  if ("missing" in result) return undefined;

  throw new DropboxOutputError(result.problem);
}

/**
 * Upload (overwrite) a file in the Dropbox app folder with raw bytes.
 *
 * Uses `mode: "overwrite"` because the output component syncs data files
 * (tracks, playlists, settings, facets) that should replace any previous
 * version, not be auto-renamed.
 *
 * @param {string} refreshToken - Long-lived refresh token for the output app.
 * @param {string} filePath - Path relative to the app folder root (e.g. "/tracks").
 * @param {Uint8Array} data - The bytes to upload.
 * @param {number} [retried]
 */
export async function putFile(refreshToken, filePath, data, retried = 0) {
  const path = normalizePath(filePath);
  const token = await getAccessTokenResult(refreshToken, APP_KEY);
  if ("problem" in token) throw new DropboxOutputError(token.problem);

  const resp = await fetch(
    "https://content.dropboxapi.com/2/files/upload",
    {
      method: "POST",
      headers: {
        "Authorization": `Bearer ${token.accessToken}`,
        "Content-Type": "application/octet-stream",
        "Dropbox-API-Arg": JSON.stringify({
          path,
          mode: "overwrite",
          mute: true,
        }),
      },
      body: new Blob([/** @type {BlobPart} */ (data)]),
    },
  );

  if (resp.ok) return;

  if (resp.status === 401 && retried === 0) {
    invalidateAccessToken(refreshToken);
    return await putFile(refreshToken, filePath, data, 1);
  }

  const result = await classifyDropboxResponse(
    resp,
    `Could not upload "${filePath}" to Dropbox.`,
  );

  if ("missing" in result) {
    throw new DropboxOutputError({
      kind: "other",
      status: resp.status,
      message: `Dropbox reported a missing path while uploading "${filePath}".`,
    });
  }

  throw new DropboxOutputError(result.problem);
}
