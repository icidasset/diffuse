import { S3Errors } from "@bradenmacdonald/s3-lite-client";

/**
 * @import {OutputProblem} from "@specs/components/output/types.d.ts"
 */

/** Error codes that mean the credentials or their permissions are wrong. */
const AUTH_CODES = new Set([
  "AccessDenied",
  "AccountProblem",
  "ExpiredToken",
  "InvalidAccessKeyId",
  "InvalidToken",
  "SignatureDoesNotMatch",
  "TokenRefreshRequired",
]);

const NETWORK_MESSAGE =
  "Could not reach S3. Your library is saved locally and will sync when it reconnects.";
const AUTH_MESSAGE =
  "Your S3 credentials are no longer valid. Reconnect S3 to resume syncing.";
const CONFIG_MESSAGE =
  "The S3 configuration is invalid. Reconnect S3 to fix it.";
const RATE_MESSAGE =
  "S3 is rate-limiting requests. Syncing will resume shortly.";
const SERVER_MESSAGE =
  "S3 is having trouble right now. Your library is saved locally and will sync when it recovers.";

/**
 * A missing object is a normal first-sync state, not a problem.
 *
 * @param {unknown} err
 */
export function isMissingS3Error(err) {
  return err instanceof S3Errors.ServerError &&
    (err.code === "NoSuchKey" ||
      (err.statusCode === 404 && err.code !== "NoSuchBucket"));
}

/**
 * Turn an S3 client error into a user-facing problem.
 *
 * @param {unknown} err
 * @returns {OutputProblem}
 */
export function classifyS3Error(err) {
  if (err instanceof S3Errors.ServerError) {
    const code = err.code;
    const status = err.statusCode;

    if (code === "NoSuchBucket") {
      return { kind: "config", message: CONFIG_MESSAGE, status, code };
    }

    if (status === 401 || status === 403 || (code && AUTH_CODES.has(code))) {
      return { kind: "auth", message: AUTH_MESSAGE, status, code };
    }

    if (status === 429) {
      return { kind: "rate-limit", message: RATE_MESSAGE, status, code };
    }

    if (status >= 500) {
      return { kind: "server", message: SERVER_MESSAGE, status, code };
    }

    return {
      kind: "other",
      message: err.message ? `S3 sync failed: ${err.message}` : "S3 sync failed.",
      status,
      code,
    };
  }

  // The client's configuration errors all derive from S3Error.
  if (err instanceof S3Errors.S3Error) {
    return { kind: "config", message: CONFIG_MESSAGE, code: err.name };
  }

  if (err instanceof TypeError || err instanceof DOMException) {
    return { kind: "network", message: NETWORK_MESSAGE, code: err.name };
  }

  return {
    kind: "other",
    message: err instanceof Error && err.message
      ? `S3 sync failed: ${err.message}`
      : "S3 sync failed.",
  };
}
