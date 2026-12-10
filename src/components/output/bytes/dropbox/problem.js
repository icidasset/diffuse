import {
  DROPBOX_AUTH_MESSAGE,
  DROPBOX_NETWORK_MESSAGE,
  DROPBOX_QUOTA_MESSAGE,
  DROPBOX_RATE_MESSAGE,
  DROPBOX_SERVER_MESSAGE,
} from "~/components/input/dropbox/constants.js";

/**
 * @import {OutputProblem} from "@specs/components/output/types.d.ts"
 */

/** A Dropbox output failure that already carries a user-facing problem. */
export class DropboxOutputError extends Error {
  /** @param {OutputProblem} problem */
  constructor(problem) {
    super(problem.message);
    this.name = "DropboxOutputError";
    this.problem = problem;
  }
}

/**
 * @param {unknown} err
 * @returns {OutputProblem}
 */
export function problemFromDropboxError(err) {
  if (err instanceof DropboxOutputError) return err.problem;

  if (err instanceof TypeError || err instanceof DOMException) {
    return {
      kind: "network",
      message: DROPBOX_NETWORK_MESSAGE,
      code: err.name,
    };
  }

  return {
    kind: "other",
    message: err instanceof Error && err.message
      ? `Dropbox sync failed: ${err.message}`
      : "Dropbox sync failed.",
  };
}

/**
 * Classify a non-ok Dropbox file response.
 *
 * Download returns 409 with `path/not_found` for a file that does not exist
 * yet; that is a normal first sync and must not look like an error.
 *
 * @param {Response} resp
 * @param {string} fallback - Message when the response has no useful detail.
 * @returns {Promise<{ missing: true } | { problem: OutputProblem }>}
 */
export async function classifyDropboxResponse(resp, fallback) {
  const text = await resp.text().catch(() => "");

  /** @type {any} */
  let body;
  try {
    body = JSON.parse(text);
  } catch {
    body = undefined;
  }

  const summary = typeof body?.error_summary === "string"
    ? body.error_summary
    : "";
  const code = summary.split("/")[0] || undefined;

  if (resp.status === 409 && summary.includes("not_found")) {
    return { missing: true };
  }

  if (resp.status === 401 || resp.status === 403) {
    return {
      problem: {
        kind: "auth",
        status: resp.status,
        code,
        message: DROPBOX_AUTH_MESSAGE,
      },
    };
  }

  if (resp.status === 429) {
    return {
      problem: {
        kind: "rate-limit",
        status: resp.status,
        code,
        message: DROPBOX_RATE_MESSAGE,
      },
    };
  }

  if (resp.status === 507 || summary.includes("insufficient_space")) {
    return {
      problem: {
        kind: "quota",
        status: resp.status,
        code,
        message: DROPBOX_QUOTA_MESSAGE,
      },
    };
  }

  if (resp.status >= 500) {
    return {
      problem: {
        kind: "server",
        status: resp.status,
        code,
        message: DROPBOX_SERVER_MESSAGE,
      },
    };
  }

  return {
    problem: {
      kind: "other",
      status: resp.status,
      code,
      message: summary ? `${fallback} (${summary.slice(0, 200)})` : fallback,
    },
  };
}
