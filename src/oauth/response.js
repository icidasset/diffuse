/**
 * Whether a response rejected the request's access token (as opposed to a
 * permission error, a DPoP nonce challenge, or an unrelated 401).
 *
 * Mirrors the check `OAuthUserAgent.handle()` uses to decide whether a 401 is
 * worth a token refresh.
 *
 * @param {Response} response
 * @returns {boolean}
 *
 * @example Only DPoP/Bearer invalid_token 401s count
 * ```js
 * import { isInvalidTokenResponse } from "~/oauth/response.js";
 *
 * const rejected = new Response(null, {
 *   status: 401,
 *   headers: { "www-authenticate": 'DPoP error="invalid_token"' },
 * });
 * const nonce = new Response(null, {
 *   status: 401,
 *   headers: { "www-authenticate": 'DPoP error="use_dpop_nonce"' },
 * });
 *
 * if (!isInvalidTokenResponse(rejected)) throw new Error("expected invalid token");
 * if (isInvalidTokenResponse(nonce)) throw new Error("expected nonce challenge");
 * if (isInvalidTokenResponse(new Response(null, { status: 200 }))) {
 *   throw new Error("expected 200 to be ignored");
 * }
 * ```
 */
export function isInvalidTokenResponse(response) {
  if (response.status !== 401) return false;

  const header = response.headers.get("www-authenticate");
  return header !== null &&
    (header.startsWith("Bearer ") || header.startsWith("DPoP ")) &&
    header.includes('error="invalid_token"');
}
