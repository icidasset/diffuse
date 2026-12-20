/**
 * Generic service-worker proxy URLs for authenticated HTTP requests.
 *
 * Browsers cannot attach custom auth headers to media-element URLs, and
 * cross-origin URLs cannot be intercepted by a service worker. This helper
 * builds a same-origin URL carrying an upstream target URL and request headers;
 * the service worker's credential interceptor strips the parameters, attaches
 * the headers, and fetches the target.
 */

import { base64url } from "iso-base/rfc4648";

/** Path suffix the service worker intercepts for proxied requests. */
export const AUTH_PROXY_PATH_SUFFIX = "/__diffuse/proxy";

const URL_PARAM = "diffuse:url";
const HEADERS_PARAM = "diffuse:headers";
const SIZE_PARAM = "diffuse:size";

/**
 * @param {Record<string, string>} headers
 * @returns {string}
 */
function encodeHeaders(headers) {
  const bytes = new TextEncoder().encode(JSON.stringify(headers));
  return base64url.encode(bytes);
}

/**
 * @param {string} value
 * @returns {Record<string, string> | null}
 */
function decodeHeaders(value) {
  try {
    const parsed = JSON.parse(
      new TextDecoder().decode(base64url.decode(value)),
    );
    if (!parsed || typeof parsed !== "object" || Array.isArray(parsed)) {
      return null;
    }

    /** @type {Record<string, string>} */
    const headers = {};
    for (const [name, headerValue] of Object.entries(parsed)) {
      if (
        typeof headerValue !== "string" ||
        /[\r\n]/.test(name) || /[\r\n]/.test(headerValue)
      ) {
        return null;
      }
      headers[name] = headerValue;
    }
    return headers;
  } catch {
    return null;
  }
}

/**
 * Build a same-origin URL that the service worker proxies to `url` with
 * `headers`.
 *
 * @param {string} base URL whose directory contains the service worker scope
 *   (normally `location.href`).
 * @param {{ url: string; headers: Record<string, string>; size?: number }} options
 * @returns {string}
 */
export function buildAuthProxyURL(base, options) {
  const proxy = new URL(`.${AUTH_PROXY_PATH_SUFFIX}`, base);
  proxy.searchParams.set(URL_PARAM, options.url);
  proxy.searchParams.set(HEADERS_PARAM, encodeHeaders(options.headers));
  if (typeof options.size === "number" && Number.isFinite(options.size)) {
    proxy.searchParams.set(SIZE_PARAM, String(options.size));
  }
  return proxy.href;
}

/**
 * Parse a proxied request URL into the upstream request.
 *
 * Returns `null` for any error or missing parameter so the service worker
 * falls through to its normal handling.
 *
 * @param {string} value
 * @returns {{
 *   url: string;
 *   headers: Record<string, string>;
 *   size?: number;
 * } | null}
 */
export function parseAuthProxyURL(value) {
  let proxy;
  try {
    proxy = new URL(value);
  } catch {
    return null;
  }

  if (!proxy.pathname.endsWith(AUTH_PROXY_PATH_SUFFIX)) return null;

  const targetValue = proxy.searchParams.get(URL_PARAM);
  const headersValue = proxy.searchParams.get(HEADERS_PARAM);
  if (!targetValue || !headersValue) return null;

  let target;
  try {
    target = new URL(targetValue);
  } catch {
    return null;
  }

  if (target.protocol !== "https:" && target.protocol !== "http:") return null;

  const headers = decodeHeaders(headersValue);
  if (!headers) return null;

  const rawSize = proxy.searchParams.get(SIZE_PARAM);
  const size = rawSize && /^\d+$/.test(rawSize)
    ? Number.parseInt(rawSize, 10)
    : undefined;

  return { url: target.href, headers, size };
}
