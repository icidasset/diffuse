/**
 * Cross-PDS reader for an AT Protocol Space.
 *
 * A Space's records are spread across the repos of its writers, so reading one
 * means reading every repo from its own PDS. A repo host only serves space
 * records to a caller that presents a **space credential** together with an
 * HTTP Message Signature by the key the credential is bound to.
 *
 * The credential is obtained by trading a 60-second delegation token from the
 * user's own PDS with the space host (`authorizeSpaceSync`). One credential
 * reads the whole Space; this reader caches it until shortly before it expires.
 *
 * `fetchOAuth` must perform an authenticated XRPC request against the user's
 * own PDS (the element passes its OAuth agent's `handle`). `resolve` maps a DID
 * to its PDS origin.
 */

import {
  createSpaceCredentialKey,
  credentialKeyId,
  jwtExpiresAt,
  signSpaceRequest,
} from "./credentials.js";
import { parseSpaceRef } from "./constants.js";
import { resolvePds as defaultResolvePds } from "./oauth.js";

/** Refresh the credential this long before it expires. */
const REFRESH_MARGIN_MS = 60_000;

/** Default credential lifetime when the JWT has no readable `exp`. */
const DEFAULT_LIFETIME_MS = 9 * 60_000;

/**
 * @typedef {Object} SpaceReaderOptions
 * @property {string} space `at:space/<did>/<type>/<skey>`
 * @property {(pathname: string, init?: RequestInit) => Promise<Response>} fetchOAuth
 * @property {(did: string) => Promise<string>} [resolve]
 * @property {typeof fetch} [fetchImpl]
 */

/**
 * Create a reader for one space.
 *
 * @param {SpaceReaderOptions} options
 */
export function createSpaceReader({
  space,
  fetchOAuth,
  resolve = defaultResolvePds,
  fetchImpl = fetch,
}) {
  const { authority } = parseSpaceRef(space);

  /** @type {string | null} */
  let credential = null;
  /** @type {Awaited<ReturnType<typeof createSpaceCredentialKey>> | null} */
  let credentialKey = null;
  let expiresAt = 0;

  /**
   * Authorization in flight. Parallel collection reads must share one
   * exchange: two runs would generate two key pairs, and a signature could be
   * made with one key while the request carried the other's credential.
   *
   * @type {Promise<void> | null}
   */
  let authorizing = null;

  async function authorize() {
    const authorityPds = await resolve(authority);

    const tokenResponse = await fetchOAuth(
      `/xrpc/com.atproto.space.getDelegationToken?space=${
        encodeURIComponent(space)
      }`,
    );

    if (!tokenResponse.ok) {
      throw await responseError(
        tokenResponse,
        "/xrpc/com.atproto.space.getDelegationToken",
      );
    }

    const tokenBody = await tokenResponse.json();
    const nextKey = await createSpaceCredentialKey();

    const response = await fetchImpl(
      new URL("/xrpc/com.atproto.space.authorizeSpaceSync", authorityPds),
      {
        method: "POST",
        headers: { "content-type": "application/json" },
        body: JSON.stringify({
          space,
          credentialKey: nextKey.didKey,
          delegationToken: tokenBody.token,
        }),
      },
    );

    if (!response.ok) {
      throw await responseError(
        response,
        `${authorityPds}/xrpc/com.atproto.space.authorizeSpaceSync`,
      );
    }

    const body = await response.json();
    const nextCredential = body.credential;

    if (typeof nextCredential !== "string") {
      throw new Error("The space host did not return a credential.");
    }

    // Assign the credential and its key together, after every await, so a
    // concurrent reader can never observe one without the other.
    credentialKey = nextKey;
    credential = nextCredential;
    expiresAt = jwtExpiresAt(nextCredential) ??
      Date.now() + DEFAULT_LIFETIME_MS;
  }

  /** @returns {Promise<void>} */
  async function ensureCredential() {
    if (
      credential !== null && credentialKey !== null &&
      Date.now() < expiresAt - REFRESH_MARGIN_MS
    ) {
      return;
    }

    if (!authorizing) {
      authorizing = authorize().finally(() => {
        authorizing = null;
      });
    }

    await authorizing;
  }

  /**
   * @param {string} audience
   * @returns {Promise<Record<string, string>>}
   */
  async function headersFor(audience) {
    await ensureCredential();

    const key = credentialKey;
    const token = credential;

    if (!key || !token) {
      throw new Error("The space credential is unavailable.");
    }

    const kid = credentialKeyId(token);
    if (kid && kid !== key.didKey) {
      throw new Error(
        "The space credential is bound to a different key than the one used to sign the request.",
      );
    }

    return await signSpaceRequest({ credential: token, audience, key });
  }

  /**
   * @param {URL} url
   * @returns {string}
   */
  function context(url) {
    return `${url.origin}${url.pathname}`;
  }

  /**
   * @param {URL} url
   * @param {string} audience
   * @returns {Promise<any>}
   */
  async function signedJson(url, audience) {
    const response = await fetchImpl(url, { headers: await headersFor(audience) });

    if (!response.ok) throw await responseError(response, context(url));

    return await response.json();
  }

  /**
   * Signed headers for reading from one writer's PDS, plus the credential's
   * expiry in Unix seconds.
   *
   * @param {string} audience Writer DID (the repo being read).
   * @returns {Promise<{ headers: Record<string, string>; expiresAt: number }>}
   */
  async function signedHeaders(audience) {
    const headers = await headersFor(audience);
    return { headers, expiresAt: Math.floor(expiresAt / 1000) };
  }

  /**
   * The latest state of every repo in the space's writer set.
   *
   * Returns the union entries from `com.atproto.space.listWriters`:
   * `#repoWrite` items carry `repo` and `repoRev`, `#repoRemoved` items mark a
   * repo that left the writer set.
   *
   * Cached briefly: the app reads several collections at once, and each read
   * asking the host for the writer set is both wasteful and more traffic than
   * the short-lived credential needs.
   *
   * @type {{ at: number, repos: any[] } | null}
   */
  let writersCache = null;

  /**
   * @returns {Promise<any[]>}
   */
  async function listWriters() {
    if (writersCache && Date.now() - writersCache.at < 5_000) {
      return writersCache.repos;
    }

    const pds = await resolve(authority);
    /** @type {any[]} */
    const repos = [];
    /** @type {string | undefined} */
    let cursor;

    do {
      const url = new URL("/xrpc/com.atproto.space.listWriters", pds);
      url.searchParams.set("space", space);
      url.searchParams.set("limit", "1000");
      if (cursor) url.searchParams.set("cursor", cursor);

      const page = await signedJson(url, authority);
      repos.push(...(page.repos ?? []));
      cursor = page.cursor;
    } while (cursor);

    writersCache = { at: Date.now(), repos };
    return repos;
  }

  /**
   * List records from one writer's repo in the space.
   *
   * @param {string} repo DID of the writer.
   * @param {string} collection NSID, or an empty string for every collection.
   * @returns {Promise<any[]>}
   */
  async function listRecords(repo, collection) {
    const pds = await resolve(repo);
    /** @type {any[]} */
    const records = [];
    /** @type {string | undefined} */
    let cursor;

    do {
      const url = new URL("/xrpc/com.atproto.space.listRecords", pds);
      url.searchParams.set("space", space);
      url.searchParams.set("repo", repo);
      url.searchParams.set("limit", "1000");
      if (collection) url.searchParams.set("collection", collection);
      if (cursor) url.searchParams.set("cursor", cursor);

      const page = await signedJson(url, repo);
      records.push(...(page.records ?? []));
      cursor = page.cursor;
    } while (cursor);

    return records;
  }

  /**
   * Fetch a blob from one writer's repo in the space.
   *
   * @param {string} repo DID of the writer.
   * @param {string} cid Blob CID.
   * @returns {Promise<Uint8Array>}
   */
  async function getBlob(repo, cid) {
    const pds = await resolve(repo);
    const url = new URL("/xrpc/com.atproto.space.getBlob", pds);
    url.searchParams.set("space", space);
    url.searchParams.set("repo", repo);
    url.searchParams.set("cid", cid);

    const response = await fetchImpl(url, {
      headers: await headersFor(repo),
    });

    if (!response.ok) throw await responseError(response, context(url));

    return new Uint8Array(await response.arrayBuffer());
  }

  return { space, authority, listWriters, listRecords, getBlob, signedHeaders };
}

/**
 * @param {Response} response
 * @param {string} [context]
 * @returns {Promise<Error>}
 */
async function responseError(response, context) {
  let detail = response.statusText;

  try {
    const body = await response.json();
    detail = body.error
      ? `${body.error}${body.message ? `: ${body.message}` : ""}`
      : JSON.stringify(body);
  } catch {
    // Keep the status text.
  }

  const where = context ? ` (${context})` : "";

  return new Error(`Space request failed${where} (${response.status}): ${detail}`);
}
