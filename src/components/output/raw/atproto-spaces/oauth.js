import { configureOAuth } from "@atcute/oauth-browser-client";
import { withOAuthContext } from "~/oauth/lock.js";
import { isInvalidTokenResponse } from "~/oauth/response.js";

import {
  AUDIO_FILE_COLLECTION,
  COLLECTIONS,
  EPOCH_COLLECTION,
  HIDDEN_COLLECTION,
  KEYRING_COLLECTION,
  PLAYLIST_ITEM_BUNDLE,
  SETTINGS_SPACE_KEY,
  SETTINGS_SPACE_TYPE,
  SPACE_KEY,
  SPACE_TYPE,
  TRACK_BUNDLE,
} from "./constants.js";
import { AUDIO_MIME_TYPES } from "./files.js";
import {
  CompositeDidDocumentResolver,
  LocalActorResolver,
  PlcDidDocumentResolver,
  WebDidDocumentResolver,
  XrpcHandleResolver,
} from "@atcute/identity-resolver";

import {
  createAuthorizationUrl,
  deleteStoredSession,
  finalizeAuthorization,
  getSession,
  OAuthUserAgent,
  TokenRefreshError,
} from "@atcute/oauth-browser-client";

export { OAuthUserAgent, TokenRefreshError };

/**
 * @import {Session} from "@atcute/oauth-browser-client"
 */

const STORAGE_KEY = "diffuse/output/raw/atproto-spaces/did";

/**
 * Build one space permission string.
 *
 * @param {{
 *   type: string,
 *   skey: string,
 *   authority: string,
 *   manage: boolean,
 *   collections: string[],
 * }} options
 * @returns {string}
 */
function spacePermission({ type, skey, authority, manage, collections }) {
  /** @type {[string, string][]} */
  const params = [["authority", authority], ["skey", skey]];

  for (const action of ["read", "create", "update", "delete"]) {
    params.push(["action", action]);
  }

  if (manage) params.push(["manage", "create"], ["manage", "update"]);

  for (const collection of collections) {
    params.push(["collection", collection]);
  }

  const query = params.map(([key, value]) =>
    `${key}=${encodeURIComponent(value)}`
  ).join("&");

  return `space:${type}?${query}`;
}

/** Collections that live in the library Space. Settings moved out. */
const LIBRARY_COLLECTIONS = [
  ...Object.values(COLLECTIONS).filter(
    (collection) => collection !== COLLECTIONS.settings,
  ),
  PLAYLIST_ITEM_BUNDLE,
  TRACK_BUNDLE,
  KEYRING_COLLECTION,
  HIDDEN_COLLECTION,
  AUDIO_FILE_COLLECTION,
];

/** The settings Space only holds settings and its keyring. */
const SETTINGS_COLLECTIONS = [
  COLLECTIONS.settings,
  KEYRING_COLLECTION,
];

/**
 * The permission requested for the account's own library.
 *
 * `read` (not `read_self`) is required once the library is shared, because the
 * owner reads members' repos through a space credential.
 */
export const PERSONAL_SPACE_SCOPE = spacePermission({
  type: SPACE_TYPE,
  skey: SPACE_KEY,
  authority: "self",
  manage: true,
  collections: [...LIBRARY_COLLECTIONS, EPOCH_COLLECTION],
});

/**
 * The permission requested when joining another account's library.
 *
 * The authority is not known until an invite is opened, and client metadata is
 * static, so this is declared and requested as `authority=*`. The space host's
 * member list still decides what the account can actually reach.
 */
export const SHARED_SPACE_SCOPE = spacePermission({
  type: SPACE_TYPE,
  skey: SPACE_KEY,
  authority: "*",
  manage: false,
  collections: LIBRARY_COLLECTIONS,
});

/**
 * The permission for the account's private settings Space.
 *
 * It is always personal and independent of whichever library the account is
 * using, so settings never end up under a shared group key.
 */
export const SETTINGS_SPACE_SCOPE = spacePermission({
  type: SETTINGS_SPACE_TYPE,
  skey: SETTINGS_SPACE_KEY,
  authority: "self",
  manage: true,
  collections: SETTINGS_COLLECTIONS,
});

/**
 * Blob upload permissions: `application/octet-stream` for CBOR bundles and one
 * `blob:<mime>` per audio type, because audio files are uploaded with their
 * real MIME type so the PDS serves them with the right Content-Type.
 */
const BLOB_SCOPE = ["application/octet-stream", ...AUDIO_MIME_TYPES]
  .map((type) => `blob:${type}`)
  .join(" ");

/**
 * The complete set of scopes declared in the client metadata.
 *
 * Authorization servers match requested permissions against these strings; the
 * earlier single wildcard permission was rejected with `invalid_scope`.
 */
export const SPACES_SCOPE =
  `atproto ${BLOB_SCOPE} ${PERSONAL_SPACE_SCOPE} ${SHARED_SPACE_SCOPE} ${SETTINGS_SPACE_SCOPE}`;

/**
 * The scope to request for a session.
 *
 * Both library permissions are requested so a device without a stored target
 * can discover and reattach a shared library the account already belongs to.
 * The Space host's member list still decides which Space the account can
 * actually reach.
 *
 * @returns {string}
 */
export function spaceScope() {
  return SPACES_SCOPE;
}
const STORAGE_NAME = "diffuse/output/raw/atproto-spaces/atcute/oauth";
const CLIENT_KEY = "diffuse/output/raw/atproto-spaces";
const OWNER = "diffuse/output/raw/atproto-spaces";

// CONFIGURE
// =========

let redirect_uri = location.origin + location.pathname + location.search;

const isLocalDev = redirect_uri.startsWith("http://127.0.0.1") ||
  redirect_uri.startsWith("http://localhost");

if (!isLocalDev) {
  redirect_uri = location.origin + "/oauth/callback";
}

const client_id = isLocalDev
  ? `http://localhost/?redirect_uri=${encodeURIComponent(redirect_uri)}&scope=${
    encodeURIComponent(SPACES_SCOPE)
  }`
  : /** @type {any} */ (import.meta).env?.ATPROTO_SPACES_CLIENT_ID ??
    "https://diffuse.sh/latest/components/output/raw/atproto-spaces/oauth-client-metadata.json";

const OAUTH_CONFIG = {
  metadata: {
    client_id,
    redirect_uri,
  },
  storageName: STORAGE_NAME,
  identityResolver: new LocalActorResolver({
    handleResolver: new XrpcHandleResolver({
      serviceUrl: "https://public.api.bsky.app",
    }),
    didDocumentResolver: new CompositeDidDocumentResolver({
      methods: {
        plc: new PlcDidDocumentResolver(),
        web: new WebDidDocumentResolver(),
      },
    }),
  }),
};

/**
 * Configure the shared atcute OAuth library for the Spaces output.
 *
 * `@atcute/oauth-browser-client` keeps its database and client id in module
 * globals shared with the publish and scrobbler modules. Whichever module
 * called `configureOAuth()` last owns the globals, and token refresh reads and
 * writes through them. Every operation must therefore re-configure while
 * holding the shared lock.
 */
function configure() {
  configureOAuth(OAUTH_CONFIG);
}

/**
 * Run `fn` with the library configured for this module, holding the shared
 * OAuth lock for the whole operation.
 *
 * @template T
 * @param {() => T | Promise<T>} fn
 * @returns {Promise<T>}
 */
export function withOAuth(fn) {
  return withOAuthContext(OWNER, configure, fn);
}

/**
 * Wrap an agent's `handle()` so every request runs under the shared OAuth
 * lock, and a rejected access token is explicitly recovered.
 *
 * `OAuthUserAgent.handle()` swallows a failed token refresh and returns the
 * original 401, which is indistinguishable from a dead session. Retrying the
 * refresh here lets a transient failure propagate as its own error (leaving
 * the stored session intact); only a definitive session failure clears it
 * and throws `TokenRefreshError`.
 *
 * @param {OAuthUserAgent} agent
 * @returns {OAuthUserAgent}
 */
export function withAuthorizedAgent(agent) {
  const originalHandle = agent.handle.bind(agent);

  agent.handle = async (pathname, init) => {
    return await withOAuthContext(OWNER, configure, async () => {
      const rejected = agent.session.token.access;
      const response = await originalHandle(pathname, init);

      if (!isInvalidTokenResponse(response)) return response;

      // `handle()` already tried to refresh and swallowed the error. Retry
      // explicitly so transient failures propagate instead of looking like a
      // revoked session.
      try {
        await agent.getSession({ staleAccessToken: rejected });
      } catch (err) {
        if (err instanceof TokenRefreshError) {
          clearStoredSessionUnlocked();
        }
        throw err;
      }

      return await originalHandle(pathname, init);
    });
  };

  return agent;
}

/**
 * Resolve an actor (handle or DID) to its PDS origin.
 *
 * Used when a shared library has to read a writer's repo from its own PDS.
 *
 * @param {string} identifier
 * @returns {Promise<string>}
 */
export async function resolvePds(identifier) {
  const actor = await OAUTH_CONFIG.identityResolver.resolve(
    /** @type {any} */ (identifier),
  );
  return /** @type {string} */ (actor.pds);
}

/**
 * Resolve a handle or DID to its DID.
 *
 * @param {string} identifier
 * @returns {Promise<string>}
 */
export async function resolveDid(identifier) {
  const actor = await OAUTH_CONFIG.identityResolver.resolve(
    /** @type {any} */ (identifier),
  );
  return /** @type {string} */ (actor.did);
}

/**
 * The DID from the last stored Spaces session, if any.
 *
 * The local settings store uses it when the session cannot be restored yet
 * (for example while starting offline).
 *
 * @returns {string | null}
 */
export function getStoredDid() {
  try {
    return localStorage.getItem(STORAGE_KEY);
  } catch {
    return null;
  }
}

/**
 * Resolve a DID to its verified handle.
 *
 * Uses the DID document (`alsoKnownAs`) plus handle verification, so it works
 * for accounts on any PDS. Returns `null` when the account has no valid handle.
 *
 * @param {string} did
 * @returns {Promise<string | null>}
 */
export async function resolveHandle(did) {
  try {
    const actor = await OAUTH_CONFIG.identityResolver.resolve(
      /** @type {any} */ (did),
    );
    const handle = /** @type {unknown} */ (actor?.handle);

    return typeof handle === "string" && handle !== "handle.invalid"
      ? handle
      : null;
  } catch {
    return null;
  }
}

/**
 * Delete the stored session and the persisted DID.
 *
 * Must only be called while holding the OAuth lock, after `configure()`.
 */
function clearStoredSessionUnlocked() {
  const did = localStorage.getItem(STORAGE_KEY);

  if (did) {
    deleteStoredSession(asDid(did));
  }

  localStorage.removeItem(STORAGE_KEY);
}

/**
 * @param {string} did
 * @returns {`did:${string}:${string}`}
 */
function asDid(did) {
  return /** @type {`did:${string}:${string}`} */ (did);
}

// LOGIN
// =====

/**
 * Initiate the OAuth authorization flow for a handle or DID.
 * Navigates the browser away to the authorization server.
 *
 * `target` is the space uri this session should be able to reach. When it is
 * omitted the grant is for the account's own space and includes management
 * actions; a joined shared library asks only for read/write on that owner's
 * space.
 *
 * @param {string} identifier
 */
export function login(identifier) {
  const scope = spaceScope();

  return withOAuthContext(OWNER, configure, async () => {
    localStorage.setItem(
      "oauth/callback/redirect_path",
      location.pathname + location.search,
    );

    localStorage.setItem("oauth/pending-client", CLIENT_KEY);

    const authUrl = await createAuthorizationUrl({
      target: { type: "account", identifier: /** @type {any} */ (identifier) },
      scope,
    });

    location.assign(authUrl.toString());
  });
}

// SESSION RESTORE / CALLBACK
// ==========================

/**
 * Consume an OAuth error the authorization server redirected back with, when it
 * belongs to this client.
 *
 * A denied authorization carries `error` in the fragment but no `code`, so
 * `restoreOrFinalize` never sees it. Without this, the error stays in the URL
 * and the flow cannot be told apart from a stale fragment.
 *
 * @returns {{ error: string, description: string | null } | null}
 */
export function takeCallbackError() {
  const params = new URLSearchParams(location.hash.slice(1));
  const error = params.get("error");

  if (!error) return null;
  if (localStorage.getItem("oauth/pending-client") !== CLIENT_KEY) return null;

  localStorage.removeItem("oauth/pending-client");
  history.replaceState(null, "", location.pathname + location.search);

  return { error, description: params.get("error_description") };
}

/**
 * Attempt to restore an existing session or finalize an OAuth callback.
 * Returns the session if successful, or `null` if there is no session to
 * restore. Transient failures (offline, timeouts, auth server errors) are
 * re-thrown and leave the stored session untouched, so a later attempt can
 * still refresh it. The stored session is only discarded when it is
 * definitively unusable (revoked / expired refresh token).
 *
 * @returns {Promise<{ session: Session | null, finalized: boolean }>}
 */
export function restoreOrFinalize() {
  return withOAuthContext(OWNER, configure, async () => {
    const loc = globalThis.location;

    // The library uses response_mode=fragment, so OAuth params arrive in the
    // URL hash rather than the query string.
    const params = new URLSearchParams(loc.hash.slice(1));

    if (
      params.has("code") &&
      localStorage.getItem("oauth/pending-client") === CLIENT_KEY
    ) {
      // Finalize first; only clear the pending marker once it succeeds. If the
      // page reloads mid-exchange (e.g. a prelude change), the marker survives
      // so the reloaded page can retry instead of silently dropping the login.
      const result = await finalizeAuthorization(params);

      localStorage.removeItem("oauth/pending-client");

      history.replaceState(null, "", loc.pathname + loc.search);

      localStorage.setItem(STORAGE_KEY, result.session.info.sub);

      return { session: result.session, finalized: true };
    }

    const did = localStorage.getItem(STORAGE_KEY);

    if (did) {
      try {
        // Restoring is only used to render connection state. Refresh tokens
        // rotate on every use, so don't spend one (and risk losing the new
        // token to a page navigation) until a request actually needs it.
        return {
          session: await getSession(asDid(did), { allowStale: true }),
          finalized: false,
        };
      } catch (err) {
        // A `TokenRefreshError` means the refresh token was rejected (revoked
        // or expired). Anything else is transient: keep the stored session so
        // a flaky network at page load doesn't permanently log the user out.
        if (err instanceof TokenRefreshError) {
          console.warn(
            "ATProto Spaces: stored session is no longer valid",
            err,
          );
          clearStoredSessionUnlocked();
          return { session: null, finalized: false };
        }

        throw err;
      }
    }

    return { session: null, finalized: false };
  });
}

// CLEAR SESSION
// =============

/**
 * Remove stored session data without contacting the server.
 * Used when the session has already been revoked.
 *
 * @returns {Promise<void>}
 */
export function clearStoredSession() {
  return withOAuth(() => {
    clearStoredSessionUnlocked();
  });
}

// LOGOUT
// ======

/**
 * Sign out and revoke the current session.
 *
 * @param {OAuthUserAgent} agent
 */
export function logout(agent) {
  return withOAuth(async () => {
    const did = localStorage.getItem(STORAGE_KEY);

    try {
      await agent.signOut();
    } catch {
      // Revocation failed (e.g. already revoked or offline); the local session
      // is still removed below.
      if (did) {
        deleteStoredSession(asDid(did));
      }
    }

    localStorage.removeItem(STORAGE_KEY);
  });
}
