import * as IDB from "idb-keyval";
import {
  ApiError,
  CMD,
  delegationTokenSource,
  Firkin,
  inlineInvocation,
  WebCryptoSigner,
} from "@tokono.ma/firkin";

/**
 * @import { BlockCache, TokenSource } from "@tokono.ma/firkin"
 */

/** IndexedDB key for the delegated Firkin account session. */
export const IDB_SESSION = "diffuse/firkin/session";

/**
 * A stable local-storage scope for one server + account.
 *
 * Output state must never be reused across accounts, even when the output
 * method (and therefore its namespace) is the same.
 *
 * @param {{ apiBase: string; did: string }} session
 */
export function sessionScope(session) {
  return `${encodeURIComponent(session.apiBase)}/${session.did}`;
}

/**
 * Whether a Firkin error means the session is no longer accepted.
 *
 * Only explicit authorization failures count: a 404, a 5xx or a network error
 * is not an auth problem and must not make a remote output look unusable.
 *
 * @param {unknown} err
 */
export function isUnauthorized(err) {
  return err instanceof ApiError && (err.status === 401 || err.status === 403);
}

/**
 * The Firkin account session shared by the storage output and the Firkin
 * input/uploader components.
 *
 * The session is a delegated ed25519 key; the account (passkey) is only
 * needed to mint a fresh delegation.
 *
 * @typedef {Object} Session
 * @property {string} apiBase
 * @property {string} did
 * @property {CryptoKey} privateKey
 * @property {Uint8Array} publicKey
 * @property {Uint8Array} proof
 * @property {string} proofCid
 * @property {number} expiresAt - Unix ms.
 * @property {boolean} [inlineProofs] - The server rejected delegation publishing
 *   (or it failed), so tokens carry their proof inline instead of by CID.
 */

/**
 * Read the persisted session, ignoring expired or malformed records.
 *
 * @returns {Promise<Session | undefined>}
 */
export async function readSession() {
  /** @type {Session | undefined} */
  const session = await IDB.get(IDB_SESSION);
  if (!session) return undefined;
  if (session.expiresAt <= Date.now()) return undefined;
  if (!(session.privateKey instanceof CryptoKey)) return undefined;

  return session;
}

/**
 * Serialize session writes across tabs and workers.
 *
 * A read-check-write is only safe when another context cannot land between
 * the read and the write: a sign-in in one tab must never be overwritten by
 * a publish finishing in another.
 *
 * @template T
 * @param {() => Promise<T>} run
 * @returns {Promise<T>}
 */
async function withSessionLock(run) {
  if (typeof navigator !== "undefined" && navigator.locks?.request) {
    return await navigator.locks.request(`diffuse:idb:${IDB_SESSION}`, run);
  }

  return await run();
}

/**
 * @param {Session} session
 */
export async function saveSession(session) {
  await withSessionLock(() => IDB.set(IDB_SESSION, session));
}

export async function deleteSession() {
  await withSessionLock(() => IDB.del(IDB_SESSION));
}

/**
 * Persist a session unless another tab replaced it meanwhile.
 *
 * Publishing can finish after a new sign-in, and that newer session must not
 * be overwritten with the older proof (or its inline fallback). A missing
 * record means the user signed out; never resurrect it.
 *
 * @param {Session} session
 */
async function saveSessionIfCurrent(session) {
  await withSessionLock(async () => {
    const stored =
      /** @type {Session | undefined} */ (await IDB.get(IDB_SESSION));

    if (!stored || stored.proofCid !== session.proofCid) return;

    await IDB.set(IDB_SESSION, session);
  });
}

/**
 * Publish the session delegation to the server's delegation store so tokens
 * can reference it by CID. Idempotent, so it is safe to run on every restore.
 *
 * Falls back to inline proofs on servers that have no delegation store.
 *
 * @param {Session} session
 * @returns {Promise<boolean>} Whether the server now holds the delegation.
 */
export async function publishSessionDelegation(session) {
  const sessionSigner = WebCryptoSigner.fromPersisted(
    session.privateKey,
    session.publicKey,
  );

  const rb = clientForSession({ ...session, inlineProofs: true });

  let published = false;

  try {
    // Bootstrap token: the delegation is not stored yet, so its proof has to
    // travel inline for this one call. Publishing is its own capability.
    const token = await inlineInvocation(sessionSigner, {
      command: `${CMD.delegationPublish}/${session.proofCid}`,
      proofs: [{ proof: session.proof, cid: session.proofCid }],
      expireIn: 60,
    });

    await rb.publishDelegation(
      { proof: session.proof, cid: session.proofCid },
      { token },
    );
    session.inlineProofs = false;
    published = true;
  } catch (err) {
    // A network failure says nothing about the server's store: keep a
    // published session published (its reads may still work), while a fresh
    // sign-in stays on the inline bootstrap shape it started with. A server
    // response (missing store, revoked proof, quota) is a reason to inline.
    // Leave `inlineProofs` untouched on a non-server failure: an absent flag
    // is the by-CID shape just like `false`.
    if (err instanceof ApiError) {
      session.inlineProofs = true;
    }

    console.warn(
      session.inlineProofs
        ? "Could not publish the Firkin session delegation; falling back to inline proofs:"
        : "Could not reach Firkin to publish the session delegation; keeping it published:",
      err,
    );
  }

  try {
    await saveSessionIfCurrent(session);
  } catch (err) {
    console.warn("Could not persist the Firkin session:", err);
  }

  return published;
}

/**
 * Delegations this realm published, so outputs that start together share one
 * request. Keyed by server + proof CID.
 *
 * @type {Map<string, Promise<boolean>>}
 */
const publications = new Map();

/** Recovery publishes currently in flight, by the same key. */
/** @type {Map<string, Promise<boolean>>} */
const recoveries = new Map();

/** When each delegation was last re-published, to bound recovery retries. */
/** @type {Map<string, number>} */
const recoveryAttempts = new Map();

/** Minimum gap between recovery publishes for one delegation. */
export const RECOVERY_COOLDOWN_MS = 60_000;

/**
 * @param {Session} session
 */
function delegationKey(session) {
  return `${session.apiBase}\u0000${session.proofCid}`;
}

/**
 * Make sure a session that references its delegation by CID still has it in
 * the server's store.
 *
 * An instance that was restarted or re-created without its delegation store
 * no longer holds the proof, and every read and write then fails as
 * unauthorized even though the session key is valid. Publishing is idempotent
 * and needs no passkey, so this is cheap insurance against a session looking
 * disconnected.
 *
 * @param {Session} session
 * @returns {Promise<boolean>} Whether the server holds the delegation.
 */
export async function ensureSessionDelegation(session) {
  if (session.inlineProofs) return false;

  const key = delegationKey(session);
  let pending = publications.get(key);

  if (!pending) {
    pending = publishSessionDelegation(session);
    publications.set(key, pending);

    // Only a successful publish is cached. A failure is retried on the next
    // check; one that fell back to inline proofs short-circuits there anyway.
    pending.then(
      (published) => {
        if (!published) publications.delete(key);
      },
      () => publications.delete(key),
    );
  }

  return await pending;
}

/**
 * Re-publish a session's delegation after the server rejected it.
 *
 * Unlike `ensureSessionDelegation`, this ignores the publish cache: a server
 * no longer accepting the proof is exactly the case worth retrying. It is
 * limited to one attempt per delegation per minute, so a revoked or expired
 * delegation cannot cause a retry loop.
 *
 * Resolves true when the caller should retry its operation: the delegation
 * was published again, or publishing failed and the session fell back to
 * inline proofs (a shape that does not need the store). An inline session
 * has nothing to republish, but with `allowInline` it still gets one bounded
 * retry with a fresh token — a replay rejection (403) on a mutation is
 * transient and succeeds once retried with a newly minted invocation.
 *
 * @param {Session} session
 * @param {{ allowInline?: boolean }} [options]
 * @returns {Promise<boolean>}
 */
export function republishSessionDelegation(session, options = {}) {
  const key = delegationKey(session);

  const pending = recoveries.get(key);
  if (pending) return pending;

  const last = recoveryAttempts.get(key) ?? 0;
  if (Date.now() - last < RECOVERY_COOLDOWN_MS) {
    return Promise.resolve(false);
  }

  if (session.inlineProofs) {
    if (!options.allowInline) return Promise.resolve(false);

    recoveryAttempts.set(key, Date.now());
    return Promise.resolve(true);
  }

  recoveryAttempts.set(key, Date.now());

  const run = publishSessionDelegation(session).then(
    (published) => published || session.inlineProofs === true,
    () => false,
  );

  recoveries.set(key, run);
  run.finally(() => {
    if (recoveries.get(key) === run) recoveries.delete(key);
  });

  return run;
}

/**
 * Build a Firkin client for a delegated session.
 *
 * Reference the delegation by CID when it has been published (the SDK's
 * default; smaller tokens). Servers without a delegation store get the
 * bootstrap shape with the proof inline.
 *
 * @param {Session} session
 * @param {{ cache?: BlockCache }} [options]
 * @returns {Firkin}
 */
export function clientForSession(session, options = {}) {
  const sessionSigner = WebCryptoSigner.fromPersisted(
    session.privateKey,
    session.publicKey,
  );

  /** @type {TokenSource} */
  const tokenSource = session.inlineProofs
    ? async (command, tokenOptions) =>
      await inlineInvocation(sessionSigner, {
        command,
        proofs: [{ proof: session.proof, cid: session.proofCid }],
        expireIn: tokenOptions?.expireIn ?? 600,
      })
    : delegationTokenSource(
      sessionSigner,
      { cid: session.proofCid },
      { subject: session.did },
    );

  return new Firkin(
    session.apiBase,
    { tokenSource },
    { cache: options.cache },
  );
}

/** @type {{ key: string; session: Session; rb: Firkin } | undefined} */
let cached;

/**
 * The shared session + client for components that do not own the sign-in.
 *
 * Cached per worker and invalidated when the persisted session changes, so a
 * sign-in or delegation refresh in the output is picked up on the next call.
 *
 * @param {{ cache?: BlockCache }} [options]
 * @returns {Promise<{ session: Session; rb: Firkin } | undefined>}
 */
export async function getSessionClient(options = {}) {
  const session = await readSession();
  if (!session) {
    cached = undefined;
    return undefined;
  }

  const key = [
    session.apiBase,
    session.did,
    session.proofCid,
    session.expiresAt,
    session.inlineProofs ? "inline" : "published",
  ].join("\0");

  if (cached?.key !== key) {
    cached = {
      key,
      session,
      rb: clientForSession(session, options),
    };
  }

  return { session: cached.session, rb: cached.rb };
}
