/**
 * Epoch key management for shared AT Protocol Spaces libraries.
 *
 * A personal library has one data encryption key (DEK). A library that is
 * shared with other accounts uses one DEK per **epoch**: a new epoch is minted
 * when a member loses access, and new records are written with the current
 * epoch. Older records keep their epoch, so a reader can pick the right key.
 *
 * The keyring record keeps the current epoch's entries in the v1 `entries`
 * field, so older clients can still unlock the current library. Previous
 * epochs live in `history`. A mixed-version keyring is therefore safe:
 *
 * ```json
 * {
 *   "v": 2,
 *   "prfSalt": "…",
 *   "currentEpoch": "e3",
 *   "entries": [{ "kind": "passkey", "wrappedDek": "…", … }],
 *   "history": [{ "id": "v1", "entries": [{ "kind": "passkey", "…": "…" }] }]
 * }
 * ```
 *
 * Encrypted field envelopes carry the epoch id (`space-encrypted://e3.…`).
 * Envelopes without an epoch segment belong to {@link DEFAULT_EPOCH}.
 *
 * Invite links hand a new member the current epoch key without asymmetric
 * cryptography: the owner wraps the key to a random one-time secret, and the
 * secret is the part that travels in the link. Wrapping is XChaCha20-Poly1305
 * with the epoch id as AAD, so it stays symmetric and post-quantum safe.
 */

import { xchacha20poly1305 } from "@noble/ciphers/chacha.js";
import { concatBytes, randomBytes } from "@noble/ciphers/utils.js";
import { sha256 } from "@noble/hashes/sha2.js";
import { base64url } from "iso-base/rfc4648";
import { utf8 } from "iso-base/utf8";

import { base32Encode, DEFAULT_EPOCH } from "./crypto.js";

/** XChaCha20-Poly1305 nonce length in bytes. */
const NONCE_LENGTH = 24;

/** 256-bit epoch key length in bytes. */
const EPOCH_KEY_LENGTH = 32;

/** AAD label for invite wraps; the epoch id is appended. */
const INVITE_LABEL = "diffuse-invite";

////////////////////////////////////////////
// EPOCH IDS
////////////////////////////////////////////

/**
 * Generate a fresh epoch id.
 *
 * Epoch ids are `e` plus 16 hex characters. They contain no dot, which keeps
 * the envelope's `epoch.` separator unambiguous.
 *
 * @returns {string}
 *
 * @example Produces distinct, dot-free ids
 * ```js
 * import { newEpochId } from "~/components/output/raw/atproto-spaces/epochs.js";
 *
 * const a = newEpochId();
 * const b = newEpochId();
 * if (a === b) throw new Error("expected distinct epochs");
 * if (!a.startsWith("e") || a.includes(".")) throw new Error("unexpected epoch id");
 * ```
 */
export function newEpochId() {
  return "e" + hexEncode(randomBytes(8));
}

/**
 * The keyring's current epoch id.
 *
 * @param {{ currentEpoch?: unknown } | null | undefined} keyring
 * @returns {string}
 */
export function currentEpochId(keyring) {
  const id = keyring?.currentEpoch;
  return typeof id === "string" && id.length > 0 ? id : DEFAULT_EPOCH;
}

/**
 * Normalize a v1 or v2 keyring to the epoch-aware shape.
 *
 * A v1 keyring is treated as a single epoch named {@link DEFAULT_EPOCH}. Other
 * fields are preserved, so normalizing is safe for callers that only read
 * `entries`, `mode`, `prfSalt`, or `state`.
 *
 * @param {any} keyring
 * @returns {any | null} `null` when the value is not a keyring.
 *
 * @example Treats a v1 keyring as one legacy epoch
 * ```js
 * import { normalizeKeyring } from "~/components/output/raw/atproto-spaces/epochs.js";
 *
 * const keyring = normalizeKeyring({ v: 1, prfSalt: "AAAA", entries: [] });
 * if (!keyring || keyring.v !== 2) throw new Error("expected a v2 keyring");
 * if (keyring.currentEpoch !== "v1") throw new Error("expected the legacy epoch");
 * if (keyring.history.length !== 0) throw new Error("expected no history");
 * ```
 */
export function normalizeKeyring(keyring) {
  if (!keyring || typeof keyring !== "object") return null;
  if (typeof keyring.prfSalt !== "string") return null;
  if (!Array.isArray(keyring.entries)) return null;

  const currentEpoch = currentEpochId(keyring);

  /** @type {any[]} */
  const history = [];

  if (Array.isArray(keyring.history)) {
    for (const epoch of keyring.history) {
      if (
        !epoch || typeof epoch !== "object" ||
        typeof epoch.id !== "string" ||
        !Array.isArray(epoch.entries)
      ) {
        continue;
      }

      if (epoch.id === currentEpoch) continue;
      if (history.some((item) => item.id === epoch.id)) continue;

      history.push({ id: epoch.id, entries: epoch.entries });
    }
  }

  return { ...keyring, v: 2, currentEpoch, entries: keyring.entries, history };
}

/**
 * Every epoch in a keyring, current first.
 *
 * @param {any} keyring
 * @returns {{ id: string, entries: any[] }[]}
 */
export function allEpochs(keyring) {
  const current = currentEpochId(keyring);

  /** @type {{ id: string, entries: any[] }[]} */
  const epochs = [{ id: current, entries: keyring?.entries ?? [] }];

  for (const epoch of keyring?.history ?? []) {
    if (!epoch || typeof epoch.id !== "string" || !Array.isArray(epoch.entries)) {
      continue;
    }
    if (epochs.some((item) => item.id === epoch.id)) continue;
    epochs.push({ id: epoch.id, entries: epoch.entries });
  }

  return epochs;
}

/**
 * Return a keyring with a new current-epoch entry list.
 *
 * @param {any} keyring
 * @param {any[]} entries
 * @returns {any}
 */
export function withCurrentEntries(keyring, entries) {
  return { ...keyring, entries };
}

/**
 * Append an entry to one epoch, creating the epoch if needed.
 *
 * @param {any} keyring
 * @param {string} epochId
 * @param {any} entry
 * @returns {any}
 */
export function addEntryToEpoch(keyring, epochId, entry) {
  if (epochId === currentEpochId(keyring)) {
    return { ...keyring, entries: [...(keyring.entries ?? []), entry] };
  }

  let found = false;
  const history = /** @type {any[]} */ (keyring.history ?? []).map(
    (/** @type {any} */ epoch) => {
      if (epoch.id !== epochId) return epoch;
      found = true;
      return { ...epoch, entries: [...epoch.entries, entry] };
    },
  );

  if (!found) history.push({ id: epochId, entries: [entry] });

  return { ...keyring, history };
}

/**
 * Rotate to a new current epoch.
 *
 * The previous current entries move to `history`. The caller is responsible for
 * producing wrapped `entries` for the new epoch key for every credential that
 * should keep access.
 *
 * @param {any} keyring
 * @param {any[]} entries
 * @param {string} [id]
 * @returns {any}
 *
 * @example Moves the current epoch into history
 * ```js
 * import { rotateKeyring } from "~/components/output/raw/atproto-spaces/epochs.js";
 *
 * const keyring = { v: 2, prfSalt: "AAAA", currentEpoch: "e1", entries: [{ kind: "recovery" }], history: [] };
 * const rotated = rotateKeyring(keyring, [{ kind: "recovery" }], "e2");
 * if (rotated.currentEpoch !== "e2") throw new Error("expected the new epoch");
 * if (rotated.history.length !== 1 || rotated.history[0].id !== "e1") {
 *   throw new Error("expected the old epoch in history");
 * }
 * ```
 */
export function rotateKeyring(keyring, entries, id = newEpochId()) {
  if (id === currentEpochId(keyring)) {
    throw new Error("The new epoch id must differ from the current epoch.");
  }

  return {
    ...keyring,
    currentEpoch: id,
    entries,
    history: [
      ...(keyring.history ?? []).filter((/** @type {any} */ epoch) =>
        epoch?.id !== id
      ),
      { id: currentEpochId(keyring), entries: keyring.entries ?? [] },
    ],
  };
}

////////////////////////////////////////////
// INVITES
////////////////////////////////////////////

/**
 * Generate a one-time invite secret.
 *
 * @returns {Uint8Array} 256 bits.
 */
export function createInviteSecret() {
  return randomBytes(32);
}

/**
 * @param {string} epochId
 * @returns {Uint8Array}
 */
function inviteAad(epochId) {
  return utf8.decode(`${INVITE_LABEL}:${epochId}`);
}

/**
 * Wrap an epoch key for an invite link.
 *
 * The invitee needs the returned secret and payload; the secret never goes into
 * the library. The epoch id is authenticated as AAD, so a payload cannot be
 * replayed for another epoch.
 *
 * @param {Uint8Array} secret
 * @param {Uint8Array} epochKey
 * @param {string} epochId
 * @returns {{ e: string, w: string }}
 *
 * @example Round-trips a wrapped epoch key
 * ```js
 * import { createInviteSecret, wrapEpochForInvite, unwrapEpochFromInvite } from "~/components/output/raw/atproto-spaces/epochs.js";
 *
 * const secret = createInviteSecret();
 * const key = crypto.getRandomValues(new Uint8Array(32));
 * const payload = wrapEpochForInvite(secret, key, "e7");
 * const result = unwrapEpochFromInvite(secret, payload);
 * if (result.epochId !== "e7") throw new Error("expected the epoch id");
 * if (result.key.length !== 32) throw new Error("expected a 256-bit key");
 * ```
 */
export function wrapEpochForInvite(secret, epochKey, epochId) {
  if (secret.length !== EPOCH_KEY_LENGTH) {
    throw new Error("The invite secret must be 256 bits.");
  }
  if (epochKey.length !== EPOCH_KEY_LENGTH) {
    throw new Error("The epoch key must be 256 bits.");
  }

  const nonce = randomBytes(NONCE_LENGTH);
  const ciphertext = xchacha20poly1305(secret, nonce, inviteAad(epochId))
    .encrypt(epochKey);

  return {
    e: epochId,
    w: base64url.encode(concatBytes(nonce, ciphertext)),
  };
}

/**
 * Unwrap an epoch key from an invite payload.
 *
 * @param {Uint8Array} secret
 * @param {{ e: string, w: string }} payload
 * @returns {{ epochId: string, key: Uint8Array }}
 */
export function unwrapEpochFromInvite(secret, payload) {
  if (!payload || typeof payload.e !== "string" || typeof payload.w !== "string") {
    throw new Error("The invite payload is invalid.");
  }
  if (secret.length !== EPOCH_KEY_LENGTH) {
    throw new Error("The invite secret must be 256 bits.");
  }

  const bytes = base64url.decode(payload.w);
  if (bytes.length <= NONCE_LENGTH) {
    throw new Error("The invite payload is invalid.");
  }

  const nonce = bytes.subarray(0, NONCE_LENGTH);
  const ciphertext = bytes.subarray(NONCE_LENGTH);
  const key = xchacha20poly1305(secret, nonce, inviteAad(payload.e))
    .decrypt(ciphertext);

  return { epochId: payload.e, key };
}

/**
 * Encode an invite payload for a URL fragment or a message.
 *
 * @param {{ e: string, w: string }} payload
 * @returns {string}
 */
export function encodeInvitePayload(payload) {
  return base64url.encode(utf8.decode(JSON.stringify(payload)));
}

/**
 * Decode an invite payload produced by {@link encodeInvitePayload}.
 *
 * @param {string} text
 * @returns {{ e: string, w: string }}
 */
export function decodeInvitePayload(text) {
  /** @type {any} */
  let parsed;

  try {
    parsed = JSON.parse(utf8.encode(base64url.decode(text)));
  } catch {
    throw new Error("The invite link is malformed.");
  }

  if (
    !parsed || typeof parsed.e !== "string" || typeof parsed.w !== "string"
  ) {
    throw new Error("The invite link is malformed.");
  }

  return { e: parsed.e, w: parsed.w };
}

/**
 * Encode a join payload (space, optional wrapped epoch key) for sharing.
 *
 * `k` is the base64url invite secret; `e`/`w` are the wrapped epoch key. A
 * payload without `e`/`w` joins an unencrypted library.
 *
 * @param {{ s: string, e?: string, w?: string, k?: string }} payload
 * @returns {string}
 */
export function encodeJoinPayload(payload) {
  return base64url.encode(utf8.decode(JSON.stringify(payload)));
}

/**
 * Decode a join payload produced by {@link encodeJoinPayload}.
 *
 * @param {string} text
 * @returns {{ s: string, e?: string, w?: string, k?: string }}
 *
 * @example Rejects payloads without a space
 * ```js
 * import { decodeJoinPayload } from "~/components/output/raw/atproto-spaces/epochs.js";
 *
 * let threw = false;
 * try { decodeJoinPayload("bm90LWpzb24"); } catch { threw = true; }
 * if (!threw) throw new Error("expected a malformed payload to throw");
 * ```
 */
export function decodeJoinPayload(text) {
  /** @type {any} */
  let parsed;

  try {
    parsed = JSON.parse(utf8.encode(base64url.decode(text)));
  } catch {
    throw new Error("The invite code is malformed.");
  }

  if (!parsed || typeof parsed.s !== "string") {
    throw new Error("The invite code is malformed.");
  }

  return parsed;
}

////////////////////////////////////////////
// EPOCH MANIFESTS
////////////////////////////////////////////

/**
 * Hash a member set for an epoch manifest.
 *
 * The manifest must not list member DIDs: that would leak membership when the
 * Space does not publish its member list. A salted hash lets each member check
 * inclusion from their own key without naming anyone.
 *
 * @param {Iterable<string>} members
 * @param {Uint8Array} salt
 * @returns {string} Unpadded base32 of the SHA-256 digest.
 *
 * @example Is order-independent and salt-dependent
 * ```js
 * import { memberSetHash } from "~/components/output/raw/atproto-spaces/epochs.js";
 *
 * const salt = new Uint8Array(32);
 * const a = memberSetHash(["did:plc:b", "did:plc:a"], salt);
 * const b = memberSetHash(["did:plc:a", "did:plc:b"], salt);
 * if (a !== b) throw new Error("expected an order-independent hash");
 * const other = memberSetHash(["did:plc:a"], salt);
 * if (a === other) throw new Error("expected a different hash for fewer members");
 * ```
 */
export function memberSetHash(members, salt) {
  if (salt.length !== 32) throw new Error("The member-set salt must be 32 bytes.");

  const sorted = [...new Set(members)]
    .filter((did) => typeof did === "string" && did.length > 0)
    .sort();

  const material = utf8.decode(
    JSON.stringify({ salt: base64url.encode(salt), members: sorted }),
  );

  return base32Encode(sha256(material));
}

/**
 * Build the epoch manifest record.
 *
 * Authenticity comes from where the record lives: members must read the
 * manifest from the authority's own repo inside the Space, not from a
 * member-written copy. No separate signature is needed, and none can be made
 * post-quantum safe with the atproto identity keys available today.
 *
 * @param {Object} input
 * @param {string} input.id
 * @param {string | null} [input.previous]
 * @param {Iterable<string>} input.members
 * @param {Uint8Array} input.salt
 * @param {string} input.authority
 * @param {string} [input.createdAt]
 * @returns {Record<string, unknown>}
 */
export function buildEpochManifest({
  id,
  previous = null,
  members,
  salt,
  authority,
  createdAt = new Date().toISOString(),
}) {
  return {
    $type: "sh.diffuse.output.epoch",
    id,
    previous,
    createdAt,
    memberSetHash: memberSetHash(members, salt),
    authority,
  };
}

/**
 * Whether a value looks like an epoch manifest.
 *
 * This is a shape check only. Trust the record's repo: only the authority's
 * copy of the manifest is meaningful.
 *
 * @param {unknown} value
 * @returns {boolean}
 */
export function isEpochManifest(value) {
  if (!value || typeof value !== "object") return false;

  const manifest = /** @type {Record<string, unknown>} */ (value);

  return typeof manifest.id === "string" &&
    typeof manifest.memberSetHash === "string" &&
    typeof manifest.authority === "string";
}

////////////////////////////////////////////
// HELPERS
////////////////////////////////////////////

/**
 * @param {Uint8Array} bytes
 * @returns {string}
 */
function hexEncode(bytes) {
  let out = "";
  for (const byte of bytes) out += byte.toString(16).padStart(2, "0");
  return out;
}
