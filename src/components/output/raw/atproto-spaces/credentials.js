/**
 * Space credential keys and request signatures.
 *
 * A space credential is a JWT bound to a P-256 key (the `cnf.kid` did:key).
 * Every read that presents a credential must also carry an HTTP Message
 * Signature (RFC 9421) over the `Authorization` and `Atproto-Space-Audience`
 * headers, made with that key. This module generates the key, encodes it as a
 * did:key, and signs requests.
 *
 * The signature is authentication only. Space data confidentiality comes from
 * the epoch keys in `epochs.js`; a P-256 signature is not post-quantum safe, but
 * it cannot decrypt anything.
 */

import { base64url } from "iso-base/rfc4648";

/** Multicodec varint for `p256-pub`. */
const P256_MULTICODEC = Uint8Array.of(0x80, 0x24);

/** Covered components, in the order the credential spec requires. */
const COVERED = '("authorization" "atproto-space-audience")';

/** Signature parameters tag for a space credential. */
const SIGNATURE_TAG = 'atproto-space-credential';

/** Base58btc alphabet (Bitcoin). */
const BASE58 = "123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz";

/**
 * Generate a credential key and its did:key identifier.
 *
 * One key per credential. Discard it when the credential expires.
 *
 * @returns {Promise<{
 *   didKey: string;
 *   publicKey: CryptoKey;
 *   sign: (data: Uint8Array) => Promise<Uint8Array>;
 * }>}
 *
 * @example Produces a did:key and a raw signature
 * ```js
 * import { createSpaceCredentialKey } from "~/components/output/raw/atproto-spaces/credentials.js";
 *
 * const key = await createSpaceCredentialKey();
 * if (!key.didKey.startsWith("did:key:z")) throw new Error("unexpected did:key");
 * const signature = await key.sign(new TextEncoder().encode("hello"));
 * if (signature.length !== 64) throw new Error("expected r || s");
 * ```
 */
export async function createSpaceCredentialKey() {
  const pair = await crypto.subtle.generateKey(
    { name: "ECDSA", namedCurve: "P-256" },
    true,
    ["sign", "verify"],
  );

  const raw = new Uint8Array(
    await crypto.subtle.exportKey("raw", pair.publicKey),
  );

  return {
    didKey: encodeDidKey(raw),
    publicKey: pair.publicKey,
    // The space credential profile signs `r || s`, each a zero-padded 32-byte
    // big-endian integer. WebCrypto already returns exactly that, but it may
    // produce a high-S signature. Normalize to low-S to match the reference
    // signer, because the verifier in some PDS builds rejects high-S.
    sign: async (data) => {
      const signature = await crypto.subtle.sign(
        { name: "ECDSA", hash: "SHA-256" },
        pair.privateKey,
        /** @type {BufferSource} */ (/** @type {unknown} */ (data)),
      );

      return normalizeLowS(new Uint8Array(signature));
    },
  };
}

/**
 * Encode a P-256 public key (raw 65-byte form) as a did:key.
 *
 * @param {Uint8Array} raw
 * @returns {string}
 */
export function encodeDidKey(raw) {
  const compressed = compressP256(raw);
  return "did:key:z" + base58btc(concatBytes(P256_MULTICODEC, compressed));
}

/**
 * Build the RFC 9421 signature base for a space read.
 *
 * @param {{ authorization: string, audience: string }} input
 * @returns {string}
 *
 * @example Covers exactly the two required headers
 * ```js
 * import { spaceSignatureBase } from "~/components/output/raw/atproto-spaces/credentials.js";
 *
 * const base = spaceSignatureBase({ authorization: "Atproto-Space-Credential x", audience: "did:plc:a" });
 * if (!base.includes('"authorization": Atproto-Space-Credential x')) throw new Error("missing authorization");
 * if (!base.includes('tag="atproto-space-credential"')) throw new Error("missing tag");
 * ```
 */
export function spaceSignatureBase({ authorization, audience }) {
  return [
    `"authorization": ${authorization}`,
    `"atproto-space-audience": ${audience}`,
    `"@signature-params": ${COVERED};tag="${SIGNATURE_TAG}"`,
  ].join("\n");
}

/**
 * Build the headers that present a credential on a space read.
 *
 * @param {Object} input
 * @param {string} input.credential
 * @param {string} input.audience
 * @param {{ sign: (data: Uint8Array) => Promise<Uint8Array> }} input.key
 * @returns {Promise<Record<string, string>>}
 *
 * @example Signs the headers for a repo read
 * ```js
 * import { createSpaceCredentialKey, signSpaceRequest } from "~/components/output/raw/atproto-spaces/credentials.js";
 *
 * const key = await createSpaceCredentialKey();
 * const headers = await signSpaceRequest({ credential: "jwt", audience: "did:plc:a", key });
 * if (headers.Authorization !== "Atproto-Space-Credential jwt") throw new Error("unexpected auth header");
 * if (!headers.Signature.startsWith("sig=:")) throw new Error("unexpected signature header");
 * ```
 */
export async function signSpaceRequest({ credential, audience, key }) {
  const authorization = `Atproto-Space-Credential ${credential}`;
  const base = spaceSignatureBase({ authorization, audience });
  const signature = await key.sign(new TextEncoder().encode(base));

  return {
    "Authorization": authorization,
    "Atproto-Space-Audience": audience,
    "Signature-Input": `sig=${COVERED};tag="${SIGNATURE_TAG}"`,
    "Signature": `sig=:${base64Encode(signature)}:`,
  };
}

/**
 * Read the `exp` claim of a JWT in milliseconds.
 *
 * @param {string} jwt
 * @returns {number | null}
 */
export function jwtExpiresAt(jwt) {
  const parts = jwt.split(".");
  if (parts.length < 2) return null;

  try {
    const payload = JSON.parse(
      new TextDecoder().decode(base64url.decode(parts[1])),
    );
    return typeof payload.exp === "number" ? payload.exp * 1000 : null;
  } catch {
    return null;
  }
}

/**
 * Read the `cnf.kid` key identifier of a space credential.
 *
 * @param {string} jwt
 * @returns {string | null}
 */
export function credentialKeyId(jwt) {
  const parts = jwt.split(".");
  if (parts.length < 2) return null;

  try {
    const payload = JSON.parse(
      new TextDecoder().decode(base64url.decode(parts[1])),
    );
    const kid = payload?.cnf?.kid;
    return typeof kid === "string" ? kid : null;
  } catch {
    return null;
  }
}

/**
 * @param {Uint8Array} raw
 * @returns {Uint8Array}
 */
function compressP256(raw) {
  if (raw.length === 33) return raw;

  if (raw.length !== 65 || raw[0] !== 0x04) {
    throw new Error("Not an uncompressed P-256 public key.");
  }

  const prefix = (raw[64] & 1) === 1 ? 0x03 : 0x02;
  return concatBytes(Uint8Array.of(prefix), raw.subarray(1, 33));
}

/** P-256 group order. */
const P256_N =
  0xffffffff00000000ffffffffffffffffbce6faada7179e84f3b9cac2fc632551n;

/** Half the group order; signatures above it are malleable. */
const P256_HALF_N = P256_N >> 1n;

/**
 * Normalize a raw ECDSA signature to low-S.
 *
 * @param {Uint8Array} raw
 * @returns {Uint8Array}
 */
function normalizeLowS(raw) {
  if (raw.length !== 64) return raw;

  const s = bytesToBigInt(raw.subarray(32));
  if (s <= P256_HALF_N) return raw;

  const out = new Uint8Array(raw);
  out.set(bigIntToBytes(P256_N - s), 32);
  return out;
}

/**
 * @param {Uint8Array} bytes
 * @returns {bigint}
 */
function bytesToBigInt(bytes) {
  let value = 0n;

  for (const byte of bytes) value = (value << 8n) | BigInt(byte);

  return value;
}

/**
 * @param {bigint} value
 * @returns {Uint8Array}
 */
function bigIntToBytes(value) {
  const out = new Uint8Array(32);

  for (let i = 31; i >= 0; i--) {
    out[i] = Number(value & 0xffn);
    value >>= 8n;
  }

  return out;
}

/**
 * @param {...Uint8Array} arrays
 * @returns {Uint8Array}
 */
function concatBytes(...arrays) {
  const length = arrays.reduce((sum, array) => sum + array.length, 0);
  const out = new Uint8Array(length);

  let offset = 0;
  for (const array of arrays) {
    out.set(array, offset);
    offset += array.length;
  }

  return out;
}

/**
 * @param {Uint8Array} bytes
 * @returns {string}
 */
function base58btc(bytes) {
  let zeros = 0;
  while (zeros < bytes.length && bytes[zeros] === 0) zeros++;

  let value = 0n;
  for (const byte of bytes) value = value * 256n + BigInt(byte);

  let out = "";
  while (value > 0n) {
    out = BASE58[Number(value % 58n)] + out;
    value /= 58n;
  }

  return "1".repeat(zeros) + out;
}

/**
 * @param {Uint8Array} bytes
 * @returns {string}
 */
function base64Encode(bytes) {
  let binary = "";
  for (const byte of bytes) binary += String.fromCharCode(byte);
  return btoa(binary);
}
