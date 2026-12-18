/**
 * Encryption primitives for the AT Protocol Spaces output.
 *
 * The library uses a random 256-bit data encryption key (DEK). The DEK is
 * wrapped by a passkey-derived KEK (HKDF-SHA256 over the passkey PRF output) or
 * by a recovery-code KEK (PBKDF2-SHA256). The wrapped DEK is stored in the
 * keyring record; the raw DEK only ever lives in memory.
 *
 * Field encryption is AES-256-GCM with a non-extractable `CryptoKey`, so a
 * decrypted library does not expose raw key bytes to page scripts. The envelope
 * is `space-encrypted://<base64url(iv || ciphertext)>`.
 *
 * All confidentiality primitives are symmetric: 256-bit keys give ~128-bit
 * post-quantum security under Grover. No RSA, ECDH or X25519 is used to wrap
 * the DEK.
 */

import { xchacha20poly1305 } from "@noble/ciphers/chacha.js";
import { managedNonce } from "@noble/ciphers/utils.js";
import * as IDB from "idb-keyval";
import { base64url } from "iso-base/rfc4648";
import { utf8 } from "iso-base/utf8";

import { deriveCipherKey } from "~/common/passkey.js";

/** HKDF label for the passkey-derived DEK key-encryption key. */
export const PASSKEY_KEK_INFO = "diffuse-atproto-spaces-dek";

/** PBKDF2 work factor (OWASP 2023 minimum for HMAC-SHA256). */
export const RECOVERY_ITERATIONS = 600_000;

/** Envelope prefix for encrypted string fields. */
export const FIELD_PREFIX = "space-encrypted://";

/**
 * Epoch id used for records written before epoch tagging existed.
 *
 * A keyring without epoch metadata is treated as a single epoch with this id,
 * and an envelope without an epoch segment belongs to it.
 */
export const DEFAULT_EPOCH = "v1";

/** AES-GCM IV length in bytes. */
const GCM_IV_LENGTH = 12;

/** 256-bit DEK length in bytes. */
const DEK_LENGTH = 32;

/** Base32 alphabet (RFC 4648, no padding). */
const BASE32 = "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567";

const xchacha = managedNonce(xchacha20poly1305);

/**
 * Generate a random 256-bit data encryption key.
 *
 * @returns {Uint8Array}
 */
export function generateDek() {
  return crypto.getRandomValues(new Uint8Array(DEK_LENGTH));
}

/**
 * Generate a random salt.
 *
 * @returns {Uint8Array}
 */
export function newSalt() {
  return crypto.getRandomValues(new Uint8Array(32));
}

/**
 * Import a raw DEK as a non-extractable AES-256-GCM key.
 *
 * @param {Uint8Array} raw
 * @returns {Promise<CryptoKey>}
 */
export async function importDek(raw) {
  return await crypto.subtle.importKey(
    "raw",
    /** @type {BufferSource} */ (/** @type {unknown} */ (raw)),
    { name: "AES-GCM" },
    false,
    ["encrypt", "decrypt"],
  );
}

/**
 * Wrap a DEK with a key-encryption key.
 *
 * XChaCha20-Poly1305 with a managed 192-bit nonce. The returned bytes include
 * the nonce.
 *
 * @param {Uint8Array} kek
 * @param {Uint8Array} dek
 * @returns {Uint8Array}
 */
export function wrapDek(kek, dek) {
  return xchacha(kek).encrypt(dek);
}

/**
 * Unwrap a DEK with a key-encryption key.
 *
 * @param {Uint8Array} kek
 * @param {Uint8Array} wrapped
 * @returns {Uint8Array}
 */
export function unwrapDek(kek, wrapped) {
  return xchacha(kek).decrypt(wrapped);
}

/**
 * Derive the passkey KEK from the passkey's PRF output.
 *
 * @param {ArrayBuffer} prfSecond
 * @returns {Promise<Uint8Array>}
 */
export function derivePasskeyKek(prfSecond) {
  return deriveCipherKey(prfSecond, PASSKEY_KEK_INFO);
}

/**
 * Derive the recovery-code KEK with PBKDF2-SHA256.
 *
 * @param {string} code
 * @param {Uint8Array} salt
 * @param {number} [iterations]
 * @returns {Promise<Uint8Array>}
 */
export async function deriveRecoveryKek(
  code,
  salt,
  iterations = RECOVERY_ITERATIONS,
) {
  const material = await crypto.subtle.importKey(
    "raw",
    /** @type {BufferSource} */ (/** @type {unknown} */ (
      utf8.decode(normalizeRecoveryCode(code))
    )),
    "PBKDF2",
    false,
    ["deriveBits"],
  );

  const bits = await crypto.subtle.deriveBits(
    {
      name: "PBKDF2",
      hash: "SHA-256",
      salt: /** @type {BufferSource} */ (/** @type {unknown} */ (salt)),
      iterations,
    },
    material,
    256,
  );

  return new Uint8Array(bits);
}

/**
 * Generate a 256-bit recovery code as grouped base32.
 *
 * @returns {string}
 */
export function generateRecoveryCode() {
  const bytes = crypto.getRandomValues(new Uint8Array(32));
  const encoded = base32Encode(bytes);
  return encoded.match(/.{1,5}/g)?.join("-") ?? encoded;
}

/**
 * Normalize a typed recovery code (strip separators and case).
 *
 * @param {string} code
 * @returns {string}
 */
export function normalizeRecoveryCode(code) {
  return code.replace(/[^A-Za-z0-9]/g, "").toUpperCase();
}

/**
 * Encode bytes as unpadded base32.
 *
 * @param {Uint8Array} bytes
 * @returns {string}
 *
 * @example Encodes the RFC 4648 test vector
 * ```js
 * import { base32Encode } from "~/components/output/raw/atproto-spaces/crypto.js";
 *
 * const encoded = base32Encode(new TextEncoder().encode("foo"));
 * if (encoded !== "MZXW6") throw new Error(`unexpected base32: ${encoded}`);
 * ```
 */
export function base32Encode(bytes) {
  let bits = 0;
  let value = 0;
  let out = "";

  for (const byte of bytes) {
    value = (value << 8) | byte;
    bits += 8;

    while (bits >= 5) {
      out += BASE32[(value >>> (bits - 5)) & 31];
      bits -= 5;
    }

    // Keep only the unconsumed bits; otherwise the 32-bit accumulator would
    // overflow on long inputs.
    value &= (1 << bits) - 1;
  }

  if (bits > 0) {
    out += BASE32[(value << (5 - bits)) & 31];
  }

  return out;
}

/**
 * Encrypt a string field with AES-256-GCM.
 *
 * The envelope is `space-encrypted://<epoch>.<base64url(iv || ciphertext)>`. The
 * epoch segment is omitted for the legacy single-epoch format, whose epoch is
 * {@link DEFAULT_EPOCH}. Dots cannot appear in an epoch id or in base64url, so
 * the first dot is an unambiguous separator.
 *
 * @param {CryptoKey} key
 * @param {string} plaintext
 * @param {string} [epoch]
 * @returns {Promise<string>}
 */
export async function encryptField(key, plaintext, epoch = DEFAULT_EPOCH) {
  const iv = crypto.getRandomValues(new Uint8Array(GCM_IV_LENGTH));
  const ciphertext = new Uint8Array(
    await crypto.subtle.encrypt(
      { name: "AES-GCM", iv },
      key,
      /** @type {BufferSource} */ (/** @type {unknown} */ (
        utf8.decode(plaintext)
      )),
    ),
  );

  const bytes = new Uint8Array(iv.length + ciphertext.length);
  bytes.set(iv, 0);
  bytes.set(ciphertext, iv.length);

  const body = base64url.encode(bytes);
  return FIELD_PREFIX + (epoch === DEFAULT_EPOCH ? "" : `${epoch}.`) + body;
}

/**
 * Read the epoch of an encrypted envelope.
 *
 * @param {string} value
 * @returns {string}
 */
export function fieldEpoch(value) {
  const rest = value.slice(FIELD_PREFIX.length);
  const dot = rest.indexOf(".");
  return dot === -1 ? DEFAULT_EPOCH : rest.slice(0, dot);
}

/**
 * Decrypt a string field produced by {@link encryptField}.
 *
 * @param {CryptoKey} key
 * @param {string} value
 * @returns {Promise<string>}
 */
export async function decryptField(key, value) {
  let rest = value.slice(FIELD_PREFIX.length);
  const dot = rest.indexOf(".");
  if (dot !== -1) rest = rest.slice(dot + 1);

  const bytes = base64url.decode(rest);
  const iv = bytes.subarray(0, GCM_IV_LENGTH);
  const ciphertext = bytes.subarray(GCM_IV_LENGTH);

  const plaintext = await crypto.subtle.decrypt(
    {
      name: "AES-GCM",
      iv: /** @type {BufferSource} */ (/** @type {unknown} */ (iv)),
    },
    key,
    /** @type {BufferSource} */ (/** @type {unknown} */ (ciphertext)),
  );

  return utf8.encode(new Uint8Array(plaintext));
}

/**
 * Whether a string field is an encrypted envelope.
 *
 * @param {unknown} value
 * @returns {boolean}
 */
export function isEncryptedField(value) {
  return typeof value === "string" && value.startsWith(FIELD_PREFIX);
}

/**
 * Encrypt raw bytes with AES-256-GCM.
 *
 * The returned bytes are `iv || ciphertext`, with a random 96-bit IV. Used for
 * encrypted audio blobs stored in the library Space.
 *
 * @param {CryptoKey} key
 * @param {Uint8Array} bytes
 * @returns {Promise<Uint8Array>}
 */
export async function encryptBytes(key, bytes) {
  const iv = crypto.getRandomValues(new Uint8Array(GCM_IV_LENGTH));
  const ciphertext = new Uint8Array(
    await crypto.subtle.encrypt(
      { name: "AES-GCM", iv },
      key,
      /** @type {BufferSource} */ (/** @type {unknown} */ (bytes)),
    ),
  );

  const out = new Uint8Array(iv.length + ciphertext.length);
  out.set(iv, 0);
  out.set(ciphertext, iv.length);
  return out;
}

/**
 * Decrypt bytes produced by {@link encryptBytes}.
 *
 * @param {CryptoKey} key
 * @param {Uint8Array} bytes
 * @returns {Promise<Uint8Array>}
 */
export async function decryptBytes(key, bytes) {
  if (bytes.length <= GCM_IV_LENGTH) {
    throw new Error("Encrypted file is truncated.");
  }

  const iv = bytes.subarray(0, GCM_IV_LENGTH);
  const ciphertext = bytes.subarray(GCM_IV_LENGTH);

  const plaintext = await crypto.subtle.decrypt(
    {
      name: "AES-GCM",
      iv: /** @type {BufferSource} */ (/** @type {unknown} */ (iv)),
    },
    key,
    /** @type {BufferSource} */ (/** @type {unknown} */ (ciphertext)),
  );

  return new Uint8Array(plaintext);
}

/**
 * Whether a record has encrypted fields.
 *
 * @param {string} name
 * @param {Record<string, any>} record
 * @returns {boolean}
 */
export function isEncryptedRecord(name, record) {
  if (!record || typeof record !== "object") return false;

  if (name === "tracks") return isEncryptedField(record.uri);
  if (name === "settings") return isEncryptedField(record.value);

  return false;
}

/**
 * Encrypt the sensitive fields of one record.
 *
 * @param {string} name
 * @param {Record<string, any>} record
 * @param {CryptoKey} key
 * @param {string} [epoch]
 * @returns {Promise<Record<string, any>>}
 */
export async function encryptRecord(
  name,
  record,
  key,
  epoch = DEFAULT_EPOCH,
) {
  const out = { ...record };

  if (
    name === "tracks" && typeof out.uri === "string" &&
    !isEncryptedField(out.uri)
  ) {
    out.uri = await encryptField(key, out.uri, epoch);
  }

  if (
    name === "settings" && typeof out.value === "string" &&
    !isEncryptedField(out.value)
  ) {
    out.value = await encryptField(key, out.value, epoch);
  }

  return out;
}

/**
 * The epoch a record's encrypted field belongs to.
 *
 * @param {string} name
 * @param {Record<string, any>} record
 * @returns {string}
 */
export function recordEpoch(name, record) {
  if (name === "tracks" && isEncryptedField(record?.uri)) {
    return fieldEpoch(record.uri);
  }

  if (name === "settings" && isEncryptedField(record?.value)) {
    return fieldEpoch(record.value);
  }

  return DEFAULT_EPOCH;
}

/**
 * Decrypt the sensitive fields of one record.
 *
 * @param {string} name
 * @param {Record<string, any>} record
 * @param {CryptoKey} key
 * @returns {Promise<Record<string, any>>}
 */
export async function decryptRecord(name, record, key) {
  const out = { ...record };

  if (
    name === "tracks" && typeof out.uri === "string" &&
    isEncryptedField(out.uri)
  ) {
    out.uri = await decryptField(key, out.uri);
  }

  if (
    name === "settings" && typeof out.value === "string" &&
    isEncryptedField(out.value)
  ) {
    out.value = await decryptField(key, out.value);
  }

  return out;
}

// DEVICE KEY
// ==========

/**
 * @param {string} did
 * @returns {string}
 */
function deviceStorageKey(did) {
  return `diffuse/output/raw/atproto-spaces/device/${did}`;
}

/**
 * Create a non-extractable device key.
 *
 * The key never leaves the browser; it wraps the library's epoch keys so a
 * page load can unlock without a passkey or recovery prompt. Symmetric, so it
 * keeps the post-quantum posture.
 *
 * @returns {Promise<CryptoKey>}
 */
export async function createDeviceKey() {
  return await crypto.subtle.generateKey(
    { name: "AES-GCM", length: 256 },
    false,
    ["encrypt", "decrypt"],
  );
}

/**
 * Load the device key record for an account.
 *
 * @param {string} did
 * @returns {Promise<{ key: CryptoKey, entries: { epoch: string, wrappedDek: string, createdAt?: string }[] } | null>}
 */
export async function loadDevice(did) {
  const stored = await IDB.get(deviceStorageKey(did));

  if (!stored || typeof stored !== "object" || !stored.key) return null;

  return {
    key: stored.key,
    entries: Array.isArray(stored.entries) ? stored.entries : [],
  };
}

/**
 * @param {string} did
 * @param {{ key: CryptoKey, entries: any[] }} device
 * @returns {Promise<void>}
 */
export async function saveDevice(did, device) {
  await IDB.set(deviceStorageKey(did), device);
}

/**
 * @param {string} did
 * @returns {Promise<void>}
 */
export async function clearDevice(did) {
  await IDB.del(deviceStorageKey(did));
}

/**
 * Wrap an epoch key with the device key.
 *
 * @param {CryptoKey} deviceKey
 * @param {Uint8Array} epochKey
 * @returns {Promise<string>} base64url `iv || ciphertext`
 */
export async function wrapForDevice(deviceKey, epochKey) {
  const iv = crypto.getRandomValues(new Uint8Array(GCM_IV_LENGTH));
  const ciphertext = new Uint8Array(
    await crypto.subtle.encrypt(
      { name: "AES-GCM", iv },
      deviceKey,
      /** @type {BufferSource} */ (/** @type {unknown} */ (epochKey)),
    ),
  );

  const bytes = new Uint8Array(iv.length + ciphertext.length);
  bytes.set(iv, 0);
  bytes.set(ciphertext, iv.length);

  return base64url.encode(bytes);
}

/**
 * @param {CryptoKey} deviceKey
 * @param {string} wrapped
 * @returns {Promise<Uint8Array>}
 */
export async function unwrapForDevice(deviceKey, wrapped) {
  const bytes = base64url.decode(wrapped);
  const iv = bytes.subarray(0, GCM_IV_LENGTH);
  const ciphertext = bytes.subarray(GCM_IV_LENGTH);

  const plaintext = await crypto.subtle.decrypt(
    {
      name: "AES-GCM",
      iv: /** @type {BufferSource} */ (/** @type {unknown} */ (iv)),
    },
    deviceKey,
    /** @type {BufferSource} */ (/** @type {unknown} */ (ciphertext)),
  );

  return new Uint8Array(plaintext);
}

// LOCAL PASSKEY ENTRIES
// ====================

/**
 * @param {string} did
 * @returns {string}
 */
function passkeyStorageKey(did) {
  return `diffuse/output/raw/atproto-spaces/passkey/${did}`;
}

/**
 * Load passkey entries kept on this device (PQ-strict mode).
 *
 * @param {string} did
 * @returns {Promise<any[]>}
 */
export async function loadLocalPasskeys(did) {
  const stored = await IDB.get(passkeyStorageKey(did));
  return Array.isArray(stored) ? stored : [];
}

/**
 * Persist passkey entries kept on this device.
 *
 * @param {string} did
 * @param {any[]} entries
 * @returns {Promise<void>}
 */
export async function saveLocalPasskeys(did, entries) {
  await IDB.set(passkeyStorageKey(did), entries);
}

/**
 * Remove the locally stored passkey entries for an account.
 *
 * @param {string} did
 * @returns {Promise<void>}
 */
export async function clearLocalPasskeys(did) {
  await IDB.del(passkeyStorageKey(did));
}
