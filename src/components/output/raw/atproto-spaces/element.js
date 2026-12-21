import { Client, ClientResponseError, ok } from "@atcute/client";
import { decode, encode } from "@atcute/cbor";
import { base64url } from "iso-base/rfc4648";

import { buildAuthProxyURL } from "~/common/auth-proxy.js";
import { mimeType } from "./files.js";
import { computed, signal } from "~/common/signal.js";
import { BroadcastedOutputElement, outputManager } from "../../common.js";
import { defineElement } from "~/common/element.js";
import { adoptPasskeyPrfResult, createPasskey } from "~/common/passkey.js";
import {
  clearStoredSession,
  getStoredDid,
  login as oauthLogin,
  logout as oauthLogout,
  OAuthUserAgent,
  resolveDid,
  resolveHandle,
  resolvePds,
  restoreOrFinalize,
  TokenRefreshError,
  withAuthorizedAgent,
} from "./oauth.js";

import {
  APPLY_WRITES_BATCH_SIZE,
  AUDIO_FILE_COLLECTION,
  COLLECTIONS,
  HIDDEN_COLLECTION,
  KEYRING_COLLECTION,
  KEYRING_KEY,
  LIST_RECORDS_LIMIT,
  MEMBER_POLICY,
  MEMBER_SPACE_POLICY,
  parseSpaceRef,
  PENDING_INVITE_KEY,
  PENDING_TARGET_KEY,
  PERSONAL_SPACE_POLICY,
  PERSONAL_TARGET,
  SETTINGS_SPACE_KEY,
  SETTINGS_SPACE_TYPE,
  SPACE_KEY,
  SPACE_TYPE,
  TARGET_PREFIX,
} from "./constants.js";
import {
  bundleCollection,
  bundleHash,
  bundlePlaylistItems,
  bundleTracks,
  desiredRecords,
  extractBlobCid,
  isSkippedRecord,
  recordHash,
} from "./common.js";
import {
  clearLocalPasskeys,
  createDeviceKey,
  decryptRecord,
  DEFAULT_EPOCH,
  derivePasskeyKek,
  deriveRecoveryKek,
  encryptRecord,
  generateDek,
  generateRecoveryCode,
  importDek,
  isEncryptedRecord,
  loadDevice,
  loadLocalPasskeys,
  newSalt,
  recordEpoch,
  RECOVERY_ITERATIONS,
  saveDevice,
  unwrapDek,
  unwrapForDevice,
  wrapDek,
  wrapForDevice,
} from "./crypto.js";
import {
  addEntryToEpoch,
  allEpochs,
  createInviteSecret,
  currentEpochId,
  decodeJoinPayload,
  encodeJoinPayload,
  newEpochId,
  normalizeKeyring,
  rotateKeyring,
  unwrapEpochFromInvite,
  wrapEpochForInvite,
} from "./epochs.js";
import { createSpaceReader } from "./reader.js";
import {
  audioFileSuppressionKey,
  isAudioFileSuppressionKey,
  suppressionKey,
  suppressionLabel,
  suppressionRkey,
} from "./hidden.js";

/**
 * @import {OutputElement, OutputManager, OutputProblem} from "@specs/components/output/types.d.ts"
 * @import {AudioFile} from "~/definitions/types.d.ts"
 * @import {ATProtoAudioFileRecord, ATProtoSpacesEncryptionMethod, ATProtoSpacesEncryptionMode, ATProtoSpacesEncryptionState, ATProtoSpacesOutputElement, ATProtoSpacesSettingsEncryptionState} from "@specs/components/output/raw/atproto-spaces/types.d.ts"
 * @import {Session} from "@atcute/oauth-browser-client"
 *
 * @typedef {{
 *   $type: string;
 *   collection: string;
 *   rkey: string;
 *   value?: Record<string, any>;
 * }} SpaceWrite
 *
 * @typedef {{
 *   rpc: InstanceType<typeof Client>;
 *   space: string;
 *   did: string;
 * }} ReadySpace
 *
 * @typedef {keyof typeof COLLECTIONS} CollectionName
 *
 * @typedef {{
 *   hash: string;
 *   encrypted: boolean;
 * }} SnapshotEntry
 *
 * @typedef {{
 *   force?: boolean;
 *   encrypt?: boolean;
 * }} PutOptions
 */

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Stores the five output collections in a personal AT Protocol Space.
 *
 * Tracks and playlist items are bundled into CBOR blobs (`trackBundle` and
 * `playlistItemBundle`) so a library sync is a handful of record writes rather
 * than one write per item. Facets, settings and collaborations stay one record
 * per item.
 *
 * Encryption is mandatory. A random 256-bit DEK per sharing epoch is wrapped
 * by a non-extractable device key (prompt-free reloads), a 256-bit recovery
 * code (in the Space keyring), and optional passkeys. Sensitive fields
 * (`tracks.uri`, `settings.value`) are encrypted with AES-256-GCM. No
 * asymmetric key wrapping is used; the confidentiality path is post-quantum
 * safe at ~128-bit security. In a shared memberspace each account writes to its
 * own repo and reads the merge; stopping sharing rotates the epoch and
 * re-encrypts this account's records.
 *
 * @implements {ATProtoSpacesOutputElement}
 */
class ATProtoSpacesOutput extends BroadcastedOutputElement {
  static NAME = "diffuse/output/raw/atproto-spaces";

  /** @type {OutputManager<null>} */
  #manager;

  // STATE

  /** @type {Map<CollectionName, Map<string, SnapshotEntry>>} */
  #snapshots = new Map();

  /** @type {InstanceType<typeof OAuthUserAgent> | null} */
  #agent = null;

  /** @type {InstanceType<typeof Client> | null} */
  #rpc = null;

  /** @type {Promise<string> | undefined} */
  #spacePromise = undefined;

  #restoring = false;
  #applyWritesUnavailable = false;

  /** @type {any | null} */
  #keyring = null;
  #keyringLoaded = false;

  /** @type {CryptoKey | null} */
  #dek = null;

  /** @type {Uint8Array | null} */
  #dekBytes = null;

  /** @type {Map<string, CryptoKey>} */
  #epochDeks = new Map();

  /** @type {Map<string, Uint8Array>} */
  #epochKeyBytes = new Map();

  /** @type {any[]} */
  #localPasskeys = [];

  /**
   * Device key record from IndexedDB: a non-extractable key wrapping the
   * epoch keys so reloads do not prompt.
   *
   * @type {{ key: CryptoKey, entries: any[] } | null}
   */
  #device = null;

  /** @type {Promise<void> | null} */
  #migrationPromise = null;

  /** @type {PromiseWithResolvers<void>} */
  #restoreSettled = Promise.withResolvers();

  /** The space this account's output is pointed at, if it was joined. */
  #targetSpace = /** @type {string | null} */ (null);

  /** Whether this device explicitly selected the personal library. */
  #selectedPersonal = false;

  #joinedSharedLibrary = signal(/** @type {string | null} */ (null));

  /** @type {ReturnType<typeof createSpaceReader> | null} */
  #reader = null;

  /** Suppression records by identity key. */
  #hiddenItems = new Map();

  /** Identity keys currently suppressed. */
  #hiddenKeys = new Set();

  #hiddenLoaded = false;

  /** Foreign items seen in the last merged read, per collection. */
  #mergedForeign = new Map();

  #sharing = signal(/** @type {string | null} */ (null));
  #members = signal(/** @type {any[]} */ ([]));
  #shared = signal(false);

  /**
   * While rotating on stop-sharing, read and write the owner's repo as the
   * whole library, even though the policy is still a memberspace.
   */
  #rotating = false;

  /** Bumped on every app-facing settings save to detect raced syncs. */
  #settingsRevision = 0;

  #settingsSyncing = false;

  /** @type {string | null} */
  #settingsSpace = null;

  /** @type {Promise<string | null> | null} */
  #settingsSpacePromise = null;

  /** @type {any | null} */
  #settingsKeyring = null;
  #settingsKeyringLoaded = false;

  /** @type {CryptoKey | null} */
  #settingsDek = null;

  /** @type {Uint8Array | null} */
  #settingsDekBytes = null;

  #settingsEncryption = signal(
    /** @type {ATProtoSpacesSettingsEncryptionState} */ ("disabled"),
  );

  settingsEncryption = this.#settingsEncryption.get;

  #joinRecovery = signal(/** @type {string | null} */ (null));
  #hiddenList = signal(/** @type {any[]} */ ([]));

  sharing = this.#sharing.get;
  members = this.#members.get;
  shared = this.#shared.get;
  joinedSharedLibrary = this.#joinedSharedLibrary.get;
  joinRecovery = this.#joinRecovery.get;
  hiddenItems = this.#hiddenList.get;

  // SIGNALS

  #isOnline = signal(navigator.onLine);
  #authenticated = signal(false);
  #did = signal(/** @type {string | null} */ (null));
  #handle = signal(/** @type {string | null} */ (null));
  #space = signal(/** @type {string | null} */ (null));
  #problem = signal(/** @type {OutputProblem | null} */ (null));
  #encryption = signal(
    /** @type {ATProtoSpacesEncryptionState} */ ({ state: "disabled" }),
  );

  did = this.#did.get;
  handle = this.#handle.get;
  space = this.#space.get;
  problem = this.#problem.get;
  encryption = this.#encryption.get;

  /**
   * Connected to the Space. Encryption may still be `locked`; the UI should use
   * `encryption()` to show an unlock prompt rather than treating the output as
   * disconnected.
   */
  ready = computed(() => {
    return this.#authenticated.value &&
      this.#space.value !== null &&
      this.#isOnline.value;
  });

  constructor() {
    super();

    this.#manager = /** @type {OutputManager<null>} */ (
      /** @type {unknown} */ (outputManager({
        collaborations: {
          empty: () => [],
          get: () => this.#get("collaborations"),
          put: (data) => this.#put("collaborations", data),
        },
        facets: {
          empty: () => [],
          get: () => this.#get("facets"),
          put: (data) => this.#put("facets", data),
        },
        init: () => this.whenConnected(),
        playlistItems: {
          empty: () => [],
          get: () => this.#get("playlistItems"),
          put: (data) => this.#put("playlistItems", data),
        },
        settings: {
          empty: () => [],
          get: () => this.#get("settings"),
          put: (data) => this.#put("settings", data),
        },
        tracks: {
          empty: () => [],
          get: () => this.#get("tracks"),
          put: (data) => this.#put("tracks", data),
        },
      }))
    );

    this.collaborations = this.#manager.collaborations;
    this.facets = this.#manager.facets;
    this.playlistItems = this.#manager.playlistItems;
    this.settings = this.#manager.settings;
    this.tracks = this.#manager.tracks;
  }

  // LIFECYCLE

  /** @override */
  connectedCallback() {
    this.replicateSavedData(this.#manager);

    super.connectedCallback();

    globalThis.addEventListener("online", this.#online);
    globalThis.addEventListener("offline", this.#offline);

    void this.#tryRestore();
  }

  /** @override */
  disconnectedCallback() {
    globalThis.removeEventListener("online", this.#online);
    globalThis.removeEventListener("offline", this.#offline);
  }

  #online = () => {
    this.#isOnline.set(true);
    void this.#flushSettings();
    if (!this.#authenticated.value) void this.#tryRestore();
  };

  #offline = () => this.#isOnline.set(false);

  // AUTH

  /**
   * @param {string} identifier Handle or DID to authorize.
   * @returns {Promise<void>}
   */
  async login(identifier) {
    await oauthLogin(identifier);
  }

  /**
   * @returns {Promise<void>}
   */
  async logout() {
    const agent = this.#agent;

    try {
      if (agent) {
        await oauthLogout(agent);
      } else {
        await clearStoredSession();
      }
    } finally {
      this.#resetSession();
    }
  }

  /**
   * @returns {Promise<void>}
   */
  whenRestored() {
    return this.#restoreSettled.promise;
  }

  // AUDIO FILES

  /**
   * Upload an audio file: upload the plaintext bytes as a PDS blob (with the
   * audio MIME type so it can be streamed with HTTP Range requests) and store
   * the metadata record in the library Space.
   *
   * @param {File} file
   * @returns {Promise<ATProtoAudioFileRecord>}
   */
  async uploadAudioFile(file) {
    const ready = await this.#ensureReady();

    const bytes = new Uint8Array(await file.arrayBuffer());
    const mappedType = mimeType(file.name);
    // Prefer the canonical MIME type for the extension so it matches the OAuth
    // blob scopes even when browsers report variants like audio/x-m4a.
    const type = mappedType !== "application/octet-stream"
      ? mappedType
      : file.type || mappedType;
    const blob = await this.#uploadBlob(ready.rpc, bytes, type);
    const cid = blob?.ref?.$link ??
      (typeof blob?.ref === "string" ? blob.ref : undefined);
    if (typeof cid !== "string") {
      throw new Error("Blob upload returned no CID");
    }

    // Content-addressed: re-uploading the same bytes updates one record
    // instead of creating duplicate file entries.
    const rkey = cid;
    const now = new Date().toISOString();
    /** @type {AudioFile} */
    const record = {
      $type: AUDIO_FILE_COLLECTION,
      name: file.name,
      mimeType: type,
      size: bytes.byteLength,
      blob,
      createdAt: now,
      updatedAt: now,
    };

    await this.#putRecord(
      ready.rpc,
      ready.space,
      ready.did,
      AUDIO_FILE_COLLECTION,
      rkey,
      record,
    );

    return {
      rkey,
      name: record.name,
      mimeType: record.mimeType,
      cid,
      size: record.size,
      createdAt: now,
      updatedAt: now,
    };
  }

  /**
   * @param {string} rkey
   * @param {any} value
   * @returns {ATProtoAudioFileRecord | null}
   */
  #audioFileRecord(rkey, value) {
    if (!value || typeof value.name !== "string") return null;
    if (typeof value.createdAt !== "string") return null;

    const cid = value.blob?.ref?.$link ??
      (typeof value.blob?.ref === "string" ? value.blob.ref : undefined);
    if (typeof cid !== "string") return null;

    return {
      rkey,
      name: value.name,
      mimeType: typeof value.mimeType === "string"
        ? value.mimeType
        : "application/octet-stream",
      cid,
      size: typeof value.size === "number" ? value.size : undefined,
      createdAt: value.createdAt,
      updatedAt: typeof value.updatedAt === "string"
        ? value.updatedAt
        : undefined,
    };
  }

  /**
   * List the audio-file records in the library Space.
   *
   * In a shared library, reads every writer's repo and tags each record with
   * the repo that owns it.
   *
   * @returns {Promise<ATProtoAudioFileRecord[]>}
   */
  async listAudioFiles() {
    const ready = await this.#ensureReady();
    await this.#ensureHidden();

    /** @type {string[]} */
    let repos;
    /** @type {(repo: string) => Promise<any[]>} */
    let listEntries;

    if (this.#isMultiRepo()) {
      const writers = await this.#writerDids();
      const reader = this.#ensureReader(ready.space);
      repos = writers;
      listEntries = (repo) => reader.listRecords(repo, AUDIO_FILE_COLLECTION);
    } else {
      repos = [ready.did];
      listEntries = () =>
        this.#listRecords(
          ready.rpc,
          ready.space,
          ready.did,
          AUDIO_FILE_COLLECTION,
        );
    }

    /** @type {ATProtoAudioFileRecord[]} */
    const files = [];

    for (const repo of repos) {
      const entries = await listEntries(repo);

      for (const entry of entries) {
        if (!entry || typeof entry.rkey !== "string") continue;
        if (
          repo !== ready.did &&
          this.#hiddenKeys.has(audioFileSuppressionKey(repo, entry.rkey))
        ) {
          continue;
        }

        const record = this.#audioFileRecord(entry.rkey, entry.value);
        if (record) files.push({ ...record, repo });
      }
    }

    return files;
  }

  /**
   * Read one audio-file metadata record by its rkey.
   *
   * Reads from the signed-in account's own repo by default. Pass `repo` to
   * read a space member's record in a shared library.
   *
   * @param {string} rkey
   * @param {string} [repo]
   * @returns {Promise<ATProtoAudioFileRecord>}
   */
  async getAudioFileRecord(rkey, repo) {
    const ready = await this.#ensureReady();
    const targetRepo = repo ?? ready.did;

    /** @type {any} */
    let value;

    if (targetRepo === ready.did) {
      const result = /** @type {any} */ (await ok(
        /** @type {any} */ (ready.rpc).get("com.atproto.space.getRecord", {
          params: {
            space: ready.space,
            repo: ready.did,
            collection: AUDIO_FILE_COLLECTION,
            rkey,
          },
        }),
      ));
      value = result?.value;
    } else {
      if (!this.#isMultiRepo()) {
        throw new Error("This file belongs to a different library space.");
      }

      await this.#ensureHidden();
      if (this.#hiddenKeys.has(audioFileSuppressionKey(targetRepo, rkey))) {
        throw new Error(`Audio file record not found: ${rkey}`);
      }

      const reader = this.#ensureReader(ready.space);
      const entries = await reader.listRecords(
        targetRepo,
        AUDIO_FILE_COLLECTION,
      );
      value = entries.find((entry) => entry?.rkey === rkey)?.value;
    }

    const record = this.#audioFileRecord(rkey, value);
    if (!record) throw new Error(`Audio file record not found: ${rkey}`);
    return record;
  }

  /**
   * Build a same-origin service-worker proxy URL for streaming an audio file
   * blob through the signed `com.atproto.space.getBlob` endpoint. Pass `repo`
   * to stream a space member's blob in a shared library.
   *
   * @param {string} cid
   * @param {string} [repo]
   * @param {number} [size]
   * @returns {Promise<{ url: string; expiresAt: number }>}
   */
  async getAudioFileURL(cid, repo, size) {
    const ready = await this.#ensureReady();
    const targetRepo = repo ?? ready.did;
    const pds = await resolvePds(targetRepo);
    const reader = this.#ensureReader(ready.space);
    const { headers, expiresAt } = await reader.signedHeaders(targetRepo);

    const target = new URL("/xrpc/com.atproto.space.getBlob", pds);
    target.searchParams.set("space", ready.space);
    target.searchParams.set("repo", targetRepo);
    target.searchParams.set("cid", cid);

    return {
      url: buildAuthProxyURL(location.href, {
        url: target.href,
        headers,
        size,
      }),
      expiresAt,
    };
  }

  /**
   * Delete an audio-file metadata record from the library Space.
   *
   * When the file belongs to another member's repo in a shared library, hides
   * it from this account's view instead: only the author can delete the
   * record.
   *
   * @param {string} rkey
   * @param {string} [repo]
   * @returns {Promise<void>}
   */
  async deleteAudioFile(rkey, repo) {
    const ready = await this.#ensureReady();
    const targetRepo = repo ?? ready.did;

    if (targetRepo !== ready.did) {
      if (!this.#isMultiRepo()) {
        throw new Error("This file belongs to a different Atmosphere account.");
      }

      await this.#ensureHidden();

      const key = audioFileSuppressionKey(targetRepo, rkey);
      if (this.#hiddenKeys.has(key)) return;

      let label = rkey;
      try {
        const record = await this.getAudioFileRecord(rkey, targetRepo);
        if (record.name) label = record.name;
      } catch {
        // The record may already be gone; keep the suppression label generic.
      }

      await this.#hideKey(key, {
        collection: AUDIO_FILE_COLLECTION,
        repo: targetRepo,
        rkey,
        label,
      });
      return;
    }

    await this.#deleteRecord(
      ready.rpc,
      ready.space,
      ready.did,
      AUDIO_FILE_COLLECTION,
      rkey,
    );
  }

  async #tryRestore() {
    if (this.#restoring) return;
    this.#restoring = true;

    try {
      await this.whenConnected();

      try {
        const storedDid = getStoredDid();
        const result = await restoreOrFinalize();
        const session = result.session;

        // A pending join survives only a real callback finalize. A reload of
        // the connect page before the redirect (or a denied authorization)
        // drops it instead of switching the output to a space without a grant.
        if (!result.finalized) {
          localStorage.removeItem(PENDING_TARGET_KEY);
          localStorage.removeItem(PENDING_INVITE_KEY);
        }

        if (session) {
          this.#setSession(session, result.finalized);

          try {
            if (!this.#targetSpace && !this.#selectedPersonal) {
              const discovered = await this.#discoverSharedSpace();
              if (discovered) {
                this.#targetSpace = discovered;
                this.#shared.value = true;
                this.#sharing.value = "members";
                this.#joinedSharedLibrary.value = discovered;
                try {
                  localStorage.setItem(
                    `${TARGET_PREFIX}/${session.info.sub}`,
                    discovered,
                  );
                } catch {
                  // Discovery can repeat on the next load if storage is blocked.
                }
              }
            }

            await this.#ensureSpace();
            await this.#ensureEncryption();
            await this.#adoptPendingInvite();

            await this.#syncSharedLibraryPointer().catch((err) => {
              console.warn(
                "ATProto Spaces: could not store shared library pointer",
                err,
              );
            });

            void this.#ensureSettingsEncryption().catch(() => {});
            void this.#flushSettings();

            if (this.#sharing.value === "members" && !this.#shared.value) {
              await this.refreshMembers().catch(() => {});
            }

            if (this.#isMultiRepo()) {
              await this.#loadHidden().catch(() => {});
            }
          } catch (err) {
            if (this.#isSessionError(err)) {
              this.#handleSessionLost();
            } else {
              this.#setProblem(err);
            }
          }
        } else {
          this.#resetSession();

          // A stored DID that could not be restored means the refresh token
          // was rejected and cleared by restoreOrFinalize(); surface that as
          // an expired session instead of silently looking signed out.
          if (storedDid) {
            this.#problem.value = {
              kind: "auth",
              message:
                "Your AT Protocol session expired. Sign in again to resume syncing.",
            };
          }
        }
      } catch (err) {
        if (this.#isSessionError(err)) {
          this.#handleSessionLost();
        } else {
          // Transient failure (offline, timeout, auth server hiccup). The
          // stored session is intact; retry on the next online event.
          this.#problem.value = {
            kind: "network",
            message:
              "Could not restore the AT Protocol session. Check your connection and try again.",
          };
          console.warn("ATProto Spaces: failed to restore the session", err);
        }
      }
    } finally {
      this.#restoring = false;
      this.#restoreSettled.resolve();
    }
  }

  /**
   * @param {Session} session
   * @param {boolean} [finalized]
   */
  #setSession(session, finalized = false) {
    // All RPC goes through `agent.handle()`, which runs under the shared OAuth
    // lock configured for this module and recovers rejected access tokens
    // without treating a transient refresh failure as a dead session.
    const agent = withAuthorizedAgent(new OAuthUserAgent(session));

    this.#agent = agent;
    this.#rpc = new Client({ handler: agent });
    this.#did.value = session.info.sub;
    this.#authenticated.value = true;
    this.#problem.value = null;
    this.#space.value = null;
    this.#snapshots.clear();
    this.#applyWritesUnavailable = false;
    this.#keyring = null;
    this.#keyringLoaded = false;
    this.#dek = null;
    this.#dekBytes = null;
    this.#epochDeks.clear();
    this.#epochKeyBytes.clear();
    this.#localPasskeys = [];
    this.#device = null;
    this.#encryption.value = { state: "disabled" };
    this.#settingsSpace = null;
    this.#settingsSpacePromise = null;
    this.#settingsKeyring = null;
    this.#settingsKeyringLoaded = false;
    this.#settingsDek = null;
    this.#settingsDekBytes = null;
    this.#settingsEncryption.value = "disabled";
    this.#reader = null;
    this.#joinRecovery.value = null;
    this.#hiddenItems.clear();
    this.#hiddenKeys.clear();
    this.#hiddenLoaded = false;
    this.#mergedForeign.clear();
    this.#hiddenList.value = [];

    // A successful join finalize persists the target for this account.
    if (finalized) {
      const pendingTarget = localStorage.getItem(PENDING_TARGET_KEY);

      if (pendingTarget) {
        localStorage.setItem(
          `${TARGET_PREFIX}/${session.info.sub}`,
          pendingTarget,
        );
        localStorage.removeItem(PENDING_TARGET_KEY);
      }
    }

    const storedTarget = localStorage.getItem(
      `${TARGET_PREFIX}/${session.info.sub}`,
    );
    this.#selectedPersonal = storedTarget === PERSONAL_TARGET;
    this.#targetSpace = storedTarget && !this.#selectedPersonal
      ? storedTarget
      : null;
    this.#shared.value = this.#targetSpace !== null &&
      parseSpaceRef(this.#targetSpace).authority !== session.info.sub;
    this.#sharing.value = this.#shared.value ? "members" : null;
    this.#joinedSharedLibrary.value = null;
    this.#members.value = [];

    this.#fetchHandle(session.info.sub);
  }

  #resetSession() {
    this.#agent = null;
    this.#rpc = null;
    this.#did.value = null;
    this.#handle.value = null;
    this.#space.value = null;
    this.#authenticated.value = false;
    this.#problem.value = null;
    this.#snapshots.clear();
    this.#applyWritesUnavailable = false;
    this.#keyring = null;
    this.#keyringLoaded = false;
    this.#dek = null;
    this.#dekBytes = null;
    this.#targetSpace = null;
    this.#selectedPersonal = false;
    this.#joinedSharedLibrary.value = null;
    this.#reader = null;
    this.#sharing.value = null;
    this.#members.value = [];
    this.#shared.value = false;
    this.#joinRecovery.value = null;
    this.#hiddenItems.clear();
    this.#hiddenKeys.clear();
    this.#hiddenLoaded = false;
    this.#mergedForeign.clear();
    this.#hiddenList.value = [];
    this.#epochDeks.clear();
    this.#epochKeyBytes.clear();
    this.#localPasskeys = [];
    this.#device = null;
    this.#migrationPromise = null;
    this.#encryption.value = { state: "disabled" };
    this.#settingsSpace = null;
    this.#settingsSpacePromise = null;
    this.#settingsKeyring = null;
    this.#settingsKeyringLoaded = false;
    this.#settingsDek = null;
    this.#settingsDekBytes = null;
    this.#settingsEncryption.value = "disabled";
  }

  /**
   * Drop a session that can no longer be refreshed so future syncs stop
   * silently failing.
   */
  #handleSessionLost() {
    this.#resetSession();
    this.#problem.value = {
      kind: "auth",
      message:
        "Your AT Protocol session expired. Sign in again to resume syncing.",
    };

    // Don't await: a failed refresh may still hold the OAuth lock. The queued
    // clear runs afterwards.
    clearStoredSession().catch((err) => {
      console.warn("ATProto Spaces: failed to clear the stored session", err);
    });
  }

  /**
   * @param {unknown} err
   * @returns {boolean}
   */
  #isSessionError(err) {
    if (err instanceof TokenRefreshError) return true;
    // OAuthUserAgent.handle() swallows TokenRefreshError and returns the
    // original 401 response, which ok() wraps as a ClientResponseError.
    if (err instanceof ClientResponseError && err.status === 401) return true;
    if (err && typeof err === "object" && "cause" in err) {
      return this.#isSessionError(
        (/** @type {{ cause: unknown }} */ (err)).cause,
      );
    }
    return false;
  }

  /**
   * @param {string} did
   */
  async #fetchHandle(did) {
    const rpc = this.#rpc;
    if (!rpc) return;

    try {
      const result = /** @type {any} */ (await ok(
        /** @type {any} */ (rpc).get(
          "com.atproto.repo.describeRepo",
          {
            params: {
              repo: /** @type {import("@atcute/lexicons").ActorIdentifier} */ (
                did
              ),
            },
          },
        ),
      ));

      if (this.#did.value === did) {
        this.#handle.value = result?.handle ?? null;
      }
    } catch {
      // Non-fatal; handle stays null.
    }
  }

  // SPACE

  /**
   * Find the shared library Space this account is joined to when this device
   * has no stored target. The pointer lives in the private settings keyring so
   * it syncs across the account's devices without a broad Space listing scope.
   *
   * @returns {Promise<string | null>}
   */
  async #discoverSharedSpace() {
    const rpc = this.#rpc;
    const did = this.#did.value;
    if (!rpc || !did) return null;

    try {
      const settingsSpace = await this.#ensureSettingsSpace(false);
      if (!settingsSpace) return null;

      const keyring = await this.#readSettingsKeyring();
      const target = keyring?.sharedLibrary;
      if (typeof target !== "string") return null;

      const ref = parseSpaceRef(target);
      if (ref.type !== SPACE_TYPE || ref.authority === did) return null;

      // Only reattach libraries this account has already joined. Being listed
      // as a pending member before accepting an invite should not switch the
      // output to a shared Space without its keyring.
      try {
        const entries = await this.#ensureReader(target).listRecords(
          did,
          KEYRING_COLLECTION,
        );
        if (entries.length > 0) return target;
      } catch (err) {
        console.warn(
          "ATProto Spaces: could not check shared space keyring via reader",
          err,
        );
      }

      const entries = await this.#listRecords(
        rpc,
        target,
        did,
        KEYRING_COLLECTION,
      );
      return entries.length > 0 ? target : null;
    } catch (err) {
      console.warn(
        "ATProto Spaces: could not restore shared library target",
        err,
      );
      return null;
    }
  }

  /**
   * Persist the current shared library target in the private settings keyring
   * so the account's other devices can reattach without an invite code.
   *
   * @returns {Promise<void>}
   */
  async #syncSharedLibraryPointer() {
    const rpc = this.#rpc;
    const did = this.#did.value;
    if (!rpc || !did) return;

    const settingsSpace = await this.#ensureSettingsSpace(false);
    if (!settingsSpace) {
      if (this.#targetSpace) {
        this.#joinedSharedLibrary.value = this.#targetSpace;
      }
      return;
    }

    const keyring = await this.#readSettingsKeyring();
    const joined = typeof keyring?.sharedLibrary === "string"
      ? keyring.sharedLibrary
      : null;
    this.#joinedSharedLibrary.value = joined;

    const target = this.#targetSpace;
    if (!target) return;

    if (!keyring) {
      this.#joinedSharedLibrary.value = target;
      return;
    }

    if (keyring.sharedLibrary === target) return;

    await this.#writeSettingsKeyring({ ...keyring, sharedLibrary: target });
    this.#joinedSharedLibrary.value = target;
  }

  /**
   * Forget the shared library target synced to the account's other devices.
   *
   * @returns {Promise<void>}
   */
  async #clearSharedLibraryPointer() {
    const rpc = this.#rpc;
    const did = this.#did.value;
    if (!rpc || !did) return;

    const settingsSpace = await this.#ensureSettingsSpace(false);
    if (!settingsSpace) return;

    const keyring = await this.#readSettingsKeyring();
    if (!keyring || !("sharedLibrary" in keyring)) return;

    const { sharedLibrary: _sharedLibrary, ...rest } = keyring;
    await this.#writeSettingsKeyring(rest);
    this.#joinedSharedLibrary.value = null;
  }

  /**
   * Switch the active library between the personal Space and a joined shared
   * Space, then reload so all per-Space state resets.
   *
   * @param {string | null} target Shared Space URI, or null for personal.
   * @returns {Promise<void>}
   */
  async selectLibrary(target) {
    const did = this.#did.value;
    if (!did) throw new Error("Sign in with AT Protocol first.");

    if (target !== null) parseSpaceRef(target);

    const active = this.#shared.value ? this.#targetSpace : null;
    if (active === target) return;

    localStorage.setItem(
      `${TARGET_PREFIX}/${did}`,
      target ?? PERSONAL_TARGET,
    );
    location.reload();
  }

  /**
   * @returns {Promise<string>}
   */
  async #ensureSpace() {
    if (this.#space.value) return this.#space.value;
    if (this.#spacePromise) return this.#spacePromise;

    this.#spacePromise = this.#shared.value
      ? this.#openSharedSpace()
      : this.#createSpace();

    try {
      return await this.#spacePromise;
    } finally {
      this.#spacePromise = undefined;
    }
  }

  /**
   * Open a space owned by another account. The space already exists, so this
   * only checks that the session can obtain a credential for it.
   *
   * @returns {Promise<string>}
   */
  async #openSharedSpace() {
    const target = this.#targetSpace;
    if (!target) throw new Error("No shared library is configured.");

    await this.#ensureReader(target).listWriters();

    this.#space.value = target;
    this.#sharing.value = "members";
    this.#problem.value = null;
    return target;
  }

  /**
   * @param {string} [space]
   * @returns {ReturnType<typeof createSpaceReader>}
   */
  #ensureReader(space = this.#space.value ?? this.#targetSpace ?? undefined) {
    const agent = this.#agent;
    if (!agent) throw new Error("Sign in with AT Protocol first.");
    if (!space) throw new Error("The library Space is not ready.");

    if (!this.#reader || this.#reader.space !== space) {
      this.#reader = createSpaceReader({
        space,
        fetchOAuth: (pathname, init) => agent.handle(pathname, init),
      });
    }

    return this.#reader;
  }

  /** Whether the library is read across multiple repos. */
  #isMultiRepo() {
    return !this.#rotating &&
      (this.#shared.value || this.#sharing.value === "members");
  }

  /**
   * Every writer repo in the space, including the current account.
   *
   * @returns {Promise<string[]>}
   */
  async #writerDids() {
    const reader = this.#ensureReader();
    const repos = await reader.listWriters();
    const did = this.#did.value;

    /** @type {Set<string>} */
    const writers = new Set();

    for (const repo of repos) {
      if (repo?.$type === "com.atproto.space.defs#repoRemoved") continue;
      if (typeof repo?.repo === "string") writers.add(repo.repo);
    }

    if (did) writers.add(did);

    return [...writers];
  }

  /**
   * @param {unknown} policy
   */
  #setPolicy(policy) {
    const type = /** @type {any} */ (policy)?.$type;
    this.#sharing.value = type === MEMBER_SPACE_POLICY ? "members" : "personal";
  }

  /**
   * @returns {Promise<string>}
   */
  async #createSpace() {
    const rpc = this.#rpc;
    const did = this.#did.value;
    if (!rpc || !did) throw new Error("Sign in with AT Protocol first.");

    const deterministic = this.#targetSpace ??
      `at:space/${did}/${SPACE_TYPE}/${SPACE_KEY}`;
    /** @type {string | undefined} */
    let space;

    // Probe first: an existing space then costs a read instead of a failed
    // `createSpace` on every page load. `getSpace` is authority-only, which the
    // owner always is.
    try {
      const info = /** @type {any} */ (await ok(
        /** @type {any} */ (rpc).get(
          "com.atproto.space.getSpace",
          { params: { space: deterministic } },
        ),
      ));
      space = deterministic;
      this.#setPolicy(info?.policy);
    } catch (err) {
      if (
        !(err instanceof ClientResponseError &&
          err.error === "SpaceNotFound") &&
        !isMethodUnavailable(err)
      ) {
        throw this.#friendlySpaceError(err);
      }
    }

    if (!space) {
      try {
        const result = /** @type {any} */ (await ok(
          /** @type {any} */ (rpc).post(
            "com.atproto.space.createSpace",
            {
              input: {
                spaceType: SPACE_TYPE,
                skey: SPACE_KEY,
                policy: { $type: PERSONAL_SPACE_POLICY },
              },
            },
          ),
        ));

        space = result?.space ?? deterministic;
      } catch (err) {
        if (
          err instanceof ClientResponseError &&
          err.error === "SpaceAlreadyExists"
        ) {
          space = deterministic;
        } else {
          throw this.#friendlySpaceError(err);
        }
      }

      this.#sharing.value = "personal";
    }

    if (!space) throw new Error("Could not create or find the library Space.");

    this.#space.value = space;
    this.#problem.value = null;
    return space;
  }

  /**
   * @param {unknown} err
   * @returns {unknown}
   */
  #friendlySpaceError(err) {
    if (err instanceof ClientResponseError) {
      if (
        err.error === "MethodNotImplemented" || err.status === 404 ||
        err.status === 501
      ) {
        return new Error(
          "This PDS does not support AT Protocol Spaces yet.",
        );
      }

      if (err.error === "UnsupportedPolicy") {
        return new Error(
          "This PDS does not support personal AT Protocol Spaces.",
        );
      }

      if (err.error === "NotAuthorized") {
        return new Error(
          "The AT Protocol session does not have Spaces permission. Sign in again.",
        );
      }
    }

    return err;
  }

  /**
   * @returns {Promise<ReadySpace>}
   */
  async #ensureReady() {
    await this.#restoreSettled.promise;

    if (!this.#isOnline.value) {
      throw new Error("AT Protocol Spaces is offline.");
    }

    if (!this.#authenticated.value) {
      throw new Error(
        "Sign in with AT Protocol to use the Spaces output.",
      );
    }

    const space = await this.#ensureSpace();
    const did = this.#did.value;
    const rpc = this.#rpc;

    if (!space || !did || !rpc) {
      throw new Error("AT Protocol Spaces is not ready.");
    }

    return { rpc, space, did };
  }

  // ENCRYPTION STATE

  /**
   * @returns {ATProtoSpacesEncryptionMode}
   */
  #mode() {
    return this.#keyring?.mode === "convenience" ? "convenience" : "pq-strict";
  }

  /**
   * @returns {ATProtoSpacesEncryptionMethod[]}
   */
  #availableMethods() {
    /** @type {Set<ATProtoSpacesEncryptionMethod>} */
    const methods = new Set();
    const current = this.#currentEpoch();

    // Only the current epoch can unlock the library. Rotation moves older
    // passkey entries to `history`; offering them would send the user into an
    // unlock that cannot succeed.
    for (const epoch of allEpochs(this.#keyring)) {
      if (epoch.id !== current) continue;

      for (const entry of epoch.entries ?? []) {
        if (
          entry?.kind === "passkey" || entry?.kind === "recovery" ||
          entry?.kind === "passphrase"
        ) {
          methods.add(entry.kind);
        }
      }
    }

    if (
      this.#localPasskeys.some((entry) =>
        entry?.kind === "passkey" &&
        (entry.epoch ?? DEFAULT_EPOCH) === current
      )
    ) {
      methods.add("passkey");
    }

    return [...methods];
  }

  /**
   * The keyring's current epoch id.
   *
   * @returns {string}
   */
  #currentEpoch() {
    return this.#keyring ? currentEpochId(this.#keyring) : DEFAULT_EPOCH;
  }

  /**
   * The unlocked key for an envelope epoch, if this session can open it.
   *
   * @param {string} epochId
   * @returns {CryptoKey | null}
   */
  #keyForEpoch(epochId) {
    return this.#epochDeks.get(epochId) ?? null;
  }

  /**
   * @param {string} kind
   * @param {string} epochId
   * @returns {any | undefined}
   */
  #findEntry(kind, epochId) {
    const epoch = allEpochs(this.#keyring).find((item) => item.id === epochId);

    return epoch?.entries?.find(
      (/** @type {any} */ entry) => entry?.kind === kind,
    );
  }

  /**
   * @param {string} credentialId
   * @param {string} epochId
   * @returns {any | undefined}
   */
  #findPasskeyEntry(credentialId, epochId) {
    const epoch = allEpochs(this.#keyring).find((item) => item.id === epochId);

    const fromKeyring = epoch?.entries?.find(
      (/** @type {any} */ entry) =>
        entry?.kind === "passkey" && entry.credentialId === credentialId,
    );

    if (fromKeyring) return fromKeyring;

    return this.#localPasskeys.find(
      (entry) =>
        entry?.kind === "passkey" &&
        entry?.credentialId === credentialId &&
        (entry.epoch ?? DEFAULT_EPOCH) === epochId,
    );
  }

  /**
   * Return a convenience-mode keyring with this device's local passkey entries
   * merged in. Entries are only added for epochs the keyring already knows.
   *
   * @param {any} keyring
   * @returns {any}
   */
  #withLocalPasskeys(keyring) {
    let next = { ...keyring, mode: "convenience" };
    if (this.#localPasskeys.length === 0) return next;

    const known = new Set(allEpochs(keyring).map((epoch) => epoch.id));

    for (const local of this.#localPasskeys) {
      if (local?.kind !== "passkey" || typeof local.credentialId !== "string") {
        continue;
      }

      const epochId = local.epoch ?? DEFAULT_EPOCH;
      if (!known.has(epochId)) continue;

      const epoch = allEpochs(next).find((item) => item.id === epochId);
      if (
        epoch?.entries?.some((entry) =>
          entry?.kind === "passkey" &&
          entry.credentialId === local.credentialId
        )
      ) {
        continue;
      }

      const entry = { ...local };
      delete entry.epoch;
      next = addEntryToEpoch(next, epochId, entry);
    }

    return next;
  }

  /**
   * Switch a PQ-strict keyring to convenience mode and copy local passkey
   * entries into the Space keyring. Local entries are cleared only after the
   * keyring write succeeds.
   *
   * @returns {Promise<void>}
   */
  async #migratePasskeysToKeyring() {
    const keyring = this.#keyring;
    if (!keyring) return;

    const hasLocal = this.#localPasskeys.length > 0;
    if (keyring.mode === "convenience" && !hasLocal) return;

    await this.#writeKeyring(this.#withLocalPasskeys(keyring));

    if (!hasLocal) return;

    this.#localPasskeys = [];
    const did = this.#did.value;
    if (did) await clearLocalPasskeys(did).catch(() => {});
  }

  /**
   * Read and cache the keyring record. The keyring is plaintext and is needed
   * before the DEK is available.
   *
   * @returns {Promise<void>}
   */
  async #ensureEncryption() {
    if (this.#keyringLoaded) return;

    const keyring = await this.#readKeyring();
    const did = this.#did.value;

    /** @type {any[]} */
    let localPasskeys = [];
    if (did) {
      try {
        localPasskeys = await loadLocalPasskeys(did);
      } catch {
        // IndexedDB may be unavailable; recovery still works.
        localPasskeys = [];
      }
    }

    this.#keyring = keyring;
    this.#localPasskeys = localPasskeys;
    this.#keyringLoaded = true;

    if (!keyring) {
      this.#dek = null;
      this.#dekBytes = null;
      this.#encryption.value = { state: "disabled" };
      return;
    }

    // Try the device key first: this is the normal, prompt-free path.
    const unlocked = await this.#unlockWithDevice(did, keyring);
    if (unlocked) return;

    this.#dek = null;
    this.#dekBytes = null;
    this.#encryption.value = {
      state: "locked",
      mode: this.#mode(),
      methods: this.#availableMethods(),
    };
  }

  /**
   * Unlock every epoch the device key can open.
   *
   * @param {string | null} did
   * @param {any} keyring
   * @returns {Promise<boolean>}
   */
  async #unlockWithDevice(did, keyring) {
    if (!did) return false;

    /** @type {{ key: CryptoKey, entries: any[] } | null} */
    let device = null;

    try {
      device = await loadDevice(did);
    } catch {
      return false;
    }

    if (!device?.key || !Array.isArray(device.entries)) return false;

    const space = this.#space.value;

    /** @type {Map<string, Uint8Array>} */
    const keys = new Map();

    for (const epoch of allEpochs(keyring)) {
      const entry = device.entries.find((item) =>
        item?.space === space && item?.epoch === epoch.id
      );
      if (!entry || typeof entry.wrappedDek !== "string") continue;

      try {
        keys.set(epoch.id, await unwrapForDevice(device.key, entry.wrappedDek));
      } catch {
        // A stale device entry for this epoch; ignore it.
      }
    }

    const currentEpoch = currentEpochId(keyring);
    if (!keys.has(currentEpoch)) return false;

    this.#device = device;
    await this.#applyUnwrappedKeys(keys, currentEpoch, "device");
    return true;
  }

  /**
   * @param {Map<string, Uint8Array>} keys
   * @param {string} currentEpoch
   * @param {ATProtoSpacesEncryptionMethod} method
   * @returns {Promise<void>}
   */
  async #applyUnwrappedKeys(keys, currentEpoch, method) {
    const currentBytes = keys.get(currentEpoch);
    if (!currentBytes) {
      throw new Error(
        "This credential cannot unlock the current library key. Use the latest recovery code, a passkey, or a device that already has access.",
      );
    }

    this.#epochDeks.clear();
    this.#epochKeyBytes.clear();

    for (const [epochId, bytes] of keys) {
      this.#epochKeyBytes.set(epochId, bytes);
      this.#epochDeks.set(epochId, await importDek(bytes));
    }

    this.#dek = /** @type {CryptoKey} */ (this.#epochDeks.get(currentEpoch));
    this.#dekBytes = currentBytes;
    this.#encryption.value = {
      state: "unlocked",
      mode: this.#mode(),
      method,
    };
    this.#problem.value = null;

    // Existing libraries were created in PQ-strict mode. Move the keyring to
    // convenience mode on the first unlock and copy this device's local
    // passkey entries into the Space keyring. Best effort: if the write
    // fails, local entries stay put and the next unlock retries.
    await this.#migratePasskeysToKeyring().catch((err) => {
      console.warn(
        "ATProto Spaces: could not migrate keyring to convenience mode",
        err,
      );
    });
  }

  /**
   * Wrap every unlocked epoch for the device key, creating the key if needed.
   *
   * @returns {Promise<void>}
   */
  async #enrollDevice() {
    const did = this.#did.value;
    const space = this.#space.value;
    if (!did || !space || this.#epochKeyBytes.size === 0) return;

    /** @type {{ key: CryptoKey, entries: any[] }} */
    let device;

    try {
      device = this.#device ?? await loadDevice(did) ?? {
        key: await createDeviceKey(),
        entries: [],
      };
    } catch {
      return;
    }

    for (const [epochId, bytes] of this.#epochKeyBytes) {
      device.entries = (device.entries ?? []).filter((entry) =>
        !(entry?.space === space && entry?.epoch === epochId)
      );
      device.entries.push({
        space,
        epoch: epochId,
        wrappedDek: await wrapForDevice(device.key, bytes),
        createdAt: new Date().toISOString(),
      });
    }

    try {
      await saveDevice(did, device);
      this.#device = device;
    } catch {
      // Non-fatal; the next unlock re-enrols the device.
    }
  }

  /**
   * @returns {Promise<void>}
   */
  async #requireUnlocked() {
    await this.#ensureEncryption();

    const state = this.#encryption.value.state;
    if (state === "locked" || state === "unlocking") {
      throw new Error(
        "The library is locked. Unlock it before reading or saving.",
      );
    }
  }

  /**
   * @param {CollectionName} name
   * @returns {boolean}
   */
  #needsEncryption(name) {
    return Boolean(this.#dek) &&
      this.#encryption.value.state !== "disabled" &&
      (name === "tracks" || name === "settings");
  }

  /**
   * @returns {string}
   */
  #passkeyNamespace() {
    const did = this.#did.value;
    if (!did) throw new Error("Sign in with AT Protocol first.");
    return `diffuse/output/raw/atproto-spaces/${did}`;
  }

  // KEYRING

  /**
   * @returns {Promise<any | null>}
   */
  async #readKeyring() {
    // Do not call `#ensureReady()` here: `#tryRestore()` calls this before it
    // resolves `#restoreSettled`, and waiting on that promise would deadlock.
    const rpc = this.#rpc;
    const space = this.#space.value;
    const did = this.#did.value;
    if (!rpc || !space || !did) return null;

    const entries = await this.#listRecords(
      rpc,
      space,
      did,
      KEYRING_COLLECTION,
    );
    const entry = entries.find((item) => item.rkey === KEYRING_KEY) ??
      entries[0];
    const value = entry?.value;

    return normalizeKeyring(value);
  }

  /**
   * @param {any} keyring
   * @returns {Promise<void>}
   */
  async #writeKeyring(keyring) {
    const rpc = this.#rpc;
    const space = this.#space.value;
    const did = this.#did.value;
    if (!rpc || !space || !did) {
      throw new Error("AT Protocol Spaces is not ready.");
    }

    await this.#putRecord(
      rpc,
      space,
      did,
      KEYRING_COLLECTION,
      KEYRING_KEY,
      { ...keyring, $type: KEYRING_COLLECTION },
    );
    this.#keyring = keyring;
  }

  // GET & PUT

  /**
   * @param {CollectionName} name
   * @returns {Promise<any[]>}
   */
  #get = async (name) => {
    try {
      if (name === "settings") return await this.#getSettings();

      const ready = await this.#ensureReady();
      await this.#requireUnlocked();

      const bundle = bundleCollection(name);
      const values = bundle
        ? await this.#getBundles(name, bundle, ready)
        : await this.#getRecords(name, ready);

      this.#problem.value = null;
      return values;
    } catch (err) {
      if (this.#isSessionError(err)) {
        this.#handleSessionLost();
      } else if (
        this.#encryption.value.state !== "locked" &&
        this.#encryption.value.state !== "unlocking"
      ) {
        // A locked library is a normal state; `encryption` drives the unlock UI.
        this.#setProblem(err);
      }
      throw err;
    }
  };

  /**
   * Decrypt a record with the key for the epoch in its envelope.
   *
   * A record written by an epoch this session cannot open fails closed instead
   * of being treated as empty: losing a record silently is worse than showing
   * that it is locked.
   *
   * @param {CollectionName} name
   * @param {Record<string, any>} value
   * @returns {Promise<Record<string, any>>}
   */
  async #decryptWithEpoch(name, value) {
    if (!isEncryptedRecord(name, value)) return value;

    const epoch = recordEpoch(name, value);
    const key = this.#keyForEpoch(epoch);

    if (!key) {
      throw new Error(
        `This library has records encrypted with an older key (${epoch}) that this device cannot unlock.`,
      );
    }

    return await decryptRecord(name, value, key);
  }

  /**
   * Read a collection across every writer repo in a shared library.
   *
   * Foreign records are tagged with `$repo` and their `id` is namespaced so two
   * writers cannot collide. Only the current account's records enter the
   * snapshot used for deletes; another writer's records are never deleted.
   *
   * @param {CollectionName} name
   * @returns {Promise<any[]>}
   */
  async #getSharedRecords(name) {
    const did = this.#did.value;
    if (!did) throw new Error("Sign in with AT Protocol first.");

    await this.#ensureHidden();

    const collection = COLLECTIONS[name];
    const writers = await this.#writerDids();
    const reader = this.#ensureReader();

    /** @type {any[]} */
    const values = [];
    /** @type {Map<string, SnapshotEntry>} */
    const ownSnapshot = new Map();
    /** @type {Map<string, any>} */
    const foreignSeen = new Map();

    for (const repo of writers) {
      const records = await reader.listRecords(repo, collection);

      for (const entry of records) {
        if (!entry || typeof entry.rkey !== "string") continue;
        const value = entry.value;
        if (!value || typeof value !== "object") continue;

        const encrypted = isEncryptedRecord(name, value);
        const plaintext = await this.#decryptWithEpoch(name, value);

        if (isSkippedRecord(name, plaintext)) continue;

        if (repo === did) {
          ownSnapshot.set(entry.rkey, {
            hash: recordHash(plaintext),
            encrypted,
          });
          values.push(plaintext);
          continue;
        }

        /** @type {Record<string, any>} */
        const foreign = { ...plaintext, $repo: repo, $rkey: entry.rkey };
        if (typeof foreign.id === "string") {
          foreign.id = `${repo}/${foreign.id}`;
        }

        const key = suppressionKey(name, foreign);

        if (key) {
          if (this.#hiddenKeys.has(key)) continue;

          foreignSeen.set(key, {
            collection,
            repo,
            rkey: entry.rkey,
            label: suppressionLabel(name, plaintext),
          });
        }

        values.push(foreign);
      }
    }

    this.#mergedForeign.set(name, foreignSeen);
    this.#snapshots.set(name, ownSnapshot);
    return values;
  }

  /**
   * Read bundled records (tracks, playlist items) across every writer repo.
   *
   * @param {CollectionName} name
   * @param {string} collection
   * @returns {Promise<any[]>}
   */
  async #getSharedBundles(name, collection) {
    const did = this.#did.value;
    if (!did) throw new Error("Sign in with AT Protocol first.");

    await this.#ensureHidden();

    const writers = await this.#writerDids();
    const reader = this.#ensureReader();

    /** @type {any[]} */
    const values = [];
    /** @type {Map<string, SnapshotEntry>} */
    const ownSnapshot = new Map();
    /** @type {Map<string, any>} */
    const foreignSeen = new Map();

    for (const repo of writers) {
      const records = await reader.listRecords(repo, collection);

      for (const entry of records) {
        if (!entry || typeof entry.rkey !== "string") continue;

        const cid = extractBlobCid(entry.value?.data);
        if (!cid) continue;

        const bytes = await reader.getBlob(repo, cid);
        const decoded = decode(bytes);
        if (!Array.isArray(decoded)) continue;

        const encrypted = name === "tracks" &&
          decoded.every((item) => !item?.uri || isEncryptedRecord(name, item));

        /** @type {any[]} */
        const items = [];

        for (const item of decoded) {
          if (!item || typeof item !== "object") continue;
          if (isSkippedRecord(name, item)) continue;

          const plaintext = await this.#decryptWithEpoch(name, item);

          if (repo === did) {
            items.push(plaintext);
            continue;
          }

          /** @type {Record<string, any>} */
          const foreign = { ...plaintext, $repo: repo };

          if (name === "playlistItems" && typeof foreign.id === "string") {
            foreign.id = `${repo}/${foreign.id}`;
          }

          const key = suppressionKey(name, foreign);

          if (key) {
            if (this.#hiddenKeys.has(key)) continue;

            foreignSeen.set(key, {
              collection,
              repo,
              label: suppressionLabel(name, plaintext),
            });
          }

          items.push(foreign);
        }

        if (repo === did) {
          ownSnapshot.set(entry.rkey, {
            hash: bundleHash(items),
            encrypted,
          });
        }

        values.push(...items);
      }
    }

    this.#mergedForeign.set(name, foreignSeen);
    this.#snapshots.set(name, ownSnapshot);
    return values;
  }

  /**
   * @param {CollectionName} name
   * @param {ReadySpace} ready
   * @returns {Promise<any[]>}
   */
  async #getRecords(name, { rpc, space, did }) {
    if (this.#isMultiRepo()) return await this.#getSharedRecords(name);

    const collection = COLLECTIONS[name];
    const entries = await this.#listRecords(rpc, space, did, collection);

    /** @type {Map<string, SnapshotEntry>} */
    const snapshot = new Map();
    /** @type {any[]} */
    const values = [];

    for (const entry of entries) {
      if (!entry || typeof entry.rkey !== "string") continue;
      const value = entry.value;
      if (!value || typeof value !== "object") continue;

      const encrypted = isEncryptedRecord(name, value);
      const plaintext = await this.#decryptWithEpoch(name, value);

      if (isSkippedRecord(name, plaintext)) continue;

      snapshot.set(entry.rkey, {
        hash: recordHash(plaintext),
        encrypted,
      });
      values.push(plaintext);
    }

    this.#snapshots.set(name, snapshot);
    return values;
  }

  /**
   * @param {CollectionName} name
   * @param {string} collection
   * @param {ReadySpace} ready
   * @returns {Promise<any[]>}
   */
  async #getBundles(name, collection, { rpc, space, did }) {
    if (this.#isMultiRepo()) {
      return await this.#getSharedBundles(name, collection);
    }

    const entries = await this.#listRecords(rpc, space, did, collection);

    /** @type {Map<string, SnapshotEntry>} */
    const snapshot = new Map();
    /** @type {any[]} */
    const values = [];

    for (const entry of entries) {
      if (!entry || typeof entry.rkey !== "string") continue;
      const record = entry.value;
      if (!record || typeof record !== "object") continue;

      const cid = extractBlobCid(record);
      if (!cid) continue;

      const bytes = await this.#getBlob(rpc, space, did, cid);
      const decoded = decode(bytes);
      if (!Array.isArray(decoded)) continue;

      const encrypted = name === "tracks" &&
        decoded.every((item) => !item?.uri || isEncryptedRecord(name, item));

      /** @type {any[]} */
      const plaintext = [];

      for (const item of decoded) {
        if (!item || typeof item !== "object") continue;
        if (isSkippedRecord(name, item)) continue;

        plaintext.push(await this.#decryptWithEpoch(name, item));
      }

      snapshot.set(entry.rkey, {
        hash: bundleHash(plaintext),
        encrypted,
      });
      values.push(...plaintext);
    }

    this.#snapshots.set(name, snapshot);
    return values;
  }

  /**
   * @param {CollectionName} name
   * @param {any} data
   * @param {PutOptions} [options]
   * @returns {Promise<void>}
   */
  #put = async (name, data, options = {}) => {
    try {
      if (name === "settings") return await this.#putSettings(data);

      const ready = await this.#ensureReady();
      await this.#requireUnlocked();

      let values = Array.isArray(data) ? data : [];
      if (this.#isMultiRepo()) {
        // Deletion detection compares against the last merged read. Load it
        // first when this save is the collection's first operation.
        if (!this.#snapshots.has(name)) await this.#get(name);

        await this.#syncSuppressions(name, values);
        values = this.#ownValues(values);
      }

      const bundle = bundleCollection(name);

      if (bundle) {
        await this.#putBundles(name, bundle, values, ready, options);
      } else {
        await this.#putRecords(name, values, ready, options);
      }

      this.#problem.value = null;
    } catch (err) {
      if (this.#isSessionError(err)) {
        this.#handleSessionLost();
      } else if (
        this.#encryption.value.state !== "locked" &&
        this.#encryption.value.state !== "unlocking"
      ) {
        this.#setProblem(err);
      }
      throw err;
    }
  };

  /**
   * Keep only records this account authored, dropping the transport tag.
   *
   * @param {any[]} values
   * @returns {any[]}
   */
  #ownValues(values) {
    const did = this.#did.value;

    return values.flatMap((value) => {
      if (!value || typeof value !== "object") return [];
      if (value.$repo && value.$repo !== did) return [];
      if (!("$repo" in value)) return [value];

      const { $repo, ...rest } = value;
      void $repo;
      return [rest];
    });
  }

  // SETTINGS SPACE

  /**
   * Settings are per account and always live in a private settings Space owned
   * by the signed-in DID, independent of the library Space. The local store is
   * the offline cache and is written first; the settings Space syncs it across
   * devices without ever using a shared library key.
   *
   * @returns {string}
   */
  #settingsKey() {
    return `diffuse/output/raw/atproto-spaces/settings/${
      this.#did.value ?? getStoredDid() ?? "anonymous"
    }`;
  }

  /**
   * @returns {string}
   */
  #settingsDirtyKey() {
    return `diffuse/output/raw/atproto-spaces/settings-dirty/${
      this.#did.value ?? getStoredDid() ?? "anonymous"
    }`;
  }

  #markSettingsDirty() {
    try {
      localStorage.setItem(this.#settingsDirtyKey(), "1");
    } catch {
      // Storage may be blocked; the in-memory value still works.
    }
  }

  #clearSettingsDirty() {
    try {
      localStorage.removeItem(this.#settingsDirtyKey());
    } catch {
      // Best effort.
    }
  }

  /** @returns {boolean} */
  #isSettingsDirty() {
    try {
      return localStorage.getItem(this.#settingsDirtyKey()) === "1";
    } catch {
      return false;
    }
  }

  /** @returns {any[]} */
  #getLocalSettings() {
    try {
      const raw = localStorage.getItem(this.#settingsKey());
      const parsed = raw ? JSON.parse(raw) : [];
      return Array.isArray(parsed) ? parsed : [];
    } catch {
      return [];
    }
  }

  /** @param {any[]} values */
  #putLocalSettings(values) {
    try {
      localStorage.setItem(this.#settingsKey(), JSON.stringify(values));
    } catch {
      // Storage may be full or blocked; settings are best effort.
    }
  }

  // SETTINGS SPACE

  /**
   * @returns {string | null}
   */
  #settingsSpaceUri() {
    const did = this.#did.value;
    return did
      ? `at:space/${did}/${SETTINGS_SPACE_TYPE}/${SETTINGS_SPACE_KEY}`
      : null;
  }

  /**
   * Probe (and optionally create) the account's private settings Space.
   *
   * @param {boolean} [create]
   * @returns {Promise<string | null>}
   */
  async #ensureSettingsSpace(create = false) {
    if (this.#settingsSpace) return this.#settingsSpace;
    if (this.#settingsSpacePromise) return await this.#settingsSpacePromise;

    const rpc = /** @type {any} */ (this.#rpc);
    const uri = this.#settingsSpaceUri();

    if (!rpc || !uri || !this.#isOnline.value || !this.#authenticated.value) {
      return null;
    }

    this.#settingsSpacePromise = (async () => {
      try {
        await ok(rpc.get("com.atproto.space.getSpace", {
          params: { space: uri },
        }));
        return uri;
      } catch (err) {
        if (
          !(err instanceof ClientResponseError && err.error === "SpaceNotFound")
        ) {
          console.warn("ATProto Spaces: settings Space unavailable", err);
          return null;
        }
      }

      if (!create) return null;

      try {
        const result = /** @type {any} */ (await ok(rpc.post(
          "com.atproto.space.createSpace",
          {
            input: {
              spaceType: SETTINGS_SPACE_TYPE,
              skey: SETTINGS_SPACE_KEY,
              policy: { $type: PERSONAL_SPACE_POLICY },
            },
          },
        )));

        return result?.space ?? uri;
      } catch (err) {
        if (
          err instanceof ClientResponseError &&
          err.error === "SpaceAlreadyExists"
        ) {
          return uri;
        }

        console.warn("ATProto Spaces: could not create settings Space", err);
        return null;
      }
    })();

    try {
      const space = await this.#settingsSpacePromise;
      if (space) this.#settingsSpace = space;
      return space;
    } finally {
      this.#settingsSpacePromise = null;
    }
  }

  /**
   * @returns {Promise<any | null>}
   */
  async #readSettingsKeyring() {
    const rpc = this.#rpc;
    const space = this.#settingsSpace;
    const did = this.#did.value;
    if (!rpc || !space || !did) return null;

    const entries = await this.#listRecords(
      rpc,
      space,
      did,
      KEYRING_COLLECTION,
    );
    const entry = entries.find((item) => item.rkey === KEYRING_KEY) ??
      entries[0];

    return normalizeKeyring(entry?.value);
  }

  /**
   * @param {any} keyring
   * @returns {Promise<void>}
   */
  async #writeSettingsKeyring(keyring) {
    const rpc = this.#rpc;
    const space = this.#settingsSpace;
    const did = this.#did.value;
    if (!rpc || !space || !did) {
      throw new Error("Settings sync is not ready.");
    }

    await this.#putRecord(
      rpc,
      space,
      did,
      KEYRING_COLLECTION,
      KEYRING_KEY,
      { ...keyring, $type: KEYRING_COLLECTION },
    );
    this.#settingsKeyring = keyring;
  }

  /**
   * Load the settings keyring and try this device's wrap.
   *
   * Settings stay readable from the local store while this returns false; the
   * settings Space can be unlocked later with its recovery code or a passkey.
   *
   * @returns {Promise<boolean>}
   */
  async #ensureSettingsEncryption() {
    if (this.#settingsKeyringLoaded) return this.#settingsDek !== null;

    if (!this.#isOnline.value || !this.#authenticated.value) {
      this.#settingsEncryption.value = this.#settingsDek
        ? "unlocked"
        : this.#settingsKeyring
        ? "locked"
        : "disabled";
      return this.#settingsDek !== null;
    }

    const space = await this.#ensureSettingsSpace(false);
    if (!space) {
      this.#settingsKeyring = null;
      this.#settingsKeyringLoaded = true;
      this.#settingsEncryption.value = "disabled";
      return false;
    }

    /** @type {any | null} */
    let keyring;

    try {
      keyring = await this.#readSettingsKeyring();
    } catch (err) {
      console.warn("ATProto Spaces: could not read settings keyring", err);
      return false;
    }

    this.#settingsKeyring = keyring;
    this.#settingsKeyringLoaded = true;

    if (!keyring) {
      this.#settingsEncryption.value = "disabled";
      return false;
    }

    const did = this.#did.value;
    const epoch = currentEpochId(keyring);

    /** @type {{ key: CryptoKey, entries: any[] } | null} */
    let device = this.#device;

    if (!device && did) {
      try {
        device = await loadDevice(did);
      } catch {
        device = null;
      }
    }

    if (device?.key) {
      const entry = (device.entries ?? []).find((item) =>
        item?.space === space && item?.epoch === epoch
      );

      if (entry?.wrappedDek) {
        try {
          const bytes = await unwrapForDevice(device.key, entry.wrappedDek);
          this.#device = device;
          this.#settingsDekBytes = bytes;
          this.#settingsDek = await importDek(bytes);
          this.#settingsEncryption.value = "unlocked";
          return true;
        } catch {
          // Fall through to locked.
        }
      }
    }

    this.#settingsEncryption.value = "locked";
    return false;
  }

  /**
   * Wrap the settings DEK with this device's key.
   *
   * @returns {Promise<void>}
   */
  async #enrollSettingsDevice() {
    const did = this.#did.value;
    const space = this.#settingsSpace;
    const bytes = this.#settingsDekBytes;
    if (!did || !space || !bytes) return;

    /** @type {{ key: CryptoKey, entries: any[] }} */
    let device;

    try {
      device = this.#device ?? await loadDevice(did) ?? {
        key: await createDeviceKey(),
        entries: [],
      };
    } catch {
      return;
    }

    const epoch = currentEpochId(this.#settingsKeyring);
    device.entries = (device.entries ?? []).filter((entry) =>
      !(entry?.space === space && entry?.epoch === epoch)
    );
    device.entries.push({
      space,
      epoch,
      wrappedDek: await wrapForDevice(device.key, bytes),
      createdAt: new Date().toISOString(),
    });

    try {
      await saveDevice(did, device);
      this.#device = device;
    } catch {
      // Non-fatal; the next unlock re-enrols the device.
    }
  }

  /**
   * Create the private settings Space and its keyring.
   *
   * The recovery wrap mirrors the library keyring's current recovery entry
   * (KEK, salt and iterations), so the library recovery code unlocks settings
   * too and a rotated library code rewraps settings with it. There is no
   * separate settings recovery code. If a settings keyring already exists on
   * the account it is kept; the caller can unlock it with the library recovery
   * code.
   *
   * @param {{ recoveryKek: Uint8Array, recoverySalt: Uint8Array, recoveryIterations?: number, prfSalt: Uint8Array }} options
   * @returns {Promise<boolean>}
   */
  async #createSettingsKeyring(
    { recoveryKek, recoverySalt, recoveryIterations, prfSalt },
  ) {
    const space = await this.#ensureSettingsSpace(true);
    if (!space) return false;

    const existing = await this.#readSettingsKeyring();
    if (existing) {
      this.#settingsSpace = space;
      this.#settingsKeyring = existing;
      this.#settingsKeyringLoaded = false;
      this.#settingsEncryption.value = "locked";
      return true;
    }

    const did = this.#did.value;
    if (!did) return false;

    const createdAt = new Date().toISOString();
    const dekBytes = generateDek();

    /** @type {any} */
    const recoveryEntry = {
      kind: "recovery",
      wrappedDek: base64url.encode(wrapDek(recoveryKek, dekBytes)),
      alg: "xchacha20poly1305",
      kdf: "pbkdf2-sha256",
      salt: base64url.encode(recoverySalt),
      iterations: recoveryIterations ?? RECOVERY_ITERATIONS,
      createdAt,
    };

    const keyring = {
      v: 2,
      mode: "convenience",
      prfSalt: base64url.encode(prfSalt),
      state: "active",
      currentEpoch: DEFAULT_EPOCH,
      entries: [recoveryEntry],
      history: [],
    };

    /** @type {{ key: CryptoKey, entries: any[] }} */
    let device;

    try {
      device = this.#device ?? await loadDevice(did) ?? {
        key: await createDeviceKey(),
        entries: [],
      };
    } catch {
      return false;
    }

    device.entries = (device.entries ?? []).filter((entry) =>
      !(entry?.space === space && entry?.epoch === DEFAULT_EPOCH)
    );
    device.entries.push({
      space,
      epoch: DEFAULT_EPOCH,
      wrappedDek: await wrapForDevice(device.key, dekBytes),
      createdAt,
    });

    await saveDevice(did, device);
    this.#device = device;

    await this.#writeSettingsKeyring(keyring);

    this.#settingsDekBytes = dekBytes;
    this.#settingsDek = await importDek(dekBytes);
    this.#settingsKeyringLoaded = true;
    this.#settingsEncryption.value = "unlocked";

    // Seed the new settings Space from any settings this device already had.
    if (this.#getLocalSettings().length > 0) this.#markSettingsDirty();
    void this.#flushSettings();

    return true;
  }

  /**
   * The current library recovery entry. The settings keyring mirrors its salt
   * and iterations so one recovery code unlocks both.
   *
   * @returns {any | undefined}
   */
  #libraryRecoveryEntry() {
    const keyring = this.#keyring;
    if (!keyring) return undefined;

    const epoch = currentEpochId(keyring);
    const current = allEpochs(keyring).find((item) => item.id === epoch);

    return current?.entries?.find(
      (/** @type {any} */ entry) => entry?.kind === "recovery",
    );
  }

  /**
   * @returns {any | undefined}
   */
  #settingsRecoveryEntry() {
    const epoch = currentEpochId(this.#settingsKeyring);
    const current = allEpochs(this.#settingsKeyring).find((item) =>
      item.id === epoch
    );

    return current?.entries?.find(
      (/** @type {any} */ entry) => entry?.kind === "recovery",
    );
  }

  /**
   * @param {string} credentialId
   * @returns {any | undefined}
   */
  #settingsPasskeyEntry(credentialId) {
    const epoch = currentEpochId(this.#settingsKeyring);
    const current = allEpochs(this.#settingsKeyring).find((item) =>
      item.id === epoch
    );

    return current?.entries?.find(
      (/** @type {any} */ entry) =>
        entry?.kind === "passkey" && entry.credentialId === credentialId,
    );
  }

  /**
   * Add a passkey wrap for the settings DEK to the private settings keyring.
   *
   * The settings keyring is in a private Space, so keeping passkey wraps there
   * is safe and lets the same passkey unlock settings on another device.
   *
   * @param {Uint8Array} kek
   * @param {string} credentialId
   * @param {string} createdAt
   * @returns {Promise<void>}
   */
  async #addSettingsPasskey(kek, credentialId, createdAt) {
    if (!this.#settingsKeyring || !this.#settingsDekBytes) return;

    const entries = (this.#settingsKeyring.entries ?? []).filter(
      (/** @type {any} */ entry) =>
        !(entry?.kind === "passkey" && entry.credentialId === credentialId),
    );

    entries.push({
      kind: "passkey",
      credentialId,
      wrappedDek: base64url.encode(wrapDek(kek, this.#settingsDekBytes)),
      alg: "xchacha20poly1305",
      kdf: "hkdf-sha256",
      createdAt,
    });

    await this.#writeSettingsKeyring({
      ...this.#settingsKeyring,
      entries,
    });
  }

  /**
   * @param {Uint8Array} kek
   * @param {string} credentialId
   * @returns {Promise<boolean>}
   */
  async #unlockSettingsWithPasskey(kek, credentialId) {
    await this.#ensureSettingsEncryption();

    const entry = this.#settingsPasskeyEntry(credentialId);
    if (!entry?.wrappedDek) return false;

    try {
      const bytes = unwrapDek(kek, base64url.decode(entry.wrappedDek));
      this.#settingsDekBytes = bytes;
      this.#settingsDek = await importDek(bytes);
      this.#settingsEncryption.value = "unlocked";
      await this.#enrollSettingsDevice();
      return true;
    } catch {
      return false;
    }
  }

  /**
   * Unlock the private settings Space with the library recovery code.
   *
   * Normally this happens automatically as part of `unlock({ method:
   * "recovery", code })`, because the settings keyring mirrors the library
   * recovery entry. It stays public so a device that unlocked the library with
   * its device key can still sign the settings keyring in without locking the
   * library.
   *
   * @param {string} code
   * @returns {Promise<void>}
   */
  async unlockSettings(code) {
    await this.#restoreSettled.promise;

    if (!this.#isOnline.value) {
      throw new Error("Connect to the internet to unlock settings sync.");
    }

    await this.#ensureSettingsEncryption();

    const keyring = this.#settingsKeyring;
    if (!keyring) {
      throw new Error("Settings sync is not set up for this account.");
    }

    const entry = this.#settingsRecoveryEntry();
    if (!entry?.salt || !entry.wrappedDek) {
      throw new Error("Settings sync has no recovery entry.");
    }

    const iterations = entry.iterations ?? RECOVERY_ITERATIONS;
    const kek = await deriveRecoveryKek(
      code,
      base64url.decode(entry.salt),
      iterations,
    );

    /** @type {Uint8Array} */
    let bytes;

    try {
      bytes = unwrapDek(kek, base64url.decode(entry.wrappedDek));
    } catch {
      throw new Error("That recovery code does not match this library.");
    }

    this.#settingsDekBytes = bytes;
    this.#settingsDek = await importDek(bytes);
    this.#settingsEncryption.value = "unlocked";

    await this.#enrollSettingsDevice();
    void this.#flushSettings();
  }

  /**
   * Unlock the settings keyring with a KEK already derived from the library
   * recovery code, so a normal recovery unlock does not run PBKDF2 twice.
   *
   * @param {Uint8Array | undefined} kek
   * @returns {Promise<boolean>}
   */
  async #unlockSettingsWithRecoveryKek(kek) {
    await this.#ensureSettingsEncryption();

    if (this.#settingsDek) return true;
    if (!kek) return false;

    const entry = this.#settingsRecoveryEntry();
    if (!entry?.wrappedDek) return false;

    try {
      const bytes = unwrapDek(kek, base64url.decode(entry.wrappedDek));
      this.#settingsDekBytes = bytes;
      this.#settingsDek = await importDek(bytes);
      this.#settingsEncryption.value = "unlocked";

      await this.#enrollSettingsDevice();
      void this.#flushSettings();
      return true;
    } catch {
      return false;
    }
  }

  /**
   * @returns {boolean}
   */
  #canSyncSettings() {
    return Boolean(this.#settingsDek) && this.#isOnline.value &&
      this.#authenticated.value;
  }

  /**
   * @returns {Promise<ReadySpace | null>}
   */
  async #settingsReady() {
    await this.#ensureSettingsEncryption();

    if (!this.#settingsDek || !this.#canSyncSettings()) return null;

    const space = this.#settingsSpace ??
      await this.#ensureSettingsSpace(false);
    const did = this.#did.value;
    const rpc = this.#rpc;

    if (!space || !did || !rpc) return null;

    return { rpc, space, did };
  }

  /**
   * @param {ReadySpace} ready
   * @returns {Promise<any[]>}
   */
  async #getSettingsRecords({ rpc, space, did }) {
    const dek = this.#settingsDek;
    if (!dek) return [];

    const entries = await this.#listRecords(
      rpc,
      space,
      did,
      COLLECTIONS.settings,
    );

    /** @type {Map<string, SnapshotEntry>} */
    const snapshot = new Map();
    /** @type {any[]} */
    const values = [];

    for (const entry of entries) {
      if (!entry || typeof entry.rkey !== "string") continue;
      const value = entry.value;
      if (!value || typeof value !== "object") continue;

      const encrypted = isEncryptedRecord("settings", value);
      const plaintext = encrypted
        ? await decryptRecord("settings", value, dek)
        : value;

      snapshot.set(entry.rkey, {
        hash: recordHash(plaintext),
        encrypted,
      });
      values.push(plaintext);
    }

    this.#snapshots.set("settings", snapshot);
    return values;
  }

  /**
   * @param {any[]} values
   * @param {ReadySpace} ready
   * @returns {Promise<void>}
   */
  async #putSettingsRecords(values, { rpc, space, did }) {
    const dek = this.#settingsDek;
    if (!dek) return;

    if (!this.#snapshots.has("settings")) {
      await this.#getSettingsRecords({ rpc, space, did });
    }

    const snapshot = this.#snapshots.get("settings") ?? new Map();
    const desired = desiredRecords("settings", values);

    for (const entry of desired.values()) {
      entry.record = await encryptRecord(
        "settings",
        entry.record,
        dek,
        DEFAULT_EPOCH,
      );
    }

    /** @type {SpaceWrite[]} */
    const writes = [];

    for (const [rkey, { record, hash }] of desired) {
      const previous = snapshot.get(rkey);
      const unchanged = previous?.hash === hash && previous?.encrypted;
      if (unchanged) continue;

      writes.push({
        $type: previous
          ? "com.atproto.space.applyWrites#update"
          : "com.atproto.space.applyWrites#create",
        collection: COLLECTIONS.settings,
        rkey,
        value: record,
      });
    }

    for (const rkey of snapshot.keys()) {
      if (desired.has(rkey)) continue;

      writes.push({
        $type: "com.atproto.space.applyWrites#delete",
        collection: COLLECTIONS.settings,
        rkey,
      });
    }

    if (writes.length === 0) return;

    await this.#applyWrites(
      rpc,
      space,
      did,
      "settings",
      desired,
      writes,
      true,
    );
  }

  /**
   * @returns {Promise<any[]>}
   */
  async #syncSettings() {
    if (this.#settingsSyncing) return this.#getLocalSettings();

    this.#settingsSyncing = true;

    try {
      const ready = await this.#settingsReady();
      if (!ready) return this.#getLocalSettings();

      const remote = await this.#getSettingsRecords(ready);
      const revision = this.#settingsRevision;
      const local = this.#getLocalSettings();

      if (this.#isSettingsDirty()) {
        await this.#putSettingsRecords(local, ready);
        if (this.#settingsRevision === revision) this.#clearSettingsDirty();
        return local;
      }

      this.#putLocalSettings(remote);
      return remote;
    } finally {
      this.#settingsSyncing = false;
    }
  }

  /**
   * @returns {Promise<any[]>}
   */
  async #getSettings() {
    await this.#restoreSettled.promise;
    await this.#ensureSettingsEncryption();

    if (!this.#settingsDek || !this.#canSyncSettings()) {
      return this.#getLocalSettings();
    }

    try {
      return await this.#syncSettings();
    } catch (err) {
      if (this.#isSessionError(err)) this.#handleSessionLost();
      return this.#getLocalSettings();
    }
  }

  /**
   * Save settings locally first, then to the private settings Space when
   * possible. The local copy is authoritative for offline edits; the dirty
   * flag is retried on reconnect/unlock.
   *
   * @param {any[]} data
   * @returns {Promise<void>}
   */
  async #putSettings(data) {
    await this.#restoreSettled.promise;

    const values = Array.isArray(data) ? data : [];
    this.#settingsRevision++;
    this.#putLocalSettings(values);
    this.#markSettingsDirty();
    this.#problem.value = null;

    await this.#ensureSettingsEncryption();

    if (!this.#settingsDek || !this.#canSyncSettings()) return;

    try {
      const ready = await this.#settingsReady();
      if (!ready) return;

      if (this.#snapshots.has("settings")) {
        // The common path: settings were read already, so the snapshot is
        // current. Write once without another remote read.
        const revision = this.#settingsRevision;
        await this.#putSettingsRecords(values, ready);
        if (this.#settingsRevision === revision) this.#clearSettingsDirty();
      } else {
        await this.#syncSettings();
      }
    } catch (err) {
      if (this.#isSessionError(err)) this.#handleSessionLost();
    }
  }

  /**
   * Push pending local settings after reconnecting or unlocking.
   *
   * @returns {Promise<void>}
   */
  async #flushSettings() {
    await this.#restoreSettled.promise;

    if (!this.#isSettingsDirty()) return;

    await this.#ensureSettingsEncryption();

    if (!this.#settingsDek || !this.#canSyncSettings()) return;

    try {
      await this.#syncSettings();
    } catch (err) {
      if (this.#isSessionError(err)) this.#handleSessionLost();
    }
  }

  /**
   * Re-wrap the settings recovery entry after the library recovery code
   * changes, so the new code unlocks both. The settings DEK itself does not
   * change and the settings records are not re-encrypted.
   *
   * @param {Uint8Array} recoveryKek
   * @param {Uint8Array} recoverySalt
   * @param {string | undefined} previousRecoverySalt
   * @returns {Promise<void>}
   */
  async #rewrapSettingsRecovery(
    recoveryKek,
    recoverySalt,
    previousRecoverySalt,
  ) {
    if (!previousRecoverySalt) return;

    // Settings may not have been unlocked in this session. Try the device wrap
    // so the code rotation can still move the settings wrap to the new code.
    await this.#ensureSettingsEncryption().catch(() => false);

    if (!this.#settingsKeyring || !this.#settingsDekBytes) return;

    const current = this.#settingsRecoveryEntry();

    // Only follow the library code if the settings keyring was created from it.
    if (!current || current.salt !== previousRecoverySalt) return;

    const createdAt = new Date().toISOString();
    const entries = (this.#settingsKeyring.entries ?? []).filter(
      (/** @type {any} */ entry) => entry?.kind !== "recovery",
    );

    entries.push({
      kind: "recovery",
      wrappedDek: base64url.encode(
        wrapDek(recoveryKek, this.#settingsDekBytes),
      ),
      alg: "xchacha20poly1305",
      kdf: "pbkdf2-sha256",
      salt: base64url.encode(recoverySalt),
      iterations: RECOVERY_ITERATIONS,
      createdAt,
    });

    try {
      await this.#writeSettingsKeyring({
        ...this.#settingsKeyring,
        entries,
      });
    } catch (err) {
      console.warn(
        "ATProto Spaces: could not rewrap the settings recovery key",
        err,
      );
    }
  }

  /**
   * @param {CollectionName} name
   * @param {any[]} values
   * @param {ReadySpace} ready
   * @param {PutOptions} options
   * @returns {Promise<void>}
   */
  async #putRecords(name, values, { rpc, space, did }, options) {
    const collection = COLLECTIONS[name];

    if (!this.#snapshots.has(name)) {
      // A save can be the first operation if the app never read the
      // collection. Load the snapshot first so deletes are not guessed.
      await this.#get(name);
    }

    const snapshot = this.#snapshots.get(name) ?? new Map();
    const desired = desiredRecords(name, values);
    const encrypt = Boolean(this.#dek) &&
      (options.encrypt ?? this.#needsEncryption(name));

    if (encrypt && this.#dek) {
      const epoch = this.#currentEpoch();

      for (const entry of desired.values()) {
        entry.record = await encryptRecord(
          name,
          entry.record,
          this.#dek,
          epoch,
        );
      }
    }

    /** @type {SpaceWrite[]} */
    const writes = [];

    for (const [rkey, { record, hash }] of desired) {
      const previous = snapshot.get(rkey);
      const unchanged = previous?.hash === hash &&
        (!encrypt || previous?.encrypted);

      if (unchanged && !options.force) continue;

      writes.push({
        $type: previous
          ? "com.atproto.space.applyWrites#update"
          : "com.atproto.space.applyWrites#create",
        collection,
        rkey,
        value: record,
      });
    }

    for (const rkey of snapshot.keys()) {
      if (desired.has(rkey)) continue;

      writes.push({
        $type: "com.atproto.space.applyWrites#delete",
        collection,
        rkey,
      });
    }

    if (writes.length === 0) return;

    await this.#applyWrites(rpc, space, did, name, desired, writes, encrypt);
  }

  /**
   * @param {CollectionName} name
   * @param {string} collection
   * @param {any[]} values
   * @param {ReadySpace} ready
   * @param {PutOptions} options
   * @returns {Promise<void>}
   */
  async #putBundles(name, collection, values, { rpc, space, did }, options) {
    if (!this.#snapshots.has(name)) {
      await this.#get(name);
    }

    const snapshot = this.#snapshots.get(name) ?? new Map();
    const buckets = name === "tracks"
      ? bundleTracks(values)
      : bundlePlaylistItems(values);

    const encrypt = Boolean(this.#dek) && name === "tracks" &&
      (options.encrypt ?? this.#needsEncryption(name));

    /** @type {Set<string>} */
    const desiredKeys = new Set();

    for (const bucket of buckets) {
      const hash = bundleHash(bucket.items);
      const previous = snapshot.get(bucket.id);
      const unchanged = previous?.hash === hash &&
        (!encrypt || previous?.encrypted);

      if (unchanged && !options.force) {
        desiredKeys.add(bucket.id);
        continue;
      }

      const items = encrypt && this.#dek
        ? await Promise.all(
          bucket.items.map((item) =>
            encryptRecord(
              name,
              item,
              /** @type {CryptoKey} */ (this.#dek),
              this.#currentEpoch(),
            )
          ),
        )
        : bucket.items;

      const bytes = encode(items);
      const blob = await this.#uploadBlob(rpc, bytes);

      /** @type {Record<string, any>} */
      const record = {
        $type: collection,
        id: bucket.id,
        data: blob,
      };

      if (name === "tracks") {
        record.scheme = bucket.key;
      } else {
        record.playlist = bucket.key;
      }

      await this.#putRecord(
        rpc,
        space,
        did,
        collection,
        bucket.id,
        record,
      );

      snapshot.set(bucket.id, { hash, encrypted: encrypt });
      desiredKeys.add(bucket.id);
    }

    for (const rkey of snapshot.keys()) {
      if (desiredKeys.has(rkey)) continue;

      await this.#deleteRecord(rpc, space, did, collection, rkey);
      snapshot.delete(rkey);
    }
  }

  /**
   * @param {InstanceType<typeof Client>} rpc
   * @param {string} space
   * @param {string} did
   * @param {CollectionName} name
   * @param {Map<string, { record: Record<string, any>; hash: string }>} desired
   * @param {SpaceWrite[]} writes
   * @param {boolean} encrypted
   * @returns {Promise<void>}
   */
  async #applyWrites(rpc, space, did, name, desired, writes, encrypted) {
    const snapshot = this.#snapshots.get(name) ?? new Map();
    this.#snapshots.set(name, snapshot);

    for (let i = 0; i < writes.length; i += APPLY_WRITES_BATCH_SIZE) {
      const batch = writes.slice(i, i + APPLY_WRITES_BATCH_SIZE);
      let applied = false;

      if (!this.#applyWritesUnavailable) {
        try {
          await ok(/** @type {any} */ (rpc).post(
            "com.atproto.space.applyWrites",
            {
              input: { space, repo: did, writes: batch },
            },
          ));
          applied = true;
        } catch (err) {
          if (!isMethodUnavailable(err)) throw err;
          this.#applyWritesUnavailable = true;
        }
      }

      if (!applied) {
        for (const write of batch) {
          await this.#applySingle(rpc, space, did, write);
        }
      }

      // Update the snapshot per batch so a later failure only retries the
      // writes that have not been applied. `putRecord` is create-or-update and
      // the fallback tolerates `RecordNotFound` on delete, so retries are
      // idempotent.
      for (const write of batch) {
        if (write.$type.endsWith("#delete")) {
          snapshot.delete(write.rkey);
          continue;
        }

        const record = desired.get(write.rkey);
        if (record) {
          snapshot.set(write.rkey, {
            hash: record.hash,
            encrypted,
          });
        }
      }
    }
  }

  /**
   * @param {InstanceType<typeof Client>} rpc
   * @param {string} space
   * @param {string} did
   * @param {SpaceWrite} write
   * @returns {Promise<void>}
   */
  async #applySingle(rpc, space, did, write) {
    if (write.$type.endsWith("#delete")) {
      await this.#deleteRecord(
        rpc,
        space,
        did,
        write.collection,
        write.rkey,
      );
      return;
    }

    if (!write.value) {
      throw new Error(
        `Missing record value for ${write.collection}/${write.rkey}`,
      );
    }

    await this.#putRecord(
      rpc,
      space,
      did,
      write.collection,
      write.rkey,
      write.value,
    );
  }

  // RPC HELPERS

  /**
   * @param {InstanceType<typeof Client>} rpc
   * @param {string} space
   * @param {string} did
   * @param {string} collection
   * @returns {Promise<any[]>}
   */
  async #listRecords(rpc, space, did, collection) {
    /** @type {any[]} */
    const entries = [];
    /** @type {string | undefined} */
    let cursor;

    do {
      const page = /** @type {any} */ (await ok(
        /** @type {any} */ (rpc).get(
          "com.atproto.space.listRecords",
          {
            params: {
              space,
              repo: did,
              collection,
              limit: LIST_RECORDS_LIMIT,
              cursor,
            },
          },
        ),
      ));

      entries.push(...(page?.records ?? []));
      cursor = page?.cursor;
    } while (cursor);

    return entries;
  }

  /**
   * @param {InstanceType<typeof Client>} rpc
   * @param {string} space
   * @param {string} did
   * @param {string} cid
   * @returns {Promise<Uint8Array>}
   */
  async #getBlob(rpc, space, did, cid) {
    return /** @type {Uint8Array} */ (await ok(
      /** @type {any} */ (rpc).get(
        "com.atproto.space.getBlob",
        {
          params: { space, repo: did, cid },
          as: "bytes",
        },
      ),
    ));
  }

  /**
   * @param {InstanceType<typeof Client>} rpc
   * @param {Uint8Array} bytes
   * @param {string} [contentType]
   * @returns {Promise<any>}
   */
  async #uploadBlob(rpc, bytes, contentType = "application/octet-stream") {
    const result = /** @type {any} */ (await ok(
      /** @type {any} */ (rpc).post(
        "com.atproto.repo.uploadBlob",
        {
          input: bytes,
          headers: { "content-type": contentType },
        },
      ),
    ));

    if (!result?.blob) throw new Error("Blob upload returned no blob");
    return result.blob;
  }

  /**
   * @param {InstanceType<typeof Client>} rpc
   * @param {string} space
   * @param {string} did
   * @param {string} collection
   * @param {string} rkey
   * @param {Record<string, any>} record
   * @returns {Promise<void>}
   */
  async #putRecord(rpc, space, did, collection, rkey, record) {
    await ok(/** @type {any} */ (rpc).post(
      "com.atproto.space.putRecord",
      {
        input: { space, repo: did, collection, rkey, record },
      },
    ));
  }

  /**
   * @param {InstanceType<typeof Client>} rpc
   * @param {string} space
   * @param {string} did
   * @param {string} collection
   * @param {string} rkey
   * @returns {Promise<void>}
   */
  async #deleteRecord(rpc, space, did, collection, rkey) {
    try {
      await ok(/** @type {any} */ (rpc).post(
        "com.atproto.space.deleteRecord",
        {
          input: { space, repo: did, collection, rkey },
        },
      ));
    } catch (err) {
      if (
        !(err instanceof ClientResponseError && err.error === "RecordNotFound")
      ) {
        throw err;
      }
    }
  }

  // SHARING

  /**
   * Share the library on first use.
   *
   * Flipping to a memberspace switches reads to the multi-repo credential path,
   * which is unnecessary work while the library is still single-account, so it
   * is deferred until a member is added or an invite code is created.
   *
   * @returns {Promise<void>}
   */
  async #ensureSharing() {
    if (this.#shared.value) return;
    if (this.#sharing.value === "members") return;

    if (!this.#keyring) {
      throw new Error(
        "Encryption is still being set up for this library. Reload the page and try again.",
      );
    }

    await this.enableSharing();
  }

  /**
   * Turn the library's Space into a shared memberspace.
   *
   * Shared libraries are always encrypted. If encryption is not on yet, it is
   * enabled here (which also returns the recovery code the owner must save)
   * before the policy changes, so every invite can carry the key.
   *
   * @returns {Promise<{ recoveryCode?: string }>}
   */
  async enableSharing() {
    await this.#ensureReady();
    const space = await this.#ensureSpace();
    const rpc = /** @type {any} */ (this.#rpc);
    if (!rpc) throw new Error("Sign in with AT Protocol first.");

    /** @type {string | undefined} */
    let recoveryCode;

    if (!this.#keyring) {
      recoveryCode = (await this.enableEncryption()).recoveryCode;
    }

    await ok(rpc.post("com.atproto.space.updateSpace", {
      input: {
        space,
        policy: { $type: MEMBER_SPACE_POLICY, ...MEMBER_POLICY },
      },
      as: null,
    }));

    this.#sharing.value = "members";
    this.#problem.value = null;
    await this.refreshMembers();
    return { recoveryCode };
  }

  /**
   * Stop sharing: restore the personal policy under a fresh epoch key.
   *
   * The key is rotated before the policy changes, while this account still has
   * write access to the memberspace. A new recovery code is generated for the
   * new epoch and returned for the caller to show once: the previous code stays
   * in the keyring's history but no longer opens the current epoch. A lost
   * recovery code therefore does not block rotation, as long as this device or
   * a passkey can unlock the library.
   *
   * Tracks and settings are re-encrypted in place so a later re-share cannot
   * hand new members records they cannot read.
   *
   * Removing a single member does not rotate; stop sharing does. Re-sharing
   * keeps this epoch, so members have to be added again and sent new invite
   * codes.
   *
   * @returns {Promise<{ recoveryCode: string }>}
   */
  async disableSharing() {
    await this.#ensureReady();
    const space = await this.#ensureSpace();
    const rpc = /** @type {any} */ (this.#rpc);
    if (!rpc) throw new Error("Sign in with AT Protocol first.");

    if (this.#shared.value) {
      throw new Error(
        "This account joined the library. Leave it instead of stopping sharing.",
      );
    }

    if (this.#sharing.value !== "members") {
      throw new Error("This library is not shared.");
    }

    await this.#ensureEncryption();

    if (this.#encryption.value.state !== "unlocked" || !this.#dekBytes) {
      throw new Error("Unlock the library before stopping sharing.");
    }

    const did = this.#did.value;
    if (!did) throw new Error("Sign in with AT Protocol first.");

    const previousRecoverySalt = this.#findEntry(
      "recovery",
      currentEpochId(this.#keyring),
    )?.salt;

    const newEpoch = newEpochId();
    const newBytes = generateDek();
    const newDek = await importDek(newBytes);
    const createdAt = new Date().toISOString();

    const recoveryCode = generateRecoveryCode();
    const recoverySalt = newSalt();
    const recoveryKek = await deriveRecoveryKek(recoveryCode, recoverySalt);

    /** @type {any} */
    const newRecoveryEntry = {
      kind: "recovery",
      wrappedDek: base64url.encode(wrapDek(recoveryKek, newBytes)),
      alg: "xchacha20poly1305",
      kdf: "pbkdf2-sha256",
      salt: base64url.encode(recoverySalt),
      iterations: RECOVERY_ITERATIONS,
      createdAt,
    };

    const rotated = rotateKeyring(this.#keyring, [newRecoveryEntry], newEpoch);

    // Save the device wrap before the keyring: if the keyring write succeeds
    // but this device has no wrap for the new epoch, a reload before the new
    // recovery code is shown would lock the library.
    /** @type {{ key: CryptoKey, entries: any[] }} */
    let device;

    try {
      device = this.#device ?? await loadDevice(did) ?? {
        key: await createDeviceKey(),
        entries: [],
      };
    } catch {
      device = { key: await createDeviceKey(), entries: [] };
    }

    device.entries = (device.entries ?? []).filter((entry) =>
      !(entry?.space === space && entry?.epoch === newEpoch)
    );
    device.entries.push({
      space,
      epoch: newEpoch,
      wrappedDek: await wrapForDevice(device.key, newBytes),
      createdAt,
    });

    await saveDevice(did, device);
    this.#device = device;

    await this.#writeKeyring(rotated);

    // Keep the old epoch keys in memory: records are about to be re-encrypted,
    // and a partial failure still leaves them readable.
    this.#epochDeks.set(newEpoch, newDek);
    this.#epochKeyBytes.set(newEpoch, newBytes);
    this.#dek = newDek;
    this.#dekBytes = newBytes;
    this.#encryption.value = {
      state: "unlocked",
      mode: this.#mode(),
      method: this.#encryption.value.state === "unlocked"
        ? this.#encryption.value.method
        : "recovery",
    };

    this.#rotating = true;
    try {
      for (const name of /** @type {CollectionName[]} */ (["tracks"])) {
        const values = await this.#get(name);
        await this.#put(name, values, { force: true });
      }
    } finally {
      this.#rotating = false;
    }

    // Settings live in their own private Space. Only the recovery wrap changes
    // with the library code; the settings DEK and records do not rotate.
    await this.#rewrapSettingsRecovery(
      recoveryKek,
      recoverySalt,
      previousRecoverySalt,
    );

    // The re-encryption also finishes an interrupted initial migration.
    if (this.#keyring?.state !== "active") {
      await this.#writeKeyring({
        ...this.#keyring,
        state: "active",
        migratedAt: new Date().toISOString(),
      });
    }

    await ok(rpc.post("com.atproto.space.updateSpace", {
      input: { space, policy: { $type: PERSONAL_SPACE_POLICY } },
      as: null,
    }));

    this.#sharing.value = "personal";
    this.#members.value = [];
    this.#problem.value = null;

    // Settings edited while sharing were kept device-local. With the
    // personal policy restored they can now be written to the Space.
    void this.#flushSettings();

    return { recoveryCode };
  }

  /**
   * Load the member list of a shared library.
   *
   * @returns {Promise<any[]>}
   */
  async refreshMembers() {
    if (this.#shared.value) {
      this.#members.value = [];
      return [];
    }

    const space = await this.#ensureSpace();
    const rpc = /** @type {any} */ (this.#rpc);
    if (!rpc) return [];

    /** @type {any[]} */
    const members = [];
    /** @type {string | undefined} */
    let cursor;

    do {
      const page = /** @type {any} */ (await ok(
        rpc.get("com.atproto.memberspace.listMembers", {
          params: { space, limit: 1000, ...(cursor ? { cursor } : {}) },
        }),
      ));
      members.push(...(page?.members ?? []));
      cursor = page?.cursor;
    } while (cursor);

    // `describeRepo` only reliably describes repos hosted by the connected
    // PDS. Members can be on any PDS, so resolve handles through the identity
    // resolver instead (DID document `alsoKnownAs` + handle verification).
    await Promise.all(
      members.map(async (member) => {
        if (typeof member?.did !== "string" || member.handle) return;
        member.handle = await resolveHandle(member.did);
      }),
    );

    this.#members.value = members;
    return members;
  }

  /**
   * @param {string} identifier Handle or DID to add.
   * @param {{ read?: boolean, write?: boolean }} [options]
   * @returns {Promise<string>} The added DID.
   */
  async addMember(identifier, { read = true, write = true } = {}) {
    const did = await resolveDid(identifier);
    const space = await this.#ensureSpace();
    await this.#ensureSharing();

    const rpc = /** @type {any} */ (this.#rpc);
    if (!rpc) throw new Error("Sign in with AT Protocol first.");

    await ok(rpc.post("com.atproto.memberspace.putMembers", {
      input: { space, members: [{ did, read, write }] },
      as: null,
    }));

    this.#problem.value = null;
    await this.refreshMembers();
    return did;
  }

  /**
   * @param {string} did
   * @returns {Promise<void>}
   */
  async removeMember(did) {
    const space = await this.#ensureSpace();
    const rpc = /** @type {any} */ (this.#rpc);
    if (!rpc) throw new Error("Sign in with AT Protocol first.");

    await ok(rpc.post("com.atproto.memberspace.removeMembers", {
      input: { space, dids: [did] },
      as: null,
    }));

    this.#problem.value = null;
    await this.refreshMembers();
  }

  /**
   * Build an invite code the owner can pass to a member.
   *
   * An encrypted library includes its current epoch key, wrapped to a one-time
   * secret; the code carries both parts, so whoever holds it can read the
   * current epoch. Send it privately.
   *
   * @returns {Promise<string>}
   */
  async createInvite() {
    await this.#ensureReady();
    const space = await this.#ensureSpace();
    await this.#ensureSharing();

    /** @type {{ s: string, e?: string, w?: string, k?: string }} */
    const payload = { s: space };

    if (this.#keyring) {
      if (!this.#dekBytes) {
        throw new Error("Unlock the library to share its encryption key.");
      }

      const epoch = this.#currentEpoch();
      const key = this.#epochKeyBytes.get(epoch);

      if (!key) {
        throw new Error("This device cannot share the current library key.");
      }

      const secret = createInviteSecret();
      const wrapped = wrapEpochForInvite(secret, key, epoch);

      payload.e = wrapped.e;
      payload.w = wrapped.w;
      payload.k = base64url.encode(secret);
    }

    return encodeJoinPayload(payload);
  }

  /**
   * Start joining a shared library.
   *
   * Stores the target and invite before redirecting, so the callback can
   * persist the target and adopt the epoch key.
   *
   * @param {string} identifier Handle or DID of the account joining.
   * @param {string} code Invite code from the owner.
   * @returns {Promise<void>}
   */
  async join(identifier, code) {
    const payload = decodeJoinPayload(code);
    parseSpaceRef(payload.s);

    localStorage.setItem(PENDING_TARGET_KEY, payload.s);
    localStorage.setItem(PENDING_INVITE_KEY, code);

    try {
      await oauthLogin(identifier);
    } catch (err) {
      // The redirect never started; don't leave a target that the next load
      // would apply without its grant.
      localStorage.removeItem(PENDING_TARGET_KEY);
      localStorage.removeItem(PENDING_INVITE_KEY);
      throw err;
    }
  }

  /**
   * Leave a joined shared library and revoke its grant.
   *
   * @returns {Promise<void>}
   */
  async leave() {
    const did = this.#did.value;
    if (did) localStorage.removeItem(`${TARGET_PREFIX}/${did}`);

    localStorage.removeItem(PENDING_TARGET_KEY);
    localStorage.removeItem(PENDING_INVITE_KEY);

    await this.#clearSharedLibraryPointer().catch((err) => {
      console.warn(
        "ATProto Spaces: could not clear shared library pointer",
        err,
      );
    });

    await this.logout();
  }

  /**
   * Adopt the epoch key from an invite after the OAuth redirect.
   *
   * A first join creates the member's keyring. A re-invite after the owner
   * stopped sharing carries a new epoch: keep the member's old epochs in
   * `history` and make the invite's epoch current, with a fresh recovery code.
   * If the invite is for the current epoch (a re-sent invite, or a device that
   * lost its device key), use it to unlock without touching the keyring.
   *
   * @returns {Promise<void>}
   */
  async #adoptPendingInvite() {
    const code = localStorage.getItem(PENDING_INVITE_KEY);
    if (!code) return;

    localStorage.removeItem(PENDING_INVITE_KEY);

    if (!this.#shared.value) return;

    const payload = decodeJoinPayload(code);
    if (!payload.e || !payload.w || !payload.k) return;

    const did = this.#did.value;
    const space = this.#space.value;
    if (!did || !space) return;

    const secret = base64url.decode(payload.k);
    const { epochId, key } = unwrapEpochFromInvite(secret, {
      e: payload.e,
      w: payload.w,
    });

    const existing = this.#keyring;

    if (existing && allEpochs(existing).some((epoch) => epoch.id === epochId)) {
      // Invites are single-use. Once this account has a keyring for the epoch,
      // another device must unlock it with the recovery code or a passkey
      // rather than reusing the invite.
      throw new Error(
        epochId === currentEpochId(existing)
          ? "This invite has already been used. Unlock this shared library with your recovery code or passkey instead."
          : "This invite is for an older library key. Ask the owner for a new invite, or unlock with your recovery code.",
      );
    }

    const createdAt = new Date().toISOString();

    const recoveryCode = generateRecoveryCode();
    const recoverySalt = newSalt();
    const recoveryKek = await deriveRecoveryKek(recoveryCode, recoverySalt);

    /** @type {any} */
    const recoveryEntry = {
      kind: "recovery",
      wrappedDek: base64url.encode(wrapDek(recoveryKek, key)),
      alg: "xchacha20poly1305",
      kdf: "pbkdf2-sha256",
      salt: base64url.encode(recoverySalt),
      iterations: RECOVERY_ITERATIONS,
      createdAt,
    };

    const keyring = existing
      ? {
        ...rotateKeyring(existing, [recoveryEntry], epochId),
        mode: "convenience",
      }
      : {
        v: 2,
        mode: "convenience",
        prfSalt: base64url.encode(newSalt()),
        state: "active",
        currentEpoch: epochId,
        entries: [recoveryEntry],
        history: [],
      };

    // No passkey prompt: the epoch key is wrapped for this device. Keep wraps
    // for other spaces this DID already has, and for older epochs of this one.
    /** @type {{ key: CryptoKey, entries: any[] }} */
    let device;

    try {
      device = this.#device ?? await loadDevice(did) ?? {
        key: await createDeviceKey(),
        entries: [],
      };
    } catch {
      device = { key: await createDeviceKey(), entries: [] };
    }

    device.entries = (device.entries ?? []).filter((entry) =>
      !(entry?.space === space && entry?.epoch === epochId)
    );
    device.entries.push({
      space,
      epoch: epochId,
      wrappedDek: await wrapForDevice(device.key, key),
      createdAt,
    });

    await saveDevice(did, device);
    this.#device = device;

    if (!existing) {
      this.#localPasskeys = [];
      await clearLocalPasskeys(did).catch(() => {});
    }

    await this.#writeKeyring(keyring);

    const prfSalt = base64url.decode(keyring.prfSalt);

    try {
      await this.#createSettingsKeyring({
        recoveryKek,
        recoverySalt,
        prfSalt,
      });
    } catch (err) {
      console.warn("ATProto Spaces: could not set up settings Space", err);
    }

    const dek = await importDek(key);

    // Keep keys for older epochs that this session already unlocked; they may
    // still be needed for records the owner has not re-encrypted yet.
    if (this.#encryption.value.state !== "unlocked") {
      this.#epochDeks.clear();
      this.#epochKeyBytes.clear();
    }

    this.#epochDeks.set(epochId, dek);
    this.#epochKeyBytes.set(epochId, key);
    this.#dek = dek;
    this.#dekBytes = key;
    this.#keyringLoaded = true;
    this.#encryption.value = {
      state: "unlocked",
      mode: this.#mode(),
      method: "device",
    };
    this.#joinRecovery.value = recoveryCode;
    this.#problem.value = null;
  }

  // HIDDEN ITEMS

  /**
   * Reload the account's suppressions from its own repo.
   *
   * @returns {Promise<void>}
   */
  async refreshHidden() {
    this.#hiddenLoaded = false;
    await this.#loadHidden();
  }

  /**
   * Restore a suppressed item.
   *
   * @param {string} rkey
   * @returns {Promise<void>}
   */
  async unhide(rkey) {
    const item = [...this.#hiddenItems.values()].find((candidate) =>
      candidate.rkey === rkey
    );

    if (!item) return;

    await this.#unhideKey(item.key);
  }

  /**
   * Load suppression records from the account's own repo.
   *
   * Does not call `#ensureReady()`: it runs during session restore, where
   * waiting for that promise would deadlock.
   *
   * @returns {Promise<void>}
   */
  async #loadHidden() {
    if (this.#hiddenLoaded) return;

    const rpc = this.#rpc;
    const space = this.#space.value;
    const did = this.#did.value;
    if (!rpc || !space || !did) return;

    const entries = await this.#listRecords(
      rpc,
      space,
      did,
      HIDDEN_COLLECTION,
    ).catch((err) => {
      // An older grant may not include the collection yet. Suppressions are an
      // additive feature; failing every read because of them is worse than
      // treating the account as having none.
      console.warn("ATProto Spaces: could not load hidden items", err);
      return null;
    });

    if (!entries) {
      this.#hiddenLoaded = true;
      this.#publishHidden();
      return;
    }

    this.#hiddenItems.clear();
    this.#hiddenKeys.clear();

    for (const entry of entries) {
      if (!entry || typeof entry.rkey !== "string") continue;

      const value = entry.value;
      if (!value || typeof value !== "object") continue;
      if (typeof value.key !== "string") continue;

      this.#hiddenItems.set(value.key, {
        rkey: entry.rkey,
        key: value.key,
        collection: value.collection,
        repo: value.repo,
        label: value.label,
        createdAt: value.createdAt,
      });
      this.#hiddenKeys.add(value.key);
    }

    this.#hiddenLoaded = true;
    this.#publishHidden();
  }

  #publishHidden() {
    this.#hiddenList.value = [...this.#hiddenItems.values()].sort((a, b) =>
      String(b.createdAt ?? "").localeCompare(String(a.createdAt ?? ""))
    );
  }

  async #ensureHidden() {
    if (!this.#isMultiRepo()) return;
    if (!this.#hiddenLoaded) await this.#loadHidden();
  }

  /**
   * @param {string} key
   * @param {{ collection: string, repo: string, rkey?: string, label: string }} meta
   * @returns {Promise<void>}
   */
  async #hideKey(key, meta) {
    const rpc = this.#rpc;
    const space = this.#space.value;
    const did = this.#did.value;
    if (!rpc || !space || !did) return;

    const rkey = suppressionRkey(key);
    const createdAt = new Date().toISOString();

    /** @type {Record<string, any>} */
    const record = {
      $type: HIDDEN_COLLECTION,
      key,
      collection: meta.collection,
      repo: meta.repo,
      label: meta.label,
      createdAt,
    };

    if (meta.rkey) record.rkey = meta.rkey;

    await this.#putRecord(rpc, space, did, HIDDEN_COLLECTION, rkey, record);

    this.#hiddenItems.set(key, {
      rkey,
      key,
      collection: meta.collection,
      repo: meta.repo,
      label: meta.label,
      createdAt,
    });
    this.#hiddenKeys.add(key);
    this.#publishHidden();
  }

  /**
   * @param {string} key
   * @returns {Promise<void>}
   */
  async #unhideKey(key) {
    const item = this.#hiddenItems.get(key);
    if (!item) return;

    const rpc = this.#rpc;
    const space = this.#space.value;
    const did = this.#did.value;
    if (!rpc || !space || !did) return;

    await this.#deleteRecord(rpc, space, did, HIDDEN_COLLECTION, item.rkey);

    this.#hiddenItems.delete(key);
    this.#hiddenKeys.delete(key);
    this.#publishHidden();
  }

  /**
   * Turn foreign removals into suppressions and re-added items into restores.
   *
   * @param {CollectionName} name
   * @param {any[]} values Incoming collection, including foreign items.
   * @returns {Promise<void>}
   */
  async #syncSuppressions(name, values) {
    const seen = this.#mergedForeign.get(name);
    if (!seen || seen.size === 0) return;

    await this.#ensureHidden();

    /** @type {Set<string>} */
    const desired = new Set();

    for (const value of values) {
      const key = suppressionKey(name, value);
      if (key && !isAudioFileSuppressionKey(key)) desired.add(key);
    }

    for (const key of desired) {
      if (this.#hiddenKeys.has(key)) await this.#unhideKey(key);
    }

    for (const [key, meta] of seen) {
      if (isAudioFileSuppressionKey(key)) continue;
      if (desired.has(key)) continue;
      if (this.#hiddenKeys.has(key)) continue;
      await this.#hideKey(key, meta);
    }
  }

  // ENCRYPTION LIFECYCLE

  /**
   * @returns {Promise<{ recoveryCode: string }>}
   */
  async enableEncryption() {
    await this.#ensureReady();
    await this.#ensureEncryption();

    if (this.#keyring) {
      throw new Error("Encryption is already enabled for this library.");
    }

    if (this.#isMultiRepo()) {
      throw new Error(
        "Encryption has to be enabled before the library is shared. Stop sharing, enable it, then share and invite members again.",
      );
    }

    const did = this.#did.value;
    if (!did) throw new Error("Sign in with AT Protocol first.");

    // A personal library starts on the legacy epoch. Envelopes stay untagged,
    // so older clients can still read it; tagging starts with the first
    // rotation when the library is shared.
    const epoch = DEFAULT_EPOCH;
    const dekBytes = generateDek();
    const dek = await importDek(dekBytes);
    const prfSalt = newSalt();
    const createdAt = new Date().toISOString();

    const recoveryCode = generateRecoveryCode();
    const recoverySalt = newSalt();
    const recoveryKek = await deriveRecoveryKek(recoveryCode, recoverySalt);

    /** @type {any} */
    const recoveryEntry = {
      kind: "recovery",
      wrappedDek: base64url.encode(wrapDek(recoveryKek, dekBytes)),
      alg: "xchacha20poly1305",
      kdf: "pbkdf2-sha256",
      salt: base64url.encode(recoverySalt),
      iterations: RECOVERY_ITERATIONS,
      createdAt,
    };

    const keyring = {
      v: 2,
      mode: "convenience",
      prfSalt: base64url.encode(prfSalt),
      state: "migrating",
      currentEpoch: epoch,
      entries: [recoveryEntry],
      history: [],
    };

    // Enrol this device first, so the next page load unlocks without a prompt.
    // Keep wraps for other spaces this DID already has.
    /** @type {{ key: CryptoKey, entries: any[] }} */
    let device;

    try {
      device = await loadDevice(did) ?? {
        key: await createDeviceKey(),
        entries: [],
      };
    } catch {
      device = { key: await createDeviceKey(), entries: [] };
    }

    const space = this.#space.value;

    device.entries = (device.entries ?? []).filter((entry) =>
      !(entry?.space === space && entry?.epoch === epoch)
    );
    device.entries.push({
      space,
      epoch,
      wrappedDek: await wrapForDevice(device.key, dekBytes),
      createdAt,
    });

    await saveDevice(did, device);
    this.#device = device;
    this.#localPasskeys = [];
    await clearLocalPasskeys(did).catch(() => {});

    await this.#writeKeyring(keyring);

    try {
      await this.#createSettingsKeyring({
        recoveryKek,
        recoverySalt,
        prfSalt,
      });
    } catch (err) {
      console.warn("ATProto Spaces: could not set up settings Space", err);
    }

    this.#problem.value = null;
    this.#epochDeks.clear();
    this.#epochKeyBytes.clear();
    this.#epochDeks.set(epoch, dek);
    this.#epochKeyBytes.set(epoch, dekBytes);
    this.#dek = dek;
    this.#dekBytes = dekBytes;
    this.#encryption.value = {
      state: "migrating",
      mode: this.#mode(),
      progress: { done: 0, total: 1 },
    };

    void this.#startMigration("device").catch((err) => this.#setProblem(err));

    return { recoveryCode };
  }

  /**
   * @param {{ method?: ATProtoSpacesEncryptionMethod; code?: string; passphrase?: string }} [options]
   * @returns {Promise<void>}
   */
  async unlock(options = {}) {
    await this.#ensureReady();
    await this.#ensureEncryption();

    if (!this.#keyring) {
      this.#encryption.value = { state: "disabled" };
      return;
    }

    if (this.#dek) return;

    const methods = this.#availableMethods();
    const method = options.method ??
      (methods.includes("passkey") ? "passkey" : "recovery");

    this.#encryption.value = {
      state: "unlocking",
      mode: this.#mode(),
      method,
    };

    try {
      /** @type {Map<string, Uint8Array>} */
      const keys = new Map();

      /** @type {Uint8Array | null} */
      let passkeyKek = null;
      /** @type {string | null} */
      let passkeyCredentialId = null;

      // Recovery KEKs, cached per unique salt/iteration pair. A settings wrap
      // mirrors the current library entry, so its KEK can be reused below.
      /** @type {Map<string, Uint8Array>} */
      const recoveryKeks = new Map();

      if (method === "passkey") {
        const prfSalt = base64url.decode(this.#keyring.prfSalt);
        const passkey = await adoptPasskeyPrfResult(
          this.#passkeyNamespace(),
          prfSalt,
        );

        if (!passkey.supported) throw new Error(passkey.reason);

        const credentialId = base64url.encode(passkey.credentialId);
        const kek = await derivePasskeyKek(passkey.prfSecond);

        passkeyKek = kek;
        passkeyCredentialId = credentialId;

        for (const epoch of allEpochs(this.#keyring)) {
          const entry = this.#findPasskeyEntry(credentialId, epoch.id);
          if (!entry) continue;

          keys.set(
            epoch.id,
            unwrapDek(kek, base64url.decode(entry.wrappedDek)),
          );
        }

        if (keys.size === 0) {
          throw new Error(
            "That passkey is not enrolled for this library. Use your recovery code, or add this passkey after unlocking.",
          );
        }
      } else if (method === "recovery") {
        if (!options.code) throw new Error("A recovery code is required.");

        // The salt is shared by all epochs of one keyring, so derive one KEK
        // per unique salt/iteration pair instead of running PBKDF2 per epoch.
        // A re-invite can put epochs under different recovery codes in the same
        // keyring, so an unwrap failure only means this code does not open that
        // epoch, not that the code is wrong.
        let found = false;

        for (const epoch of allEpochs(this.#keyring)) {
          const entry = this.#findEntry("recovery", epoch.id);
          if (!entry?.salt) continue;

          found = true;

          const iterations = entry.iterations ?? RECOVERY_ITERATIONS;
          const cacheKey = `${entry.salt}:${iterations}`;

          let kek = recoveryKeks.get(cacheKey);
          if (!kek) {
            kek = await deriveRecoveryKek(
              options.code,
              base64url.decode(entry.salt),
              iterations,
            );
            recoveryKeks.set(cacheKey, kek);
          }

          try {
            keys.set(
              epoch.id,
              unwrapDek(kek, base64url.decode(entry.wrappedDek)),
            );
          } catch {
            // This epoch belongs to a different recovery code.
          }
        }

        if (!found) {
          throw new Error("This library has no recovery code.");
        }

        if (keys.size === 0) {
          throw new Error("That recovery code does not match this library.");
        }
      } else {
        throw new Error("Passphrase unlock is not available yet.");
      }

      const currentEpoch = this.#currentEpoch();

      /** @type {Uint8Array | undefined} */
      let recoveryKek;
      /** @type {Uint8Array | undefined} */
      let recoverySalt;
      let recoveryIterations = RECOVERY_ITERATIONS;

      if (method === "recovery") {
        const entry = this.#libraryRecoveryEntry();
        if (entry?.salt) {
          recoveryIterations = entry.iterations ?? RECOVERY_ITERATIONS;
          recoveryKek = recoveryKeks.get(`${entry.salt}:${recoveryIterations}`);
          recoverySalt = base64url.decode(entry.salt);
        }
      }

      await this.#applyUnwrappedKeys(keys, currentEpoch, method);

      // Enrol this device so future loads unlock without a prompt.
      await this.#enrollDevice();

      if (method === "recovery" && options.code) {
        const code = options.code;

        void (async () => {
          if (await this.#unlockSettingsWithRecoveryKek(recoveryKek)) return;

          if (!this.#settingsKeyring) {
            // The settings Space/keyring was never created (for example the
            // original setup request failed). Finish it now with the library
            // recovery KEK instead of surfacing a separate setup step.
            if (recoveryKek && recoverySalt) {
              await this.#createSettingsKeyring({
                recoveryKek,
                recoverySalt,
                recoveryIterations,
                prfSalt: this.#keyring?.prfSalt
                  ? base64url.decode(this.#keyring.prfSalt)
                  : newSalt(),
              });
            }
            return;
          }

          // A settings wrap from before the one-code rule can use a different
          // salt; try the entered code against the settings keyring itself.
          await this.unlockSettings(code);
        })().catch(() => {});
      }

      if (passkeyKek && passkeyCredentialId) {
        void this.#unlockSettingsWithPasskey(passkeyKek, passkeyCredentialId)
          .catch(() => {});
      }

      void this.#flushSettings();

      if (this.#keyring.state === "migrating") {
        void this.#startMigration(method)
          .then(() => this.#reloadAll())
          .catch((err) => this.#setProblem(err));
      } else {
        void this.#reloadAll().catch(() => {});
      }
    } catch (err) {
      this.#epochDeks.clear();
      this.#epochKeyBytes.clear();
      this.#dek = null;
      this.#dekBytes = null;
      this.#encryption.value = {
        state: "locked",
        mode: this.#mode(),
        methods: this.#availableMethods(),
      };
      throw err;
    }
  }

  /**
   * @returns {Promise<void>}
   */
  lock() {
    this.#dek = null;
    this.#dekBytes = null;
    this.#epochDeks.clear();
    this.#epochKeyBytes.clear();
    this.#problem.value = null;

    if (this.#keyring) {
      this.#encryption.value = {
        state: "locked",
        mode: this.#mode(),
        methods: this.#availableMethods(),
      };
    } else {
      this.#encryption.value = { state: "disabled" };
    }

    this.#settingsDek = null;
    this.#settingsDekBytes = null;
    this.#settingsEncryption.value = this.#settingsKeyring
      ? "locked"
      : "disabled";

    void this.#reloadAll().catch(() => {});
    return Promise.resolve();
  }

  /**
   * Enable encryption by default for a personal library. Returns the one-time
   * recovery code, or `null` when nothing was enabled.
   *
   * @returns {Promise<{ recoveryCode: string } | null>}
   */
  async ensureDefaultEncryption() {
    const did = this.#did.value;
    if (!did) return null;
    if (this.#shared.value || this.#sharing.value === "members") return null;

    await this.#ensureReady();
    await this.#ensureEncryption();

    if (this.#keyring) return null;

    return await this.enableEncryption();
  }

  /**
   * @returns {Promise<void>}
   */
  async addPasskey() {
    await this.#ensureReady();
    await this.#ensureEncryption();

    if (!this.#keyring) {
      throw new Error("Enable encryption before adding a passkey.");
    }

    if (!this.#dekBytes) {
      throw new Error("Unlock the library again to add a passkey.");
    }

    if (this.#epochKeyBytes.size === 0) {
      throw new Error("Unlock the library again to add a passkey.");
    }

    const did = this.#did.value;
    if (!did) throw new Error("Sign in with AT Protocol first.");

    const passkey = await createPasskey(
      this.#passkeyNamespace(),
      base64url.decode(this.#keyring.prfSalt),
    );

    if (!passkey.supported) throw new Error(passkey.reason);

    const kek = await derivePasskeyKek(passkey.prfSecond);
    const credentialId = base64url.encode(passkey.credentialId);
    const createdAt = new Date().toISOString();

    // One entry per epoch: the new passkey must open history, not just the
    // current key.
    /** @type {{ epochId: string, entry: any }[]} */
    const perEpoch = [...this.#epochKeyBytes.entries()].map(
      ([epochId, bytes]) => ({
        epochId,
        entry: {
          kind: "passkey",
          credentialId,
          wrappedDek: base64url.encode(wrapDek(kek, bytes)),
          alg: "xchacha20poly1305",
          kdf: "hkdf-sha256",
          createdAt,
        },
      }),
    );

    // Passkey wraps live in the Space keyring so the same passkey can unlock
    // the library on another device. This also migrates any older PQ-strict
    // local entries still on this device.
    let keyring = this.#withLocalPasskeys(this.#keyring);

    for (const { epochId, entry } of perEpoch) {
      keyring = addEntryToEpoch(keyring, epochId, entry);
    }

    await this.#writeKeyring(keyring);

    if (this.#localPasskeys.length > 0) {
      this.#localPasskeys = [];
      await clearLocalPasskeys(did).catch(() => {});
    }

    // Load the settings keyring and try this device's wrap before adding the
    // passkey, so the same passkey can unlock settings on another device even
    // when settings was not unlocked first in this session.
    await this.#ensureSettingsEncryption().catch(() => false);

    // The same passkey opens the private settings Space. Its keyring uses the
    // library's prfSalt, so the derived KEK matches.
    if (this.#settingsKeyring && this.#settingsDekBytes) {
      await this.#addSettingsPasskey(kek, credentialId, createdAt).catch(
        (err) => {
          console.warn(
            "ATProto Spaces: could not add settings passkey",
            err,
          );
        },
      );
    }
  }

  /**
   * Start a migration unless one is already running.
   *
   * @param {ATProtoSpacesEncryptionMethod} method
   * @returns {Promise<void>}
   */
  #startMigration(method) {
    if (this.#migrationPromise) return this.#migrationPromise;

    const promise = this.#migrate(method).finally(() => {
      if (this.#migrationPromise === promise) this.#migrationPromise = null;
    });

    this.#migrationPromise = promise;
    return promise;
  }

  /**
   * Encrypt every existing record. Idempotent: `#get` decrypts already-encrypted
   * fields, and `#put` re-writes only because `force` is set.
   *
   * @param {ATProtoSpacesEncryptionMethod} [method]
   * @returns {Promise<void>}
   */
  async #migrate(method = "passkey") {
    const keyring = this.#keyring;

    if (!keyring || keyring.state !== "migrating" || !this.#dek) return;

    // V1 field encryption only touches tracks.uri. Settings live in the
    // private settings Space and are encrypted from creation.
    /** @type {CollectionName[]} */
    const names = ["tracks"];

    let done = 0;

    this.#encryption.value = {
      state: "migrating",
      mode: this.#mode(),
      progress: { done, total: names.length },
    };

    for (const name of names) {
      const values = await this.#get(name);
      await this.#put(name, values, { force: true });
      done++;
      this.#encryption.value = {
        state: "migrating",
        mode: this.#mode(),
        progress: { done, total: names.length },
      };
    }

    const active = {
      ...keyring,
      state: "active",
      migratedAt: new Date().toISOString(),
    };

    await this.#writeKeyring(active);
    this.#encryption.value = {
      state: "unlocked",
      mode: this.#mode(),
      method,
    };
  }

  /**
   * Reload every manager collection. Used after unlocking/locking so the app
   * stops showing decrypted data or starts showing it.
   *
   * @returns {Promise<void>}
   */
  async #reloadAll() {
    await Promise.all([
      this.#manager.collaborations.reload(),
      this.#manager.facets.reload(),
      this.#manager.playlistItems.reload(),
      this.#manager.settings.reload(),
      this.#manager.tracks.reload(),
    ]);
  }

  /**
   * @param {unknown} err
   */
  #setProblem(err) {
    this.#problem.value = {
      kind: "other",
      message: err instanceof Error ? err.message : String(err),
    };
  }
}

/**
 * @param {unknown} err
 * @returns {boolean}
 */
function isMethodUnavailable(err) {
  return err instanceof ClientResponseError &&
    (err.error === "MethodNotImplemented" || err.status === 404 ||
      err.status === 501);
}

export default ATProtoSpacesOutput;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ATProtoSpacesOutput;
export const NAME = "dor-atproto-spaces";

defineElement(NAME, ATProtoSpacesOutput);
