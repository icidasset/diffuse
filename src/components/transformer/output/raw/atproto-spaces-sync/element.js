import { del } from "idb-keyval";
import { ifDefined } from "lit-html/directives/if-defined.js";

import "~/components/output/polymorphic/indexed-db/element.js";

import { IDB_PREFIX } from "~/components/output/polymorphic/indexed-db/constants.js";
import { defineElement } from "~/common/element.js";
import * as Output from "~/common/output.js";
import { computed, signal } from "~/common/signal.js";
import { OutputTransformer } from "../../base.js";

/**
 * @import { OutputElement } from "@specs/components/output/types.d.ts"
 * @import { ATProtoSpacesOutputElement } from "@specs/components/output/raw/atproto-spaces/types.d.ts"
 */

/**
 * Collections kept in the local IndexedDB copy.
 *
 * `settings` is deliberately absent from this wrapper: the raw output owns a
 * per-account local settings store. In shared mode it is device-local; in
 * personal mode it writes through to the Space when online and unlocked. It is
 * already local-first, so sending it through the library merge would be both
 * redundant and unsafe.
 */
const COLLECTIONS = /** @type {const} */ ([
  "collaborations",
  "facets",
  "playlistItems",
  "tracks",
]);

const STORAGE_PREFIX = "diffuse/transformer/output/raw/atproto-spaces-sync";
const OWNER_KEY = `${STORAGE_PREFIX}/owner`;

/**
 * @typedef {{ did: string | null, space: string | null }} CacheOwner
 */

/**
 * Local-first wrapper for the AT Protocol Spaces output.
 *
 * Reads come from the local IndexedDB copy. When the Space is ready and
 * unlocked, the wrapper fetches the remote collections and union-merges them
 * by record `id` (`updatedAt` breaks ties). Deletions are recorded in
 * tombstones so the next pull cannot resurrect them.
 *
 * Each save updates the local copy first and pushes to the Space in the
 * background. A failed push leaves the dirty flag set, so the next ready,
 * unlock, or save retries. The local cache is scoped to the account and Space
 * that filled it; switching to another one clears it before syncing.
 *
 * Settings stay on the raw output: that element owns the per-account local
 * settings store and its offline write-through, so they remain readable and
 * writable while the Space is offline or locked.
 *
 * @extends {OutputTransformer<null>}
 */
class ATProtoSpacesSyncOutput extends OutputTransformer {
  static NAME = "diffuse/transformer/output/raw/atproto-spaces-sync";

  #localOutput = signal(
    /** @type {OutputElement<any> | undefined} */ (undefined),
  );

  #ownerChecked = signal(false);

  /** @type {Promise<void> | null} */
  #syncPromise = null;

  /** @type {PromiseWithResolvers<void>} */
  #restored = Promise.withResolvers();

  constructor() {
    super();

    const remote = this.base();
    const local = this.#localOutput.get;

    for (const name of COLLECTIONS) {
      /** @type {any} */ (this)[name] = {
        collection: computed(() => {
          if (!this.#ownerChecked.value) return { state: "loading" };

          const l = local();
          if (!l) return { state: "loading" };

          const c = /** @type {Record<string, any>} */ (l)[name].collection();
          if (c.state !== "loaded") return c;

          return { state: "loaded", data: c.data ?? [] };
        }),
        reload: () => this.#sync(),
        save: async (/** @type {any[]} */ newData) => {
          await this.#restored.promise;

          const l = local();
          if (!l) return;

          const lAny = /** @type {Record<string, any>} */ (l);
          const remoteAny = /** @type {Record<string, any>} */ (remote);

          const data = Array.isArray(newData) ? newData : [];
          const newIds = new Set(data.map((/** @type {any} */ r) => r.id));

          // Add tombstones for records removed from the collection, and remove
          // tombstones for records being added again so fixed ids can be
          // recreated after deletion.
          const tombstones = this.#getTombstones(name);
          let tombstonesChanged = false;

          const existing = lAny[name].collection();
          const existingArr = existing.state === "loaded" &&
              Array.isArray(existing.data)
            ? existing.data
            : [];

          for (const record of existingArr) {
            // Foreign records are deleted through the output's hidden
            // suppressions, not tombstones. Tombstoning them here would keep
            // blocking them after the user restores them.
            if (record.$repo) continue;

            if (!newIds.has(record.id) && !tombstones.has(record.id)) {
              tombstones.add(record.id);
              tombstonesChanged = true;
            }
          }

          for (const record of data) {
            if (tombstones.has(record.id)) {
              tombstones.delete(record.id);
              tombstonesChanged = true;
            }
          }

          if (tombstonesChanged) {
            localStorage.setItem(
              `${STORAGE_PREFIX}/tombstones/${name}`,
              JSON.stringify([...tombstones]),
            );
          }

          this.#markDirty(name);
          await lAny[name].save(data);

          if (!this.#remoteWritable()) return;

          // Merge with the loaded remote view so this save does not delete
          // records this tab has not read yet. If the remote view is not
          // loaded, leave the dirty flag set and let the next sync reload and
          // merge before pushing.
          const remoteCol = remoteAny[name].collection();
          if (remoteCol.state !== "loaded") return;

          const remoteData = Array.isArray(remoteCol.data)
            ? remoteCol.data
            : [];
          const dataForRemote = this.#mergeRecords(name, data, remoteData);

          void remoteAny[name].save(dataForRemote).then(() => {
            this.#clearDirty(name);
          }).catch(() => {
            // Keep the dirty flag; the next sync retries.
          });
        },
      };
    }

    // Settings go straight to the Space output: they are device-local in a
    // shared library and encrypted in a personal one.
    /** @type {any} */ (this).settings = remote.settings;

    this.ready = () => true;
    this.problem = remote.problem;

    this.effect(() => {
      const l = local();
      const r = /** @type {ATProtoSpacesOutputElement | undefined} */ (
        this.output.signal()
      );
      if (!l || !r) return;

      // Only refresh while this output is the selected one. Reading the
      // configurator's `selected` signal re-runs this effect on selection.
      const configurator = /** @type {any} */ (this.closest("dc-output"));
      if (configurator && configurator.selected?.()?.id !== this.id) return;

      // Re-sync when the Space becomes ready or unlocked, and when the
      // account or target Space changes.
      r.ready?.();
      r.encryption?.();
      r.did?.();
      r.space?.();

      void this.#sync();
    });
  }

  // SYNC

  /**
   * Sync local collections with the Space now, joining an in-flight sync if
   * one is already running.
   *
   * @returns {Promise<void>}
   */
  sync() {
    return this.#sync();
  }

  /**
   * @returns {Promise<void>}
   */
  #sync() {
    if (this.#syncPromise) return this.#syncPromise;

    const promise = this.#doSync().finally(() => {
      if (this.#syncPromise === promise) this.#syncPromise = null;
    });

    this.#syncPromise = promise;
    return promise;
  }

  async #doSync() {
    try {
      await this.#restored.promise;

      const l = this.#localOutput.get();
      const remote = /** @type {ATProtoSpacesOutputElement | undefined} */ (
        this.output.signal()
      );
      if (!l || !remote) return;
      if (!(await this.isLeader())) return;

      const lAny = /** @type {Record<string, any>} */ (l);
      const remoteAny = /** @type {Record<string, any>} */ (remote);

      await this.#checkOwner();

      // Offline, locked, or migrating: the local copy stays authoritative
      // until the Space becomes usable again.
      if (!this.#remoteWritable()) return;

      for (const name of COLLECTIONS) {
        await remoteAny[name].reload();
      }

      const localCollections = await Promise.all(
        COLLECTIONS.map((name) => Output.data(lAny[name])),
      );

      const localHasData = localCollections.some(
        (data) => Array.isArray(data) && data.length > 0,
      );
      const dirty = this.#getDirty();

      if (!localHasData && !this.#isDirty()) {
        // Local is empty and clean: pull remote.
        for (const name of COLLECTIONS) {
          const remoteCol = remoteAny[name].collection();
          if (
            remoteCol.state !== "loaded" || !Array.isArray(remoteCol.data) ||
            remoteCol.data.length === 0
          ) {
            continue;
          }

          this.#trackIds(name, remoteCol.data);
          await lAny[name].save(remoteCol.data);
        }
      } else {
        // Union merge both sides.
        for (const [index, name] of COLLECTIONS.entries()) {
          const localArr = localCollections[index] ?? [];
          const remoteCol = remoteAny[name].collection();
          const remoteArr =
            remoteCol.state === "loaded" && Array.isArray(remoteCol.data)
              ? remoteCol.data
              : [];

          const merged = this.#mergeRecords(name, localArr, remoteArr);

          await lAny[name].save(merged);

          // Only push local edits. A clean local cache can legitimately differ
          // from the merged remote view (stale shared-library records, hidden
          // suppressions, foreign `$repo` records); rewriting the bundle from
          // that difference would upload on every page load.
          if (dirty.has(name) && this.#differFromRemote(merged, remoteArr)) {
            await remoteAny[name].save(merged);
          }

          this.#trackIds(name, merged);
        }
      }

      this.#clearAllDirty();
    } catch (err) {
      // Offline, locked, or a transient failure. The local copy remains
      // usable; the next ready/unlock/save retries.
      console.warn("Atmosphere space sync failed:", err);
    }
  }

  /**
   * @returns {boolean}
   */
  #remoteWritable() {
    const remote = /** @type {ATProtoSpacesOutputElement | undefined} */ (
      this.output.signal()
    );
    if (!remote?.ready?.()) return false;

    const encryption = remote.encryption?.();
    return !encryption || encryption.state === "unlocked" ||
      encryption.state === "disabled";
  }

  /**
   * Union merge two record arrays by `id`.
   *
   * - Records only in local → keep (unless tombstoned)
   * - Records only in remote → keep (unless tombstoned)
   * - Records in both → pick the one with the later `updatedAt`; local wins on
   *   missing/equal timestamps
   * - Records whose id is tombstoned are excluded
   *
   * @template {Record<string, any> & { id: string }} T
   * @param {string} collection
   * @param {T[]} localArr
   * @param {T[]} remoteArr
   * @returns {T[]}
   */
  #mergeRecords(collection, localArr, remoteArr) {
    const tombstones = this.#getTombstones(collection);
    const knownIds = this.#getKnownIds(collection);
    const remoteIds = new Set(remoteArr.map((r) => this.#mergeKey(r)));

    /** @type {Map<string, T>} */
    const merged = new Map();

    // Spaces have no `rev`/firehose to distinguish "remote changed" from
    // "remote never written to". An empty remote is ambiguous: it can mean a
    // new Space or a silently failed write, not that the user deleted
    // everything remotely. Only trust the "deleted remotely" heuristic when
    // the remote actually has records to compare against.
    const remoteAuthoritative = remoteArr.length > 0;

    for (const record of localArr) {
      if (!record.$repo && tombstones.has(record.id)) continue;
      const key = this.#mergeKey(record);
      if (
        remoteAuthoritative &&
        knownIds.has(record.id) &&
        !remoteIds.has(key)
      ) {
        continue;
      }
      merged.set(key, record);
    }

    for (const record of remoteArr) {
      if (!record.$repo && tombstones.has(record.id)) continue;

      const key = this.#mergeKey(record);

      // If this id was previously known but is absent from local, it may have
      // been deleted locally. Only apply that heuristic to this account's own
      // records: foreign records are filtered by the output's hidden
      // suppressions, so a foreign record present remotely is a restore, not a
      // local delete. An empty local may also just be a cleared cache.
      if (
        !record.$repo &&
        localArr.length > 0 &&
        knownIds.has(record.id) &&
        !merged.has(key)
      ) {
        continue;
      }

      const existing = merged.get(key);

      if (!existing) {
        merged.set(key, record);
      } else {
        const lt = existing.updatedAt;
        const rt = record.updatedAt;
        if (lt && rt && rt > lt) {
          merged.set(key, record);
        }
      }
    }

    return [...merged.values()];
  }

  /**
   * Merge identity for a record. Foreign records are tagged with `$repo`, so
   * their owner's record and this account's record can share an id without
   * collapsing into one another.
   *
   * @param {{ id: string, $repo?: string }} record
   * @returns {string}
   */
  #mergeKey(record) {
    return record.$repo ? `${record.$repo}/${record.id}` : record.id;
  }

  /**
   * @param {Array<{ id: string, $repo?: string, updatedAt?: string }>} merged
   * @param {Array<{ id: string, $repo?: string, updatedAt?: string }>} remote
   * @returns {boolean}
   */
  #differFromRemote(merged, remote) {
    if (merged.length !== remote.length) return true;

    const remoteMap = new Map(
      remote.map((r) => [this.#mergeKey(r), r.updatedAt]),
    );
    return merged.some((r) => remoteMap.get(this.#mergeKey(r)) !== r.updatedAt);
  }

  // DIRTY FLAG

  /**
   * @returns {Set<string>}
   */
  #getDirty() {
    const raw = localStorage.getItem(`${STORAGE_PREFIX}/dirty`);

    try {
      const parsed = raw ? JSON.parse(raw) : [];
      return Array.isArray(parsed) ? new Set(parsed) : new Set();
    } catch {
      return new Set();
    }
  }

  /** @param {string} collection */
  #markDirty(collection) {
    const dirty = this.#getDirty();
    dirty.add(collection);

    localStorage.setItem(
      `${STORAGE_PREFIX}/dirty`,
      JSON.stringify([...dirty]),
    );
  }

  /** @param {string} collection */
  #clearDirty(collection) {
    const dirty = this.#getDirty();
    dirty.delete(collection);

    if (dirty.size === 0) {
      localStorage.removeItem(`${STORAGE_PREFIX}/dirty`);
    } else {
      localStorage.setItem(
        `${STORAGE_PREFIX}/dirty`,
        JSON.stringify([...dirty]),
      );
    }
  }

  #clearAllDirty() {
    localStorage.removeItem(`${STORAGE_PREFIX}/dirty`);
  }

  /** @returns {boolean} */
  #isDirty() {
    return this.#getDirty().size > 0;
  }

  // TOMBSTONES & KNOWN IDS

  /**
   * @param {string} collection
   * @returns {Set<string>}
   */
  #getTombstones(collection) {
    const raw = localStorage.getItem(
      `${STORAGE_PREFIX}/tombstones/${collection}`,
    );

    try {
      return raw ? new Set(JSON.parse(raw)) : new Set();
    } catch {
      return new Set();
    }
  }

  /**
   * @param {string} collection
   * @returns {Set<string>}
   */
  #getKnownIds(collection) {
    const raw = localStorage.getItem(`${STORAGE_PREFIX}/known/${collection}`);

    try {
      return raw ? new Set(JSON.parse(raw)) : new Set();
    } catch {
      return new Set();
    }
  }

  /**
   * @param {string} collection
   * @param {Array<{ id: string }>} data
   */
  #trackIds(collection, data) {
    const known = this.#getKnownIds(collection);
    for (const record of data) known.add(record.id);

    localStorage.setItem(
      `${STORAGE_PREFIX}/known/${collection}`,
      JSON.stringify([...known]),
    );
  }

  // LOCAL CACHE OWNER

  /**
   * Clear the local copy when the signed-in account or target Space changes.
   *
   * The cache is plaintext and shared across the browser, so without this a
   * member who joins another library (or signs into another account) would
   * merge the previous library's records into the new one.
   *
   * @returns {Promise<void>}
   */
  async #checkOwner() {
    const remote = /** @type {ATProtoSpacesOutputElement | undefined} */ (
      this.output.signal()
    );
    const did = remote?.did?.() ?? null;
    const space = remote?.space?.() ?? null;

    /** @type {CacheOwner | null} */
    let stored = null;

    try {
      stored = JSON.parse(localStorage.getItem(OWNER_KEY) ?? "null");
    } catch {
      stored = null;
    }

    if (!stored) {
      if (did || space) {
        // No recorded owner: either a first run or localStorage was cleared
        // while the IndexedDB copy survived. Clear before adopting this
        // account/space so an unknown cache cannot be merged into it.
        await this.#clearLocalCache();
        localStorage.setItem(OWNER_KEY, JSON.stringify({ did, space }));
      }
      return;
    }

    const changed = Boolean(
      (did && (!stored.did || did !== stored.did)) ||
        (space && (!stored.space || space !== stored.space)),
    );

    if (changed) {
      await this.#clearLocalCache();
      localStorage.setItem(OWNER_KEY, JSON.stringify({ did, space }));
      return;
    }

    if ((did && !stored.did) || (space && !stored.space)) {
      localStorage.setItem(
        OWNER_KEY,
        JSON.stringify({
          did: did ?? stored.did,
          space: space ?? stored.space,
        }),
      );
    }
  }

  /**
   * @returns {Promise<void>}
   */
  async #clearLocalCache() {
    const namespace = this.getAttribute("namespace");
    const prefix = namespace ? `${IDB_PREFIX}/${namespace}` : IDB_PREFIX;

    await Promise.all(
      COLLECTIONS.map((name) => del(`${prefix}/${name}`)),
    );

    for (const name of COLLECTIONS) {
      localStorage.removeItem(`${STORAGE_PREFIX}/tombstones/${name}`);
      localStorage.removeItem(`${STORAGE_PREFIX}/known/${name}`);
    }

    localStorage.removeItem(`${STORAGE_PREFIX}/dirty`);

    const local = this.#localOutput.get();
    if (local) {
      const localAny = /** @type {Record<string, any>} */ (local);
      await Promise.all(
        COLLECTIONS.map((name) => localAny[name].reload()),
      );
    }
  }

  // LIFECYCLE

  /** @override */
  async connectedCallback() {
    if (this.hasAttribute("group")) {
      this.broadcast(this.identifier, {});
    }

    super.connectedCallback();

    /** @type {OutputElement<any> | null} */
    const local = this.root().querySelector("dop-indexed-db");
    if (!local) throw new Error("Can't find local output");

    try {
      await customElements.whenDefined(local.localName);
      this.#localOutput.value = local;

      await this.output.whenDefined;

      const remote = /** @type {ATProtoSpacesOutputElement | undefined} */ (
        this.output.signal()
      );

      if (typeof remote?.whenRestored === "function") {
        await remote.whenRestored();
      }

      await this.#checkOwner();
    } finally {
      this.#ownerChecked.value = true;
      this.#restored.resolve();
    }
  }

  // RENDER

  /**
   * @param {import("~/common/element.d.ts").RenderArg} _
   */
  render({ html }) {
    return html`
      <dop-indexed-db
        group="${ifDefined(this.getAttribute("group"))}"
        namespace="${ifDefined(this.getAttribute("namespace"))}"
      ></dop-indexed-db>
    `;
  }
}

export default ATProtoSpacesSyncOutput;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ATProtoSpacesSyncOutput;
export const NAME = "dtor-atproto-spaces-sync";

defineElement(NAME, ATProtoSpacesSyncOutput);
