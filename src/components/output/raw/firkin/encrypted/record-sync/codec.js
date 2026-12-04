import * as DagCBOR from "@ipld/dag-cbor";

/**
 * The Record Sync state and patch codec.
 *
 * A collection is a map of record id → the record and the version that last
 * wrote it, plus tombstones and one LWW order. Patches carry a single version
 * for the batch; snapshots carry per-entry versions so they merge by LWW like
 * any other patch.
 *
 * Versions are `(at, n, device)`: the physical component of a hybrid logical
 * clock, its logical counter, and the writer's public key. Comparing them is
 * lexicographic. The counter makes versions unique within a millisecond and
 * the clock keeps a local write ordered after every version this replica has
 * seen, so clock skew only decides the winner between writes that actually
 * raced.
 *
 * @typedef {{ at: string; n: number; device: string }} Version
 * @typedef {{ at: string; n?: number; device?: string }} VersionTime
 * @typedef {{ record: any; at: string; n: number; device: string }} VersionedRecord
 * @typedef {{ value: string[]; at: string; n: number; device: string }} VersionedOrder
 *
 * @typedef {Object} State
 * @property {1} v
 * @property {Record<string, VersionedRecord>} records
 * @property {Record<string, Version>} tombstones
 * @property {VersionedOrder} order
 *
 * @typedef {Object} DeltaPatch
 * @property {1} v
 * @property {string} at
 * @property {number} [n]
 * @property {string} device
 * @property {Record<string, any>} [put]
 * @property {string[]} [del]
 * @property {string[]} [order]
 *
 * @typedef {Object} SnapshotPatch
 * @property {1} v
 * @property {string} at
 * @property {number} [n]
 * @property {string} device
 * @property {{ records: Record<string, VersionedRecord>; tombstones: Record<string, Version>; order: VersionedOrder }} snapshot
 *
 * @typedef {DeltaPatch | SnapshotPatch} Patch
 */

/** @returns {State} */
export function emptyState() {
  return {
    v: 1,
    records: {},
    tombstones: {},
    order: { value: [], at: "", n: 0, device: "" },
  };
}

/**
 * @param {VersionTime} a
 * @param {VersionTime} b
 */
export function compareVersions(a, b) {
  if (a.at !== b.at) return a.at < b.at ? -1 : 1;

  const an = typeof a.n === "number" && Number.isInteger(a.n) && a.n >= 0
    ? a.n
    : 0;
  const bn = typeof b.n === "number" && Number.isInteger(b.n) && b.n >= 0
    ? b.n
    : 0;

  if (an !== bn) return an < bn ? -1 : 1;

  const ad = a.device ?? "";
  const bd = b.device ?? "";

  if (ad !== bd) return ad < bd ? -1 : 1;

  return 0;
}

/**
 * A version with the physical timestamp defaulted and the counter normalised,
 * so states written before the HLC counter keep merging.
 *
 * @param {any} value
 * @returns {Version}
 */
function normalizeVersion(value) {
  return {
    at: typeof value?.at === "string" ? value.at : "",
    n: Number.isInteger(value?.n) && value.n >= 0 ? value.n : 0,
    device: typeof value?.device === "string" ? value.device : "",
  };
}

/** @param {any} value */
const isObject = (value) =>
  typeof value === "object" && value !== null && !Array.isArray(value);

/** @param {State} state */
export function hasState(state) {
  return Object.keys(state.records).length > 0 ||
    Object.keys(state.tombstones).length > 0 ||
    state.order.value.length > 0;
}

/** @param {State} state @returns {any[]} */
export function stateItems(state) {
  const ids = state.order.value.filter((id) => state.records[id]);
  const seen = new Set(ids);

  for (const id of Object.keys(state.records)) {
    if (!seen.has(id)) ids.push(id);
  }

  return ids.map((id) => state.records[id].record);
}

/**
 * Remove `undefined`-valued properties recursively.
 *
 * Records come from other components and regularly carry optional fields set
 * to `undefined` (e.g. `stats`/`tags` on a freshly listed track). DAG-CBOR, which
 * this state and its patches are encoded with, cannot represent `undefined` at
 * all — it throws instead of dropping the field like JSON does.
 *
 * @template T
 * @param {T} value
 * @returns {T}
 */
export function stripUndefined(value) {
  if (Array.isArray(value)) {
    return /** @type {T} */ (value.map((entry) =>
      entry === undefined ? null : stripUndefined(entry)
    ));
  }

  if (value !== null && typeof value === "object") {
    const proto = Object.getPrototypeOf(value);
    if (proto === Object.prototype || proto === null) {
      /** @type {Record<string, unknown>} */
      const out = {};

      for (const [key, entry] of Object.entries(value)) {
        if (entry === undefined) continue;
        out[key] = stripUndefined(entry);
      }

      return /** @type {T} */ (out);
    }
  }

  return value;
}

/** @param {State} state */
export function encodeState(state) {
  return new Uint8Array(DagCBOR.encode(stripUndefined(state)));
}

/**
 * @param {Uint8Array} bytes
 * @returns {State}
 */
export function decodeState(bytes) {
  const value = /** @type {any} */ (DagCBOR.decode(bytes));

  if (!isObject(value) || value.v !== 1) {
    throw new TypeError("Not a Record Sync state");
  }

  const state = emptyState();

  if (isObject(value.records)) {
    for (const [id, entry] of Object.entries(value.records)) {
      if (isObject(entry)) {
        state.records[id] = {
          ...normalizeVersion(entry),
          record: entry.record,
        };
      }
    }
  }

  if (isObject(value.tombstones)) {
    for (const [id, entry] of Object.entries(value.tombstones)) {
      if (isObject(entry)) state.tombstones[id] = normalizeVersion(entry);
    }
  }

  if (isObject(value.order) && Array.isArray(value.order.value)) {
    state.order = {
      ...normalizeVersion(value.order),
      value: value.order.value.map(String),
    };
  }

  return state;
}

/** @param {Patch} patch */
export function encodePatch(patch) {
  return new Uint8Array(DagCBOR.encode(stripUndefined(patch)));
}

/**
 * @param {Uint8Array} bytes
 * @returns {Patch}
 */
export function decodePatch(bytes) {
  const value = /** @type {any} */ (DagCBOR.decode(bytes));

  if (!isObject(value) || value.v !== 1) {
    throw new TypeError("Not a Record Sync patch");
  }
  if (typeof value.at !== "string" || typeof value.device !== "string") {
    throw new TypeError("Record Sync patch has no version");
  }

  value.n = Number.isInteger(value.n) && value.n >= 0 ? value.n : 0;

  if (isObject(value.snapshot)) {
    for (const entries of [value.snapshot.records, value.snapshot.tombstones]) {
      if (!isObject(entries)) continue;

      for (const [id, entry] of Object.entries(entries)) {
        if (isObject(entry)) entries[id] = normalizeVersion(entry);
      }
    }

    if (isObject(value.snapshot.order)) {
      value.snapshot.order = {
        ...normalizeVersion(value.snapshot.order),
        value: Array.isArray(value.snapshot.order.value)
          ? value.snapshot.order.value.map(String)
          : [],
      };
    }
  }

  return value;
}

/**
 * @param {State} state
 * @param {string} id
 * @param {Version} version
 */
function isNewer(state, id, version) {
  const current = state.records[id] ?? state.tombstones[id];

  return !current || compareVersions(version, current) > 0;
}

/**
 * Apply one patch. LWW per record, tombstone and order; idempotent and
 * independent of the order patches arrive in.
 *
 * @param {State} state
 * @param {Patch} patch
 * @returns {boolean} Whether anything changed.
 */
export function applyPatch(state, patch) {
  /** @type {any} */
  const value = patch;

  if (isObject(value.snapshot)) {
    return applySnapshot(state, {
      at: patch.at,
      device: patch.device,
      ...value.snapshot,
    });
  }

  const version = normalizeVersion({
    at: patch.at,
    n: patch.n,
    device: patch.device,
  });
  let changed = false;

  for (const [id, record] of Object.entries(value.put ?? {})) {
    if (!isNewer(state, id, version)) continue;

    state.records[id] = { record, ...version };
    delete state.tombstones[id];
    changed = true;
  }

  for (const id of value.del ?? []) {
    if (!isNewer(state, id, version)) continue;

    delete state.records[id];
    state.tombstones[id] = { ...version };
    changed = true;
  }

  if (Array.isArray(value.order) && compareVersions(version, state.order) > 0) {
    state.order = { value: value.order.map(String), ...version };
    changed = true;
  }

  return changed;
}

/**
 * Merge a snapshot as a set of LWW entries, not as a replacement: a local
 * record newer than the snapshot's copy survives.
 *
 * @param {State} state
 * @param {{ at: string; device: string; records?: Record<string, VersionedRecord>; tombstones?: Record<string, Version>; order?: VersionedOrder }} snapshot
 * @returns {boolean}
 */
function applySnapshot(state, snapshot) {
  let changed = false;

  for (const [id, entry] of Object.entries(snapshot.records ?? {})) {
    if (!isObject(entry) || !isObject(entry.record)) continue;
    if (!isNewer(state, id, entry)) continue;

    state.records[id] = {
      record: entry.record,
      ...normalizeVersion(entry),
    };
    delete state.tombstones[id];
    changed = true;
  }

  for (const [id, entry] of Object.entries(snapshot.tombstones ?? {})) {
    if (!isObject(entry)) continue;
    if (!isNewer(state, id, entry)) continue;

    delete state.records[id];
    state.tombstones[id] = normalizeVersion(entry);
    changed = true;
  }

  if (snapshot.order && compareVersions(snapshot.order, state.order) > 0) {
    state.order = {
      ...normalizeVersion(snapshot.order),
      value: snapshot.order.value.map(String),
    };
    changed = true;
  }

  return changed;
}

/**
 * Every version a patch carries, so a clock can observe them before the patch
 * is applied. A delta has one; a snapshot has one per entry.
 *
 * @param {Patch} patch
 * @returns {Version[]}
 */
export function patchVersions(patch) {
  /** @type {any} */
  const value = patch;

  if (!isObject(value.snapshot)) {
    return [normalizeVersion({
      at: patch.at,
      n: patch.n,
      device: patch.device,
    })];
  }

  /** @type {Version[]} */
  const versions = [];

  for (const entries of [value.snapshot.records, value.snapshot.tombstones]) {
    if (!isObject(entries)) continue;

    for (const entry of Object.values(entries)) {
      if (isObject(entry) && typeof entry.at === "string") {
        versions.push(normalizeVersion(entry));
      }
    }
  }

  if (isObject(value.snapshot.order)) {
    versions.push(normalizeVersion(value.snapshot.order));
  }

  return versions;
}

/** @param {any} a @param {any} b */
function sameRecord(a, b) {
  try {
    const left = DagCBOR.encode(a);
    const right = DagCBOR.encode(b);
    if (left.length !== right.length) return false;

    for (let index = 0; index < left.length; index++) {
      if (left[index] !== right[index]) return false;
    }

    return true;
  } catch {
    return false;
  }
}

/** @param {string[]} a @param {string[]} b */
function sameOrder(a, b) {
  return a.length === b.length && a.every((id, index) => id === b[index]);
}

/**
 * Diff a new sealed collection against the current state.
 *
 * @param {State} state
 * @param {Record<string, any>} sealed - sealed records by id
 * @param {string[]} order
 * @param {Version} version
 * @returns {DeltaPatch | undefined}
 */
export function deltaPatch(state, sealed, order, version) {
  /** @type {Record<string, any>} */
  const put = {};

  for (const [id, record] of Object.entries(sealed)) {
    if (!sameRecord(state.records[id]?.record, record)) put[id] = record;
  }

  const del = Object.keys(state.records).filter((id) => !(id in sealed));
  const orderChanged = !sameOrder(state.order.value, order);

  if (Object.keys(put).length === 0 && del.length === 0 && !orderChanged) {
    return undefined;
  }

  /** @type {DeltaPatch} */
  const patch = {
    v: 1,
    at: version.at,
    n: version.n,
    device: version.device,
  };
  if (Object.keys(put).length > 0) patch.put = put;
  if (del.length > 0) patch.del = del;
  if (orderChanged) patch.order = order;

  return patch;
}

/**
 * The full-state entry written every `SNAPSHOT_EVERY` pushes so the log stays
 * replayable after old entries are trimmed.
 *
 * @param {State} state
 * @param {Version} version
 * @returns {SnapshotPatch}
 */
export function snapshotPatch(state, version) {
  return {
    v: 1,
    at: version.at,
    n: version.n,
    device: version.device,
    snapshot: {
      records: state.records,
      tombstones: state.tombstones,
      order: state.order,
    },
  };
}
