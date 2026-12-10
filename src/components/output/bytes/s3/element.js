import * as IDB from "idb-keyval";

import { computed, signal } from "~/common/signal.js";
import { BroadcastedOutputElement, outputManager } from "../../common.js";
import { defineElement } from "~/common/element.js";

const STORAGE_PREFIX = "diffuse/output/bytes/s3";

/** How long before a transient remote problem is retried. */
const RETRY_PROBLEM_MS = 30_000;

/**
 * @import {ProxiedActions} from "~/common/worker.d.ts"
 * @import {OutputElement, OutputManager, OutputProblem} from "@specs/components/output/types.d.ts"
 * @import {Bucket} from "@specs/components/input/s3/types.d.ts"
 * @import {S3OutputElement, S3OutputWorkerActions} from "@specs/components/output/bytes/s3/types.d.ts"
 */

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * @implements {OutputElement<Uint8Array | undefined>}
 * @implements {S3OutputElement}
 */
class S3Output extends BroadcastedOutputElement {
  static NAME = "diffuse/output/bytes/s3";
  static WORKER_URL = "components/output/bytes/s3/worker.js";

  #manager;

  constructor() {
    super();

    /** @type {ProxiedActions<S3OutputWorkerActions>} */
    this.proxy = this.workerProxy();

    /** @type {OutputManager<Uint8Array | undefined>} */
    this.#manager = outputManager({
      collaborations: {
        empty: () => undefined,
        get: () => this.#get("collaborations"),
        put: (data) => this.#put("collaborations", data),
      },
      facets: {
        empty: () => undefined,
        get: () => this.#get("facets"),
        put: (data) => this.#put("facets", data),
      },
      init: () => this.whenConnected(),
      playlistItems: {
        empty: () => undefined,
        get: () => this.#get("playlistItems"),
        put: (data) => this.#put("playlistItems", data),
      },
      settings: {
        empty: () => undefined,
        get: () => this.#get("settings"),
        put: (data) => this.#put("settings", data),
      },
      tracks: {
        empty: () => undefined,
        get: () => this.#get("tracks"),
        put: (data) => this.#put("tracks", data),
      },
    });

    this.collaborations = this.#manager.collaborations;
    this.facets = this.#manager.facets;
    this.playlistItems = this.#manager.playlistItems;
    this.settings = this.#manager.settings;
    this.tracks = this.#manager.tracks;
  }

  // SIGNALS

  #isOnline = signal(navigator.onLine);

  // STATE

  #problem = signal(/** @type {OutputProblem | null} */ (null));

  /** @type {ReturnType<typeof setTimeout> | undefined} */
  #retryTimer;

  ready = computed(() => {
    return this.#bucket.value !== undefined &&
      this.#isOnline.value &&
      this.#problem.value?.kind !== "auth" &&
      this.#problem.value?.kind !== "config";
  });

  problem = this.#problem.get;

  // LIFECYCLE

  /**
   * @override
   */
  async connectedCallback() {
    this.replicateSavedData(this.#manager);

    super.connectedCallback();

    /** @type {Bucket | undefined} */
    const stored = await IDB.get(`${STORAGE_PREFIX}/bucket`);
    if (stored) this.#bucket.value = stored;

    globalThis.addEventListener("online", this.#online);
    globalThis.addEventListener("offline", this.#offline);
  }

  /** @override */
  disconnectedCallback() {
    globalThis.removeEventListener("online", this.#online);
    globalThis.removeEventListener("offline", this.#offline);
    this.#clearRetry();
  }

  #offline = () => this.#isOnline.set(false);
  #online = () => {
    this.#isOnline.set(true);

    // A network problem is worth retrying as soon as connectivity returns.
    const problem = this.#problem.value;
    if (
      problem &&
      (problem.kind === "network" || problem.kind === "server" ||
        problem.kind === "rate-limit")
    ) {
      this.#problem.value = null;
      this.#reloadAll();
    }
  };

  // BUCKET

  #bucket = signal(/** @type {Bucket | undefined} */ (undefined));

  bucket = this.#bucket.get;

  /** @returns {Promise<Bucket | undefined>} */
  async getBucket() {
    if (!this.#bucket.value) {
      /** @type {Bucket | undefined} */
      const stored = await IDB.get(`${STORAGE_PREFIX}/bucket`);
      if (stored) this.#bucket.value = stored;
      return stored;
    }

    return this.#bucket.value;
  }

  /**
   * @param {Bucket} bucket
   */
  async setBucket(bucket) {
    this.#bucket.value = bucket;
    this.#setProblem(null);
    await IDB.set(`${STORAGE_PREFIX}/bucket`, bucket);
    this.#reloadAll();
  }

  async unsetBucket() {
    this.#bucket.value = undefined;
    this.#setProblem(null);
    await IDB.del(`${STORAGE_PREFIX}/bucket`);
  }

  // GET & PUT

  /** @param {string} name */
  #get = async (name) => {
    const bucket = await this.getBucket();
    if (!bucket) return undefined;

    const result = await this.proxy.get({ bucket, name: this.#cat(name) });
    if (!result.ok) {
      this.#setProblem(result.problem);
      throw new Error(result.problem.message);
    }

    this.#setProblem(null);
    return result.data;
  };

  /** @param {string} name; @param {any} data */
  #put = async (name, data) => {
    const bucket = await this.getBucket();
    if (!bucket) return undefined;

    const result = await this.proxy.put({ bucket, data, name: this.#cat(name) });
    if (!result.ok) {
      this.#setProblem(result.problem);
      throw new Error(result.problem.message);
    }

    this.#setProblem(null);
  };

  // PROBLEMS

  /** @param {OutputProblem | null} problem */
  #setProblem(problem) {
    this.#problem.value = problem;

    if (
      problem &&
      (problem.kind === "network" || problem.kind === "server" ||
        problem.kind === "rate-limit")
    ) {
      this.#scheduleRetry();
      return;
    }

    this.#clearRetry();
  }

  #scheduleRetry() {
    if (this.#retryTimer !== undefined) return;

    this.#retryTimer = setTimeout(() => {
      this.#retryTimer = undefined;

      if (!this.#isOnline.value) {
        this.#scheduleRetry();
        return;
      }

      this.#problem.value = null;
      this.#reloadAll();
    }, RETRY_PROBLEM_MS);
  }

  #clearRetry() {
    if (this.#retryTimer === undefined) return;

    clearTimeout(this.#retryTimer);
    this.#retryTimer = undefined;
  }

  #reloadAll() {
    for (
      const collection of [
        this.collaborations,
        this.facets,
        this.playlistItems,
        this.settings,
        this.tracks,
      ]
    ) {
      void collection.reload().catch(() => {});
    }
  }

  // 🛠️

  /** @param {string} name */
  #cat(name) {
    const ns = this.namespace;
    return `${ns?.length ? ns + "/" : ""}${name}`;
  }
}

export default S3Output;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = S3Output;
export const NAME = "dob-s3";

defineElement(NAME, S3Output);
