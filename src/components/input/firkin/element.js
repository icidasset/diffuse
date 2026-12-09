import { defineElement, DiffuseElement } from "~/common/element.js";
import { signal } from "~/common/signal.js";
import {
  parseBlobURI,
  parseSourceURI,
  SCHEME,
} from "~/common/firkin/files.js";

/**
 * @import {Source} from "@specs/components/input/types.d.ts"
 */

/**
 * @import {InputActions, InputSchemeProvider} from "@specs/components/input/types.d.ts"
 * @import {ProxiedActions} from "~/common/worker.d.ts"
 * @import {Track} from "~/definitions/types.d.ts"
 */

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Audio source for Firkin account files and generic CID-addressed blobs.
 *
 * Account files are listed from the account's file registry using the shared
 * Firkin session, but their tracks are addressed by CID
 * (`firkin://<host>/blob/<cid>/<name>`), so any space member can play them
 * without the owner's session when the instance serves RASL. Generic blobs
 * also resolve anonymously via RASL by default; a `?token=` query parameter
 * opts into an authenticated read.
 *
 * The worker reads the shared Firkin session from IndexedDB, so listing,
 * upload and delete only need the Connect / Firkin page to have been used
 * once.
 *
 * @implements {ProxiedActions<InputActions>}
 * @implements {InputSchemeProvider}
 */
class FirkinInput extends DiffuseElement {
  static NAME = "diffuse/input/firkin";
  static WORKER_URL = "components/input/firkin/worker.js";

  SCHEME = SCHEME;

  /** The host-addressed source for this device's signed-in account. */
  #source = signal(/** @type {string | null} */ (null));
  source = this.#source.get;

  #sourceRequested = false;

  /** @type {() => Promise<string | null>} */
  #sourceUriAction;

  constructor() {
    super();

    /** @type {ProxiedActions<InputActions>} */
    const proxy = this.workerProxy();

    this.#sourceUriAction = /** @type {() => Promise<string | null>} */ (
      /** @type {any} */ (proxy).sourceUri
    );

    this.artwork = proxy.artwork;
    this.consult = proxy.consult;
    this.detach = proxy.detach;
    this.groupConsult = proxy.groupConsult;
    this.list = proxy.list;
    this.resolve = proxy.resolve;
  }

  // LIFECYCLE

  /**
   * Fetch the account source on the first listing, not on every page that
   * mounts the input bundle (the worker is otherwise lazy).
   */
  #ensureSource() {
    if (this.#sourceRequested) return;
    this.#sourceRequested = true;

    void this.#sourceUriAction()
      .then((uri) => {
        this.#source.value = uri ?? null;
      })
      .catch(() => {});
  }

  // 🛠️

  /**
   * @param {Track[]} tracks
   * @returns {Source[]}
   */
  sources(tracks) {
    this.#ensureSource();

    const account = this.source();

    /** @type {Map<string, Source>} */
    const sources = new Map();

    for (const track of tracks) {
      const source = parseSourceURI(track.uri);
      if (source) {
        const uri = `${SCHEME}://${source.host}`;
        const canSync = account === null
          ? track.kind === "placeholder"
          : account === uri;

        if (!sources.has(uri)) {
          sources.set(uri, {
            label: account === uri ? "File manager" : `Firkin (${source.host})`,
            uri,
            canSync,
          });
        } else if (canSync) {
          const existing = sources.get(uri);
          if (existing) {
            existing.canSync = true;
            existing.label = "File manager";
          }
        }
        continue;
      }

      const blob = parseBlobURI(track.uri);
      if (!blob) continue;

      const uri = `${SCHEME}://${blob.host}`;
      if (sources.has(uri)) continue;

      const isAccount = account === uri;
      sources.set(uri, {
        label: isAccount ? "File manager" : `Firkin (${blob.host})`,
        uri,
        canSync: isAccount,
      });
    }

    // Keep the account source available even before its first file exists.
    if (account && !sources.has(account)) {
      sources.set(account, {
        label: "File manager",
        uri: account,
        canSync: true,
      });
    }

    const list = [...sources.values()];
    list.sort(
      (a, b) => Number(b.canSync === true) - Number(a.canSync === true),
    );
    return list;
  }
}

export default FirkinInput;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = FirkinInput;
export const NAME = "di-firkin";

defineElement(NAME, CLASS);
