import { durable, isEphemeral } from "~/common/ephemeral.js";
import { loadCachedTracks } from "~/components/input/ephemeral-cache/tracks.js";
import { computed, signal } from "~/common/signal.js";
import { OutputTransformer } from "../../base.js";
import { defineElement } from "~/common/element.js";

/**
 * Channel used to share the in-memory ephemeral collections between grouped
 * instances.
 */
const BROADCAST_CHANNEL =
  "diffuse/transformer/output/refiner/default/ephemeral";

/**
 * @import { OutputManagerDeputy } from "@specs/components/output/types.d.ts"
 * @import { Collaboration, Facet, PlaylistItem, Setting, Track } from "~/definitions/types.d.ts"
 */

/**
 * @extends {OutputTransformer}
 */
class DefaultOutputRefinerTransformer extends OutputTransformer {
  constructor() {
    super();

    const base = this.base();

    // Cached local files are ephemeral (derived) tracks whose records are not
    // stored. The ephemeral-cache component owns how they are rebuilt; this
    // refiner just merges the ones it re-provides.
    void this.#restoreCachedTracks();

    /** @type {OutputManagerDeputy} */
    const manager = {
      collaborations: base.collaborations,
      facets: {
        ...base.facets,
        collection: computed(() => {
          const col = base.facets.collection();
          if (col.state !== "loaded") return col;
          return { state: "loaded", data: col.data };
        }),
      },
      playlistItems: {
        ...base.playlistItems,
        collection: computed(() => {
          const col = base.playlistItems.collection();
          if (col.state !== "loaded") return col;
          return {
            state: "loaded",
            data: [...asArray(col.data), ...this.#ephemeralPlaylistItems.get()],
          };
        }),
        save: async (newPlaylists) => {
          this.#ephemeralPlaylistItems.set(newPlaylists.filter(isEphemeral));

          await base.playlistItems.save(durable(newPlaylists));
        },
      },
      tracks: {
        ...base.tracks,
        collection: computed(() => {
          const col = base.tracks.collection();
          if (col.state !== "loaded") return col;
          if (!this.#tracksReady.get()) return { state: "loading" };
          return {
            state: "loaded",
            data: [...asArray(col.data), ...this.#ephemeralTracks.get()],
          };
        }),
        save: async (newTracks) => {
          // Wait for the cache read before replacing the set, so a save racing
          // startup cannot drop the restored tracks.
          await this.#tracksRestored.promise;

          this.#ephemeralTracks.set(newTracks.filter(isEphemeral));

          await base.tracks.save(durable(newTracks));
        },
      },

      settings: base.settings,

      // Other
      ready: base.ready,
    };

    // Assign manager properties to class
    this.collaborations = manager.collaborations;
    this.facets = manager.facets;
    this.playlistItems = manager.playlistItems;
    this.settings = manager.settings;
    this.tracks = manager.tracks;
    this.ready = manager.ready;
  }

  // SIGNALS

  #ephemeralPlaylistItems = signal(/** @type {PlaylistItem[]} */ ([]));
  #ephemeralTracks = signal(/** @type {Track[]} */ ([]));
  #tracksReady = signal(false);
  #tracksRestored = /** @type {PromiseWithResolvers<void>} */ (
    Promise.withResolvers()
  );

  // RESTORATION

  /**
   * Ask the ephemeral-cache component for the tracks of the local files it
   * still holds. The component owns the storage format and the record shape.
   */
  async #restoreCachedTracks() {
    try {
      const tracks = await loadCachedTracks();
      if (tracks.length) this.#ephemeralTracks.set(tracks);
    } catch (err) {
      console.warn("Could not restore cached ephemeral tracks:", err);
    } finally {
      this.#tracksReady.value = true;
      this.#tracksRestored.resolve();
    }
  }

  // LIFECYCLE

  /** @override */
  connectedCallback() {
    if (this.hasAttribute("group")) {
      const actions = this.broadcast(BROADCAST_CHANNEL, {
        getEphemeralPlaylistItems: {
          strategy: "leaderOnly",
          fn: this.#ephemeralPlaylistItems.get,
        },
        setEphemeralPlaylistItems: {
          strategy: "replicate",
          fn: this.#ephemeralPlaylistItems.set,
        },
        getEphemeralTracks: {
          strategy: "leaderOnly",
          fn: this.#ephemeralTracks.get,
        },
        setEphemeralTracks: {
          strategy: "replicate",
          fn: this.#ephemeralTracks.set,
        },
      });

      if (actions) {
        this.#ephemeralPlaylistItems.set = actions.setEphemeralPlaylistItems;
        this.#ephemeralTracks.set = actions.setEphemeralTracks;

        actions.getEphemeralPlaylistItems().then((items) => {
          this.#ephemeralPlaylistItems.value = items;
        });

        actions.getEphemeralTracks().then((tracks) => {
          this.#ephemeralTracks.value = tracks;
        });
      }
    }

    super.connectedCallback();
  }
}

export default DefaultOutputRefinerTransformer;

////////////////////////////////////////////
// HELPERS
////////////////////////////////////////////

/**
 * A backing output that has never been written reports `loaded` with
 * `undefined` data. Treat that as an empty collection.
 *
 * @template T
 * @param {T[] | undefined} data
 * @returns {T[]}
 */
function asArray(data) {
  return Array.isArray(data) ? data : [];
}

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = DefaultOutputRefinerTransformer;
export const NAME = "dtor-default";

defineElement(NAME, CLASS);
