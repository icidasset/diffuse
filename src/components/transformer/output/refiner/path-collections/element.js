import { computed, signal } from "~/common/signal.js";
import { OutputTransformer } from "../../base.js";
import { defineElement } from "~/common/element.js";
import * as URI from "fast-uri";
import { isEphemeral } from "~/common/ephemeral.js";

/**
 * @import {PlaylistItem, Track} from "~/definitions/types.d.ts"
 */

////////////////////////////////////////////
// CONSTANTS
////////////////////////////////////////////

// Id prefix of the ephemeral items this transformer generates. Items with
// an id starting with this prefix are excluded from storage on save.
const ID_PREFIX = "path-collections";

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Generates a playlist per path segment from the durable library tracks.
 *
 * Playlists only take their name from real folder structure. Ephemeral tracks
 * are skipped (they are device-local records, e.g. files in the ephemeral
 * cache), as are Firkin blob URIs: `firkin://<host>/blob/<cid>[/<name>]` is a
 * flat, content-addressed namespace rather than folders.
 *
 * This is a derived source: the items are computed on every read and never
 * stored. Removing the transformer removes its playlists.
 *
 * @extends {OutputTransformer}
 */
class PathCollectionsTransformer extends OutputTransformer {
  static NAME = "diffuse/transformer/output/refiner/path-collections";

  /**
   * @override
   */
  static observedAttributes = ["output-selector", "path-part"];

  /** 1-based path part of each track's URI to group playlists by. Defaults to 1. */
  #pathPart = signal(1);

  constructor() {
    super();

    const base = this.base();

    const ephemeralItems = computed(() => {
      const col = base.tracks.collection();
      return createEphemeralItems(
        col.state === "loaded" ? col.data : [],
        this.#pathPart.get(),
      );
    });

    this.facets = base.facets;
    this.collaborations = base.collaborations;
    this.settings = base.settings;
    this.playlistItems = {
      ...base.playlistItems,
      collection: computed(() => {
        const col = base.playlistItems.collection();
        if (col.state !== "loaded") return col;
        return { state: "loaded", data: [...col.data, ...ephemeralItems()] };
      }),
      /** @type {(typeof base.playlistItems.save)} */
      save: async (items) => {
        await base.playlistItems.save(
          (items || []).filter((p) => !p.id.startsWith(`${ID_PREFIX}/`)),
        );
      },
    };
    this.tracks = base.tracks;

    this.ready = base.ready;
  }

  /**
   * @override
   * @param {string} name
   * @param {string} oldValue
   * @param {string} newValue
   */
  attributeChangedCallback(name, oldValue, newValue) {
    super.attributeChangedCallback(name, oldValue, newValue);

    if (name === "path-part") this.#pathPart.set(parsePathPart(newValue));
  }
}

/**
 * One ephemeral playlist item per durable track: the playlist is named after
 * the track's nth path part, and the item matches exactly that track
 * (criteria only support exact equality). Grouping the items by their
 * `playlist` name (see `Playlist.gather`) then yields one playlist per path
 * part containing all of its tracks.
 *
 * @param {Track[]} tracks
 * @param {number} pathPart
 * @returns {PlaylistItem[]}
 */
function createEphemeralItems(tracks, pathPart) {
  /** @type {PlaylistItem[]} */
  const items = [];

  tracks.forEach((track) => {
    // Ephemeral tracks are device-local records (e.g. files in the cache);
    // they have no shared folder structure to derive a playlist from.
    if (isEphemeral(track)) return;

    const segment = pathSegment(track.uri, pathPart);
    if (!segment) return;

    items.push({
      $type: "sh.diffuse.output.playlistItem",
      id: `${ID_PREFIX}/${track.id}`,
      playlist: segment,
      criteria: [{ field: "uri", value: /** @type {any} */ (track.uri) }],
      ephemeral: true,
    });
  });

  return items;
}

/**
 * @param {string} uri
 * @param {number} pathPart
 * @returns {string | undefined}
 */
function pathSegment(uri, pathPart) {
  try {
    // Parse with `fast-uri`, not `new URL`: browsers don't parse an authority
    // for non-special schemes like `firkin:` or `s3:`, which would put the
    // host (and any userinfo) in the path.
    const parsed = URI.parse(uri);
    if (!parsed.scheme) return undefined;

    // Firkin files live in a flat, content-addressed blob namespace
    // (`firkin://<host>/blob/<cid>[/<name>]`). Every segment there is internal,
    // so there is no folder structure to derive a playlist from.
    if (parsed.scheme === "firkin" && parsed.path?.startsWith("/blob/")) {
      return undefined;
    }

    const segment = (parsed.path ?? "").split("/").filter(Boolean)[
      pathPart - 1
    ];

    if (!segment) return undefined;

    try {
      return decodeURIComponent(segment);
    } catch {
      return segment;
    }
  } catch {
    return undefined;
  }
}

/**
 * @param {string | null} value
 * @returns {number}
 */
function parsePathPart(value) {
  const parsed = Number.parseInt(value ?? "", 10);
  return Number.isNaN(parsed) || parsed < 1 ? 1 : parsed;
}

export default PathCollectionsTransformer;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = PathCollectionsTransformer;
export const NAME = "dtor-path-collections";

defineElement(NAME, CLASS);
