/**
 * Ephemeral (derived) records are the part of a collection that does not belong
 * in the shared output. They are never written to the selected output,
 * published, exported, or shared with collaborators.
 *
 * The output layer does not store them. Their owner must re-provide them on
 * every load from a source. The source itself may be persistent (the durable
 * records, or a device-local cache); it is the ephemeral record that is not
 * stored:
 *
 * - A generated refiner derives them from other records (e.g. path collections
 *   derive playlists from the library tracks).
 * - A device-local component derives them from its own store (e.g. the
 *   ephemeral cache rebuilds track records from its cached files).
 *
 * "Ephemeral" describes a record's relationship to the shared output, not its
 * device scope. Scope belongs to the source: path-derived records reproduce
 * wherever their source records exist, while cached local records only exist
 * on the device that holds the cache. A URI scheme such as
 * `ephemeral+cache://` identifies a device-local source when one is needed.
 */

/**
 * Whether an item is an ephemeral (derived, non-shared) record.
 *
 * @param {{ ephemeral?: boolean }} item
 * @returns {boolean}
 *
 * @example Flags ephemeral items
 * ```js
 * import { isEphemeral } from "~/common/ephemeral.js";
 *
 * if (!isEphemeral({ ephemeral: true })) throw new Error("expected ephemeral");
 * if (isEphemeral({})) throw new Error("expected durable");
 * ```
 */
export function isEphemeral(item) {
  return Boolean(item.ephemeral);
}

/**
 * The durable subset of a collection: the records that belong in the shared
 * output.
 *
 * @template {{ ephemeral?: boolean }} T
 * @param {T[]} items
 * @returns {T[]}
 *
 * @example Removes ephemeral items
 * ```js
 * import { durable } from "~/common/ephemeral.js";
 *
 * const items = [{ id: "a" }, { id: "b", ephemeral: true }];
 * const kept = durable(items);
 *
 * if (kept.length !== 1) throw new Error("expected one item");
 * if (kept[0].id !== "a") throw new Error("expected the durable item");
 * ```
 *
 * @example Returns an empty list when every item is ephemeral
 * ```js
 * import { durable } from "~/common/ephemeral.js";
 *
 * if (durable([{ ephemeral: true }]).length !== 0) {
 *   throw new Error("expected no durable items");
 * }
 * ```
 */
export function durable(items) {
  return items.filter((item) => !isEphemeral(item));
}
