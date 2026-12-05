import { DiffuseElement, defineElement, query } from "~/common/element.js";

/**
 * @import {ScrobbleStatus} from "@specs/components/supplement/types.d.ts"
 */

////////////////////////////////////////////
// CONSTANTS
////////////////////////////////////////////

/** User-facing names for the bundled scrobblers, keyed by their element NAME. */
/** @type {Record<string, string>} */
const LABELS = {
  "diffuse/supplement/last.fm": "Last.fm",
  "diffuse/supplement/listenbrainz": "ListenBrainz",
  "diffuse/supplement/rocksky": "Rocksky",
  "diffuse/supplement/teal.fm": "Teal.fm",
};

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Turns scrobbler auth states into notifications. A scrobbler only produces a
 * notification when it reports `reauth-required`, so users who never signed in
 * (or who signed out on purpose) aren't nagged.
 */
class ScrobblingNotificationsOrchestrator extends DiffuseElement {
  static NAME = "diffuse/orchestrator/notifications/scrobbling";

  /** @type {import("~/components/configurator/scrobbles/element.js").CLASS | undefined} */
  configurator;

  /** @type {import("~/components/engine/notifications/element.js").CLASS | undefined} */
  notifications;

  /** Ids of the reauth notifications currently managed by this orchestrator. */
  #known = new Set();

  // LIFECYCLE

  /** @override */
  async connectedCallback() {
    super.connectedCallback();

    /** @type {import("~/components/configurator/scrobbles/element.js").CLASS} */
    this.configurator = query(this, "scrobble-selector");

    /** @type {import("~/components/engine/notifications/element.js").CLASS} */
    this.notifications = query(this, "notifications-selector");

    await Promise.all([
      customElements.whenDefined(this.configurator.localName),
      customElements.whenDefined(this.notifications.localName),
    ]);

    this.effect(() => this.#sync());
  }

  // SYNC

  #sync() {
    const configurator = this.configurator;
    const notifications = this.notifications;

    if (!configurator || !notifications) return;

    // Re-run whenever a scrobbler is added to or removed from the configurator.
    configurator.revision();

    /** @type {Set<string>} */
    const seen = new Set();

    for (const scrobbler of configurator.scrobblers()) {
      const { NAME = scrobbler.localName } = /** @type {{ NAME?: string }} */ (
        /** @type {unknown} */ (scrobbler.constructor)
      );
      const folder = NAME.split("/").pop() ?? NAME;
      const id = `scrobble:${folder}:reauth`;
      seen.add(id);

      const status = /** @type {ScrobbleStatus | undefined} */ (
        "status" in scrobbler && typeof scrobbler.status === "function"
          ? scrobbler.status()
          : undefined
      );

      if (status === "reauth-required") {
        const label = LABELS[NAME] ?? NAME;

        notifications.add({
          id,
          kind: "warning",
          title: `Reconnect ${label}`,
          message:
            `${label} isn't connected, so scrobbles aren't being sent. Reconnect to keep tracking your plays.`,
          action: {
            label: "Reconnect",
            href: `l/?path=${
              encodeURIComponent(`facets/misc/scrobble/${folder}/index.tile`)
            }`,
          },
        });
      } else {
        notifications.dismiss(id);
      }
    }

    // Drop notifications for scrobblers that are no longer present.
    for (const id of this.#known) {
      if (!seen.has(id)) notifications.dismiss(id);
    }

    this.#known = seen;
  }
}

export default ScrobblingNotificationsOrchestrator;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ScrobblingNotificationsOrchestrator;
export const NAME = "do-notifications-scrobbling";

defineElement(NAME, CLASS);
