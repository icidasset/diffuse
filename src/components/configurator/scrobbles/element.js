import { defineElement, DiffuseElement } from "~/common/element.js";
import { signal } from "~/common/signal.js";

/**
 * @import {Track} from "~/definitions/types.d.ts"
 * @import {ScrobbleActions, ScrobbleElement} from "@specs/components/supplement/types.d.ts"
 */

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * @implements {ScrobbleActions}
 */
class ScrobblesConfigurator extends DiffuseElement {
  static NAME = "diffuse/configurator/scrobbles";

  // SIGNALS

  #revision = signal(0);

  /** Bumped whenever a scrobbler is added to or removed from the configurator. */
  revision = this.#revision.get;

  /** @type {MutationObserver | null} */
  #observer = null;

  // LIFECYCLE

  /** @override */
  connectedCallback() {
    super.connectedCallback();

    if (this.#observer) return;

    this.#observer = new MutationObserver(() => this.#revision.value++);
    this.#observer.observe(this.root(), { childList: true });
  }

  /** @override */
  disconnectedCallback() {
    this.#observer?.disconnect();
    this.#observer = null;

    super.disconnectedCallback();
  }

  // SCROBBLE ACTIONS

  /**
   * @param {Track} track
   */
  async nowPlaying(track) {
    return await Promise.all(
      this.#activeScrobblers().map((s) => s.nowPlaying(track)),
    );
  }

  /**
   * @param {Track} track
   * @param {number} startedAt Unix timestamp in milliseconds
   * @param {{ duration?: number }} [options] duration in milliseconds
   */
  async scrobble(track, startedAt, options) {
    return await Promise.all(
      this.#activeScrobblers().map((s) => s.scrobble(track, startedAt, options)),
    );
  }

  // MISC

  /**
   * All child scrobble elements, regardless of authentication state.
   *
   * @returns {ScrobbleElement[]}
   */
  scrobblers() {
    return Array.from(this.root().children).flatMap((el) => {
      if (!("isAuthenticated" in el && "nowPlaying" in el)) return [];
      return [/** @type {ScrobbleElement} */ (/** @type {unknown} */ (el))];
    });
  }

  /**
   * Child scrobble elements that are currently authenticated.
   *
   * @returns {ScrobbleElement[]}
   */
  #activeScrobblers() {
    return this.scrobblers().filter((s) => s.isAuthenticated());
  }
}

export default ScrobblesConfigurator;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ScrobblesConfigurator;
export const NAME = "dc-scrobbles";

defineElement(NAME, CLASS);
