import {
  BroadcastableDiffuseElement,
  defineElement,
} from "~/common/element.js";
import { signal } from "~/common/signal.js";

/**
 * @import {Notification, NotificationInput} from "@specs/components/engine/notifications/types.d.ts"
 */

////////////////////////////////////////////
// CONSTANTS
////////////////////////////////////////////

const MAX_NOTIFICATIONS = 20;

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Holds the notifications shown by the notifications prelude. Notifications are
 * keyed by id, so adding the same id again updates the existing entry instead
 * of stacking duplicates (which matters when multiple tabs add the same
 * condition).
 */
class NotificationsEngine extends BroadcastableDiffuseElement {
  static NAME = "diffuse/engine/notifications";

  // SIGNALS

  #items = signal(/** @type {Notification[]} */ ([]));

  notifications = this.#items.get;

  /** @type {Map<string, ReturnType<typeof setTimeout>>} */
  #timers = new Map();

  /** Whether the visibility listeners are attached. */
  #listening = false;

  // LIFECYCLE

  /** @override */
  connectedCallback() {
    // Broadcast if needed
    if (this.hasAttribute("group")) {
      const actions = this.broadcast(this.identifier, {
        add: { strategy: "replicate", fn: this.#add },
        dismiss: { strategy: "replicate", fn: this.#dismiss },
        clear: { strategy: "replicate", fn: this.#clear },
      });

      if (actions) {
        this.add = actions.add;
        this.dismiss = actions.dismiss;
        this.clear = actions.clear;
      }
    }

    super.connectedCallback();

    if (!this.#listening) {
      this.#listening = true;
      document.addEventListener(
        "visibilitychange",
        this.#handleVisibilityChange,
      );
      window.addEventListener("pageshow", this.#handleVisibilityChange);
    }
  }

  /** @override */
  disconnectedCallback() {
    if (this.#listening) {
      this.#listening = false;
      document.removeEventListener(
        "visibilitychange",
        this.#handleVisibilityChange,
      );
      window.removeEventListener("pageshow", this.#handleVisibilityChange);
    }

    this.#clearTimers();
    super.disconnectedCallback();
  }

  // ACTIONS

  /** @param {NotificationInput} notification */
  add = (notification) => this.#add(notification);

  /** @param {string} id */
  dismiss = (id) => this.#dismiss(id);

  clear = () => this.#clear();

  // PRIVATE

  /** @param {NotificationInput} notification */
  #add(notification) {
    const id = notification.id ?? crypto.randomUUID();
    const item = /** @type {Notification} */ ({
      ...notification,
      id,
      createdAt: notification.createdAt ?? Date.now(),
    });

    const current = this.#items.value;
    const existing = current.find((n) => n.id === id);

    if (existing && sameNotification(existing, item)) return;

    this.#clearTimer(id);

    this.#items.value = [
      item,
      ...current.filter((n) => n.id !== id),
    ].slice(0, MAX_NOTIFICATIONS);

    if (item.timeout != null && item.timeout > 0) {
      // Every tab schedules its own timer, but all of them aim for the same
      // instant, so a replicated notification disappears together.
      const remaining = Math.max(0, item.createdAt + item.timeout - Date.now());

      this.#scheduleDismiss(id, remaining);
    }
  }

  /** @param {string} id */
  #dismiss(id) {
    this.#clearTimer(id);

    const current = this.#items.value;
    if (!current.some((n) => n.id === id)) return;

    this.#items.value = current.filter((n) => n.id !== id);
  }

  #clear() {
    this.#clearTimers();

    if (this.#items.value.length === 0) return;
    this.#items.value = [];
  }

  /** @param {string} id */
  #clearTimer(id) {
    const timer = this.#timers.get(id);
    if (timer === undefined) return;

    clearTimeout(timer);
    this.#timers.delete(id);
  }

  #clearTimers() {
    for (const timer of this.#timers.values()) clearTimeout(timer);
    this.#timers.clear();
  }

  /**
   * @param {string} id
   * @param {number} delay
   */
  #scheduleDismiss(id, delay) {
    this.#clearTimer(id);

    this.#timers.set(
      id,
      setTimeout(() => {
        this.#timers.delete(id);
        this.#dismiss(id);
      }, delay),
    );
  }

  /**
   * Background tabs throttle timers, so a timer scheduled before the tab was
   * hidden can fire late. Re-anchor every pending timer to wall-clock time when
   * the document becomes visible again, and dismiss anything already expired.
   */
  #handleVisibilityChange = () => {
    if (document.visibilityState !== "visible") return;

    const now = Date.now();

    for (const item of this.#items.value) {
      if (item.timeout == null || item.timeout <= 0) continue;

      const remaining = item.createdAt + item.timeout - now;

      if (remaining <= 0) {
        this.#dismiss(item.id);
      } else {
        this.#scheduleDismiss(item.id, remaining);
      }
    }
  };
}

/**
 * @param {Notification} a
 * @param {Notification} b
 */
function sameNotification(a, b) {
  return a.id === b.id &&
    a.kind === b.kind &&
    a.title === b.title &&
    a.message === b.message &&
    a.dismissible === b.dismissible &&
    a.timeout === b.timeout &&
    a.action?.label === b.action?.label &&
    a.action?.href === b.action?.href;
}

export default NotificationsEngine;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = NotificationsEngine;
export const NAME = "de-notifications";

defineElement(NAME, CLASS);
