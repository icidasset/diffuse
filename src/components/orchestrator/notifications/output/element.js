import { DiffuseElement, defineElement, query } from "~/common/element.js";
import { signal } from "~/common/signal.js";

/**
 * @import {OutputElement} from "@specs/components/output/types.d.ts"
 * @import {Signal} from "~/common/signal.d.ts"
 */

////////////////////////////////////////////
// CONSTANTS
////////////////////////////////////////////

/**
 * How long a selected output may stay not-ready before it is reported.
 *
 * Outputs keep working from their local store while a connection check or a
 * first sync is in flight, so a notification is only useful once the output
 * has had a fair chance to finish starting. Explicit problems (an expired
 * session, a missing key) are reported immediately.
 */
const PROBLEM_DELAY_MS = 30_000;

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Turns the selected output's connection state into notifications.
 *
 * The output configurator never deselects an output that cannot reach its
 * server: every output has an offline-capable local store, so the user's
 * choice and cached data stay available. This orchestrator tells the user
 * when syncing stopped and which connect page fixes it.
 */
class OutputNotificationsOrchestrator extends DiffuseElement {
  static NAME = "diffuse/orchestrator/notifications/output";

  /** @type {import("~/components/configurator/output/element.js").CLASS | undefined} */
  configurator;

  /** @type {import("~/components/engine/notifications/element.js").CLASS | undefined} */
  notifications;

  /** @type {Signal<boolean>} */
  #isOnline = signal(navigator.onLine);

  /** @type {ReturnType<typeof setTimeout> | undefined} */
  #timer;

  /** Output id the pending timer belongs to. */
  /** @type {string | undefined} */
  #timerId;

  /** Output id, title and message of the notification currently shown. */
  /** @type {string | undefined} */
  #notifiedId;
  /** @type {string | undefined} */
  #notifiedTitle;
  /** @type {string | undefined} */
  #notifiedMessage;

  #handleOnline = () => this.#isOnline.value = true;
  #handleOffline = () => this.#isOnline.value = false;

  // LIFECYCLE

  /** @override */
  async connectedCallback() {
    super.connectedCallback();

    /** @type {import("~/components/configurator/output/element.js").CLASS} */
    this.configurator = query(this, "configurator-selector");

    /** @type {import("~/components/engine/notifications/element.js").CLASS} */
    this.notifications = query(this, "notifications-selector");

    await Promise.all([
      customElements.whenDefined(this.configurator.localName),
      customElements.whenDefined(this.notifications.localName),
    ]);

    // The element may have been detached while the definitions were pending.
    if (!this.isConnected) return;

    globalThis.addEventListener("online", this.#handleOnline);
    globalThis.addEventListener("offline", this.#handleOffline);

    this.effect(() => this.#sync());
  }

  /** @override */
  disconnectedCallback() {
    globalThis.removeEventListener("online", this.#handleOnline);
    globalThis.removeEventListener("offline", this.#handleOffline);

    this.#clearTimer();

    super.disconnectedCallback();
  }

  // SYNC

  #sync() {
    const configurator = this.configurator;
    const notifications = this.notifications;
    if (!configurator || !notifications) return;

    const selected = configurator.selected();
    const defaultId = configurator.getAttribute("default");
    const online = this.#isOnline.value;

    if (!selected || (defaultId && selected.id === defaultId) || !online) {
      this.#clearTimer();
      this.#dismissNotified();
      return;
    }

    const problem = selected.problem?.() ?? null;
    const ready = selected.ready?.() ?? true;

    if (ready && !problem) {
      this.#clearTimer();
      this.#dismissNotified();
      return;
    }

    if (problem) {
      this.#clearTimer();
      this.#notifyProblem(selected, problem);
      return;
    }

    // Not ready, but no explicit reason: give the output time to finish its
    // first connection check or local-cache load before reporting it.
    if (this.#notifiedId === selected.id) {
      // The explicit reason cleared but the output is still not ready. Keep
      // the notification accurate without re-adding one the user dismissed.
      this.#notify(selected);
      return;
    }

    if (this.#timerId === selected.id) return;

    this.#clearTimer();
    this.#timerId = selected.id;

    this.#timer = setTimeout(() => {
      this.#timer = undefined;
      this.#timerId = undefined;

      const current = configurator.selected();
      if (!current || current.id !== selected.id) return;
      if (!this.#isOnline.value) return;
      if (current.ready?.() ?? true) return;

      this.#notify(current);
    }, this.#delay);
  }

  /**
   * @param {OutputElement} output
   */
  #notify(output) {
    const label = output.getAttribute("label") ?? output.id;
    const connect = output.getAttribute("connect");

    this.#show(
      output,
      `Reconnect ${label}`,
      `${label} can't reach its server right now. Your library is saved locally and will sync when it reconnects.`,
      "warning",
      connect
        ? {
          label: "Reconnect",
          href: `l/?path=${encodeURIComponent(connect)}`,
        }
        : undefined,
    );
  }

  /**
   * @param {OutputElement} output
   * @param {import("@specs/components/output/types.d.ts").OutputProblem} problem
   */
  #notifyProblem(output, problem) {
    const label = output.getAttribute("label") ?? output.id;
    const connect = output.getAttribute("connect");
    const needsAction = problem.kind === "auth" ||
      problem.kind === "config" ||
      problem.kind === "quota" ||
      problem.kind === "other";

    this.#show(
      output,
      needsAction ? `Reconnect ${label}` : `${label} sync paused`,
      problem.message,
      problem.kind === "quota" ? "error" : "warning",
      needsAction && connect
        ? {
          label: "Reconnect",
          href: `l/?path=${encodeURIComponent(connect)}`,
        }
        : undefined,
    );
  }

  /**
   * @param {OutputElement} output
   * @param {string} title
   * @param {string} message
   * @param {import("@specs/components/engine/notifications/types.d.ts").NotificationKind} kind
   * @param {{ label: string; href: string } | undefined} action
   */
  #show(output, title, message, kind, action) {
    // A dismissed notification stays dismissed until the condition changes.
    if (
      this.#notifiedId === output.id &&
      this.#notifiedTitle === title &&
      this.#notifiedMessage === message
    ) {
      return;
    }

    this.notifications?.add({
      id: `output:${output.id}:connection`,
      kind,
      title,
      message,
      action,
    });

    this.#notifiedId = output.id;
    this.#notifiedTitle = title;
    this.#notifiedMessage = message;
  }

  #dismissNotified() {
    if (this.#notifiedId === undefined) return;

    this.notifications?.dismiss(`output:${this.#notifiedId}:connection`);
    this.#notifiedId = undefined;
    this.#notifiedTitle = undefined;
    this.#notifiedMessage = undefined;
  }

  #clearTimer() {
    if (this.#timer === undefined) return;

    clearTimeout(this.#timer);
    this.#timer = undefined;
    this.#timerId = undefined;
  }

  /** The startup grace before a silent not-ready output is reported. */
  get #delay() {
    const raw = this.getAttribute("notify-after");
    if (!raw) return PROBLEM_DELAY_MS;

    const parsed = Number(raw);

    return Number.isFinite(parsed) && parsed >= 0 ? parsed : PROBLEM_DELAY_MS;
  }
}

export default OutputNotificationsOrchestrator;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = OutputNotificationsOrchestrator;
export const NAME = "do-notifications-output";

defineElement(NAME, CLASS);
