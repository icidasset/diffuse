import { html, nothing, render } from "lit-html";
import { repeat } from "lit-html/directives/repeat.js";

import foundation from "~/common/foundation.js";
import { effect } from "~/common/signal.js";

/**
 * @import {Notification} from "@specs/components/engine/notifications/types.d.ts"
 */

////////////////////////////////////////////
// SETUP
////////////////////////////////////////////

const container = /** @type {HTMLElement} */ (
  document.querySelector("[data-notifications]")
);

if (!container) throw new Error("notifications container not found");

const engine = await foundation.engine.notifications();

// Creates the scrobbles configurator and the orchestrator that watches it.
await foundation.orchestrator.notifications.scrobbling();

// Keep the selected userdata output selected when it can't reach its server;
// tell the user what to reconnect instead.
await foundation.orchestrator.notifications.output();

await customElements.whenDefined(engine.localName);

////////////////////////////////////////////
// ICONS
////////////////////////////////////////////

/** @param {Notification["kind"]} kind */
function notificationIcon(kind) {
  let svg;

  switch (kind) {
    case "success":
      svg = html`
        <svg
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          stroke-width="1.8"
          stroke-linecap="round"
          stroke-linejoin="round"
        >
          <circle cx="12" cy="12" r="9" />
          <path d="m8 12 2.5 2.5L16 9" />
        </svg>
      `;
      break;
    case "warning":
      svg = html`
        <svg
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          stroke-width="1.8"
          stroke-linecap="round"
          stroke-linejoin="round"
        >
          <path
            d="M10.3 3.9 2.1 18a2 2 0 0 0 1.7 3h16.4a2 2 0 0 0 1.7-3L13.7 3.9a2 2 0 0 0-3.4 0Z"
          />
          <path d="M12 9v4M12 17h.01" />
        </svg>
      `;
      break;
    case "error":
      svg = html`
        <svg
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          stroke-width="1.8"
          stroke-linecap="round"
          stroke-linejoin="round"
        >
          <circle cx="12" cy="12" r="9" />
          <path d="m9 9 6 6M15 9l-6 6" />
        </svg>
      `;
      break;
    default:
      svg = html`
        <svg
          viewBox="0 0 24 24"
          fill="none"
          stroke="currentColor"
          stroke-width="1.8"
          stroke-linecap="round"
          stroke-linejoin="round"
        >
          <circle cx="12" cy="12" r="9" />
          <path d="M12 11v5M12 8h.01" />
        </svg>
      `;
  }

  return html`
    <span class="notification__icon" aria-hidden="true">${svg}</span>
  `;
}

////////////////////////////////////////////
// TEMPLATE
////////////////////////////////////////////

/** @param {Notification} notification */
function notificationTemplate(notification) {
  const timeout = notification.timeout ?? 0;

  return html`
    <div
      class="notification notification--${notification.kind}"
      role="${notification.kind === "error" ? "alert" : "status"}"
    >
      ${notificationIcon(notification.kind)}

      <div class="notification__content">
        ${notification.title
          ? html`
            <strong class="notification__title">${notification.title}</strong>
          `
          : nothing}
        <span class="notification__message">${notification.message}</span>
        ${notification.action
          ? html`
            <a
              class="notification__action"
              href="${notification.action.href}"
            >
              ${notification.action.label}
              <svg
                viewBox="0 0 24 24"
                fill="none"
                stroke="currentColor"
                stroke-width="2"
                stroke-linecap="round"
                stroke-linejoin="round"
                aria-hidden="true"
              >
                <path d="M5 12h14M13 6l6 6-6 6" />
              </svg>
            </a>
          `
          : nothing}
      </div>

      ${notification.dismissible === false
        ? nothing
        : html`
          <button
            class="notification__dismiss"
            type="button"
            title="Dismiss"
            aria-label="Dismiss"
            @click="${() => engine.dismiss(notification.id)}"
          >
            <svg
              viewBox="0 0 24 24"
              fill="none"
              stroke="currentColor"
              stroke-width="2"
              stroke-linecap="round"
              aria-hidden="true"
            >
              <path d="M6 6l12 12M18 6 6 18" />
            </svg>
          </button>
        `}

      ${timeout > 0
        ? html`
          <span
            class="notification__progress"
            data-created-at="${notification.createdAt}"
            data-timeout="${timeout}"
            style="--notification-timeout: ${timeout}ms"
          ></span>
        `
        : nothing}
    </div>
  `;
}

////////////////////////////////////////////
// REACTIVE UI
////////////////////////////////////////////

/**
 * Position every progress animation from wall-clock time. CSS animations and
 * background timers are throttled while the tab is hidden, so re-anchor them
 * when the page becomes visible again.
 */
function syncProgress() {
  if (document.visibilityState !== "visible") return;

  const now = Date.now();

  for (
    const el of /** @type {NodeListOf<HTMLElement>} */ (
      container.querySelectorAll(".notification__progress")
    )
  ) {
    const createdAt = Number(el.dataset.createdAt);
    const timeout = Number(el.dataset.timeout);

    if (!Number.isFinite(createdAt) || !Number.isFinite(timeout)) continue;

    const animation = el.getAnimations()[0];
    if (!animation) continue;

    animation.currentTime = Math.min(timeout, Math.max(0, now - createdAt));
  }
}

effect(() => {
  const notifications = engine.notifications();

  render(
    html`
      ${repeat(notifications, (notification) => notification.id, notificationTemplate)}
    `,
    container,
  );

  syncProgress();
  requestAnimationFrame(syncProgress);
});

document.addEventListener("visibilitychange", syncProgress);
window.addEventListener("pageshow", syncProgress);
