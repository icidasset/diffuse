import foundation from "~/common/foundation.js";
import { effect } from "~/common/signal.js";

/**
 * @import {Notification as AppNotification} from "@specs/components/engine/notifications/types.d.ts"
 */

////////////////////////////////////////////
// SETUP
////////////////////////////////////////////

const container = /** @type {HTMLElement} */ (
  document.querySelector("[data-os-notifications]")
);

if (!container) throw new Error("OS notifications container not found");

const button = /** @type {HTMLButtonElement | null} */ (
  document.querySelector("[data-enable-os-notifications]")
);

const engine = await foundation.engine.notifications();

// The OS prelude can run without the internal prelude, so make sure scrobbler
// and output notifications are still generated.
await foundation.orchestrator.notifications.scrobbling();
await foundation.orchestrator.notifications.output();

await customElements.whenDefined(engine.localName);

const supported = "Notification" in window;
const APP_NAME = "Diffuse";
const ICON = new URL("android-chrome-192x192.png", document.baseURI).href;

/** @type {Record<string, { color: string, glyph: string }>} */
const KIND_ICON = {
  info: { color: "#3b82f6", glyph: "#ffffff" },
  success: { color: "#22c55e", glyph: "#ffffff" },
  warning: { color: "#f59e0b", glyph: "#3a2a00" },
  error: { color: "#ef4444", glyph: "#ffffff" },
};

/** @type {Map<string, string>} */
const iconCache = new Map();

/**
 * The Web Notifications API has no severity field, so render a small kind
 * badge instead. Data URLs keep the icon self-contained for both page and
 * service-worker notifications.
 *
 * @param {AppNotification["kind"]} kind
 */
function kindIcon(kind) {
  const cached = iconCache.get(kind);
  if (cached) return cached;

  const canvas = document.createElement("canvas");
  canvas.width = 96;
  canvas.height = 96;

  const ctx = canvas.getContext("2d");
  if (!ctx) return ICON;

  const style = KIND_ICON[kind] ?? KIND_ICON.info;

  ctx.fillStyle = style.color;
  ctx.beginPath();
  ctx.arc(48, 48, 46, 0, Math.PI * 2);
  ctx.fill();

  ctx.strokeStyle = style.glyph;
  ctx.fillStyle = style.glyph;
  ctx.lineWidth = 7;
  ctx.lineCap = "round";
  ctx.lineJoin = "round";

  switch (kind) {
    case "success":
      ctx.beginPath();
      ctx.moveTo(29, 49);
      ctx.lineTo(42, 62);
      ctx.lineTo(67, 35);
      ctx.stroke();
      break;
    case "warning":
      ctx.beginPath();
      ctx.moveTo(48, 30);
      ctx.lineTo(48, 54);
      ctx.stroke();
      ctx.beginPath();
      ctx.arc(48, 66, 4.5, 0, Math.PI * 2);
      ctx.fill();
      break;
    case "error":
      ctx.beginPath();
      ctx.moveTo(34, 34);
      ctx.lineTo(62, 62);
      ctx.moveTo(62, 34);
      ctx.lineTo(34, 62);
      ctx.stroke();
      break;
    default:
      ctx.beginPath();
      ctx.moveTo(48, 42);
      ctx.lineTo(48, 64);
      ctx.stroke();
      ctx.beginPath();
      ctx.arc(48, 32, 4.5, 0, Math.PI * 2);
      ctx.fill();
      break;
  }

  const icon = canvas.toDataURL("image/png");
  iconCache.set(kind, icon);
  return icon;
}

/** @type {ServiceWorkerRegistration | null} */
let registration = null;

/** @type {Map<string, string>} */
const shown = new Map();

/** @type {Map<string, Notification>} */
const pageNotifications = new Map();

/** @type {Promise<unknown>} */
let syncChain = Promise.resolve();

////////////////////////////////////////////
// PERMISSION
////////////////////////////////////////////

function permission() {
  return supported ? Notification.permission : "denied";
}

function updatePermissionUi() {
  container.toggleAttribute("hidden", permission() !== "default");
}

button?.addEventListener("click", async () => {
  if (!supported) return;

  try {
    await Notification.requestPermission();
  } catch (err) {
    console.warn("os-notifications: permission request failed", err);
  }

  updatePermissionUi();
  sync();
});

if (supported && navigator.permissions) {
  navigator.permissions.query({ name: "notifications" }).then((status) => {
    status.addEventListener("change", () => {
      updatePermissionUi();
      sync();
    });
  }).catch(() => {
    // The Permissions API is optional; the UI still updates on page load.
  });
}

////////////////////////////////////////////
// SERVICE WORKER
////////////////////////////////////////////

if ("serviceWorker" in navigator) {
  navigator.serviceWorker.ready.then((reg) => {
    registration = reg;
    sync();
  }).catch(() => {
    // Fall back to page-context notifications.
  });
}

////////////////////////////////////////////
// OS NOTIFICATIONS
////////////////////////////////////////////

/**
 * @param {AppNotification} item
 */
function keyFor(item) {
  return JSON.stringify([
    item.kind,
    item.title,
    item.message,
    item.action?.label,
    item.action?.href,
  ]);
}

/**
 * @param {string} id
 */
async function closeOsNotification(id) {
  shown.delete(id);

  const pageNotification = pageNotifications.get(id);
  if (pageNotification) {
    pageNotifications.delete(id);
    pageNotification.close();
  }

  if (!registration) return;

  try {
    const notifications = await registration.getNotifications({ tag: id });
    for (const notification of notifications) notification.close();
  } catch {
    // The registration may have been replaced; nothing else to close.
  }
}

async function closeAll() {
  for (const id of new Set([...shown.keys(), ...pageNotifications.keys()])) {
    await closeOsNotification(id);
  }
}

/**
 * @param {AppNotification} item
 */
async function showOsNotification(item) {
  const key = keyFor(item);

  if (shown.get(item.id) === key) return;

  await closeOsNotification(item.id);

  const options = {
    body: item.message,
    tag: item.id,
    icon: kindIcon(item.kind),
    timestamp: item.createdAt,
    data: {
      ...(item.action ? { href: item.action.href } : {}),
      kind: item.kind,
    },
    silent: item.kind === "info",
    renotify: item.kind === "warning" || item.kind === "error",
    ...(item.kind === "error" ? { requireInteraction: true } : {}),
  };

  const title = item.title ?? APP_NAME;

  if (registration) {
    try {
      await registration.showNotification(title, options);
      shown.set(item.id, key);
      return;
    } catch (err) {
      console.warn("os-notifications: showNotification failed", err);
    }
  }

  try {
    const notification = new Notification(title, options);
    shown.set(item.id, key);
    pageNotifications.set(item.id, notification);

    notification.onclick = () => {
      notification.close();

      if (pageNotifications.get(item.id) === notification) {
        pageNotifications.delete(item.id);
      }

      window.focus();
      if (item.action?.href) location.assign(item.action.href);
    };

    notification.onclose = () => {
      if (pageNotifications.get(item.id) === notification) {
        pageNotifications.delete(item.id);
      }
    };

    notification.onerror = (err) => {
      console.warn("os-notifications: notification error", err);

      if (pageNotifications.get(item.id) === notification) {
        pageNotifications.delete(item.id);
      }
    };
  } catch (err) {
    console.warn("os-notifications: Notification failed", err);
  }
}

async function syncOnce() {
  if (permission() !== "granted") {
    await closeAll();
    return;
  }

  const notifications = engine.notifications();
  const current = new Set(
    notifications.map((notification) => notification.id),
  );

  for (const notification of notifications) {
    await showOsNotification(notification);
  }

  for (const id of [...shown.keys()]) {
    if (!current.has(id)) await closeOsNotification(id);
  }
}

function sync() {
  syncChain = syncChain.then(syncOnce).catch((err) => {
    console.warn("os-notifications: sync failed", err);
  });

  return syncChain;
}

////////////////////////////////////////////
// REACTIVE UI
////////////////////////////////////////////

effect(() => {
  engine.notifications();
  sync();
});

document.addEventListener("visibilitychange", () => {
  updatePermissionUi();
  sync();
});

window.addEventListener("pageshow", sync);

window.addEventListener("pagehide", () => {
  void closeAll();
});

////////////////////////////////////////////
// 🚀
////////////////////////////////////////////

updatePermissionUi();
container.dataset.ready = "true";
