import "./dom-shim.js";

import { effect } from "~/common/signal.js";
import { ostiary, rpc } from "~/common/worker.js";

/**
 * Host a fixed-collection output element in a SharedWorker.
 *
 * Both Record Sync and the Loro output expose the same shape: five collections,
 * a `ready()` flag, and `collection`/`save`/`reload` per collection. This module
 * owns the element lifecycle, the ports and the broadcast, so each output's
 * worker entry only names its class and collections.
 *
 * The element runs on `dom-shim.js`; the class is loaded lazily so the shim is
 * installed before the element (and its DOM-dependent imports) load.
 */

/**
 * @param {Object} options
 * @param {string} options.ns - Message namespace on the client ports.
 * @param {string} options.localName - The element's local name, for `label`.
 * @param {string[]} options.collections
 * @param {() => Promise<any>} options.loadClass
 */
export function hostOutput({ ns, localName, collections, loadClass }) {
  /** @type {Set<any>} */
  const ports = new Set();

  /** @type {any} */
  let element;

  /** @type {{ namespace: string } | undefined} */
  let config;

  /**
   * @param {Record<string, unknown>} event
   */
  function broadcast(event) {
    for (const port of ports) {
      try {
        port.postMessage({ ns, ...event });
      } catch {
        // A closed port; the next `open` will re-add it.
        ports.delete(port);
      }
    }
  }

  /**
   * @param {any} port
   */
  function sendSnapshot(port) {
    if (!element) return;

    for (const name of collections) {
      const collection = element[name].collection();
      if (collection.state !== "loaded") continue;

      port.postMessage({
        ns,
        type: "items",
        collection: name,
        items: collection.data,
      });
    }

    port.postMessage({
      ns,
      type: "status",
      ready: element.ready(),
      problem: element.problem?.() ?? null,
    });
  }

  /**
   * @param {any} target
   * @param {{ namespace: string; keep?: number; attributes?: Record<string, unknown> }} options
   */
  function applyOptions(target, { namespace, keep, attributes }) {
    target.setAttribute("namespace", namespace);

    if (Number.isInteger(keep) && /** @type {number} */ (keep) > 0) {
      target.setAttribute("keep", String(keep));
    }

    for (const [name, value] of Object.entries(attributes ?? {})) {
      if (value === null || value === undefined || value === false) {
        target.removeAttribute(name);
      } else if (value === true) {
        target.setAttribute(name, "");
      } else {
        target.setAttribute(name, String(value));
      }
    }
  }

  /**
   * @param {{ namespace: string; keep?: number; attributes?: Record<string, unknown> }} next
   */
  async function ensureElement(next) {
    if (element) return element;

    const CLASS = await loadClass();

    config = { namespace: next.namespace };
    element = new CLASS();
    element.localName = localName;
    element.isConnected = true;
    applyOptions(element, next);

    // One effect per collection. A single effect that reads all collections
    // re-runs when *any* of them changes and then re-broadcasts every collection
    // — sending structured clones of unchanged items (e.g. facets) that make
    // consumers treat them as new objects. Saving tracks would therefore make
    // the facets collection look updated, causing facet UIs to re-resolve their
    // tiles. Tracking each collection separately keeps broadcasts scoped to the
    // collection that actually changed.
    for (const name of collections) {
      effect(() => {
        if (!element) return;

        const collection = element[name].collection();
        if (collection.state !== "loaded") return;

        broadcast({
          type: "items",
          collection: name,
          items: collection.data,
        });
      });
    }

    effect(() => {
      if (!element) return;
      broadcast({
        type: "status",
        ready: element.ready(),
        problem: element.problem?.() ?? null,
      });
    });

    element.connectedCallback();

    return element;
  }

  /**
   * @param {string} name
   */
  function collection(name) {
    if (!element) throw new Error("The output worker is not open");
    if (!collections.includes(name)) {
      throw new TypeError(`Unknown collection '${name}'`);
    }

    return element[name];
  }

  ostiary((context) => {
    rpc(context, {
      /** @param {{ namespace: string; keep?: number; attributes?: Record<string, unknown> }} options */
      async open(options) {
        if (config && config.namespace !== options.namespace) {
          throw new Error(
            `This worker already serves '${config.namespace}', not '${options.namespace}'`,
          );
        }

        // A detached element can reconnect on the same port after `close`.
        // Registering here (rather than on connect) keeps both cases working.
        ports.add(context);
        await ensureElement({ ...options, keep: options.keep ?? 64 });
        sendSnapshot(context);
      },

      /**
       * @param {string} name
       * @param {any[]} items
       * @param {any} [extra]
       */
      save(name, items, extra) {
        return collection(name).save(items, extra);
      },

      /** @param {string} name */
      reload(name) {
        return collection(name).reload();
      },

      /** @param {boolean} online */
      online(online) {
        globalThis.dispatchEvent(new Event(online ? "online" : "offline"));
      },

      visible() {
        const document = /** @type {any} */ (globalThis).document;
        document.visibilityState = "visible";
        document.dispatchEvent(new Event("visibilitychange"));
      },

      hidden() {
        const document = /** @type {any} */ (globalThis).document;
        document.visibilityState = "hidden";
        document.dispatchEvent(new Event("visibilitychange"));
      },

      close() {
        ports.delete(context);
      },
    });
  });
}
