import { signal } from "~/common/signal.js";

/**
 * @import { DiffuseElement } from "~/common/element.js";
 * @import { Signal } from "~/common/signal.d.ts";
 * @import { ScrobbleElement } from "@specs/components/supplement/types.d.ts";
 */

const url = new URL(document.location.href);
export const GROUP = url.searchParams.get("group") ?? "facets";

/**
 * [PRIVATE] Signals.
 */
const signals = {
  configurator: {
    artwork: signal(
      /** @type {import("~/components/configurator/artwork/element.js").CLASS | null} */ (null),
    ),
    collaboration: signal(
      /** @type {import("~/components/configurator/collaboration/element.js").CLASS | null} */ (null),
    ),
    metadata: signal(
      /** @type {import("~/components/configurator/metadata/element.js").CLASS | null} */ (null),
    ),
    input: signal(
      /** @type {import("~/components/configurator/input/element.js").CLASS | null} */ (null),
    ),
    scrobbles: signal(
      /** @type {import("~/components/configurator/scrobbles/element.js").CLASS | null} */ (null),
    ),
    upload: signal(
      /** @type {import("~/components/configurator/upload/element.js").CLASS | null} */ (null),
    ),
  },

  engine: {
    audio: signal(
      /** @type {import("~/components/engine/audio/element.js").CLASS | null} */ (null),
    ),
    queue: signal(
      /** @type {import("~/components/engine/queue/element.js").CLASS | null} */ (null),
    ),
    repeatShuffle: signal(
      /** @type {import("~/components/engine/repeat-shuffle/element.js").CLASS | null} */ (null),
    ),
    scope: signal(
      /** @type {import("~/components/engine/scope/element.js").CLASS | null} */ (null),
    ),
    notifications: signal(
      /** @type {import("~/components/engine/notifications/element.js").CLASS | null} */ (null),
    ),
  },

  orchestrator: {
    artwork: signal(
      /** @type {import("~/components/orchestrator/artwork/element.js").CLASS | null} */ (null),
    ),
    controller: signal(
      /** @type {import("~/components/orchestrator/controller/element.js").CLASS | null} */ (null),
    ),
    cooperativePlaylists: signal(
      /** @type {import("~/components/orchestrator/cooperative-playlists/element.js").CLASS | null} */ (null),
    ),
    coverGroups: signal(
      /** @type {import("~/components/orchestrator/cover-groups/element.js").CLASS | null} */ (null),
    ),
    autoQueue: signal(
      /** @type {import("~/components/orchestrator/auto-queue/element.js").CLASS | null} */ (null),
    ),
    favourites: signal(
      /** @type {import("~/components/orchestrator/favourites/element.js").CLASS | null} */ (null),
    ),
    fileManager: signal(
      /** @type {import("~/components/orchestrator/file-manager/element.js").CLASS | null} */ (null),
    ),
    mediaSession: signal(
      /** @type {import("~/components/orchestrator/media-session/element.js").CLASS | null} */ (null),
    ),
    notifications: {
      output: signal(
        /** @type {import("~/components/orchestrator/notifications/output/element.js").CLASS | null} */ (null),
      ),
      scrobbling: signal(
        /** @type {import("~/components/orchestrator/notifications/scrobbling/element.js").CLASS | null} */ (null),
      ),
    },
    output: signal(
      /** @type {import("~/components/orchestrator/output/element.js").CLASS | null} */ (null),
    ),
    processTracks: signal(
      /** @type {import("~/components/orchestrator/process-tracks/element.js").CLASS | null} */ (null),
    ),
    queueAudio: signal(
      /** @type {import("~/components/orchestrator/queue-audio/element.js").CLASS | null} */ (null),
    ),
    scopedTracks: signal(
      /** @type {import("~/components/orchestrator/scoped-tracks/element.js").CLASS | null} */ (null),
    ),
    scrobbleAudio: signal(
      /** @type {import("~/components/orchestrator/scrobble-audio/element.js").CLASS | null} */ (null),
    ),
    sources: signal(
      /** @type {import("~/components/orchestrator/sources/element.js").CLASS | null} */ (null),
    ),
    spectrogramAudio: signal(
      /** @type {import("~/components/orchestrator/spectrogram-audio/element.js").CLASS | null} */ (null),
    ),
  },
};

/**
 * How long to wait for pending stylesheets before revealing the facet anyway.
 * A stylesheet that fails or stalls must not keep the loader spinning forever.
 */
const STYLE_WAIT_TIMEOUT_MS = 2500;

/**
 * Whether every stylesheet in `root` (including open shadow roots) has loaded
 * and has no imports still in flight.
 *
 * Facets inject their HTML into the hidden `#container` and theme elements
 * render their own `<link>` tags into a shadow root, so revealing the content
 * as soon as `ready()` is called can show it before its CSS applies.
 *
 * @param {Document | ShadowRoot} root
 * @param {Set<CSSStyleSheet>} [seen]
 * @returns {boolean}
 */
function stylesLoaded(root, seen = new Set()) {
  for (const el of root.querySelectorAll("*")) {
    if (el instanceof HTMLLinkElement) {
      if (
        el.relList.contains("stylesheet") && !el.disabled &&
        (!el.media || matchMedia(el.media).matches)
      ) {
        // A loaded sheet is attached; while the request is in flight (or after
        // a failure) it is null.
        if (!el.sheet || !importsLoaded(el.sheet, seen)) return false;
      }
    } else if (el instanceof HTMLStyleElement) {
      if (!el.sheet || !importsLoaded(el.sheet, seen)) return false;
    }

    if (el.shadowRoot && !stylesLoaded(el.shadowRoot, seen)) return false;
  }

  return true;
}

/**
 * `@import`ed sheets inside a `<style>` (or another sheet) have no load event;
 * `CSSImportRule.styleSheet` stays null until the import has loaded.
 *
 * @param {CSSStyleSheet} sheet
 * @param {Set<CSSStyleSheet>} seen
 * @returns {boolean}
 */
function importsLoaded(sheet, seen) {
  if (seen.has(sheet)) return true;
  seen.add(sheet);

  /** @type {CSSRuleList} */
  let rules;
  try {
    rules = sheet.cssRules;
  } catch {
    // Cross-origin sheets can't be inspected; their `<link>` load event is the
    // best signal we have, and `link.sheet` above already waited for it.
    return true;
  }

  for (const rule of rules) {
    if (rule.type !== CSSRule.IMPORT_RULE) continue;

    /** @type {CSSStyleSheet | null} */
    let imported;
    try {
      imported = /** @type {CSSImportRule} */ (rule).styleSheet;
    } catch {
      continue;
    }

    if (!imported || !importsLoaded(imported, seen)) return false;
  }

  return true;
}

/**
 * Waits for the stylesheets that apply to the facet to load. Resolves after
 * `STYLE_WAIT_TIMEOUT_MS` at the latest so a missing file can't block the
 * loader.
 */
function waitForStyles() {
  return new Promise((resolve) => {
    const deadline = performance.now() + STYLE_WAIT_TIMEOUT_MS;

    const check = () => {
      if (stylesLoaded(document) || performance.now() >= deadline) {
        resolve(undefined);
        return;
      }

      requestAnimationFrame(check);
    };

    check();
  });
}

/**
 * Default config for facets.
 */
export const config = {
  GROUP,

  // Elements
  configurator: {
    artwork: configuratorArtwork,
    collaboration: configuratorCollaboration,
    metadata: configuratorMetadata,
    input,
    scrobbles,
    upload,
  },

  engine: {
    audio,
    queue,
    repeatShuffle,
    scope,
    notifications,
  },

  orchestrator: {
    artwork,
    controller,
    cooperativePlaylists,
    coverGroups,
    autoQueue,
    favourites,
    fileManager,
    mediaSession,
    notifications: {
      output: outputNotifications,
      scrobbling,
    },
    output,
    processTracks,
    queueAudio,
    scopedTracks,
    scrobbleAudio,
    sources,
    spectrogramAudio,
  },

  /**
   * Element signals
   */
  signals: {
    configurator: {
      artwork: signals.configurator.artwork.get,
      collaboration: signals.configurator.collaboration.get,
      metadata: signals.configurator.metadata.get,
      input: signals.configurator.input.get,
      scrobbles: signals.configurator.scrobbles.get,
      upload: signals.configurator.upload.get,
    },

    engine: {
      audio: signals.engine.audio.get,
      queue: signals.engine.queue.get,
      repeatShuffle: signals.engine.repeatShuffle.get,
      scope: signals.engine.scope.get,
      notifications: signals.engine.notifications.get,
    },

    orchestrator: {
      artwork: signals.orchestrator.artwork.get,
      controller: signals.orchestrator.controller.get,
      cooperativePlaylists: signals.orchestrator.cooperativePlaylists.get,
      coverGroups: signals.orchestrator.coverGroups.get,
      autoQueue: signals.orchestrator.autoQueue.get,
      favourites: signals.orchestrator.favourites.get,
      fileManager: signals.orchestrator.fileManager.get,
      mediaSession: signals.orchestrator.mediaSession.get,
      notifications: {
        output: signals.orchestrator.notifications.output.get,
        scrobbling: signals.orchestrator.notifications.scrobbling.get,
      },
      output: signals.orchestrator.output.get,
      processTracks: signals.orchestrator.processTracks.get,
      queueAudio: signals.orchestrator.queueAudio.get,
      scopedTracks: signals.orchestrator.scopedTracks.get,
      scrobbleAudio: signals.orchestrator.scrobbleAudio.get,
      sources: signals.orchestrator.sources.get,
      spectrogramAudio: signals.orchestrator.spectrogramAudio.get,
    },
  },

  // Utilities

  container: () => {
    return document.body.querySelector("#container");
  },

  hideLoader: () => {
    const loader = document.querySelector("#diffuse-loader");

    if (loader) {
      loader.classList.add("loaded");
      setTimeout(() => {
        loader.remove();
        loader.parentElement?.remove();
      }, 750);
    }
  },

  /**
   * @param {{ title: string }} options
   */
  setup: ({ title }) => {
    document.title = title;
  },

  /**
   * Hide the loader and fade in the facet content by adding the `has-loaded`
   * class to `#container` after two animation frames (so the initial opacity:0
   * is painted first and the CSS transition actually runs).
   *
   * The facet's stylesheets are still loading when it calls this (theme
   * elements render their own `<link>` tags into a shadow root), so wait for
   * them to apply first — otherwise the fade-in shows unstyled content.
   */
  ready: async () => {
    await waitForStyles();

    config.hideLoader();

    requestAnimationFrame(() => {
      requestAnimationFrame(() => {
        document.querySelector("#container")?.classList.add("has-loaded");
      });
    });
  },
};

export default config;

// 🥡

// Configurators

async function configuratorArtwork() {
  const { CLASS: ArtworkConfigurator } = await import(
    "~/components/configurator/artwork/element.js"
  );

  const ac = new ArtworkConfigurator();
  ac.setAttribute("group", GROUP);

  return findExistingOrAdd(ac, signals.configurator.artwork);
}

async function configuratorCollaboration() {
  const { CLASS: CollaborationConfigurator } = await import(
    "~/components/configurator/collaboration/element.js"
  );

  const cc = new CollaborationConfigurator();
  cc.setAttribute("group", GROUP);

  return findExistingOrAdd(cc, signals.configurator.collaboration);
}

async function configuratorMetadata() {
  const { CLASS: MetadataConfigurator } = await import(
    "~/components/configurator/metadata/element.js"
  );

  const mc = new MetadataConfigurator();
  mc.setAttribute("group", GROUP);

  return findExistingOrAdd(mc, signals.configurator.metadata);
}

async function input() {
  const { CLASS: InputConfigurator } = await import(
    "~/components/configurator/input/element.js"
  );

  const i = new InputConfigurator();
  i.setAttribute("group", GROUP);

  return findExistingOrAdd(i, signals.configurator.input);
}

async function upload() {
  const { CLASS: UploadConfigurator } = await import(
    "~/components/configurator/upload/element.js"
  );

  const u = new UploadConfigurator();
  u.setAttribute("group", GROUP);

  return findExistingOrAdd(u, signals.configurator.upload);
}

/**
 * @returns {Promise<ScrobbleElement>}
 */
async function scrobbles() {
  const { CLASS: ScrobblesConfigurator } = await import(
    "~/components/configurator/scrobbles/element.js"
  );

  const sc = new ScrobblesConfigurator();
  sc.setAttribute("group", GROUP);

  const existing = document.body.querySelector(sc.selector);

  if (existing) {
    return /** @type {ScrobbleElement} */ (existing);
  }

  document.body.append(sc);
  return /** @type {ScrobbleElement} */ (/** @type {unknown} */ (sc));
}

// Engines
async function audio() {
  const { CLASS: AudioEngine } = await import(
    "~/components/engine/audio/element.js"
  );

  const a = new AudioEngine();
  a.setAttribute("group", GROUP);

  return findExistingOrAdd(a, signals.engine.audio);
}

async function queue() {
  const { CLASS: Queue } = await import(
    "~/components/engine/queue/element.js"
  );

  const q = new Queue();
  q.setAttribute("group", GROUP);

  return findExistingOrAdd(q, signals.engine.queue);
}

async function repeatShuffle() {
  const { CLASS: RepeatShuffleEngine } = await import(
    "~/components/engine/repeat-shuffle/element.js"
  );

  const r = new RepeatShuffleEngine();
  r.setAttribute("group", GROUP);

  return findExistingOrAdd(r, signals.engine.repeatShuffle);
}

async function scope() {
  const { CLASS: ScopeEngine } = await import(
    "~/components/engine/scope/element.js"
  );

  const s = new ScopeEngine();
  s.setAttribute("group", GROUP);

  return findExistingOrAdd(s, signals.engine.scope);
}

async function notifications() {
  const { CLASS: NotificationsEngine } = await import(
    "~/components/engine/notifications/element.js"
  );

  const n = new NotificationsEngine();
  n.setAttribute("group", GROUP);

  return findExistingOrAdd(n, signals.engine.notifications);
}

// Orchestrators

async function artwork() {
  const [{ CLASS: ArtworkOrchestrator }, ac] = await Promise.all([
    import("~/components/orchestrator/artwork/element.js"),
    configuratorArtwork(),
  ]);

  const a = new ArtworkOrchestrator();
  a.setAttribute("group", GROUP);
  a.setAttribute("artwork-selector", ac.selector);

  return findExistingOrAdd(a, signals.orchestrator.artwork);
}

async function autoQueue() {
  const [{ CLASS: AutoQueueOrchestrator }, q, r, t] = await Promise.all([
    import("~/components/orchestrator/auto-queue/element.js"),
    queue(),
    repeatShuffle(),
    scopedTracks(),
  ]);

  const aqo = new AutoQueueOrchestrator();
  aqo.setAttribute("group", GROUP);
  aqo.setAttribute("queue-engine-selector", q.selector);
  aqo.setAttribute("repeat-shuffle-engine-selector", r.selector);
  aqo.setAttribute("tracks-selector", t.selector);

  return findExistingOrAdd(aqo, signals.orchestrator.autoQueue);
}

async function controller() {
  const [{ CLASS: ControllerOrchestrator }, a, o, q] = await Promise.all([
    import("~/components/orchestrator/controller/element.js"),
    audio(),
    output(),
    queue(),
  ]);

  const co = new ControllerOrchestrator();
  co.setAttribute("audio-engine-selector", a.selector);
  co.setAttribute("output-selector", o.selector);
  co.setAttribute("queue-engine-selector", q.selector);

  return findExistingOrAdd(co, signals.orchestrator.controller);
}

/**
 * @param {{ depth?: number }} [options]
 */
async function cooperativePlaylists(options) {
  const [
    { CLASS: CooperativePlaylistsOrchestrator },
    { NAME: ATPROTO_SOURCE_NAME },
    o,
    c,
  ] = await Promise.all([
    import("~/components/orchestrator/cooperative-playlists/element.js"),
    import("~/components/collaboration/atproto/element.js"),
    output(),
    configuratorCollaboration(),
  ]);

  // Register the default source. Other sources can append to the same
  // configurator before or after the orchestrator is created.
  if (!c.querySelector(ATPROTO_SOURCE_NAME)) {
    c.append(document.createElement(ATPROTO_SOURCE_NAME));
  }

  const cpo = new CooperativePlaylistsOrchestrator();
  cpo.setAttribute("group", GROUP);
  cpo.setAttribute("output-selector", o.selector);
  cpo.setAttribute("collaboration-configurator-selector", c.selector);

  if (options?.depth) cpo.setAttribute("depth", String(options.depth));

  return findExistingOrAdd(cpo, signals.orchestrator.cooperativePlaylists);
}

async function coverGroups() {
  const [{ CLASS: CoverGroupsOrchestrator }, t] = await Promise.all([
    import("~/components/orchestrator/cover-groups/element.js"),
    scopedTracks(),
  ]);

  const cgo = new CoverGroupsOrchestrator();
  cgo.setAttribute("tracks-selector", t.selector);

  return findExistingOrAdd(cgo, signals.orchestrator.coverGroups);
}

async function favourites() {
  const [{ CLASS: FavouritesOrchestrator }, o] = await Promise.all([
    import("~/components/orchestrator/favourites/element.js"),
    output(),
  ]);

  const fo = new FavouritesOrchestrator();
  fo.setAttribute("group", GROUP);
  fo.setAttribute("output-selector", o.selector);

  return findExistingOrAdd(fo, signals.orchestrator.favourites);
}

async function fileManager() {
  const [
    { CLASS: FileManagerOrchestrator },
    i,
    u,
    o,
    s,
    p,
    m,
  ] = await Promise.all([
    import("~/components/orchestrator/file-manager/element.js"),
    input(),
    upload(),
    output(),
    sources(),
    processTracks({ disableWhenReady: true }),
    configuratorMetadata(),
  ]);

  const fmo = new FileManagerOrchestrator();
  fmo.setAttribute("group", GROUP);
  fmo.setAttribute("input-selector", i.selector);
  fmo.setAttribute("upload-selector", u.selector);
  fmo.setAttribute("output-selector", o.selector);
  fmo.setAttribute("sources-selector", s.selector);
  fmo.setAttribute("process-selector", p.selector);
  fmo.setAttribute("metadata-selector", m.selector);

  return findExistingOrAdd(fmo, signals.orchestrator.fileManager);
}

async function mediaSession() {
  const [{ CLASS: MediaSessionOrchestrator }, a, aw, o, q] = await Promise
    .all([
      import("~/components/orchestrator/media-session/element.js"),
      audio(),
      artwork(),
      output(),
      queue(),
    ]);

  const mso = new MediaSessionOrchestrator();
  mso.setAttribute("group", GROUP);
  mso.setAttribute("audio-engine-selector", a.selector);
  mso.setAttribute("artwork-selector", aw.selector);
  mso.setAttribute("output-selector", o.selector);
  mso.setAttribute("queue-engine-selector", q.selector);

  return findExistingOrAdd(mso, signals.orchestrator.mediaSession);
}

/**
 * @param {Object} [options] - Options
 * @param {string} [options.namespace] - The namespace to use for the output.
 */
async function output(options) {
  const { CLASS: OutputOrchestrator } = await import(
    "~/components/orchestrator/output/element.js"
  );

  const o = new OutputOrchestrator();
  o.setAttribute("group", GROUP);

  if (options?.namespace) o.setAttribute("namespace", options.namespace);

  return findExistingOrAdd(o, signals.orchestrator.output);
}

/**
 * @param {Object} opts - Options
 * @param {boolean} [opts.disableWhenReady] - Whether to disable processing when ready.
 */
async function processTracks(opts = { disableWhenReady: false }) {
  const [{ CLASS: ProcessTracksOrchestrator }, i, o, m] = await Promise.all([
    import("~/components/orchestrator/process-tracks/element.js"),
    input(),
    output(),
    configuratorMetadata(),
  ]);

  const opt = new ProcessTracksOrchestrator();
  opt.setAttribute("group", GROUP);
  opt.setAttribute("input-selector", i.selector);
  opt.setAttribute("output-selector", o.selector);
  opt.setAttribute("metadata-selector", m.selector);

  if (!opts.disableWhenReady) {
    opt.toggleAttribute("process-when-ready");
  }

  return findExistingOrAdd(opt, signals.orchestrator.processTracks);
}

async function queueAudio() {
  const [{ CLASS: QueueAudioOrchestrator }, a, i, o, q, r] = await Promise
    .all([
      import("~/components/orchestrator/queue-audio/element.js"),
      audio(),
      input(),
      output(),
      queue(),
      repeatShuffle(),
    ]);

  const oqa = new QueueAudioOrchestrator();
  oqa.setAttribute("group", GROUP);
  oqa.setAttribute("audio-engine-selector", a.selector);
  oqa.setAttribute("input-selector", i.selector);
  oqa.setAttribute("output-selector", o.selector);
  oqa.setAttribute("queue-engine-selector", q.selector);
  oqa.setAttribute("repeat-shuffle-engine-selector", r.selector);

  return findExistingOrAdd(oqa, signals.orchestrator.queueAudio);
}

async function scopedTracks() {
  const [{ CLASS: ScopedTracksOrchestrator }, i, o, e] = await Promise.all([
    import("~/components/orchestrator/scoped-tracks/element.js"),
    input(),
    output(),
    scope(),
  ]);

  const sto = new ScopedTracksOrchestrator();
  sto.setAttribute("group", GROUP);
  sto.setAttribute("input-selector", i.selector);
  sto.setAttribute("output-selector", o.selector);
  sto.setAttribute("scope-engine-selector", e.selector);

  return findExistingOrAdd(sto, signals.orchestrator.scopedTracks);
}

async function scrobbleAudio() {
  const [{ CLASS: ScrobbleAudioOrchestrator }, a, sc] = await Promise.all([
    import("~/components/orchestrator/scrobble-audio/element.js"),
    audio(),
    scrobbles(),
  ]);

  const sao = new ScrobbleAudioOrchestrator();
  sao.setAttribute("group", GROUP);
  sao.setAttribute("audio-engine-selector", a.selector);
  sao.setAttribute("scrobble-selector", sc.selector);

  return findExistingOrAdd(sao, signals.orchestrator.scrobbleAudio);
}

async function scrobbling() {
  const [
    { CLASS: ScrobblingNotificationsOrchestrator },
    n,
    sc,
  ] = await Promise.all([
    import("~/components/orchestrator/notifications/scrobbling/element.js"),
    notifications(),
    scrobbles(),
  ]);

  const sno = new ScrobblingNotificationsOrchestrator();
  sno.setAttribute("group", GROUP);
  sno.setAttribute("notifications-selector", n.selector);
  sno.setAttribute("scrobble-selector", sc.selector);

  return findExistingOrAdd(
    sno,
    signals.orchestrator.notifications.scrobbling,
  );
}

async function outputNotifications() {
  const [{ CLASS: OutputNotificationsOrchestrator }, n, o] = await Promise.all([
    import("~/components/orchestrator/notifications/output/element.js"),
    notifications(),
    output(),
  ]);

  const ono = new OutputNotificationsOrchestrator();
  ono.setAttribute("group", GROUP);
  ono.setAttribute("notifications-selector", n.selector);
  ono.setAttribute("configurator-selector", o.outputConfigurator.selector);

  return findExistingOrAdd(
    ono,
    signals.orchestrator.notifications.output,
  );
}

async function spectrogramAudio() {
  const [
    { CLASS: SpectrogramAudioOrchestrator },
    { CLASS: SpectrogramMetadata },
    a,
    i,
    o,
  ] = await Promise.all([
    import("~/components/orchestrator/spectrogram-audio/element.js"),
    import("~/components/metadata/spectrogram/element.js"),
    audio(),
    input(),
    output(),
  ]);

  // A standalone spectrogram metadata element the orchestrator can call
  // directly. It's given the input configurator so its worker can fetch audio.
  const sm = new SpectrogramMetadata();
  sm.setAttribute("group", GROUP);
  sm.setAttribute("input-selector", i.selector);

  if (!document.body.querySelector(sm.selector)) {
    document.body.append(sm);
  }

  const sao = new SpectrogramAudioOrchestrator();
  sao.setAttribute("group", GROUP);
  sao.setAttribute("audio-engine-selector", a.selector);
  sao.setAttribute("spectrogram-selector", sm.selector);
  sao.setAttribute("output-selector", o.selector);

  return findExistingOrAdd(sao, signals.orchestrator.spectrogramAudio);
}

async function sources() {
  const [{ CLASS: SourcesOrchestrator }, i, o] = await Promise.all([
    import("~/components/orchestrator/sources/element.js"),
    input(),
    output(),
  ]);

  const so = new SourcesOrchestrator();
  so.setAttribute("group", GROUP);
  so.setAttribute("input-selector", i.selector);
  so.setAttribute("output-selector", o.selector);

  return findExistingOrAdd(so, signals.orchestrator.sources);
}

// 🛠️

/**
 * @template {DiffuseElement} T
 * @param {T} element
 * @param {Signal<T | null>} signal
 * @returns {T}
 */
export function findExistingOrAdd(element, signal) {
  /** @type {T | null} */
  const alreadyAdded = document.body.querySelector(element.selector);

  if (!alreadyAdded) {
    document.body.append(element);
    signal.value = element;
    return element;
  }

  signal.value = alreadyAdded;
  return alreadyAdded;
}
