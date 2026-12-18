import { html } from "lit-html";

import {
  defineElement,
  DiffuseElement,
  query,
  whenElementsDefined,
} from "~/common/element.js";
import { computed, signal } from "~/common/signal.js";
import { safeDecodeURIComponent } from "~/common/utils.js";

/**
 * @import {RenderArg} from "~/common/element.d.ts"
 * @import {SignalReader} from "~/common/signal.d.ts"
 * @import {Track} from "~/definitions/types.d.ts"
 * @import {Source} from "@specs/components/input/types.d.ts"
 * @import {TrackPools} from "@specs/components/orchestrator/scoped-tracks/types.d.ts"
 *
 * @typedef {"root" | "source" | "folder" | "track"} NodeKind
 * @typedef {{
 *   kind: NodeKind;
 *   key: string;
 *   parentKey: string | null;
 *   label: string;
 *   children: ExplorerNode[];
 *   scheme?: string;
 *   uri?: string;
 *   address?: string;
 *   track?: Track;
 *   fileName?: string;
 *   count?: number;
 * }} ExplorerNode
 * @typedef {{ root: ExplorerNode; index: Map<string, ExplorerNode> }} ExplorerTree
 * @typedef {{ label: string; action: string; shortcut?: string; checked?: boolean; disabled?: boolean }} MenuItem
 * @typedef {{ label: string; items: Array<MenuItem | { separator: true }> }} Menu
 */

const UI_STATE_KEY = "facets/themes/winamp/explorer/ui";

const ROOT_KEY = "root";

const DEFAULT_SIDEBAR_WIDTH = 200;
const MIN_SIDEBAR_WIDTH = 120;
const MAX_SIDEBAR_WIDTH = 600;

/**
 * A Windows 98 Explorer window for the collection, browsed as a folder tree
 * built from the paths of the tracks' URIs. Double-click a folder to open it
 * and a track to play it.
 */
class ExplorerElement extends DiffuseElement {
  constructor() {
    super();
    this.attachShadow({ mode: "open" });
  }

  // SIGNALS - DEPENDENCIES

  $tracks = signal(
    /** @type {DiffuseElement & { tracks: SignalReader<TrackPools> } | undefined} */ (
      undefined
    ),
  );

  $queue = signal(
    /** @type {import("~/components/engine/queue/element.js").CLASS | undefined} */ (
      undefined
    ),
  );

  $sources = signal(
    /** @type {import("~/components/orchestrator/sources/element.js").CLASS | undefined} */ (
      undefined
    ),
  );

  $output = signal(
    /** @type {import("@specs/components/output/types.d.ts").OutputElement | undefined} */ (
      undefined
    ),
  );

  // SIGNALS - UI

  $currentKey = signal(ROOT_KEY);
  $selectedKey = signal(/** @type {string | null} */ (null));
  $expanded = signal(new Set([ROOT_KEY]));
  $history = signal(/** @type {string[]} */ ([]));
  $future = signal(/** @type {string[]} */ ([]));
  $openMenu = signal(/** @type {string | null} */ (null));
  $view = signal(
    /** @type {"icons" | "list"} */ (
      loadUiState().view === "list" || loadUiState().view === "details"
        ? "list"
        : "icons"
    ),
  );
  $sidebarWidth = signal(
    normalizeSidebarWidth(loadUiState().sidebarWidth),
  );

  // COMPUTED

  /** @type {{ tracks: Track[]; sources: { [scheme: string]: Source[] }; tree: ExplorerTree } | undefined} */
  #treeCache;

  #tree = computed(() => {
    const tracks = this.$tracks.value?.tracks().available ?? [];
    const sources = this.$sources.value?.sources() ?? {};

    // `tracks()` also changes when the browser's search scope changes, but the
    // `available` pool is the same array. Reuse the built tree in that case.
    if (
      this.#treeCache && this.#treeCache.tracks === tracks &&
      this.#treeCache.sources === sources
    ) {
      return this.#treeCache.tree;
    }

    const tree = buildExplorerTree(tracks, sources);
    this.#treeCache = { tracks, sources, tree };
    return tree;
  });

  #currentNode = computed(() => {
    const tree = this.#tree();
    return tree.index.get(this.$currentKey.value) ?? tree.root;
  });

  #currentTracks = computed(() => this.#descendantTracks(this.#currentNode()));

  // LIFECYCLE

  /**
   * @override
   */
  connectedCallback() {
    super.connectedCallback();

    /** @type {DiffuseElement & { tracks: SignalReader<TrackPools> }} */
    const tracks = query(this, "tracks-selector");

    /** @type {import("~/components/engine/queue/element.js").CLASS} */
    const queue = query(this, "queue-engine-selector");

    /** @type {import("~/components/orchestrator/sources/element.js").CLASS} */
    const sources = query(this, "sources-orchestrator-selector");

    /** @type {import("@specs/components/output/types.d.ts").OutputElement} */
    const output = query(this, "output-selector");

    whenElementsDefined({ tracks, queue, sources, output }).then(() => {
      this.$tracks.value = tracks;
      this.$queue.value = queue;
      this.$sources.value = sources;
      this.$output.value = output;
    });

    document.addEventListener("click", this.#closeMenus);
    this.root().addEventListener("keydown", this.#onKeyDown);

    this.effect(() => {
      const width = this.$sidebarWidth.value;
      this.style.setProperty("--explorer-sidebar-width", `${width}px`);
    });

    // If the collection changes underneath us and the current folder no
    // longer exists, fall back to the root instead of showing a blank pane.
    this.effect(() => {
      const tree = this.#tree();
      if (!tree.index.has(this.$currentKey.value)) {
        this.$currentKey.value = ROOT_KEY;
      }
    });
  }

  /**
   * @override
   */
  disconnectedCallback() {
    super.disconnectedCallback();
    document.removeEventListener("click", this.#closeMenus);
    this.root().removeEventListener("keydown", this.#onKeyDown);
  }

  // ACTIONS

  /**
   * @param {string} key
   * @param {{ history?: boolean; future?: boolean }} [options]
   */
  #navigate(key, options = {}) {
    if (key === this.$currentKey.value) return;

    if (options.history !== false) {
      this.$history.value = [...this.$history.value, this.$currentKey.value];
    }

    if (options.future !== false) {
      this.$future.value = [];
    }

    this.$currentKey.value = key;
    this.$selectedKey.value = null;
    this.#expandAncestors(key);
  }

  back = () => {
    const history = this.$history.value;
    if (history.length === 0) return;

    const key = history[history.length - 1];
    this.$history.value = history.slice(0, -1);
    this.$future.value = [this.$currentKey.value, ...this.$future.value];
    this.#navigate(key, { history: false, future: false });
  };

  forward = () => {
    const future = this.$future.value;
    if (future.length === 0) return;

    const key = future[0];
    this.$future.value = future.slice(1);
    this.#navigate(key, { future: false });
  };

  up = () => {
    const node = this.#currentNode();
    if (!node.parentKey) return;
    this.#navigate(node.parentKey);
  };

  /**
   * @param {"icons" | "list"} view
   */
  setView = (view) => {
    this.$view.value = view;
    saveUiState({ view });
  };

  // RESIZING

  #maxSidebarWidth = () => {
    const body = this.root().querySelector(".explorer-body");
    const available = body instanceof HTMLElement ? body.clientWidth : 800;
    return Math.min(
      MAX_SIDEBAR_WIDTH,
      Math.max(MIN_SIDEBAR_WIDTH, available - 180),
    );
  };

  /**
   * @param {number} width
   * @param {boolean} [persist]
   */
  #setSidebarWidth(width, persist = false) {
    const next = clampSidebarWidth(width, this.#maxSidebarWidth());
    this.$sidebarWidth.value = next;
    if (persist) saveUiState({ sidebarWidth: next });
  }

  #startResize = (/** @type {MouseEvent} */ event) => {
    if (event.button !== 0) return;

    const pane = this.root().querySelector(".folders-pane");
    if (!(pane instanceof HTMLElement)) return;

    event.preventDefault();

    const startX = event.clientX;
    const startWidth = pane.getBoundingClientRect().width;
    const previousCursor = document.body.style.cursor;
    const previousUserSelect = document.body.style.userSelect;

    document.body.style.cursor = "col-resize";
    document.body.style.userSelect = "none";

    const onMove = (/** @type {MouseEvent} */ moveEvent) => {
      this.#setSidebarWidth(startWidth + (moveEvent.clientX - startX));
    };

    const cleanup = () => {
      document.removeEventListener("mousemove", onMove);
      document.removeEventListener("mouseup", cleanup);
      document.removeEventListener("mouseleave", cleanup);
      document.body.style.cursor = previousCursor;
      document.body.style.userSelect = previousUserSelect;
      saveUiState({ sidebarWidth: this.$sidebarWidth.value });
    };

    document.addEventListener("mousemove", onMove);
    document.addEventListener("mouseup", cleanup);
    document.addEventListener("mouseleave", cleanup);
  };

  #onSplitterKeyDown = (/** @type {KeyboardEvent} */ event) => {
    if (event.key !== "ArrowLeft" && event.key !== "ArrowRight") return;

    event.preventDefault();

    const pane = this.root().querySelector(".folders-pane");
    const current = pane instanceof HTMLElement
      ? pane.getBoundingClientRect().width
      : this.$sidebarWidth.value;
    const direction = event.key === "ArrowLeft" ? -16 : 16;

    this.#setSidebarWidth(current + direction, true);
  };

  /**
   * @param {ExplorerNode} node
   */
  #activate = (node) => {
    if (node.kind === "track" && node.track) {
      this.#queueTracks([node.track], { start: true });
      return;
    }

    this.#navigate(node.key);
    const pane = this.root().querySelector(".contents-pane");
    if (pane instanceof HTMLElement) pane.focus({ preventScroll: true });
  };

  /**
   * @param {Track[]} tracks
   * @param {{ inFront?: boolean; start?: boolean }} [options]
   */
  #queueTracks(tracks, options = {}) {
    if (tracks.length === 0) return;

    const queue = this.$queue.value;
    if (!queue) return;

    const wasIdle = !queue.now();
    queue.add({
      inFront: options.inFront ?? true,
      trackIds: tracks.map((track) => track.id),
    });

    // `add` already promotes the first item when the queue is idle; only
    // advance manually when something was already playing.
    if (options.start && !wasIdle) queue.shift();
  }

  /**
   * @param {ExplorerNode} node
   * @returns {Track[]}
   */
  #descendantTracks(node) {
    /** @type {Track[]} */
    const tracks = [];

    /** @param {ExplorerNode} current */
    const walk = (current) => {
      if (current.kind === "track" && current.track) {
        tracks.push(current.track);
        return;
      }
      current.children.forEach(walk);
    };

    walk(node);
    return tracks;
  }

  #folderTracks = () => this.#descendantTracks(this.#currentNode());

  #selectionTracks = () => {
    const selected = this.#selectedNode();
    if (!selected) return this.#folderTracks();
    if (selected.kind === "track" && selected.track) return [selected.track];
    return this.#descendantTracks(selected);
  };

  #playSelection = () => {
    this.#queueTracks(this.#selectionTracks(), { start: true });
  };

  #playFolder = () => {
    this.#queueTracks(this.#folderTracks(), { start: true });
  };

  #playNext = () => {
    this.#queueTracks(this.#selectionTracks(), { inFront: true });
  };

  #playFolderNext = () => {
    this.#queueTracks(this.#folderTracks(), { inFront: true });
  };

  #addToQueue = () => {
    this.#queueTracks(this.#selectionTracks(), { inFront: false });
  };

  #addFolderToQueue = () => {
    this.#queueTracks(this.#folderTracks(), { inFront: false });
  };

  /**
   * @param {string} key
   * @param {Event} event
   */
  #syncExpanded(key, event) {
    const details = event.currentTarget;
    if (!(details instanceof HTMLDetailsElement)) return;

    const expanded = new Set(this.$expanded.value);
    if (details.open === expanded.has(key)) return;

    if (details.open) {
      expanded.add(key);
    } else {
      expanded.delete(key);
    }

    this.$expanded.value = expanded;
  }

  /**
   * Reveal the given node in the tree by expanding its ancestors and itself.
   *
   * @param {string} key
   */
  #expandAncestors(key) {
    const tree = this.#tree();
    const expanded = new Set(this.$expanded.value);

    let node = tree.index.get(key);
    while (node) {
      expanded.add(node.key);
      node = node.parentKey ? tree.index.get(node.parentKey) : undefined;
    }

    this.$expanded.value = expanded;
  }

  /**
   * @returns {ExplorerNode | null}
   */
  #selectedNode() {
    const key = this.$selectedKey.value;
    if (!key) return null;
    return this.#tree().index.get(key) ?? null;
  }

  /**
   * @param {ExplorerNode[]} nodes
   * @param {Element} target
   */
  #contentsIndex(nodes, target) {
    const holder = target.closest("[data-node-index]");
    if (holder instanceof HTMLElement) {
      const index = Number(holder.dataset.nodeIndex);
      if (Number.isInteger(index) && index >= 0 && index < nodes.length) {
        return index;
      }
    }

    return nodes.findIndex((node) => node.key === this.$selectedKey.value);
  }

  /**
   * @param {KeyboardEvent} event
   * @param {Element} target
   */
  #handleContentsKeyDown(event, target) {
    const nodes = this.#currentNode().children;
    if (nodes.length === 0) return;

    if (event.key === "Enter") {
      const index = this.#contentsIndex(nodes, target);
      const node = index === -1 ? null : nodes[index];
      if (!node) return;
      event.preventDefault();
      this.$selectedKey.value = node.key;
      this.#activate(node);
      return;
    }

    const isList = this.$view.value === "list";
    const isVertical = event.key === "ArrowUp" || event.key === "ArrowDown";
    const isHorizontal = event.key === "ArrowLeft" ||
      event.key === "ArrowRight";
    if (!isVertical && !(isHorizontal && !isList)) return;

    const currentIndex = this.#contentsIndex(nodes, target);
    let nextIndex = currentIndex;

    if (currentIndex === -1) {
      nextIndex = event.key === "ArrowUp" || event.key === "ArrowLeft"
        ? nodes.length - 1
        : 0;
    } else if (isList) {
      const direction = event.key === "ArrowUp" ? -1 : 1;
      nextIndex = Math.max(
        0,
        Math.min(nodes.length - 1, currentIndex + direction),
      );
    } else {
      const items = [
        ...this.root().querySelectorAll(
          ".contents-pane .icon-grid .icon-item",
        ),
      ].filter((el) => el instanceof HTMLElement);

      if (items.length !== nodes.length) {
        const direction = event.key === "ArrowLeft"
          ? -1
          : event.key === "ArrowRight"
          ? 1
          : event.key === "ArrowUp"
          ? -1
          : 1;
        nextIndex = Math.max(
          0,
          Math.min(nodes.length - 1, currentIndex + direction),
        );
      } else {
        /** @type {number[][]} */
        const rows = [];
        /** @type {number | null} */
        let rowTop = null;
        items.forEach((item, index) => {
          const top = item.offsetTop;
          if (rowTop === null || top !== rowTop) {
            rows.push([]);
            rowTop = top;
          }
          rows[rows.length - 1].push(index);
        });

        const rowIndex = rows.findIndex((row) => row.includes(currentIndex));
        const colIndex = rowIndex === -1
          ? 0
          : rows[rowIndex].indexOf(currentIndex);

        switch (event.key) {
          case "ArrowRight":
            nextIndex = Math.min(nodes.length - 1, currentIndex + 1);
            break;
          case "ArrowLeft":
            nextIndex = Math.max(0, currentIndex - 1);
            break;
          case "ArrowDown": {
            const nextRow = rowIndex === -1 ? undefined : rows[rowIndex + 1];
            if (nextRow) {
              nextIndex = nextRow[Math.min(colIndex, nextRow.length - 1)];
            }
            break;
          }
          case "ArrowUp": {
            const prevRow = rowIndex === -1 ? undefined : rows[rowIndex - 1];
            if (prevRow) {
              nextIndex = prevRow[Math.min(colIndex, prevRow.length - 1)];
            }
            break;
          }
        }
      }
    }

    const nextNode = nodes[nextIndex];
    if (!nextNode) return;

    event.preventDefault();
    this.$selectedKey.value = nextNode.key;
    const nextEl = this.root().querySelector(
      `.contents-pane [data-node-index="${nextIndex}"]`,
    );
    if (nextEl instanceof HTMLElement) nextEl.focus();
  }

  #visibleTreeNodes() {
    const tree = this.#tree();
    const expanded = this.$expanded.value;

    /** @type {ExplorerNode[]} */
    const nodes = [];

    /** @param {ExplorerNode} node */
    const walk = (node) => {
      nodes.push(node);
      if (!expanded.has(node.key)) return;
      for (const child of node.children) {
        if (child.kind !== "track") walk(child);
      }
    };

    walk(tree.root);
    return nodes;
  }

  /** @param {string} key */
  #focusTreeNode(key) {
    const anchors = this.root().querySelectorAll(".folders-pane a");
    for (const anchor of anchors) {
      if (
        anchor instanceof HTMLAnchorElement &&
        anchor.dataset.treeKey === key
      ) {
        anchor.focus();
        return;
      }
    }
  }

  /**
   * @param {KeyboardEvent} event
   * @param {Element} target
   */
  #handleTreeKeyDown(event, target) {
    if (
      event.key !== "ArrowUp" && event.key !== "ArrowDown" &&
      event.key !== "ArrowLeft" && event.key !== "ArrowRight"
    ) {
      return;
    }

    const anchor = target.closest("a");
    if (!(anchor instanceof HTMLAnchorElement)) return;
    const key = anchor.dataset.treeKey;
    if (!key) return;

    const tree = this.#tree();
    const node = tree.index.get(key);
    if (!node) return;

    const folders = node.children.filter((child) => child.kind !== "track");
    const expanded = this.$expanded.value;

    if (event.key === "ArrowRight") {
      if (folders.length === 0) return;
      event.preventDefault();
      if (!expanded.has(node.key)) {
        this.$expanded.value = new Set([...expanded, node.key]);
      } else {
        const first = folders[0];
        this.#navigate(first.key);
        this.#focusTreeNode(first.key);
      }
      return;
    }

    if (event.key === "ArrowLeft") {
      if (folders.length > 0 && expanded.has(node.key)) {
        event.preventDefault();
        const next = new Set(expanded);
        next.delete(node.key);
        this.$expanded.value = next;
        return;
      }
      if (node.parentKey) {
        event.preventDefault();
        this.#navigate(node.parentKey);
        this.#focusTreeNode(node.parentKey);
      }
      return;
    }

    const visible = this.#visibleTreeNodes();
    const currentIndex = visible.findIndex((item) => item.key === node.key);
    if (currentIndex === -1) return;
    const direction = event.key === "ArrowUp" ? -1 : 1;
    const nextIndex = Math.max(
      0,
      Math.min(visible.length - 1, currentIndex + direction),
    );
    const nextNode = visible[nextIndex];
    if (!nextNode) return;

    event.preventDefault();
    this.#navigate(nextNode.key);
    this.#focusTreeNode(nextNode.key);
  }

  /**
   * @param {string} label
   */
  #toggleMenu(label) {
    this.$openMenu.value = this.$openMenu.value === label ? null : label;
  }

  /**
   * @param {string} action
   */
  #runMenuAction(action) {
    this.$openMenu.value = null;

    switch (action) {
      case "play":
        this.#playSelection();
        break;
      case "play-folder":
        this.#playFolder();
        break;
      case "play-next":
        this.#playNext();
        break;
      case "play-folder-next":
        this.#playFolderNext();
        break;
      case "add-to-queue":
        this.#addToQueue();
        break;
      case "add-folder-to-queue":
        this.#addFolderToQueue();
        break;
      case "view-icons":
        this.setView("icons");
        break;
      case "view-list":
        this.setView("list");
        break;
      case "back":
        this.back();
        break;
      case "forward":
        this.forward();
        break;
      case "up":
        this.up();
        break;
      case "close":
        this.closest("dtw-window")?.removeAttribute("open");
        break;
      case "about":
        alert(
          "Explorer\n\n" +
            "Browses your collection as folders derived from track URIs.",
        );
        break;
    }
  }

  #isLoading = () => {
    const output = this.$output.value;
    if (!output) return true;

    try {
      return output.tracks.collection().state !== "loaded";
    } catch {
      // The output orchestrator may not have rendered its inner output yet.
      return true;
    }
  };

  // EVENTS

  #closeMenus = (/** @type {MouseEvent} */ event) => {
    if (this.$openMenu.value === null) return;

    const inside = event.composedPath().some((target) =>
      target instanceof HTMLElement && target.classList.contains("menu-bar")
    );
    if (inside) return;

    this.$openMenu.value = null;
  };

  #onKeyDown = (/** @type {Event} */ event) => {
    if (!(event instanceof KeyboardEvent)) return;

    if (event.key === "Escape") {
      this.$openMenu.value = null;
      return;
    }

    if (
      (event.altKey && event.key === "ArrowLeft") ||
      (event.key === "Backspace" && !event.altKey && !event.ctrlKey)
    ) {
      event.preventDefault();
      this.back();
      return;
    }

    if (event.altKey && event.key === "ArrowRight") {
      event.preventDefault();
      this.forward();
      return;
    }

    if (event.altKey && event.key === "ArrowUp") {
      event.preventDefault();
      this.up();
      return;
    }

    if (event.altKey || event.ctrlKey || event.metaKey) return;

    const target = event.target;
    if (!(target instanceof Element)) return;

    if (target.closest(".contents-pane")) {
      this.#handleContentsKeyDown(event, target);
      return;
    }

    if (target.closest(".folders-pane")) {
      this.#handleTreeKeyDown(event, target);
    }
  };

  // RENDER

  /**
   * @param {RenderArg} _
   */
  render({ html: tag }) {
    const tree = this.#tree();
    const node = this.#currentNode();
    const canBack = this.$history.value.length > 0;
    const canForward = this.$future.value.length > 0;
    const canUp = node.parentKey !== null;
    const children = node.children;
    const selected = this.#selectedNode();
    const totalTracks = this.#currentTracks();

    return tag`
      <link rel="stylesheet" href="vendor/98.css" />
      <link rel="stylesheet" href="facets/themes/winamp/98-scrollbar.css" />
      <link rel="stylesheet" href="facets/themes/winamp/98-vars.css" />
      <link rel="stylesheet" href="facets/themes/winamp/explorer/element.css" />

      <div class="explorer">
        ${this.#renderMenuBar(canBack, canForward, canUp)}
        ${this.#renderToolbar(canBack, canForward, canUp)}
        ${this.#renderAddressBar(node)}

        <div class="explorer-body">
          <div class="folders-pane">
            <div class="folders-header status-bar-field">
              <img
                src="images/icons/windows_98/directory_closed-3.png"
                width="16"
                height="16"
                alt=""
              />
              <span>Folders</span>
            </div>
            <div class="folders-scroll">${this.#renderTree(tree)}</div>
          </div>

          <div
            class="splitter"
            role="separator"
            aria-orientation="vertical"
            aria-label="Resize sidebar"
            tabindex="0"
            @mousedown="${this.#startResize}"
            @keydown="${this.#onSplitterKeyDown}"
          ></div>

          <div class="contents-pane sunken-panel" tabindex="-1">
            ${
      this.#isLoading() && children.length === 0
        ? tag`<div class="empty-folder">Loading collection…</div>`
        : children.length === 0
        ? tag`<div class="empty-folder">This folder is empty.</div>`
        : this.$view.value === "list"
        ? this.#renderList(children)
        : this.#renderIcons(children)
    }
          </div>
        </div>

        ${this.#renderStatusBar(children, selected, totalTracks)}
      </div>
    `;
  }

  /**
   * @param {boolean} canBack
   * @param {boolean} canForward
   * @param {boolean} canUp
   */
  #renderMenuBar(canBack, canForward, canUp) {
    const view = this.$view.value;
    const open = this.$openMenu.value;

    /** @type {Menu[]} */
    const menus = [
      {
        label: "File",
        items: [
          { label: "Play", action: "play", shortcut: "Enter" },
          { label: "Play folder", action: "play-folder" },
          { separator: true },
          { label: "Play next", action: "play-next" },
          { label: "Play folder next", action: "play-folder-next" },
          { separator: true },
          { label: "Add to queue", action: "add-to-queue" },
          { label: "Add folder to queue", action: "add-folder-to-queue" },
          { separator: true },
          { label: "Close", action: "close" },
        ],
      },
      {
        label: "View",
        items: [
          {
            label: "Icons",
            action: "view-icons",
            checked: view === "icons",
          },
          {
            label: "List",
            action: "view-list",
            checked: view === "list",
          },
        ],
      },
      {
        label: "Go",
        items: [
          {
            label: "Back",
            action: "back",
            shortcut: "Alt+Left",
            disabled: !canBack,
          },
          {
            label: "Forward",
            action: "forward",
            shortcut: "Alt+Right",
            disabled: !canForward,
          },
          { label: "Up", action: "up", shortcut: "Alt+Up", disabled: !canUp },
        ],
      },
      {
        label: "Help",
        items: [{ label: "About Explorer", action: "about" }],
      },
    ];

    return html`
      <div class="menu-bar" role="menubar">
        ${menus.map((menu) =>
          html`
            <div class="menu-bar-item ${open === menu.label ? "open" : ""}">
              <button
                aria-label="${menu.label}"
                aria-haspopup="true"
                aria-expanded="${open === menu.label ? "true" : "false"}"
                @click="${(/** @type {MouseEvent} */ event) => {
                  event.stopPropagation();
                  this.#toggleMenu(menu.label);
                }}"
              ><u>${menu.label[0]}</u>${menu.label.slice(1)}</button>

              <ul class="menu" role="menu">
                ${menu.items.map((item) =>
                  "separator" in item
                    ? html`<li class="divider" role="separator"></li>`
                    : html`
                      <li
                        role="menuitem"
                        class="${item.disabled ? "disabled" : ""}"
                        @click="${() => {
                          if (!item.disabled) {
                            this.#runMenuAction(item.action);
                          }
                        }}"
                      >
                        ${item.checked ? "✓ " : "\u00A0\u00A0"}${item
                          .label}${item
                            .shortcut
                          ? html`<span>${item.shortcut}</span>`
                          : ""}
                      </li>
                    `
                )}
              </ul>
            </div>
          `
        )}
      </div>
    `;
  }

  /**
   * @param {boolean} canBack
   * @param {boolean} canForward
   * @param {boolean} canUp
   */
  #renderToolbar(canBack, canForward, canUp) {
    const view = this.$view.value;

    return html`
      <div class="toolbar">
        <button
          class="tool-button"
          title="Back (Alt+Left)"
          ?disabled="${!canBack}"
          @click="${this.back}"
        >
          <img
            class="nav-icon"
            src="images/icons/windows_98/extracted/explorer_back.png"
            width="16"
            height="16"
            alt=""
          /><span>Back</span>
        </button>
        <button
          class="tool-button"
          title="Forward (Alt+Right)"
          ?disabled="${!canForward}"
          @click="${this.forward}"
        >
          <img
            class="nav-icon"
            src="images/icons/windows_98/extracted/explorer_forward.png"
            width="16"
            height="16"
            alt=""
          /><span>Forward</span>
        </button>
        <button
          class="tool-button"
          title="Up one level (Alt+Up)"
          ?disabled="${!canUp}"
          @click="${this.up}"
        >
          <img
            class="nav-icon"
            src="images/icons/windows_98/extracted/explorer_up.png"
            width="16"
            height="16"
            alt=""
          /><span>Up</span>
        </button>

        <div class="toolbar-separator"></div>

        <button
          class="tool-button"
          title="Icons"
          aria-pressed="${view === "icons" ? "true" : "false"}"
          @click="${() => this.setView("icons")}"
        >
          <img
            class="nav-icon"
            src="images/icons/windows_98/extracted/explorer_icons.png"
            width="16"
            height="16"
            alt=""
          /><span>Icons</span>
        </button>
        <button
          class="tool-button"
          title="List"
          aria-pressed="${view === "list" ? "true" : "false"}"
          @click="${() => this.setView("list")}"
        >
          <img
            class="nav-icon"
            src="images/icons/windows_98/extracted/explorer_list.png"
            width="16"
            height="16"
            alt=""
          /><span>List</span>
        </button>
      </div>
    `;
  }

  /**
   * @param {ExplorerNode} node
   */
  #renderAddressBar(node) {
    const address = node.address ?? "";

    return html`
      <div class="address-bar field-row">
        <label>Address</label>
        <div class="address-field field-border">
          <span class="address-path" title="${address}">${address}</span>
        </div>
      </div>
    `;
  }

  /**
   * @param {ExplorerTree} tree
   */
  #renderTree(tree) {
    const expanded = this.$expanded.value;
    const currentKey = this.$currentKey.value;

    /**
     * @param {ExplorerNode} node
     * @returns {import("lit-html").TemplateResult}
     */
    const renderNode = (node) => {
      const folders = node.children.filter((child) => child.kind !== "track");
      const hasFolders = folders.length > 0;
      const isExpanded = expanded.has(node.key);
      const isCurrent = node.key === currentKey;

      const link = html`
        <a
          href="#"
          class="${isCurrent ? "current" : ""}"
          title="${node.label}"
          data-tree-key="${node.key}"
          @click="${(/** @type {MouseEvent} */ event) => {
            event.preventDefault();
            this.#navigate(node.key);
          }}"
        >
          <img src="${nodeIcon(node)}" width="16" height="16" alt="" />
          <span>${node.label}</span>
        </a>
      `;

      return html`
        <li>
          ${hasFolders
            ? html`
              <details
                ?open="${isExpanded}"
                @toggle="${(/** @type {Event} */ event) =>
                  this.#syncExpanded(node.key, event)}"
              >
                <summary>${link}</summary>
                <ul>${folders.map(renderNode)}</ul>
              </details>
            `
            : link}
        </li>
      `;
    };

    return html`<ul class="tree-view">${renderNode(tree.root)}</ul>`;
  }

  /**
   * @param {ExplorerNode[]} nodes
   */
  #renderIcons(nodes) {
    const selected = this.$selectedKey.value;

    return html`
      <div class="icon-grid">
        ${nodes.map((node, index) => {
          const isSelected = node.key === selected;
          const tabindex = isSelected || (!selected && index === 0) ? 0 : -1;
          return html`
            <button
              class="icon-item ${isSelected ? "selected" : ""}"
              title="${nodeTooltip(node)}"
              tabindex="${tabindex}"
              data-node-index="${index}"
              @click="${(/** @type {MouseEvent} */ event) => {
                this.$selectedKey.value = node.key;
                if (event.currentTarget instanceof HTMLElement) {
                  event.currentTarget.focus();
                }
              }}"
              @dblclick="${() => this.#activate(node)}"
            >
              <img src="${nodeIcon(node)}" width="32" height="32" alt="" />
              <span class="icon-label">${node.label}</span>
            </button>
          `;
        })}
      </div>
    `;
  }

  /**
   * @param {ExplorerNode[]} nodes
   */
  #renderList(nodes) {
    const selected = this.$selectedKey.value;

    return html`
      <table class="interactive list-table">
        <thead>
          <tr>
            <th>Name</th>
          </tr>
        </thead>
        <tbody>
          ${nodes.map((node, index) => {
            const isSelected = node.key === selected;
            const tabindex = isSelected || (!selected && index === 0)
              ? 0
              : -1;
            return html`
              <tr
                class="${isSelected ? "highlighted" : ""}"
                tabindex="${tabindex}"
                data-node-index="${index}"
                @click="${(/** @type {MouseEvent} */ event) => {
                  this.$selectedKey.value = node.key;
                  if (event.currentTarget instanceof HTMLElement) {
                    event.currentTarget.focus();
                  }
                }}"
                @dblclick="${() => this.#activate(node)}"
              >
                <td>
                  <span class="name-cell">
                    <img src="${nodeIcon(
                      node,
                    )}" width="16" height="16" alt="" />
                    <span title="${nodeTooltip(node)}">${entryName(
                      node,
                    )}</span>
                  </span>
                </td>
              </tr>
            `;
          })}
        </tbody>
      </table>
    `;
  }

  /**
   * @param {ExplorerNode[]} children
   * @param {ExplorerNode | null} selected
   * @param {Track[]} totalTracks
   */
  #renderStatusBar(children, selected, totalTracks) {
    const total = totalTracks.reduce(
      (sum, track) => sum + (track.stats?.duration ?? 0),
      0,
    );

    return html`
      <div class="status-bar">
        <p class="status-bar-field">${children
          .length} object${children.length === 1 ? "" : "s"}</p>
        <p class="status-bar-field">${total > 0
          ? formatTotalDuration(total)
          : ""}</p>
        <p class="status-bar-field">${selected ? selected.label : ""}</p>
      </div>
    `;
  }
}

export default ExplorerElement;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ExplorerElement;
export const NAME = "dtw-explorer";

defineElement(NAME, ExplorerElement);

////////////////////////////////////////////
// TREE
////////////////////////////////////////////

/**
 * Build a folder tree from track URIs, using the configured sources as the
 * top-level drives so their labels are shown instead of raw schemes/hosts.
 *
 * @param {Track[]} tracks
 * @param {{ [scheme: string]: Source[] }} sources
 * @returns {ExplorerTree}
 */
function buildExplorerTree(tracks, sources) {
  /** @type {Map<string, ExplorerNode>} */
  const index = new Map();

  /** @type {ExplorerNode} */
  const root = {
    kind: "root",
    key: ROOT_KEY,
    parentKey: null,
    label: "My Computer",
    address: "",
    children: [],
  };
  index.set(root.key, root);

  /** @type {Map<string, ExplorerNode>} */
  const sourcesByPrefix = new Map();

  /**
   * @param {string} scheme
   * @param {string} uri
   * @param {string} label
   * @returns {ExplorerNode}
   */
  const addSource = (scheme, uri, label) => {
    const key = `src:${uri}`;
    const existing = index.get(key);
    if (existing) return existing;

    /** @type {ExplorerNode} */
    const node = {
      kind: "source",
      key,
      parentKey: root.key,
      label,
      address: uriPath(uri),
      children: [],
      scheme,
      uri,
    };

    index.set(key, node);
    root.children.push(node);
    sourcesByPrefix.set(stripQuery(uri), node);
    return node;
  };

  // Configured sources first, so their labels win over fallback hosts.
  for (const [scheme, list] of Object.entries(sources)) {
    for (const source of list) {
      addSource(scheme, source.uri, source.label || source.uri);
    }
  }

  for (const track of tracks) {
    if (!track.uri) continue;

    const trackKey = stripQuery(track.uri);
    /** @type {ExplorerNode | null} */
    let parent = null;
    let parentPrefix = "";

    for (const [prefix, sourceNode] of sourcesByPrefix) {
      if (!matchesSourcePrefix(trackKey, prefix)) continue;
      if (prefix.length < parentPrefix.length) continue;
      parent = sourceNode;
      parentPrefix = prefix;
    }

    if (!parent) {
      const scheme = schemeOf(track.uri);
      const host = hostOf(track.uri);
      const uri = host ? `${scheme}://${host}` : `${scheme}://`;
      parent = addSource(scheme, uri, host || scheme);
    }

    const segments = relativeSegments(trackKey, parent);
    const rawFileName = segments.length > 0
      ? segments[segments.length - 1]
      : "";
    const fileName = rawFileName
      ? safeDecodeURIComponent(rawFileName)
      : firkinBlobName(track.uri);
    const trackNodeKey = `track:${track.id}`;

    // A track could be present twice while the collection is updating.
    if (index.has(trackNodeKey)) continue;

    let directory = parent;
    let directoryKey = parent.key;

    for (let i = 0; i < segments.length - 1; i++) {
      const segment = segments[i];
      directoryKey += `/${segment}`;

      let next = index.get(directoryKey);
      if (!next) {
        const label = safeDecodeURIComponent(segment) || segment;

        /** @type {ExplorerNode} */
        next = {
          kind: "folder",
          key: directoryKey,
          parentKey: directory.key,
          label,
          address: joinPath(directory.address ?? "/", label),
          children: [],
        };
        index.set(directoryKey, next);
        directory.children.push(next);
      }

      directory = next;
    }

    /** @type {ExplorerNode} */
    const trackNode = {
      kind: "track",
      key: trackNodeKey,
      parentKey: directory.key,
      label: displayName(track, fileName),
      address: joinPath(directory.address ?? "/", fileName || track.id),
      fileName,
      children: [],
      track,
    };

    index.set(trackNodeKey, trackNode);
    directory.children.push(trackNode);
  }

  countTracks(root);
  sortNodes(root);
  return { root, index };
}

/**
 * @param {ExplorerNode} node
 */
function sortNodes(node) {
  node.children.sort((a, b) => {
    const aIsTrack = a.kind === "track";
    const bIsTrack = b.kind === "track";

    if (aIsTrack !== bIsTrack) return aIsTrack ? 1 : -1;

    if (aIsTrack && bIsTrack) {
      return compareTracks(a, b);
    }

    return a.label.localeCompare(b.label, undefined, { sensitivity: "base" });
  });

  node.children.forEach(sortNodes);
}

/**
 * @param {ExplorerNode} a
 * @param {ExplorerNode} b
 */
function compareTracks(a, b) {
  return (a.fileName ?? a.label).localeCompare(
    b.fileName ?? b.label,
    undefined,
    {
      numeric: true,
      sensitivity: "base",
    },
  );
}

/**
 * Count the tracks beneath each node so folders can show their contents
 * without walking the tree again on every render.
 *
 * @param {ExplorerNode} node
 * @returns {number}
 */
function countTracks(node) {
  if (node.kind === "track") {
    node.count = 1;
    return 1;
  }

  let count = 0;
  for (const child of node.children) count += countTracks(child);
  node.count = count;
  return count;
}

////////////////////////////////////////////
// HELPERS
////////////////////////////////////////////

/**
 * @param {string} uri
 * @returns {string}
 */
function stripQuery(uri) {
  const index = uri.indexOf("?");
  return index === -1 ? uri : uri.slice(0, index);
}

/**
 * @param {string} uri
 * @returns {string}
 */
function schemeOf(uri) {
  const index = uri.indexOf(":");
  return index === -1 ? uri : uri.slice(0, index);
}

/**
 * @param {string} uri
 * @returns {string}
 */
function hostOf(uri) {
  try {
    return new URL(uri).host;
  } catch {
    return "";
  }
}

/**
 * The decoded path component of a URI, used for the address bar. Queries and
 * credentials are deliberately excluded.
 *
 * @param {string} uri
 * @returns {string}
 */
function uriPath(uri) {
  let pathname = "";

  try {
    pathname = new URL(uri).pathname;
  } catch {
    const index = uri.indexOf("://");
    const rest = index === -1 ? uri : uri.slice(index + 3);
    const slash = rest.indexOf("/");
    pathname = slash === -1 ? "" : rest.slice(slash);
  }

  pathname = safeDecodeURIComponent(pathname);
  if (pathname.length > 1 && pathname.endsWith("/")) {
    pathname = pathname.slice(0, -1);
  }
  return pathname || "/";
}

/**
 * @param {string} base
 * @param {string} segment
 * @returns {string}
 */
function joinPath(base, segment) {
  if (!base) return `/${segment}`;
  return base.endsWith("/") ? `${base}${segment}` : `${base}/${segment}`;
}

/**
 * Path segments relative to the source's own URI, so a source pointed at
 * `https://example.com/Music` shows `Album One` at its root instead of
 * repeating `Music`.
 *
 * @param {string} trackKey
 * @param {ExplorerNode} sourceNode
 * @returns {string[]}
 */
function relativeSegments(trackKey, sourceNode) {
  const prefix = stripQuery(sourceNode.uri ?? "");
  let segments =
    (prefix && trackKey.startsWith(prefix)
      ? trackKey.slice(prefix.length)
      : trackKey)
      .split("/")
      .filter(Boolean);

  // Firkin wraps account files in a synthetic /files/ directory and generic
  // blobs in /blob/<cid>; hide those implementation details in the tree.
  if (sourceNode.scheme === "firkin") {
    if (segments[0] === "files") segments = segments.slice(1);
    else if (segments[0] === "blob") segments = [];
  }

  return segments;
}

/**
 * Display name for a generic Firkin blob, taken from its `?name=` query or
 * falling back to the CID.
 *
 * @param {string} uri
 * @returns {string}
 */
function firkinBlobName(uri) {
  const query = uri.indexOf("?");
  if (query !== -1) {
    const name = new URLSearchParams(uri.slice(query + 1)).get("name");
    if (name) return name;
  }

  const match = /^firkin:\/\/[^/]+\/blob\/([^/?#]+)/.exec(uri);
  return match ? match[1] : "";
}

/**
 * Match a track to a source at a path boundary, so `/Music` does not absorb
 * tracks from `/Music Videos`.
 *
 * @param {string} uri
 * @param {string} prefix
 * @returns {boolean}
 */
function matchesSourcePrefix(uri, prefix) {
  if (uri === prefix) return true;
  if (!uri.startsWith(prefix)) return false;
  if (prefix.endsWith("://")) return true;
  if (prefix.endsWith("/")) return true;
  return uri[prefix.length] === "/";
}

/**
 * @param {Track} track
 * @param {string} fileName
 * @returns {string}
 */
function displayName(track, fileName) {
  const title = track.tags?.title?.trim();
  if (title) return title;
  if (fileName) return fileName;
  return track.uri;
}

/**
 * @param {ExplorerNode} node
 * @returns {string}
 */
function nodeIcon(node) {
  if (node.kind === "root") return "images/icons/windows_98/windows-0.png";
  if (node.kind === "source") return sourceIcon(node.scheme ?? "");
  if (node.kind === "folder") {
    return "images/icons/windows_98/directory_closed-3.png";
  }
  return "images/icons/windows_98/cd_audio_cd_a-0.png";
}

/**
 * @param {string} scheme
 * @returns {string}
 */
function sourceIcon(scheme) {
  switch (scheme) {
    case "local":
      return "images/icons/windows_98/cd_drive-0.png";
    case "ephemeral+cache":
      return "images/icons/windows_98/media_player-0.png";
    case "icecast":
      return "images/icons/windows_98/connected_world-0.png";
    default:
      return "images/icons/windows_98/network_drive_world-0.png";
  }
}

/**
 * @param {ExplorerNode} node
 * @returns {string}
 */
function nodeTooltip(node) {
  if (node.kind === "track" && node.track) return node.track.uri;

  const count = node.count ?? 0;
  return count > 0
    ? `${node.label} (${count} item${count === 1 ? "" : "s"})`
    : node.label;
}

/**
 * @param {ExplorerNode} node
 * @returns {string}
 */
function entryName(node) {
  if (node.kind === "track") return node.fileName || node.label;
  return node.label;
}

/**
 * @param {number} ms
 * @returns {string}
 */
function formatTotalDuration(ms) {
  const totalSeconds = Math.round(ms / 1000);
  const hours = Math.floor(totalSeconds / 3600);
  const minutes = Math.round((totalSeconds % 3600) / 60);

  if (hours > 0 && minutes > 0) return `${hours} hr ${minutes} min`;
  if (hours > 0) return `${hours} hr`;
  if (minutes > 0) return `${minutes} min`;
  return `${totalSeconds} sec`;
}

////////////////////////////////////////////
// UI STATE
////////////////////////////////////////////

/**
 * @returns {{ view?: "icons" | "list" | "details"; sidebarWidth?: number }}
 */
function loadUiState() {
  try {
    const parsed = JSON.parse(localStorage.getItem(UI_STATE_KEY) ?? "{}");
    return parsed && typeof parsed === "object" ? parsed : {};
  } catch {
    return {};
  }
}

/**
 * @param {{ view?: "icons" | "list"; sidebarWidth?: number }} patch
 */
function saveUiState(patch) {
  try {
    localStorage.setItem(
      UI_STATE_KEY,
      JSON.stringify({ ...loadUiState(), ...patch }),
    );
  } catch {
    // Storage may be unavailable; settings still work for this session.
  }
}

/**
 * @param {unknown} value
 * @returns {number}
 */
function normalizeSidebarWidth(value) {
  if (typeof value !== "number" || !Number.isFinite(value)) {
    return DEFAULT_SIDEBAR_WIDTH;
  }
  return clampSidebarWidth(value);
}

/**
 * @param {number} value
 * @param {number} [max]
 * @returns {number}
 */
function clampSidebarWidth(value, max = MAX_SIDEBAR_WIDTH) {
  return Math.min(
    Math.max(value, MIN_SIDEBAR_WIDTH),
    Math.max(MIN_SIDEBAR_WIDTH, max),
  );
}
