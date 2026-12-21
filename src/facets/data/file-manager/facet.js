import * as TID from "@atcute/tid";
import * as IDB from "idb-keyval";
import { html, nothing, render as litRender } from "lit-html";

import * as Output from "~/common/output.js";
import {
  CACHE_KEY_PREFIX,
  SCHEME as SCHEME_EPHEMERAL_CACHE,
} from "~/components/input/ephemeral-cache/constants.js";
import {
  parseBlobURI,
  SCHEME as SCHEME_FIRKIN,
} from "~/common/firkin/files.js";
import {
  parseFileURI as parseAtprotoFileURI,
  parseSourceURI as parseAtprotoSourceURI,
  SCHEME as SCHEME_ATPROTO,
} from "~/common/atproto/files.js";
import { isAudioFile } from "~/components/input/common.js";
import {
  CLASS as AudioFileMetadata,
  NAME as AUDIO_FILE_NAME,
} from "~/components/metadata/audio-file/element.js";
import { SCHEME as SCHEME_DROPBOX } from "~/components/input/dropbox/constants.js";
import {
  buildURI,
  parseURI as parseS3URI,
} from "~/components/input/s3/common.js";
import { SCHEME as SCHEME_S3 } from "~/components/input/s3/constants.js";
import {
  buildURI as buildWebdavURI,
  parseURI as parseWebdavURI,
} from "~/components/input/webdav/common.js";
import { SCHEME as SCHEME_WEBDAV } from "~/components/input/webdav/constants.js";
import { effect, signal } from "~/common/signal.js";
import { safeDecodeURIComponent } from "~/common/utils.js";
import foundation from "~/common/foundation.js";

/**
 * @import { TemplateResult } from "lit-html"
 * @import {Track} from "~/definitions/types.d.ts"
 * @import {UploadElement} from "@specs/components/upload/types.d.ts"
 * @import {Bucket} from "@specs/components/input/s3/types.d.ts"
 * @import {Server} from "@specs/components/input/webdav/types.d.ts"
 */

/** Human-readable labels for upload component schemes. */
/** @type {Record<string, string>} */
const SCHEME_LABELS = {
  [SCHEME_ATPROTO]: "Atmosphere",
  [SCHEME_DROPBOX]: "Dropbox",
  [SCHEME_FIRKIN]: "Firkin",
  [SCHEME_S3]: "S3",
  [SCHEME_WEBDAV]: "WebDAV",
};

/** Directory in the cloud where uploaded files are stored. */
const UPLOAD_DIRECTORY = "/Diffuse";

/** IDB key for persisting the sync scheme across sessions. */
const SYNC_SCHEME_KEY = "file-manager:sync-scheme";

/** IDB key for storing a pending delete path (retried after reconnection). */
const PENDING_DELETE_KEY = "file-manager:pending-delete";

/** IDB key for a persisted map of CID → original filename, so the
 * "Artist - Title" label survives upload (remote tracks) and reloads. */
const CID_NAMES_KEY = "file-manager:cid-names";

foundation.setup({ title: "File Manager" });

////////////////////////////////////////////
// SETUP
////////////////////////////////////////////

const [
  inputConfigurator,
  outputOrchestrator,
  uploadConfigurator,
  sourcesOrchestrator,
  processOrchestrator,
] = await Promise.all([
  foundation.configurator.input(),
  foundation.orchestrator.output(),
  foundation.configurator.upload(),
  foundation.orchestrator.sources(),
  foundation.orchestrator.processTracks({ disableWhenReady: true }),
]);

await Promise.all([
  customElements.whenDefined(inputConfigurator.localName),
  customElements.whenDefined(outputOrchestrator.localName),
  customElements.whenDefined(uploadConfigurator.localName),
  customElements.whenDefined(sourcesOrchestrator.localName),
  customElements.whenDefined(processOrchestrator.localName),
]);

/** Maps ephemeral cache URIs to their original filename. */
const ephemeralNames = new Map();

/** Maps a content CID to its original filename. Persisted to IDB so the label
 * is available for remote tracks (after upload) and across reloads. */
const cidNames = new Map();

/** Bumped whenever `ephemeralNames` or `cidNames` is updated so the reactive
 * effect re-fires (they're plain Maps, not signals). */
const namesVersion = signal(0);

/** Tracks the upload button state: "idle", "caching", or "uploading". */
const uploadState = signal(
  /** @type {"idle" | "caching" | "uploading"} */ ("idle"),
);

/** The scheme currently being synced with (e.g. "dropbox"), or null. */
const syncScheme = signal(/** @type {string | null} */ (null));

/** Track URIs whose deletion is in flight. They are filtered out of the lists
 * immediately, so deleting doesn't wait for the (possibly slow) cloud
 * round-trip. */
const pendingRemovals = signal(/** @type {Set<string>} */ (new Set()));

////////////////////////////////////////////
// UI
////////////////////////////////////////////

/**
 * @typedef {{ name: string; subtitle?: string; onRemove: () => void }} FileItem
 */

/**
 * Renders the File Manager layout (left: logo, title, description; right: the
 * supplied content, an error callout, and a summary card per group of tracks)
 * and returns helpers to update it.
 *
 * Tracks are not listed inline. Each card summarises its group (local or
 * remote) and opens a dialog with the full list, where tracks can be deleted
 * individually.
 *
 * @param {Object} config
 * @param {string} config.title
 * @param {TemplateResult | string} config.description
 * @param {TemplateResult} [config.leftContent]
 * @param {TemplateResult} config.rightContent
 * @returns {{ setLocalItems: (items: FileItem[]) => void, setRemoteItems: (items: FileItem[], detail?: string) => void, setError: (message: string | TemplateResult | null) => void }}
 */
function setup({ title, description, leftContent, rightContent }) {
  const main = document.querySelector("main");
  if (!main) throw new Error("No <main> element");

  /**
   * A summary card for a group of tracks, plus a dialog with its full list.
   *
   * @param {"local" | "remote"} group
   * @param {string} label
   * @param {string} icon
   * @returns {TemplateResult}
   */
  const groupMarkup = (group, label, icon) =>
    html`
      <div id="${group}-section" class="file-group" hidden>
        <i class="file-group__icon ${icon}"></i>
        <div class="file-group__info">
          <h2 class="file-group__title">${label}</h2>
          <span id="${group}-summary" class="file-group__summary"></span>
        </div>
        <button id="${group}-show-all" class="button--small" type="button">
          Show all
        </button>
      </div>

      <dialog id="${group}-dialog" aria-labelledby="${group}-dialog-title">
        <div class="dialog-header">
          <strong id="${group}-dialog-title">${label}</strong>
          <button
            id="${group}-dialog-close"
            class="button--plain button--icon"
            type="button"
            aria-label="Close"
          >
            <i class="ph-fill ph-x"></i>
          </button>
        </div>
        <div class="file-filter">
          <i class="ph-bold ph-magnifying-glass" aria-hidden="true"></i>
          <input
            id="${group}-filter"
            type="search"
            placeholder="Filter tracks"
            autocomplete="off"
            spellcheck="false"
            aria-label="Filter ${label.toLowerCase()}"
          />
          <button
            id="${group}-filter-clear"
            class="button--plain button--icon"
            type="button"
            aria-label="Clear filter"
            hidden
          >
            <i class="ph-bold ph-x"></i>
          </button>
        </div>
        <div class="dialog-body">
          <ul id="${group}-list" class="file-list"></ul>
          <p id="${group}-empty" class="caption" hidden>
            No tracks in this group.
          </p>
        </div>
        <div class="dialog-footer">
          <button id="${group}-dialog-done" type="button">Done</button>
        </div>
      </dialog>
    `;

  litRender(
    html`
      <div class="facet__left">
        <div>
          <a href="./dashboard/" class="diffuse-logo-container">
            <svg viewBox="0 0 902 134" width="160">
              <title>Diffuse</title>
              <use
                xlink:href="images/diffuse-current.svg#diffuse"
                href="images/diffuse-current.svg#diffuse"
              ></use>
            </svg>
          </a>
        </div>
        <h1>${title}</h1>
        ${description}
        ${leftContent}
      </div>
      <div class="facet__right">
        ${rightContent}
        <div id="file-card-error" class="callout callout--danger" hidden></div>
        ${groupMarkup("local", "Local tracks", "ph-fill ph-folder-open")}
        ${groupMarkup("remote", "Remote tracks", "ph-fill ph-file-cloud")}
      </div>
    `,
    main,
  );

  /**
   * @param {"local" | "remote"} group
   */
  const groupUi = (group) => {
    /** @param {string} suffix @returns {HTMLElement} */
    const el = (
      suffix,
    ) => /** @type {HTMLElement} */ (main.querySelector(`#${group}-${suffix}`));

    return {
      section: el("section"),
      summary: el("summary"),
      showAll: /** @type {HTMLButtonElement} */ (el("show-all")),
      dialog: /** @type {HTMLDialogElement} */ (el("dialog")),
      dialogTitle: el("dialog-title"),
      list: el("list"),
      empty: el("empty"),
      filterInput: /** @type {HTMLInputElement} */ (el("filter")),
      filterClear: el("filter-clear"),
      filter: "",
    };
  };

  const localUi = groupUi("local");
  const remoteUi = groupUi("remote");
  const cardErrorEl =
    /** @type {HTMLElement} */ (main.querySelector("#file-card-error"));

  /** @type {FileItem[]} */
  let localItems = [];
  /** @type {FileItem[]} */
  let remoteItems = [];
  /** Label of the remote storage provider (e.g. "Dropbox"). */
  let remoteDetail = "";

  /**
   * @param {string | TemplateResult | null} message
   */
  const setError = (message) => {
    cardErrorEl.hidden = message === null;
    litRender(message ?? nothing, cardErrorEl);
  };

  /**
   * @param {"local" | "remote"} group
   */
  const renderGroup = (group) => {
    const ui = group === "local" ? localUi : remoteUi;
    const items = group === "local" ? localItems : remoteItems;
    const count = items.length;
    const noun = count === 1 ? "track" : "tracks";
    const query = ui.filter.trim().toLowerCase();
    const visibleItems = query
      ? items.filter(({ name, subtitle }) =>
        name.toLowerCase().includes(query) ||
        (subtitle ? subtitle.toLowerCase().includes(query) : false)
      )
      : items;

    ui.section.hidden = count === 0;
    ui.summary.textContent = group === "local"
      ? `${count} ${noun} cached on this device`
      : remoteDetail
      ? `${count} ${noun} synced with ${remoteDetail}`
      : `${count} ${noun}`;
    ui.filterClear.hidden = ui.filter.length === 0;
    ui.empty.hidden = visibleItems.length > 0;
    ui.empty.textContent = count === 0
      ? "No tracks in this group."
      : `No tracks match “${ui.filter.trim()}”.`;
    renderFileList(ui.list, visibleItems, group);
  };

  /**
   * @param {"local" | "remote"} group
   */
  const wireGroup = (group) => {
    const ui = group === "local" ? localUi : remoteUi;

    ui.showAll.addEventListener("click", () => {
      // Start from the full list every time the dialog opens, so a previously
      // typed filter can't hide tracks unexpectedly.
      ui.filter = "";
      ui.filterInput.value = "";
      renderGroup(group);
      ui.dialog.showModal();
      ui.filterInput.focus();
    });

    ui.filterInput.addEventListener("input", () => {
      ui.filter = ui.filterInput.value;
      renderGroup(group);
    });

    ui.filterClear.addEventListener("click", () => {
      ui.filter = "";
      ui.filterInput.value = "";
      renderGroup(group);
      ui.filterInput.focus();
    });

    for (
      const selector of [`#${group}-dialog-close`, `#${group}-dialog-done`]
    ) {
      /** @type {HTMLElement | null} */ (main.querySelector(selector))
        ?.addEventListener("click", () => ui.dialog.close());
    }
  };

  wireGroup("local");
  wireGroup("remote");

  /** @param {FileItem[]} items */
  const setLocalItems = (items) => {
    localItems = items;
    renderGroup("local");
  };

  /**
   * @param {FileItem[]} items
   * @param {string} [detail] - The remote storage provider's label.
   */
  const setRemoteItems = (items, detail = "") => {
    remoteItems = items;
    remoteDetail = detail;
    remoteUi.dialogTitle.textContent = detail
      ? `Remote tracks (${detail})`
      : "Remote tracks";
    renderGroup("remote");
  };

  return { setLocalItems, setRemoteItems, setError };
}

/**
 * Renders a list of file items into the given list element.
 *
 * @param {HTMLElement} listEl
 * @param {FileItem[]} items
 * @param {string} prefix - Unique prefix for popover IDs to avoid collisions.
 */
function renderFileList(listEl, items, prefix) {
  litRender(
    html`
      ${items.map(
        ({ name, subtitle, onRemove }, index) =>
          html`
            <li class="file-item">
              <div class="file-item__info">
                <span class="file-item__name">${name}</span>
                ${subtitle
                  ? html`<span class="file-item__subtitle monospace-font">${subtitle}</span>`
                  : null}
              </div>
              <button
                class="button--plain button--icon"
                aria-label="More"
                popovertarget="${prefix}-menu-${index}"
              >
                <i class="ph-fill ph-dots-three-outline-vertical"></i>
              </button>
              <div id="${prefix}-menu-${index}" class="dropdown" popover>
                ${subtitle
                  ? html`
                    <button
                      @click="${(/** @type {MouseEvent} */ e) => {
                        /** @type {HTMLElement | null} */ (/** @type {HTMLElement} */ (e
                          .currentTarget).closest("[popover]"))?.hidePopover();
                        navigator.clipboard?.writeText(subtitle).catch(
                          () => {},
                        );
                      }}"
                    >
                                          <i class="ph-fill ph-copy"></i>
                                          Copy CID
                                        </button>
                  `
                  : null}
                <button
                  @click="${(/** @type {MouseEvent} */ e) => {
                    /** @type {HTMLElement | null} */ (/** @type {HTMLElement} */ (e
                      .currentTarget).closest("[popover]"))?.hidePopover();
                    onRemove();
                  }}"
                >
                  <i class="ph-fill ph-skull"></i>
                  Delete
                </button>
              </div>
            </li>
          `,
      )}
    `,
    listEl,
  );
}

const { setLocalItems, setRemoteItems, setError } = setup({
  title: "File Manager",
  description: html`
    <p>Upload audio files to play them and optionally sync them with your cloud storage. These are automatically added as inputs (aka. sources) and then processed into playable tracks.</p>

    <p>
      <small style="display: block;">
        Got music stored elsewhere, or don't want Diffuse to manage your music? There's a bunch more options to <a href="l/?path=facets%2Fconnect%2Findex.tile">connect</a> to with just read-only access.
      </small>
    </p>
  `,

  leftContent: html`
    <div class="button-row"
      style="align-items: center; margin-top: var(--space-md)">
      <button id="upload-btn" popovertarget="upload-menu">
        <i id="upload-icon" class="ph-fill ph-cloud-arrow-up"></i>
        <span id="upload-label">Upload tracks</span>
      </button>
      <div id="upload-menu" class="dropdown" popover></div>
      <button id="stop-sync-btn" class="button--danger" hidden>
        <i class="ph-fill ph-cloud-slash"></i>
        <span id="stop-sync-label">Stop syncing</span>
      </button>
      <button id="process-btn">
        <i id="process-icon" class="ph-fill ph-arrows-clockwise"></i>
        <span id="process-label">Process</span>
      </button>
      <i id="upload-indicator"
        class="ph-bold ph-spinner animate-spin upload-indicator" hidden></i>
    </div>

    <dialog id="connect-source-dialog">
      <div class="dialog-header">
        <strong id="connect-source-title"></strong>
      </div>
      <form id="connect-source-form" class="dialog-body">
        <div id="connect-source-error" class="callout callout--danger" hidden
          style="margin: 0"></div>
        <div id="connect-source-existing" hidden></div>
        <div id="connect-source-fields"></div>
        <p id="connect-source-caption" class="caption" style="margin: 0"></p>
      </form>
      <div class="dialog-footer">
        <button id="connect-source-submit-btn" type="submit"
          form="connect-source-form"
          class="button--brand">Connect</button>
        <button id="connect-source-cancel-btn" type="button">Cancel</button>
      </div>
    </dialog>
  `,

  rightContent: html`
    <label class="dropzone" id="local-dropzone">
      <input id="local-dropzone-input" type="file" accept="audio/*" multiple
        hidden />
      <i class="ph-bold ph-upload-simple"></i>
      <span>Drop files or folders, or click to select files</span>
    </label>
    <div id="local-folder-row" class="button-row"
      style="margin-top: var(--space-2xs)">
      <button id="local-folder-btn" class="button--outlined button--small"
        type="button">
        <i class="ph-bold ph-folder-open"></i>
        Select a folder
      </button>
      <input id="local-folder-input" type="file" webkitdirectory multiple
        hidden />
    </div>
  `,
});

const dropzone = document.querySelector("#local-dropzone");
const dropzoneInput =
  /** @type {HTMLInputElement | null} */ (document.querySelector(
    "#local-dropzone-input",
  ));

const uploadBtn = /** @type {HTMLButtonElement | null} */ (
  document.querySelector("#upload-btn")
);
const uploadIcon = /** @type {HTMLElement | null} */ (document.querySelector(
  "#upload-icon",
));
const uploadLabel = /** @type {HTMLElement | null} */ (document.querySelector(
  "#upload-label",
));
const uploadMenu = /** @type {HTMLElement | null} */ (document.querySelector(
  "#upload-menu",
));

const stopSyncBtn = /** @type {HTMLButtonElement | null} */ (
  document.querySelector("#stop-sync-btn")
);
const stopSyncLabel = /** @type {HTMLElement | null} */ (
  document.querySelector("#stop-sync-label")
);
const uploadIndicator = /** @type {HTMLElement | null} */ (
  document.querySelector("#upload-indicator")
);

const processBtn = /** @type {HTMLButtonElement | null} */ (
  document.querySelector("#process-btn")
);
const processIcon = /** @type {HTMLElement | null} */ (
  document.querySelector("#process-icon")
);
const processLabel = /** @type {HTMLElement | null} */ (
  document.querySelector("#process-label")
);

dropzoneInput?.addEventListener("change", async () => {
  const files = Array.from(dropzoneInput.files ?? []).filter((f) =>
    isAudioFile(f.name)
  );
  dropzoneInput.value = "";
  if (files.length === 0) return;
  await cacheFiles(files);
});

const dropzoneFolderInput =
  /** @type {HTMLInputElement | null} */ (document.querySelector(
    "#local-folder-input",
  ));
const dropzoneFolderBtn = /** @type {HTMLButtonElement | null} */ (
  document.querySelector("#local-folder-btn")
);
const dropzoneFolderRow =
  /** @type {HTMLElement | null} */ (document.querySelector(
    "#local-folder-row",
  ));

// Folder selection uses the non-standard `webkitdirectory` attribute, which
// every current browser supports. Dragging folders onto the dropzone works
// regardless, so hide the button where it isn't available.
if (
  dropzoneFolderRow && !("webkitdirectory" in document.createElement("input"))
) {
  dropzoneFolderRow.hidden = true;
}

dropzoneFolderBtn?.addEventListener("click", () => {
  dropzoneFolderInput?.click();
});

dropzoneFolderInput?.addEventListener("change", async () => {
  const files = Array.from(dropzoneFolderInput.files ?? []).filter((f) =>
    isAudioFile(f.name)
  );
  dropzoneFolderInput.value = "";
  if (files.length === 0) return;
  await cacheFiles(files);
});

dropzone?.addEventListener("dragover", (e) => {
  e.preventDefault();
  dropzone.classList.add("dropzone--active");
});

dropzone?.addEventListener("dragleave", () => {
  dropzone.classList.remove("dropzone--active");
});

dropzone?.addEventListener("drop", async (e) => {
  e.preventDefault();
  dropzone.classList.remove("dropzone--active");

  const dragEvent = /** @type {DragEvent} */ (e);
  // `dataTransfer.files` is reliably populated in every browser, but Firefox
  // (and older Safari) can return `null` from `getAsFile()` for files dragged
  // in from the OS. Read the direct files from `files` and only use `items` to
  // additionally expand dropped directories via the (non-standard) entries API.
  const directFiles = Array.from(dragEvent.dataTransfer?.files ?? []);
  const items = Array.from(dragEvent.dataTransfer?.items ?? []);
  const files = await collectFiles(items, directFiles);
  if (files.length === 0) return;

  await cacheFiles(files);
});

stopSyncBtn?.addEventListener("click", () => stopSyncing());

////////////////////////////////////////////
// CONNECT SOURCE DIALOG
////////////////////////////////////////////

/**
 * @typedef {{
 *   id: string;
 *   label: string;
 *   required?: boolean;
 *   placeholder?: string;
 *   type?: "text" | "password";
 * }} ConnectField
 */

/**
 * Describes how to connect a source for a scheme without an OAuth flow,
 * so the file manager can host the connect form itself.
 *
 * @typedef {{
 *   scheme: string;
 *   fields: ConnectField[];
 *   build?: (values: Record<string, string>) => string;
 *   caption: string;
 *   unavailable?: string | TemplateResult;
 *   isSyncTarget?: (uri: string) => boolean;
 *   sourceParts: (uri: string) => { name: string; detail: string };
 * }} ConnectConfig
 */

/** @type {Record<string, ConnectConfig>} */
const CONNECT_CONFIGS = {
  [SCHEME_S3]: {
    scheme: SCHEME_S3,

    fields: [
      { id: "access-key", label: "Access key", required: true },
      {
        id: "secret-key",
        label: "Secret key",
        required: true,
        type: "password",
      },
      {
        id: "bucket-name",
        label: "Bucket name",
        required: true,
        placeholder: "my-bucket",
      },
      { id: "host", label: "Host", placeholder: "s3.amazonaws.com" },
      { id: "region", label: "Region", placeholder: "us-east-1" },
      { id: "path", label: "Path", placeholder: "/" },
    ],

    build: (values) => {
      /** @type {Bucket} */
      const bucket = {
        accessKey: values["access-key"],
        bucketName: values["bucket-name"],
        host: values.host
          ? values.host.replace(/^\w+:\/\//, "")
          : "s3.amazonaws.com",
        path: values.path || "/",
        region: values.region || "us-east-1",
        secretKey: values["secret-key"],
      };
      return buildURI(bucket);
    },

    caption: "Uploaded files are placed inside the bucket's path.",

    sourceParts: (uri) => {
      const parsed = parseS3URI(uri);
      if (!parsed) return { name: uri, detail: "" };
      return {
        name: parsed.bucket.bucketName || parsed.bucket.host,
        detail: parsed.bucket.host,
      };
    },
  },

  [SCHEME_WEBDAV]: {
    scheme: SCHEME_WEBDAV,

    fields: [
      {
        id: "host",
        label: "Host",
        required: true,
        placeholder: "music.example.com",
      },
      { id: "dir", label: "Directory", placeholder: "/" },
      { id: "username", label: "Username" },
      { id: "password", label: "Password", type: "password" },
    ],

    build: (values) => {
      /** @type {Server} */
      const server = {
        dir: values.dir || "/",
        host: values.host,
        password: values.password || "",
        username: values.username || "",
      };
      return buildWebdavURI(server);
    },

    caption: "Uploaded files are placed inside the server's directory.",

    sourceParts: (uri) => {
      const parsed = parseWebdavURI(uri);
      if (!parsed) return { name: uri, detail: "" };
      return {
        name: parsed.server.host,
        detail: parsed.server.dir,
      };
    },
  },

  [SCHEME_FIRKIN]: {
    scheme: SCHEME_FIRKIN,

    fields: [],

    caption:
      "Uses the Firkin account you're signed in to. Uploaded files are stored as Firkin blobs and listed from its registry.",

    sourceParts: () => ({
      name: "Firkin",
      detail: "Firkin blobs + registry pointers",
    }),
  },

  [SCHEME_ATPROTO]: {
    scheme: SCHEME_ATPROTO,

    fields: [],

    caption:
      "Uses the Atmosphere account you're signed in to. Uploaded files are stored as PDS blobs in your library Space.",

    unavailable:
      "Your Atmosphere library is not ready. Unlock it or reconnect Atmosphere on the Setup sync page, then try again.",

    sourceParts: (uri) => {
      const parsed = parseAtprotoSourceURI(uri);
      return {
        name: "Atmosphere",
        detail: parsed?.spaceDid ?? uri,
      };
    },
  },
};

const connectSourceDialog = /** @type {HTMLDialogElement | null} */ (
  document.querySelector("#connect-source-dialog")
);
const connectSourceForm = /** @type {HTMLFormElement | null} */ (
  document.querySelector("#connect-source-form")
);
const connectSourceErrorEl =
  /** @type {HTMLElement | null} */ (document.querySelector(
    "#connect-source-error",
  ));
const connectSourceFieldsEl =
  /** @type {HTMLElement | null} */ (document.querySelector(
    "#connect-source-fields",
  ));
const connectSourceExistingEl =
  /** @type {HTMLElement | null} */ (document.querySelector(
    "#connect-source-existing",
  ));
const connectSourceCaptionEl =
  /** @type {HTMLElement | null} */ (document.querySelector(
    "#connect-source-caption",
  ));
const connectSourceTitleEl =
  /** @type {HTMLElement | null} */ (document.querySelector(
    "#connect-source-title",
  ));
const connectSourceSubmitBtn = /** @type {HTMLButtonElement | null} */ (
  document.querySelector("#connect-source-submit-btn")
);

/** The config of the scheme the dialog is currently open for. */
let currentConnectConfig = /** @type {ConnectConfig | null} */ (null);

/**
 * Shows the dialog-level error inside the connect source dialog.
 *
 * @param {string | TemplateResult | null} message
 */
const setConnectSourceError = (message) => {
  if (!connectSourceErrorEl) return;
  connectSourceErrorEl.hidden = message === null;
  litRender(message ?? nothing, connectSourceErrorEl);
};

/**
 * Enables/disables the dialog's interactive elements while an action
 * (consulting a source, connecting a new one) is in flight.
 *
 * @param {boolean} busy
 */
const setConnectSourceBusy = (busy) => {
  connectSourceSubmitBtn?.toggleAttribute("disabled", busy);
  connectSourceExistingEl?.querySelectorAll("button").forEach((btn) => {
    btn.toggleAttribute("disabled", busy);
  });
};

/**
 * Opens the connect source dialog for the given scheme: existing sources for
 * the scheme are offered as destinations to sync with (the user chooses —
 * none is silently preferred), plus a form to connect a new one.
 *
 * @param {ConnectConfig} config
 */
function openConnectSourceDialog(config) {
  if (
    !connectSourceDialog || !connectSourceForm || !connectSourceFieldsEl ||
    !connectSourceExistingEl
  ) return;

  currentConnectConfig = config;

  const label = SCHEME_LABELS[config.scheme] ?? config.scheme;
  if (connectSourceTitleEl) {
    connectSourceTitleEl.textContent = `Set up syncing (${label})`;
  }
  if (connectSourceCaptionEl) {
    connectSourceCaptionEl.textContent = config.caption;
  }

  // Destinations already connected for this scheme.
  const sources = (sourcesOrchestrator.sources()[config.scheme] ?? [])
    .filter((source) =>
      source.canSync !== undefined
        ? source.canSync
        : config.isSyncTarget?.(source.uri) ?? true
    );
  const existing = sources.map((source) => ({
    ...source,
    ...config.sourceParts(source.uri),
    disabled: sourcesOrchestrator.isDisabled(source.uri),
  }));

  const hasFields = config.fields.length > 0;
  // With no fields and an existing source there is nothing new to connect; the
  // Connect button would just re-add the same source. A fieldless config can
  // still create a source through its uploader (Firkin uses the signed-in
  // account), so an empty list keeps the button available.
  const canConnectNew = hasFields || existing.length === 0;

  connectSourceExistingEl.hidden = existing.length === 0;
  litRender(
    existing.length === 0 ? nothing : html`
      <p style="margin-bottom: var(--space-2xs); margin-top: 0;">
        Sync with a connected source:
      </p>
      <ul class="file-list">
        ${existing.map(({ uri, name, detail, disabled }) =>
          html`
            <li class="file-item">
              <button
                type="button"
                class="button--plain connect-source-option"
                title="${disabled
                  ? "Enable and sync with"
                  : "Sync with"} ${name}"
                @click="${() => selectExistingSource(config, uri, disabled)}"
              >
                <i class="ph-fill ph-cloud-arrow-up"></i>
                <div class="file-item__info">
                  <span class="file-item__name">${name}${disabled
                    ? " (disabled)"
                    : ""}</span>
                  ${detail
                    ? html`<span class="file-item__subtitle">${detail}</span>`
                    : null}
                </div>
              </button>
            </li>
          `
        )}
      </ul>
      ${hasFields
        ? html`<p style="margin-top: var(--space-md);">
            Or connect a new one:
          </p>`
        : null}
    `,
    connectSourceExistingEl,
  );

  connectSourceFieldsEl.hidden = !hasFields;
  litRender(
    hasFields
      ? config.fields.map((field) =>
        html`
          <label>
            <span class="label__name">${field.label}</span>
            <input
              id="connect-source-field-${field.id}"
              type="${field.type ?? "text"}"
              placeholder="${field.placeholder ?? ""}"
              ?required="${field.required ?? false}"
              autocomplete="off"
            >
          </label>
        `
      )
      : nothing,
    connectSourceFieldsEl,
  );

  if (connectSourceCaptionEl) connectSourceCaptionEl.hidden = !canConnectNew;
  if (connectSourceSubmitBtn) connectSourceSubmitBtn.hidden = !canConnectNew;

  connectSourceForm.reset();
  setConnectSourceError(null);
  connectSourceDialog.showModal();
}

/**
 * Selects an existing source as the syncing destination. Consults it first —
 * an unreachable source can't be synced with, so the dialog stays open with
 * an error instead.
 *
 * @param {ConnectConfig} config
 * @param {string} uri
 * @param {boolean} disabled - Whether the source is currently disabled
 *   (it is re-enabled when syncing starts).
 */
async function selectExistingSource(config, uri, disabled) {
  setConnectSourceError(null);
  setConnectSourceBusy(true);

  try {
    const result = await uploadConfigurator.consult(uri);
    if (result.supported && result.consult === "no") {
      setConnectSourceError(
        config.unavailable ??
          "This source could not be reached right now. Check its credentials (and the server's CORS settings), then try again.",
      );
      return;
    }

    if (disabled) await sourcesOrchestrator.toggle(uri);

    connectSourceDialog?.close();
    await beginSync(config.scheme, uri);
  } catch (err) {
    setConnectSourceError(
      err instanceof Error ? err.message : "Failed to start syncing",
    );
  } finally {
    setConnectSourceBusy(false);
  }
}

connectSourceForm?.addEventListener("submit", async (e) => {
  e.preventDefault();
  const config = currentConnectConfig;
  if (!connectSourceDialog || !config) return;

  // Collect the field values.
  const values = /** @type {Record<string, string>} */ ({});
  for (const field of config.fields) {
    values[field.id] = /** @type {HTMLInputElement | null} */ (
      document.querySelector(`#connect-source-field-${field.id}`)
    )?.value?.trim() ?? "";
  }

  // Required fields are enforced by the browser as well — this covers
  // programmatic submissions.
  if (config.fields.some((f) => f.required && !values[f.id])) return;

  setConnectSourceError(null);
  setConnectSourceBusy(true);
  if (connectSourceSubmitBtn) {
    connectSourceSubmitBtn.textContent = "Connecting …";
  }

  try {
    /** @type {Track | undefined} */
    let sourceTrack;

    /** @type {string} */
    let uri;

    if (config.build) {
      uri = config.build(values);
    } else {
      // The uploader owns the source (Firkin's account session); it returns
      // the placeholder track the File Manager should store.
      sourceTrack = await uploadConfigurator.createSource({
        scheme: config.scheme,
        refreshToken: "",
        directoryPath: "/",
      });
      uri = sourceTrack.uri;
    }

    // Verify the new source is reachable before saving it — a typo'd secret
    // key or missing CORS config shouldn't create a junk source.
    const result = await uploadConfigurator.consult(uri);
    if (result.supported && result.consult === "no") {
      setConnectSourceError(
        config.unavailable ??
          "The source could not be reached. Check the values (and the server's CORS settings), then try again.",
      );
      return;
    }

    // Add the source, the same way the Connect page does.
    const now = new Date().toISOString();
    /** @type {Track} */
    const placeholderTrack = sourceTrack ?? {
      $type: "sh.diffuse.output.track",
      id: TID.now(),
      createdAt: now,
      updatedAt: now,
      kind: "placeholder",
      uri,
    };
    const tracks = await Output.data(outputOrchestrator.tracks);
    await outputOrchestrator.tracks.save([...tracks, placeholderTrack]);

    connectSourceDialog.close();
    await beginSync(config.scheme, uri);
  } catch (err) {
    setConnectSourceError(
      err instanceof Error ? err.message : "Failed to connect the source",
    );
  } finally {
    setConnectSourceBusy(false);
    if (connectSourceSubmitBtn) {
      connectSourceSubmitBtn.textContent = "Connect";
    }
  }
});

document.querySelector("#connect-source-cancel-btn")?.addEventListener(
  "click",
  () => {
    setConnectSourceError(null);
    connectSourceDialog?.close();
  },
);

////////////////////////////////////////////
// OAUTH CALLBACK
////////////////////////////////////////////

// Detect the OAuth callback: if `?uploading=<scheme>` is in the URL and
// `#refresh_token=...` is in the hash, we just returned from the OAuth
// provider. Clean the URL (remove only the `uploading` param and the hash,
// preserving any other query parameters the loader needs) and resume the
// upload flow.
{
  const url = new URL(location.href);
  const uploadingScheme = url.searchParams.get("uploading");

  if (uploadingScheme) {
    const hashParams = new URLSearchParams(url.hash.slice(1));
    const refreshToken = hashParams.get("refresh_token");

    // Clean URL: remove the `uploading` param and the hash, keep everything else.
    url.searchParams.delete("uploading");
    url.hash = "";
    history.replaceState({}, "", url);

    if (refreshToken) {
      // Don't await — let the page render while the upload runs.
      resumeUpload(uploadingScheme, refreshToken);
    } else {
      setError("Authorization failed. Please try again.");
    }
  }
}

////////////////////////////////////////////
// REACTIVE LISTS
////////////////////////////////////////////

// Recover filenames for tracks cached in previous sessions: the cached
// `File` blob retains its `.name` across IDB round-trips, so we read it back
// once on load and seed the in-memory map before the first render.
await (async () => {
  // Restore the persisted CID → filename map so remote tracks (uploaded in a
  // previous session) can still show their "Artist - Title" label.
  const persisted = await IDB.get(CID_NAMES_KEY);
  if (persisted) {
    for (const [cid, name] of Object.entries(persisted)) {
      cidNames.set(cid, name);
    }
  }

  // Recover filenames for tracks still in the ephemeral cache: the cached
  // `File` blob retains its `.name` across IDB round-trips, so we read it back
  // once on load and seed the in-memory maps before the first render.
  const tracks = await Output.data(outputOrchestrator.tracks);
  const ephemeralUris = tracks
    .filter((t) => t.uri.startsWith("ephemeral+cache://"))
    .map((t) => t.uri);

  await Promise.all(
    ephemeralUris.map(async (uri) => {
      if (ephemeralNames.has(uri)) return;
      const blob = await IDB.get(CACHE_KEY_PREFIX + uri);
      if (blob?.name) {
        ephemeralNames.set(uri, blob.name);
        const cid = cidFromUri(uri);
        if (cid) cidNames.set(cid, blob.name);
      }
    }),
  );

  namesVersion.value++;
})();

// Load persisted sync scheme. Drop schemes this build no longer provides
// (e.g. the old `wnfs+firkin` scheme).
{
  const scheme = await IDB.get(SYNC_SCHEME_KEY);
  if (scheme && scheme in SCHEME_LABELS) {
    syncScheme.value = scheme;
  } else if (scheme) {
    await IDB.del(SYNC_SCHEME_KEY);
  }
}

effect(() => {
  // Re-fire when ephemeralNames/cidNames are updated (plain Maps, not signals).
  namesVersion.get();
  // Also re-fire when a deletion starts/ends, so removed rows disappear at once.
  const pending = pendingRemovals.get();
  const tracksCol = outputOrchestrator.tracks.collection();
  const tracks = tracksCol.state === "loaded" ? tracksCol.data : [];

  // Local tracks: ephemeral cache tracks (files cached locally, not yet
  // uploaded to the cloud). Prefer the extracted tags (artist/title), falling
  // back to the original filename without its extension; the CID is a subtitle.
  const localEntries = tracks
    .filter((t) =>
      t.uri.startsWith("ephemeral+cache://") && !pending.has(t.uri)
    )
    .map((t) => {
      const cid = cidFromUri(t.uri);
      const original = ephemeralNames.get(t.uri) ?? cidNames.get(cid);
      return {
        label: metadataLabel(t) ?? (original ? stemOf(original) : cid),
        cid,
        uri: t.uri,
      };
    })
    .sort((a, b) =>
      a.label.localeCompare(b.label, undefined, { sensitivity: "base" })
    );

  setLocalItems(
    localEntries.map(({ label, cid, uri }) => ({
      name: label,
      subtitle: cid,
      onRemove: () => removeLocalEntry(uri, label),
    })),
  );

  // Remote tracks: tracks from the selected upload method's input only.
  // When no upload method is selected, no remote tracks are shown. Prefer the
  // synced tags (artist/title) so every device shows the same track name;
  // fall back to the local CID → filename map, then the URI name.
  const scheme = syncScheme.get();
  const remoteEntries = scheme
    ? tracks
      .filter(
        (t) =>
          uriScheme(t.uri) === scheme &&
          t.kind !== "placeholder" &&
          !pending.has(t.uri),
      )
      .map((t) => {
        const cid = cidFromUri(t.uri);
        const original = cidNames.get(cid);

        return {
          label: metadataLabel(t) ??
            (original ? stemOf(original) : trackLabel(t.uri)),
          cid,
          uri: t.uri,
        };
      })
      .sort((a, b) =>
        a.label.localeCompare(b.label, undefined, { sensitivity: "base" })
      )
    : [];

  setRemoteItems(
    remoteEntries.map(({ label, cid, uri }) => ({
      name: label,
      subtitle: cid,
      onRemove: () => removeRemoteEntry(uri, label),
    })),
    scheme ? SCHEME_LABELS[scheme] ?? scheme : "",
  );
});

////////////////////////////////////////////
// UPLOAD BUTTON / STOP SYNCING
////////////////////////////////////////////

// When not syncing: show the "Connect" button with a dropdown of available
// upload methods. When syncing: show a "Stop syncing" button that disconnects
// the upload method and stops auto-uploading.
effect(() => {
  if (!uploadBtn || !uploadIcon || !uploadLabel || !uploadMenu) return;
  if (!stopSyncBtn || !stopSyncLabel) return;

  const state = uploadState.get();
  const isBusy = state !== "idle";
  if (uploadIndicator) {
    uploadIndicator.hidden = !isBusy;
    uploadIndicator.title = state === "caching"
      ? "Processing local files …"
      : state === "uploading"
      ? "Uploading to cloud storage …"
      : "";
  }

  const syncing = syncScheme.get();

  if (syncing) {
    // Sync mode: hide upload button, show stop syncing button.
    uploadBtn.hidden = true;
    uploadMenu.hidePopover?.();
    stopSyncBtn.hidden = false;
    stopSyncLabel.textContent = "Stop syncing";
    return;
  }

  // Idle mode: show upload button, hide stop syncing button.
  uploadBtn.hidden = false;
  uploadMenu.hidden = false;
  stopSyncBtn.hidden = true;

  const uploadComponents = uploadConfigurator.uploaders();
  const uploadEntries = Object.entries(uploadComponents)
    .map(([scheme, element]) => ({
      scheme,
      element,
      label: SCHEME_LABELS[scheme] ?? scheme,
    }))
    .sort((a, b) =>
      a.label.localeCompare(b.label, undefined, { sensitivity: "base" })
    );

  const canUpload = uploadEntries.length > 0;

  uploadBtn.disabled = isBusy || !canUpload;
  uploadIcon.className = "ph-fill ph-cloud-arrow-up";
  uploadLabel.textContent = isBusy ? "Uploading ..." : "Set up syncing";

  litRender(
    html`
      ${uploadEntries.map(({ scheme, element, label }) =>
        html`
          <button
            @click="${(/** @type {MouseEvent} */ e) => {
              /** @type {HTMLElement | null} */ (
                /** @type {HTMLElement} */ (e.currentTarget).closest(
                  "[popover]",
                )
              )?.hidePopover();
              startUpload(scheme, element);
            }}"
          >
            <i class="ph-fill ph-cloud-arrow-up"></i>
            ${label}
          </button>
        `
      )}
    `,
    uploadMenu,
  );
});

////////////////////////////////////////////
// PROCESS BUTTON
////////////////////////////////////////////

effect(() => {
  if (!processBtn || !processIcon || !processLabel) return;

  const isProcessing = processOrchestrator.isProcessing();
  const { processed, total } = processOrchestrator.progress();
  const pct = total > 0 ? Math.round((processed / total) * 100) : null;

  processBtn.disabled = isProcessing;
  processIcon.className = isProcessing
    ? "ph-fill ph-arrows-clockwise animate-spin"
    : "ph-fill ph-arrows-clockwise";
  processLabel.textContent = isProcessing
    ? (pct !== null ? `Processing (${pct}%)` : "Listing")
    : "Process";
});

processBtn?.addEventListener("click", async () => {
  await Output.data(outputOrchestrator.tracks);
  // (Re)process local files (the ephemeral cache) and — while syncing — the
  // connected cloud source too, so freshly uploaded tracks get metadata.
  // The orchestrator skips tracks that already have tags & stats (and
  // placeholders), so this is incremental. When not syncing, only local
  // files are processed: the file manager manages no cloud source then.
  const scheme = syncScheme.value;
  const sourceUri = scheme ? enabledSourceUri(scheme) : null;
  await processOrchestrator.process([
    `${SCHEME_EPHEMERAL_CACHE}://`,
    ...(sourceUri ? [sourcePrefix(sourceUri)] : []),
  ]);
});

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * Builds an "Artist - Title" label from a track's tags, if either is present.
 *
 * @param {Track} track
 * @returns {string | undefined}
 */
function metadataLabel(track) {
  const rawTitle = track.tags?.title;
  // Ignore the synthetic blob URL that the metadata fallback uses when a file
  // has no readable tags, so the filename fallback can still be used.
  const title = rawTitle && !rawTitle.startsWith("blob:")
    ? rawTitle
    : undefined;
  const artist = track.tags?.artist ??
    (track.tags?.artists?.length ? track.tags.artists.join(", ") : undefined);

  return title || artist
    ? [artist, title].filter(Boolean).join(" - ")
    : undefined;
}

/**
 * Extracts a human-readable label from a track URI (the last path segment,
 * URL-decoded).
 *
 * @param {string} uri
 * @returns {string}
 */
function trackLabel(uri) {
  const query = uri.indexOf("?");
  if (query >= 0) {
    const name = new URLSearchParams(uri.slice(query)).get("name");
    if (name) return name;
  }

  const withoutQuery = uri.split("?")[0];
  const parts = withoutQuery.split("/");
  const last = parts[parts.length - 1];
  return last ? safeDecodeURIComponent(last) : uri;
}

/**
 * Extracts the file extension (without the dot) from a filename, or "" if it
 * has none. Used to build the cloud filename as `<CID>.<ext>`.
 *
 * @param {string} name
 * @returns {string}
 */
function extOf(name) {
  const slash = Math.max(name.lastIndexOf("/"), name.lastIndexOf("\\"));
  const base = slash >= 0 ? name.slice(slash + 1) : name;
  const dot = base.lastIndexOf(".");
  return dot > 0 ? base.slice(dot + 1) : "";
}

/**
 * Returns the filename without its extension — the "Artist - Title" part of
 * "Artist - Title.mp3".
 *
 * @param {string} name
 * @returns {string}
 */
function stemOf(name) {
  const slash = Math.max(name.lastIndexOf("/"), name.lastIndexOf("\\"));
  const base = slash >= 0 ? name.slice(slash + 1) : name;
  const dot = base.lastIndexOf(".");
  return dot > 0 ? base.slice(0, dot) : base;
}

/**
 * Extracts the content CID from a track URI. For ephemeral tracks the URI is
 * `ephemeral+cache://<cid>`; for remote tracks the last path segment is the
 * uploaded file `<cid>.<ext>`.
 *
 * @param {string} uri
 * @returns {string}
 */
function cidFromUri(uri) {
  const atprotoFile = parseAtprotoFileURI(uri);
  if (atprotoFile) return atprotoFile.rkey;

  // Firkin account files and generic blobs are CID-addressed directly.
  const blob = parseBlobURI(uri);
  if (blob) return blob.cid;

  const schemeSep = uri.indexOf("://");
  if (schemeSep < 0) return "";
  const rest = uri.slice(schemeSep + 3).split("?")[0];
  const slash = rest.lastIndexOf("/");
  const file = slash >= 0 ? rest.slice(slash + 1) : rest;
  const dot = file.lastIndexOf(".");
  return dot > 0 ? file.slice(0, dot) : file;
}

/**
 * Finds the first enabled (non-disabled) source URI for the given scheme.
 *
 * @param {string} scheme
 * @returns {string | null}
 */
function enabledSourceUri(scheme) {
  const sourcesRecord = sourcesOrchestrator.sources();
  const sources = (sourcesRecord[scheme] ?? []).filter(
    (s) => s.canSync !== false && !sourcesOrchestrator.isDisabled(s.uri),
  );
  return sources.length > 0 ? sources[0].uri : null;
}

/**
 * Strips a source URI's query string, leaving the prefix shared by the source
 * and all of its tracks. Used when a URI prefix is needed (e.g. the process
 * orchestrator matches tracks by prefix).
 *
 * @param {string} uri
 * @returns {string}
 */
function sourcePrefix(uri) {
  const query = uri.indexOf("?");
  return query === -1 ? uri : uri.slice(0, query);
}

/**
 * @param {string} uri
 * @returns {string}
 */
function uriScheme(uri) {
  const colon = uri.indexOf(":");
  return colon > 0 ? uri.slice(0, colon) : "";
}

/**
 * A source's identity: its scheme + authority + query string. Track URIs put
 * their path before the query, so this is what stays equal between a source
 * and its tracks. It also keeps sources apart that differ only in the query
 * (e.g. two S3 buckets on the same host, or two Dropbox directories in the
 * same account) — unlike a plain URI prefix.
 *
 * @param {string} uri
 * @returns {string}
 */
function sourceIdentity(uri) {
  const atprotoFile = parseAtprotoFileURI(uri);
  if (atprotoFile) return atprotoFile.space;

  const atprotoSource = parseAtprotoSourceURI(uri);
  if (atprotoSource) return atprotoSource.space;

  const schemeEnd = uri.indexOf("://");
  if (schemeEnd < 0) return uri;

  const authorityStart = schemeEnd + 3;
  const slash = uri.indexOf("/", authorityStart);
  const query = uri.indexOf("?", authorityStart);

  const authorityEnd = Math.min(
    ...[slash, query, uri.length].filter((index) => index >= 0),
  );

  return `${uri.slice(0, authorityEnd)}?${
    query >= 0 ? uri.slice(query + 1) : ""
  }`;
}

/**
 * Re-lists a single source and merges the result with the untouched tracks
 * from every other source.
 *
 * `inputConfigurator.list` re-lists every source found in the tracks it is
 * given (regardless of whether those sources are disabled), so passing the
 * whole library refreshes everything. Scoping the input to the source's own
 * tracks keeps the refresh limited to the source that was just written to.
 *
 * @param {string} sourceUri
 * @param {Track[]} tracks
 * @returns {Promise<Track[]>}
 */
async function listSource(sourceUri, tracks) {
  const identity = sourceIdentity(sourceUri);
  const scoped = tracks.filter((t) => sourceIdentity(t.uri) === identity);
  const others = tracks.filter((t) => sourceIdentity(t.uri) !== identity);

  if (scoped.length === 0) return tracks;

  const listed = await inputConfigurator.list(scoped);
  return [...others, ...listed];
}

/**
 * Re-lists one source and replaces its tracks in the library. Works even when
 * the library currently has no track for the source (e.g. after reconnecting):
 * a placeholder seeds the listing so the input knows which source to enumerate.
 *
 * @param {string} sourceUri
 * @returns {Promise<void>}
 */
async function refreshSource(sourceUri) {
  const identity = sourceIdentity(sourceUri);
  const tracks = await Output.data(outputOrchestrator.tracks);
  const hasSource = tracks.some((track) =>
    sourceIdentity(track.uri) === identity
  );

  const now = new Date().toISOString();
  const seed = hasSource ? tracks : [
    ...tracks,
    /** @type {Track} */ ({
      $type: "sh.diffuse.output.track",
      id: TID.now(),
      createdAt: now,
      updatedAt: now,
      kind: "placeholder",
      uri: sourceUri,
    }),
  ];

  await outputOrchestrator.tracks.save(await listSource(sourceUri, seed));
}

/**
 * Hides a track's row immediately while its deletion is in flight.
 *
 * @param {string} uri
 */
function markPendingRemoval(uri) {
  const next = new Set(pendingRemovals.value);
  next.add(uri);
  pendingRemovals.value = next;
}

/**
 * Stops hiding a track's row (its deletion failed, or the track data already
 * reflects the removal).
 *
 * @param {string} uri
 */
function clearPendingRemoval(uri) {
  if (!pendingRemovals.value.has(uri)) return;
  const next = new Set(pendingRemovals.value);
  next.delete(uri);
  pendingRemovals.value = next;
}

/**
 * @param {string} uri
 * @param {string} name
 */
async function removeLocalEntry(uri, name) {
  if (!confirm(`Are you sure you want to remove "${name}"?`)) return;
  setError(null);
  // Remove the row right away instead of waiting for the cache/detach round-trip.
  markPendingRemoval(uri);

  try {
    const tracks = await Output.data(outputOrchestrator.tracks);
    const detachedTracks = await inputConfigurator.detach({
      fileUriOrScheme: uri,
      tracks,
    });

    if (detachedTracks) {
      await outputOrchestrator.tracks.save(detachedTracks);
      ephemeralNames.delete(uri);
      const cid = cidFromUri(uri);
      if (cid && cidNames.delete(cid)) {
        await IDB.set(CID_NAMES_KEY, Object.fromEntries(cidNames));
      }
      namesVersion.value++;
    }

    clearPendingRemoval(uri);
  } catch (err) {
    clearPendingRemoval(uri);
    setError(err instanceof Error ? err.message : "Failed to remove entry");
  }
}

/**
 * Deletes a remote track: first deletes the file from the cloud, then
 * detaches the track from the output.
 *
 * If the access token has expired, the delete is stored as pending and the
 * OAuth reconnection flow is triggered automatically. After reconnection,
 * `resumeUpload` picks up the pending delete and retries it.
 *
 * @param {string} uri
 * @param {string} name
 */
async function removeRemoteEntry(uri, name) {
  if (!confirm(`Are you sure you want to remove "${name}"?`)) return;
  setError(null);
  // Remove the row right away. Cloud deletes can take a while, and a stale row
  // after confirming the delete reads as if the action did nothing.
  markPendingRemoval(uri);

  // Whether the file is gone from the cloud. Once it is, the row must stay
  // hidden even if a follow-up re-listing fails.
  let cloudDeleted = false;

  try {
    // Delete the file from the cloud first.
    await uploadConfigurator.delete(uri);
    cloudDeleted = true;

    // Drop the stored label for this CID; the file is gone.
    const cid = cidFromUri(uri);
    if (cid && cidNames.delete(cid)) {
      await IDB.set(CID_NAMES_KEY, Object.fromEntries(cidNames));
    }

    // Then remove just this track from the output (not the entire source —
    // `inputConfigurator.detach` would remove all tracks for the account).
    const tracks = await Output.data(outputOrchestrator.tracks);
    const filteredTracks = tracks.filter((t) => t.uri !== uri);
    await outputOrchestrator.tracks.save(filteredTracks);

    // Re-list from the cloud and save the result. This ensures the output
    // is consistent with the cloud state. Without this, the process-tracks
    // orchestrator's `mergeById` (which uses stale `cachedTracks` from the
    // start of its run) can bring back the deleted track on the next
    // `process()` call.
    //
    // Pass the *unfiltered* tracks (not `filteredTracks`): input components
    // derive their accounts from the cached tracks and only emit a
    // placeholder for a source that still has one. Filtering out the last
    // track of a source would erase it from the listings entirely, so the
    // source would disappear from `sourcesOrchestrator.sources()` and
    // subsequent uploads would have no destination. The deleted track itself
    // won't come back because the cloud listing no longer contains it.
    //
    // Scope the listing to the deleted track's source: deleting one track must
    // not make unrelated sources hit the network.
    const listed = await listSource(uri, tracks);
    await outputOrchestrator.tracks.save(listed);

    clearPendingRemoval(uri);
  } catch (err) {
    const msg = err instanceof Error ? err.message : "Failed to remove entry";
    if (msg.includes("expired")) {
      // Token expired — store the file path so the delete can be retried
      // after reconnection, then trigger OAuth. The row stays hidden: the
      // delete has been accepted and will be retried.
      try {
        const path = new URL(uri).pathname;
        await IDB.set(PENDING_DELETE_KEY, path);
      } catch {
        // If path extraction fails, the user can retry manually after
        // reconnection.
      }
      reconnectSync();
      return;
    }
    // Restore the row only when the cloud still has the file.
    if (!cloudDeleted) clearPendingRemoval(uri);
    setError(msg);
  }
}

/**
 * Uploads all ephemeral cache tracks to the selected source's cloud storage,
 * then removes them from the ephemeral cache (they're now in the cloud and
 * will be picked up by the matching input component's `list()` on the next
 * processing run).
 *
 * @param {string} sourceUri - The account/source URI to upload to.
 * @returns {Promise<boolean>} Whether there was anything to upload.
 */
async function uploadTracks(sourceUri) {
  setError(null);
  uploadState.value = "uploading";

  try {
    let tracks = await Output.data(outputOrchestrator.tracks);
    let ephemeralTracks = tracks.filter((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );

    if (ephemeralTracks.length === 0) return false;

    tracks = await prepareLocalTracks();
    ephemeralTracks = tracks.filter((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );
    if (ephemeralTracks.length === 0) return false;

    // Reconstruct Files from the IDB-cached blobs. The uploaded file is
    // named after its content ID with the original extension preserved
    // (e.g. "bafy…foo.mp3"), so duplicate uploads don't clobber each other
    // and the filename is stable across re-uploads. The cached blob is
    // itself a `File` and retains its `.name` across IDB round-trips, so it's
    // a reliable fallback when `ephemeralNames` hasn't been seeded yet (e.g.
    // right after an OAuth redirect).
    const files = await Promise.all(
      ephemeralTracks.map(async (track) => {
        const blob = await IDB.get(CACHE_KEY_PREFIX + track.uri);
        const original = ephemeralNames.get(track.uri) ?? blob?.name ?? "audio";
        const cid = cidFromUri(track.uri);
        const ext = extOf(original);
        const name = ext ? `${cid}.${ext}` : cid;
        return new File([blob], name, { type: blob?.type ?? "audio/*" });
      }),
    );

    // Upload each file to the selected source's account, remembering the
    // returned remote URI so local metadata follows the file after listing.
    const uploads = await Promise.all(
      files.map(async (file, index) => ({
        uri: await uploadConfigurator.upload({ file, uri: sourceUri }),
        track: /** @type {Track} */ (ephemeralTracks[index]),
      })),
    );

    // Remove the ephemeral cache tracks (they're now in the cloud).
    const detachedTracks = await inputConfigurator.detach({
      fileUriOrScheme: SCHEME_EPHEMERAL_CACHE,
      tracks,
    });
    await outputOrchestrator.tracks.save(detachedTracks);

    // Clean up the filename map for the now-removed ephemeral tracks.
    for (const track of ephemeralTracks) {
      ephemeralNames.delete(track.uri);
    }
    namesVersion.value++;

    // List the source we just uploaded to so the new files appear. Scoped to
    // this source: re-listing the whole library would touch every source
    // (including disabled ones). We call `list` directly (instead of relying
    // on the process-tracks orchestrator) for reliability — the orchestrator
    // may not be fully initialised yet when this runs.
    const listed = await listSource(sourceUri, detachedTracks);
    await outputOrchestrator.tracks.save(withUploadedMetadata(listed, uploads));

    return true;
  } catch (err) {
    const msg = err instanceof Error ? err.message : "Failed to upload tracks";
    if (msg.includes("expired")) {
      // Token expired — trigger reconnection. Ephemeral tracks are preserved
      // in IDB and will be uploaded automatically after reconnection.
      reconnectSync();
      return true;
    }
    setError(msg);
    return true;
  } finally {
    uploadState.value = "idle";
  }
}

/**
 * Uploads all ephemeral cache tracks to the sync source, then drains: if new
 * ephemeral tracks appeared during the upload (e.g. from concurrent drops),
 * uploads them too.
 */
async function syncUpload() {
  if (uploadState.get() === "uploading") return;
  if (!syncScheme.value) return;

  const sourceUri = enabledSourceUri(syncScheme.value);
  if (!sourceUri) return;

  await uploadTracks(sourceUri);

  // Drain: check if there are new ephemeral tracks (e.g. from concurrent
  // drops) and upload them too.
  if (syncScheme.value) {
    const tracks = await Output.data(outputOrchestrator.tracks);
    const hasEphemeral = tracks.some((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );
    if (hasEphemeral) {
      await syncUpload();
    }
  }
}

/**
 * Enters sync mode for the given scheme: arms auto-uploading of new local
 * tracks and persists the scheme so it survives reloads.
 *
 * Only called once the syncing destination is chosen (and consulted) —
 * entering sync mode earlier would flash the "Stop syncing" button in the
 * UI.
 *
 * @param {string} scheme
 */
async function enterSyncMode(scheme) {
  syncScheme.value = scheme;
  await IDB.set(SYNC_SCHEME_KEY, scheme);
}

/**
 * Arms syncing for the given source and uploads all pending local tracks to
 * it. The destination must already be consulted (or have just been created).
 *
 * When there is nothing new to upload (e.g. disconnecting and reconnecting),
 * the source is listed anyway so all of its existing files show up.
 *
 * @param {string} scheme
 * @param {string} sourceUri
 */
async function beginSync(scheme, sourceUri) {
  await enterSyncMode(scheme);

  const uploaded = await uploadTracks(sourceUri);
  if (!uploaded) await refreshSource(sourceUri);
}

/**
 * Starts the sync flow for the selected upload component. For uploaders
 * without an OAuth flow this opens the connect dialog, where the user picks
 * which existing source to sync with or connects a new one — no source is
 * silently preferred, since the user may have several and only want to sync
 * to one. OAuth uploaders reuse an existing source if its token is still
 * valid (re-enabling if necessary), or trigger the OAuth flow (adding
 * `?uploading=<scheme>` to the URL so we can resume after the redirect).
 *
 * @param {string} scheme
 * @param {UploadElement} uploadElement
 */
async function startUpload(scheme, uploadElement) {
  setError(null);

  // Non-OAuth uploaders with a connect form: always ask for the destination.
  const connectConfig = CONNECT_CONFIGS[scheme];
  if (connectConfig) {
    openConnectSourceDialog(connectConfig);
    return;
  }

  const sourcesRecord = sourcesOrchestrator.sources();
  const allSources = (sourcesRecord[scheme] ?? []).filter(
    (source) => source.canSync !== false,
  );
  const enabledSources = allSources.filter(
    (s) => !sourcesOrchestrator.isDisabled(s.uri),
  );
  const disabledSources = allSources.filter((s) =>
    sourcesOrchestrator.isDisabled(s.uri)
  );

  // Check if an existing source's token is still valid before re-using it.
  // If the token has expired (consult returns "no"), fall through to the
  // OAuth flow to get a fresh token.
  if (enabledSources.length > 0) {
    const result = await uploadConfigurator.consult(enabledSources[0].uri);
    if (result.supported && result.consult !== "no") {
      // Token is valid (or inconclusive — be optimistic): upload directly.
      await beginSync(scheme, enabledSources[0].uri);
      return;
    }
  }

  if (disabledSources.length > 0) {
    const result = await uploadConfigurator.consult(disabledSources[0].uri);
    if (result.supported && result.consult !== "no") {
      // Token is valid — re-enable the source, then upload.
      await sourcesOrchestrator.toggle(disabledSources[0].uri);
      await beginSync(scheme, disabledSources[0].uri);
      return;
    }
  }

  // No usable existing source — authenticate via OAuth.
  if (!uploadElement.authorize) {
    // Fallback for uploaders without an OAuth flow or a connect form: they
    // can't mint a source themselves — one must be connected first, and if
    // one exists but is unreachable, re-authenticating can't help.
    const label = SCHEME_LABELS[scheme] ?? scheme;
    const connectPath = uploadElement.CONNECT_PATH ??
      "facets/connect/index.tile";
    const connectLink = html`<a href="l/?path=${
      encodeURIComponent(connectPath)
    }">Connect page</a>`;

    setError(
      allSources.length === 0
        ? html`No ${label} source is connected. Connect one on the ${connectLink} first, then set up syncing again.`
        : html`The ${label} storage could not be reached. Check its credentials (and the bucket's CORS settings) on the ${connectLink}, then try again.`,
    );
    return;
  }

  // Enter sync mode before the redirect so it survives the page reload
  // (resumeUpload sets it again as well).
  await enterSyncMode(scheme);

  const url = new URL(location.href);
  url.searchParams.set("uploading", scheme);
  history.replaceState({}, "", url);

  uploadElement.authorize();
  // Page will redirect to the OAuth provider.
}

/**
 * Resumes the sync flow after returning from the OAuth redirect. The refresh
 * token is in the URL hash; we use it to build a placeholder track (via the
 * upload component's `createSource`), upload files to that account, then save
 * the placeholder track so the matching input component lists the files.
 *
 * @param {string} scheme
 * @param {string} refreshToken
 */
async function resumeUpload(scheme, refreshToken) {
  setError(null);
  uploadState.value = "uploading";

  // Enter sync mode (persisted before the redirect, but set again for safety).
  syncScheme.value = scheme;
  await IDB.set(SYNC_SCHEME_KEY, scheme);

  try {
    /** @type {UploadElement | undefined} */
    const uploadElement = uploadConfigurator.uploaders()[scheme];
    if (!uploadElement) {
      setError(`Unsupported upload scheme: ${scheme}`);
      return;
    }

    let tracks = await Output.data(outputOrchestrator.tracks);
    let ephemeralTracks = tracks.filter((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );

    tracks = await prepareLocalTracks();
    ephemeralTracks = tracks.filter((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );

    // Build the placeholder track — its URI is the account URI we upload to.
    // Routed through the configurator so it reaches the correct upload
    // component by scheme.
    const placeholderTrack = await uploadConfigurator.createSource({
      scheme,
      refreshToken,
      directoryPath: UPLOAD_DIRECTORY,
    });
    const uri = placeholderTrack.uri;

    /** @type {Array<{ uri: string; track: Track }>} */
    let uploads = [];

    // Upload ephemeral tracks if any.
    if (ephemeralTracks.length > 0) {
      // Reconstruct Files from the IDB-cached blobs. The uploaded file is
      // named after its content ID with the original extension preserved
      // (e.g. "bafy…foo.mp3"), so duplicate uploads don't clobber each other
      // and the filename is stable across re-uploads. The cached blob is
      // itself a `File` and retains its `.name` across IDB round-trips, so it's
      // a reliable fallback when `ephemeralNames` hasn't been seeded yet (e.g.
      // right after an OAuth redirect).
      const files = await Promise.all(
        ephemeralTracks.map(async (track) => {
          const blob = await IDB.get(CACHE_KEY_PREFIX + track.uri);
          const original = ephemeralNames.get(track.uri) ?? blob?.name ??
            "audio";
          const cid = cidFromUri(track.uri);
          const ext = extOf(original);
          const name = ext ? `${cid}.${ext}` : cid;
          return new File([blob], name, { type: blob?.type ?? "audio/*" });
        }),
      );

      // Upload each file to the account, remembering the returned remote URI
      // so local metadata follows the file after listing.
      uploads = await Promise.all(
        files.map(async (file, index) => ({
          uri: await uploadConfigurator.upload({ file, uri }),
          track: /** @type {Track} */ (ephemeralTracks[index]),
        })),
      );
    }

    // Replace ALL existing tracks for this scheme (old placeholder + remote
    // tracks with an expired token) with the new placeholder. A new token
    // creates a different account ID, so old tracks won't be matched by a
    // fresh listing — they must be explicitly removed.
    const tracksWithoutOldScheme = tracks.filter(
      (t) => uriScheme(t.uri) !== scheme,
    );
    const tracksWithPlaceholder = [...tracksWithoutOldScheme, placeholderTrack];
    await outputOrchestrator.tracks.save(tracksWithPlaceholder);

    // Remove the ephemeral cache tracks if any were uploaded.
    let detachedTracks = tracksWithPlaceholder;
    if (ephemeralTracks.length > 0) {
      detachedTracks = await inputConfigurator.detach({
        fileUriOrScheme: SCHEME_EPHEMERAL_CACHE,
        tracks: tracksWithPlaceholder,
      });
      await outputOrchestrator.tracks.save(detachedTracks);

      // Clean up the filename map for the now-removed ephemeral tracks.
      for (const track of ephemeralTracks) {
        ephemeralNames.delete(track.uri);
      }
      namesVersion.value++;
    }

    // List the source we just uploaded to so the new files appear. Scoped to
    // this source: re-listing the whole library would touch every source
    // (including disabled ones). We call `list` directly (instead of relying
    // on the process-tracks orchestrator) for reliability — the orchestrator
    // may not be fully initialised yet when this runs.
    const listed = await listSource(uri, detachedTracks);
    await outputOrchestrator.tracks.save(withUploadedMetadata(listed, uploads));

    // Retry a pending delete if one was stored (e.g. the user tried to delete
    // a track but the token had expired — after reconnection the track is
    // re-listed with a fresh token, so we retry the delete now).
    const pendingPath = await IDB.get(PENDING_DELETE_KEY);
    if (pendingPath) {
      await IDB.del(PENDING_DELETE_KEY);
      const target = listed.find((t) => {
        try {
          return new URL(t.uri).pathname === pendingPath;
        } catch {
          return false;
        }
      });
      if (target) {
        await uploadConfigurator.delete(target.uri);
        // Re-list from the cloud so deleting the last track of a source
        // leaves a placeholder behind (keeping the source available for
        // future uploads) instead of dropping the source entirely. Pass the
        // pre-delete tracks so their accounts are still known to the input
        // component, and scope the re-list to the affected source only.
        const afterDelete = await listSource(uri, listed);
        await outputOrchestrator.tracks.save(afterDelete);
      }
    }
  } catch (err) {
    setError(err instanceof Error ? err.message : "Failed to upload tracks");
  } finally {
    uploadState.value = "idle";
  }
}

/**
 * Stops syncing: clears the sync state so new local tracks are no longer
 * auto-uploaded. Does NOT disable the input source or remove the remote
 * tracks — they stay in the output and remain visible (and deletable) in
 * the remote tracks list.
 */
async function stopSyncing() {
  setError(null);

  const scheme = syncScheme.value;
  if (!scheme) return;

  // Clear sync state. The input source stays enabled so remote tracks remain
  // visible and deletable.
  syncScheme.value = null;
  await IDB.del(SYNC_SCHEME_KEY);
}

/**
 * Triggers the OAuth flow to get a fresh access token for the current sync
 * scheme. Called automatically when an expired token is detected during a
 * delete or upload operation. Bypasses the `consult()` cache (which may
 * still report "yes" right after expiry) and goes straight to re-authorisation.
 */
function reconnectSync() {
  const scheme = syncScheme.value;
  if (!scheme) return;

  const uploadElement = uploadConfigurator.uploaders()[scheme];
  if (!uploadElement?.authorize) {
    setError(
      `Upload component "${
        SCHEME_LABELS[scheme] ?? scheme
      }" does not support reconnection.`,
    );
    return;
  }

  setError("Token expired. Reconnecting…");

  const url = new URL(location.href);
  url.searchParams.set("uploading", scheme);
  history.replaceState({}, "", url);

  uploadElement.authorize();
}

/**
 * Copy tags/stats from local ephemeral tracks onto the remote tracks that
 * replaced them after upload. Uploaded files return the remote URI, and
 * listings normally produce the same URI; match by CID as a fallback for
 * inputs that normalize paths.
 *
 * @param {Track[]} tracks
 * @param {ReadonlyArray<{ uri: string; track: Track }>} uploads
 * @returns {Track[]}
 */
function withUploadedMetadata(tracks, uploads) {
  if (uploads.length === 0) return tracks;

  /** @type {Map<string, Track>} */
  const byUri = new Map();
  /** @type {Map<string, Track>} */
  const byCid = new Map();

  for (const { uri, track } of uploads) {
    if (!track.tags && !track.stats) continue;
    byUri.set(uri, track);
    const cid = cidFromUri(uri);
    if (cid) byCid.set(cid, track);
  }

  if (byUri.size === 0) return tracks;

  return tracks.map((track) => {
    const local = byUri.get(track.uri) ??
      byCid.get(cidFromUri(track.uri));
    if (!local) return track;

    return {
      ...track,
      ...(local.stats ? { stats: local.stats } : {}),
      ...(local.tags ? { tags: local.tags } : {}),
    };
  });
}

/**
 * Get the foundation's audio-file metadata element, attaching it to the
 * metadata configurator if the metadata-bundle prelude hasn't done so yet.
 *
 * @returns {Promise<InstanceType<typeof AudioFileMetadata>>}
 */
async function audioFileMetadata() {
  const [metadata, input] = await Promise.all([
    foundation.configurator.metadata(),
    foundation.configurator.input(),
  ]);
  await customElements.whenDefined(AUDIO_FILE_NAME);

  const existing = metadata.querySelector(AUDIO_FILE_NAME);
  if (existing) {
    return /** @type {InstanceType<typeof AudioFileMetadata>} */ (
      /** @type {unknown} */ (existing)
    );
  }

  const element = new AudioFileMetadata();
  element.setAttribute("input-selector", input.selector);
  metadata.append(element);
  return element;
}

/**
 * @param {Track} track
 * @param {InstanceType<typeof AudioFileMetadata>} metadata
 * @returns {Promise<Track>}
 */
async function withAudioFileMetadata(track, metadata) {
  try {
    return await metadata.patch(track);
  } catch (err) {
    console.warn("file-manager metadata error", err);
    return track;
  }
}

/**
 * Ensure ephemeral local tracks have metadata (using the foundation's
 * audio-file metadata element) and let the process-tracks orchestrator settle
 * for those tracks before they are uploaded to remote storage. Scoped to the
 * ephemeral cache so unrelated sources are not re-listed.
 *
 * @returns {Promise<Track[]>}
 */
async function prepareLocalTracks() {
  const tracks = await Output.data(outputOrchestrator.tracks);
  const missing = tracks.filter((track) =>
    track.uri.startsWith("ephemeral+cache://") &&
    (!track.tags || !track.stats)
  );

  if (missing.length === 0) return tracks;

  const metadata = await audioFileMetadata();
  const patched = await Promise.all(
    missing.map((track) => withAudioFileMetadata(track, metadata)),
  );
  const patchedById = new Map(patched.map((track) => [track.id, track]));

  await outputOrchestrator.tracks.save(
    tracks.map((track) => patchedById.get(track.id) ?? track),
  );

  await processOrchestrator.process([`${SCHEME_EPHEMERAL_CACHE}://`]);

  return await Output.data(outputOrchestrator.tracks);
}

/**
 * @param {File[]} files
 */
async function cacheFiles(files) {
  setError(null);
  uploadState.value = "caching";
  try {
    const uris = await Promise.all(
      files.map((file) => inputConfigurator.cacheBlob(file)),
    );
    files.forEach((file, i) => {
      const uri = uris[i];
      ephemeralNames.set(uri, file.name);
      const cid = cidFromUri(uri);
      if (cid) cidNames.set(cid, file.name);
    });
    // Persist the CID → filename map so labels survive upload and reloads.
    await IDB.set(CID_NAMES_KEY, Object.fromEntries(cidNames));
    namesVersion.value++;
    const now = new Date().toISOString();
    const existingTracks = await Output.data(outputOrchestrator.tracks);
    const existingUris = new Set(existingTracks.map((t) => t.uri));
    const newUris = uris.filter((uri) => !existingUris.has(uri));

    const metadata = await audioFileMetadata();

    /** @type {Track[]} */
    const newTracks = await Promise.all(
      newUris.map(async (uri) => {
        /** @type {Track} */
        const track = {
          $type: "sh.diffuse.output.track",
          id: TID.now(),
          createdAt: now,
          updatedAt: now,
          ephemeral: true,
          uri,
        };
        return await withAudioFileMetadata(track, metadata);
      }),
    );

    await outputOrchestrator.tracks.save([
      ...existingTracks,
      ...newTracks,
    ]);

    if (newTracks.length > 0) {
      // Trigger the automatic process-tracks pass for the local cache now that
      // the track metadata is ready, and wait for it to finish before remote
      // uploading. Scope it to the ephemeral cache: an unscoped process would
      // re-list every other enabled source too.
      await processOrchestrator.process([`${SCHEME_EPHEMERAL_CACHE}://`]);
    }

    // If in sync mode, auto-upload the newly cached tracks.
    if (syncScheme.value) {
      await syncUpload();
    }
  } catch (err) {
    setError(err instanceof Error ? err.message : "Failed to cache files");
  } finally {
    // Only reset if we're still in "caching" state — if syncUpload ran, it
    // manages its own upload state ("uploading" → "idle").
    if (uploadState.value === "caching") uploadState.value = "idle";
  }
}

/**
 * @param {DataTransferItem[]} items
 * @param {File[]} directFiles
 * @returns {Promise<File[]>}
 */
async function collectFiles(items, directFiles) {
  // `isAudioFile` matches on the filename extension. This is deliberate: it
  // relies on the canonical `~/components/input/common.js` list and works even
  // when Firefox reports an empty `File.type` for OS-dragged files.
  const files = directFiles.filter((file) => isAudioFile(file.name));

  await Promise.all(
    items.map(async (item) => {
      if (item.kind !== "file") return;

      const entry = item.webkitGetAsEntry?.();
      if (entry?.isDirectory) {
        const dirFiles = await readDirectoryEntry(
          /** @type {FileSystemDirectoryEntry} */ (entry),
        );
        files.push(...dirFiles.filter((file) => isAudioFile(file.name)));
      } else {
        // `getAsFile()` can return `null` on Firefox for OS-dragged files, so
        // a `File` arriving here is best-effort; direct files already came via
        // `dataTransfer.files`. Only add when it's usable.
        const file = item.getAsFile();
        if (file && isAudioFile(file.name)) files.push(file);
      }
    }),
  );

  return files;
}

/**
 * @param {FileSystemDirectoryEntry} dir
 * @returns {Promise<File[]>}
 */
async function readDirectoryEntry(dir) {
  const reader = dir.createReader();

  return new Promise((resolve, reject) => {
    /** @type {File[]} */
    const files = [];

    const readBatch = () => {
      reader.readEntries(async (entries) => {
        if (entries.length === 0) {
          resolve(files);
          return;
        }

        await Promise.all(
          entries.map(async (entry) => {
            if (entry.isDirectory) {
              const nested = await readDirectoryEntry(
                /** @type {FileSystemDirectoryEntry} */ (entry),
              );
              files.push(...nested);
            } else {
              const file = await new Promise(
                /** @param {(f: File) => void} res */
                (res, rej) =>
                  /** @type {FileSystemFileEntry} */ (entry).file(res, rej),
              );
              if (file.type.startsWith("audio/")) files.push(file);
            }
          }),
        );

        readBatch();
      }, reject);
    };

    readBatch();
  });
}

////////////////////////////////////////////
// AUTO-UPLOAD ON LOAD
////////////////////////////////////////////

// If we're in sync mode on page load (persisted from a previous session) and
// there are ephemeral tracks that haven't been uploaded yet, upload them now.
// Skip if resumeUpload is already handling it (detected via the OAuth callback).
{
  if (syncScheme.value && uploadState.get() !== "uploading") {
    const tracks = await Output.data(outputOrchestrator.tracks);
    const hasEphemeral = tracks.some((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );
    if (hasEphemeral) {
      syncUpload();
    }
  }
}

foundation.ready();
