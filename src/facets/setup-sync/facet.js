import * as IDB from "idb-keyval";
import { html, nothing, render as litRender } from "lit-html";

import * as Output from "~/common/output.js";
import foundation from "~/common/foundation.js";
import { effect, signal } from "~/common/signal.js";
import { waitForOutputOption } from "~/facets/connect/common.js";

import {
  buildURI,
  parseURI as parseDropboxURI,
} from "~/components/input/dropbox/common.js";
import { SCHEME as SCHEME_DROPBOX } from "~/components/input/dropbox/constants.js";
import {
  parseFileURI as parseAtprotoFileURI,
  parseSourceURI as parseAtprotoSourceURI,
  SCHEME as SCHEME_ATPROTO,
} from "~/common/atproto/files.js";
import {
  CACHE_KEY_PREFIX,
  SCHEME as SCHEME_EPHEMERAL_CACHE,
} from "~/components/input/ephemeral-cache/constants.js";
import { NAME as DROPBOX_OUTPUT_NAME } from "~/components/output/bytes/dropbox/element.js";
import { NAME as ATPROTO_SPACES_NAME } from "~/components/output/raw/atproto-spaces/element.js";
import { takeCallbackError } from "~/components/output/raw/atproto-spaces/oauth.js";

/**
 * @import {ATProtoSpacesOutputElement} from "@specs/components/output/raw/atproto-spaces/types.d.ts"
 * @import {DropboxOutputElement} from "@specs/components/output/bytes/dropbox/types.d.ts"
 * @import {OutputOption} from "@specs/components/configurator/output/types.d.ts"
 * @import {Track} from "~/definitions/types.d.ts"
 */

foundation.setup({ title: "Setup sync" });

const PENDING_KEY = "diffuse/facets/setup-sync/pending";
const SYNC_SCHEME_KEY = "file-manager:sync-scheme";
const UPLOAD_DIRECTORY = "/Diffuse";

/** @typedef {{ service: "atmosphere" | "dropbox", stage?: "output" | "upload" }} PendingSetup */

////////////////////////////////////////////
// SETUP
////////////////////////////////////////////

const [inputConfigurator, outputOrchestrator, uploadConfigurator] =
  await Promise.all([
    foundation.configurator.input(),
    foundation.orchestrator.output(),
    foundation.configurator.upload(),
  ]);

await Promise.all([
  customElements.whenDefined(inputConfigurator.localName),
  customElements.whenDefined(outputOrchestrator.localName),
  customElements.whenDefined(uploadConfigurator.localName),
]);

// Restore the persisted output selection before reading the current output's
// tracks. The configurator does this asynchronously in connectedCallback.
if (outputOrchestrator.hasSelected() && !outputOrchestrator.selected()) {
  await outputOrchestrator.waitForSelected();
}

const main = document.querySelector("main");
if (!main) throw new Error("No <main> element");

////////////////////////////////////////////
// STATE
////////////////////////////////////////////

const $working = signal(/** @type {"atmosphere" | "dropbox" | null} */ (null));
const $error = signal(/** @type {string | null} */ (null));
const $notice = signal(/** @type {string | null} */ (null));
const $atmosphereDialog = signal(false);
const $recovery = signal(/** @type {string | null} */ (null));
const $recoverySaved = signal(false);
const $recoveryCopied = signal(false);

function readPending() {
  try {
    const raw = localStorage.getItem(PENDING_KEY);
    if (!raw) return null;

    const parsed = JSON.parse(raw);
    if (parsed?.service === "dropbox" || parsed?.service === "atmosphere") {
      return /** @type {PendingSetup} */ (parsed);
    }
  } catch {
    // localStorage can be unavailable, or a partial write could corrupt it.
  }

  return null;
}

/** @param {PendingSetup} pending */
function writePending(pending) {
  try {
    localStorage.setItem(PENDING_KEY, JSON.stringify(pending));
  } catch {
    // Not fatal: the callback can still be processed from the token hash.
  }
}

function clearPending() {
  try {
    localStorage.removeItem(PENDING_KEY);
  } catch {
    // Nothing to clean up.
  }
}

////////////////////////////////////////////
// HELPERS
////////////////////////////////////////////

/**
 * @returns {Promise<ATProtoSpacesOutputElement>}
 */
async function getSpacesElement() {
  await customElements.whenDefined(ATPROTO_SPACES_NAME);

  let spaces = /** @type {ATProtoSpacesOutputElement | null} */ (
    /** @type {unknown} */ (
      outputOrchestrator.root().querySelector(ATPROTO_SPACES_NAME)
    )
  );

  if (!spaces) {
    const created = document.createElement(ATPROTO_SPACES_NAME);
    created.id = "do-output__dor-atproto-spaces";
    created.setAttribute("group", foundation.GROUP);
    outputOrchestrator.append(created);
    spaces = /** @type {ATProtoSpacesOutputElement} */ (
      /** @type {unknown} */ (created)
    );
  }

  return spaces;
}

/**
 * @returns {Promise<{ option: OutputOption; el: DropboxOutputElement | undefined }>}
 */
async function getDropboxTargets() {
  const option = await waitForOutputOption(
    outputOrchestrator,
    "Dropbox",
    10_000,
  );
  const el = /** @type {DropboxOutputElement | undefined} */ (
    /** @type {unknown} */ (
      outputOrchestrator.root().querySelector(DROPBOX_OUTPUT_NAME)
    )
  );

  return { option, el };
}

/**
 * @param {Track[]} tracks
 * @returns {string | null}
 */
function dropboxSourceUriFromTracks(tracks) {
  for (const track of tracks) {
    if (!track.uri.startsWith(`${SCHEME_DROPBOX}://`)) continue;

    const parsed = parseDropboxURI(track.uri);
    if (!parsed) continue;

    return buildURI({
      refreshToken: parsed.refreshToken,
      directoryPath: parsed.directoryPath,
    });
  }

  return null;
}

/**
 * Find an existing Dropbox source in the current output or the local default
 * output, as a URI that can be used as the file-manager sync destination.
 *
 * @returns {Promise<string | null>}
 */
async function findDropboxSourceUri() {
  const tracks = await Output.data(outputOrchestrator.tracks);
  const current = dropboxSourceUriFromTracks(tracks);
  if (current) return current;

  const localEl = /** @type {any} */ (
    outputOrchestrator.root().querySelector("#do-output__dc-output__local")
  );
  if (
    !localEl || !localEl.tracks ||
    localEl === outputOrchestrator.selected()
  ) {
    return null;
  }

  try {
    const localTracks = /** @type {Track[]} */ (
      await Output.data(localEl.tracks)
    );
    return dropboxSourceUriFromTracks(localTracks);
  } catch {
    return null;
  }
}

/**
 * Select a synced output for userdata. The configurator carries the local data
 * over asynchronously after selection; when there is local data, wait for that
 * to finish before the caller writes tracks into the output.
 *
 * @param {OutputOption} option
 */
async function selectOutput(option) {
  if (outputOrchestrator.selected()?.id === option.id) return;

  const localEl = /** @type {any} */ (
    outputOrchestrator.root().querySelector("#do-output__dc-output__local")
  );

  let hasLocalData = false;
  if (
    localEl?.tracks && localEl?.facets && localEl?.playlistItems &&
    localEl?.settings && localEl?.collaborations
  ) {
    try {
      const collections = await Promise.all([
        Output.data(localEl.collaborations),
        Output.data(localEl.facets),
        Output.data(localEl.playlistItems),
        Output.data(localEl.settings),
        Output.data(localEl.tracks),
      ]);
      hasLocalData = collections.some((items) =>
        Array.isArray(items) && items.length > 0
      );
    } catch {
      hasLocalData = false;
    }
  }

  await outputOrchestrator.select(option.id);

  if (!hasLocalData) return;

  const deadline = Date.now() + 15_000;
  while (Date.now() < deadline) {
    if (Output.isOutputInitialized(option.id)) return;
    await new Promise((resolve) => setTimeout(resolve, 50));
  }
}

/**
 * Wait until a scheme's element has been appended by its prelude. Prelude
 * modules execute asynchronously, so on an OAuth callback page the uploader
 * and input elements may not be in the configurator yet.
 *
 * @param {() => Record<string, any>} getMap
 * @param {string} scheme
 * @returns {Promise<any>}
 */
async function waitForSchemeEntry(getMap, scheme) {
  const deadline = Date.now() + 10_000;

  while (Date.now() < deadline) {
    const entry = getMap()[scheme];
    if (entry) return entry;
    await new Promise((resolve) => setTimeout(resolve, 50));
  }

  return undefined;
}

/**
 * Start the Dropbox upload authorization flow. This is the input/upload app,
 * separate from the userdata output app, so it's a second OAuth redirect.
 */
async function startDropboxUploadAuth() {
  const authorizer = await waitForSchemeEntry(
    () => ({
      ...uploadConfigurator.uploaders(),
      ...inputConfigurator.inputs(),
    }),
    SCHEME_DROPBOX,
  );
  if (!authorizer?.authorize) {
    throw new Error(
      "Dropbox upload authorization is not available. Make sure the upload bundle is enabled.",
    );
  }

  writePending({ service: "dropbox", stage: "upload" });
  await authorizer.authorize();
}

/**
 * @param {string} uri
 * @returns {string}
 */
function cidFromUri(uri) {
  const schemeSep = uri.indexOf("://");
  if (schemeSep < 0) return "";

  const rest = uri.slice(schemeSep + 3).split("?")[0];
  const slash = rest.lastIndexOf("/");
  const file = slash >= 0 ? rest.slice(slash + 1) : rest;
  const dot = file.lastIndexOf(".");
  return dot > 0 ? file.slice(0, dot) : file;
}

/**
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
 * Re-list one file-sync source and keep the other sources untouched.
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
 * Finish the file-manager sync setup after authorization: create the source,
 * upload any local cached tracks, save the placeholder source and list its
 * remote files, and persist the sync scheme.
 *
 * @param {{ scheme: string; refreshToken: string; directoryPath: string; notice: string }} options
 */
async function completeFileSyncUpload(
  { scheme, refreshToken, directoryPath, notice },
) {
  await Promise.all([
    waitForSchemeEntry(() => uploadConfigurator.uploaders(), scheme),
    waitForSchemeEntry(() => inputConfigurator.inputs(), scheme),
  ]);

  await IDB.set(SYNC_SCHEME_KEY, scheme);

  const tracks = await Output.data(outputOrchestrator.tracks);
  const ephemeralTracks = tracks.filter((t) =>
    t.uri.startsWith(`${SCHEME_EPHEMERAL_CACHE}://`)
  );

  const placeholderTrack = await uploadConfigurator.createSource({
    scheme,
    refreshToken,
    directoryPath,
  });
  const uri = placeholderTrack.uri;

  if (ephemeralTracks.length > 0) {
    const files = await Promise.all(
      ephemeralTracks.map(async (track) => {
        const blob = /** @type {File | undefined} */ (
          await IDB.get(CACHE_KEY_PREFIX + track.uri)
        );
        if (!blob) return null;

        const original = blob.name ?? "audio";
        const cid = cidFromUri(track.uri);
        const ext = extOf(original);
        const name = ext ? `${cid}.${ext}` : cid;
        return new File([blob], name, { type: blob.type ?? "audio/*" });
      }),
    );

    await Promise.all(
      files
        .filter((file) => file !== null)
        .map((file) => uploadConfigurator.upload({ file, uri })),
    );
  }

  // Replace old tracks for this scheme with the new placeholder source. A new
  // token can refer to a different account, so stale tracks must not linger.
  const withoutOld = tracks.filter((t) =>
    t.uri.slice(0, t.uri.indexOf(":")) !== scheme
  );
  const withPlaceholder = [...withoutOld, placeholderTrack];
  await outputOrchestrator.tracks.save(withPlaceholder);

  let nextTracks = withPlaceholder;
  if (ephemeralTracks.length > 0) {
    nextTracks = await inputConfigurator.detach({
      fileUriOrScheme: SCHEME_EPHEMERAL_CACHE,
      tracks: withPlaceholder,
    });
    await outputOrchestrator.tracks.save(nextTracks);
  }

  const listed = await listSource(uri, nextTracks);
  await outputOrchestrator.tracks.save(listed);

  clearPending();
  $notice.value = notice;
}

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

async function selectDropbox() {
  if ($working.value) return;

  $error.value = null;
  $notice.value = null;
  $working.value = "dropbox";

  try {
    const { option, el } = await getDropboxTargets();
    if (!el) throw new Error("Dropbox storage is not available.");

    const outputToken = await el.getRefreshToken();
    if (!outputToken) {
      writePending({ service: "dropbox", stage: "output" });
      await el.authorize();
      return;
    }

    const sourceUri = await findDropboxSourceUri();
    if (sourceUri) {
      await selectOutput(option);
      await IDB.set(SYNC_SCHEME_KEY, SCHEME_DROPBOX);
      $notice.value =
        "Dropbox is set up. Your userdata and audio files will sync.";
      return;
    }

    await startDropboxUploadAuth();
  } catch (err) {
    clearPending();
    $error.value = err instanceof Error
      ? err.message
      : "Failed to set up Dropbox";
  } finally {
    $working.value = null;
  }
}

/**
 * @param {string} token
 */
async function finishDropboxOutputAuth(token) {
  $error.value = null;
  $notice.value = null;
  $working.value = "dropbox";

  try {
    const { option, el } = await getDropboxTargets();
    if (!el) throw new Error("Dropbox storage is not available.");

    await el.setRefreshToken(token);

    const sourceUri = await findDropboxSourceUri();
    if (sourceUri) {
      await selectOutput(option);
      await IDB.set(SYNC_SCHEME_KEY, SCHEME_DROPBOX);
      clearPending();
      $notice.value =
        "Dropbox is set up. Your userdata and audio files will sync.";
      return;
    }

    await startDropboxUploadAuth();
  } catch (err) {
    clearPending();
    $error.value = err instanceof Error
      ? err.message
      : "Failed to connect Dropbox";
  } finally {
    $working.value = null;
  }
}

/**
 * @param {string} token
 */
async function finishDropboxUploadAuth(token) {
  $error.value = null;
  $notice.value = null;
  $working.value = "dropbox";

  try {
    const { option, el } = await getDropboxTargets();
    const outputToken = await el?.getRefreshToken();

    if (!outputToken) {
      throw new Error(
        "Connect Dropbox userdata storage first, then try again.",
      );
    }

    await selectOutput(option);
    await completeFileSyncUpload({
      scheme: SCHEME_DROPBOX,
      refreshToken: token,
      directoryPath: UPLOAD_DIRECTORY,
      notice: "Dropbox is set up. Your userdata and audio files will sync.",
    });
  } catch (err) {
    clearPending();
    $error.value = err instanceof Error
      ? err.message
      : "Failed to set up Dropbox sync";
  } finally {
    $working.value = null;
  }
}

/**
 * Set up Atmosphere for both userdata and File Manager sync.
 *
 * @param {ATProtoSpacesOutputElement} [givenSpaces]
 */
async function configureAtmosphere(givenSpaces) {
  $error.value = null;
  $notice.value = null;
  $working.value = "atmosphere";

  try {
    const spaces = givenSpaces ?? await getSpacesElement();
    await spaces.whenRestored();

    if (!spaces.did()) {
      throw new Error("Atmosphere sign-in did not complete. Try again.");
    }

    if (!spaces.ready()) {
      const problem = spaces.problem();
      throw new Error(
        problem?.message ??
          "Atmosphere is not ready. Check your connection and try again.",
      );
    }

    const option = await waitForOutputOption(
      outputOrchestrator,
      "Atmosphere",
      10_000,
    );

    const defaultEncryption = await spaces.ensureDefaultEncryption();
    const recoveryCode = defaultEncryption?.recoveryCode ?? null;

    if (recoveryCode) {
      $recovery.value = recoveryCode;
      $recoverySaved.value = false;
      $recoveryCopied.value = false;
    }

    await selectOutput(option);

    await completeFileSyncUpload({
      scheme: SCHEME_ATPROTO,
      refreshToken: "",
      directoryPath: "/",
      notice: "Atmosphere is set up. Your userdata and audio files will sync.",
    });
  } catch (err) {
    clearPending();
    $error.value = err instanceof Error
      ? err.message
      : "Failed to set up Atmosphere";
  } finally {
    $working.value = null;
  }
}

async function selectAtmosphere() {
  if ($working.value) return;

  $error.value = null;
  $notice.value = null;
  $working.value = "atmosphere";

  try {
    const spaces = await getSpacesElement();
    await spaces.whenRestored();

    if (spaces.did()) {
      await configureAtmosphere(spaces);
      return;
    }

    $working.value = null;
    $atmosphereDialog.value = true;
  } catch (err) {
    $error.value = err instanceof Error
      ? err.message
      : "Failed to check the Atmosphere session";
    $working.value = null;
  }
}

/**
 * @param {SubmitEvent} e
 */
async function submitAtmosphereLogin(e) {
  e.preventDefault();

  const input = document.querySelector("#sync-atmosphere-handle");
  const handle = input instanceof HTMLInputElement
    ? input.value.trim().replace(/^@/, "")
    : "";
  if (!handle) return;

  $error.value = null;
  $notice.value = null;
  $atmosphereDialog.value = false;
  $working.value = "atmosphere";

  try {
    const spaces = await getSpacesElement();
    await spaces.whenRestored();

    writePending({ service: "atmosphere" });
    await spaces.login(handle);
  } catch (err) {
    clearPending();
    $working.value = null;
    $error.value = err instanceof Error
      ? err.message
      : "Could not connect Atmosphere";
  }
}

function closeAtmosphereDialog() {
  $atmosphereDialog.value = false;
}

async function copyRecoveryCode() {
  const code = $recovery.value;
  if (!code) return;

  try {
    await navigator.clipboard.writeText(code);
    $recoveryCopied.value = true;
    setTimeout(() => {
      $recoveryCopied.value = false;
    }, 1600);
  } catch {
    $error.value = "Could not copy the recovery code; select it manually.";
  }
}

function dismissRecoveryCode() {
  if (!$recoverySaved.value) return;
  $recovery.value = null;
  $recoverySaved.value = false;
  $recoveryCopied.value = false;
}

/**
 * @param {Event} e
 */
function onRecoverySavedChange(e) {
  $recoverySaved.value = /** @type {HTMLInputElement} */ (e.currentTarget)
    .checked;
}

////////////////////////////////////////////
// UI
////////////////////////////////////////////

effect(() => {
  const working = $working.value;
  const error = $error.value;
  const notice = $notice.value;
  const recovery = $recovery.value;
  const recoverySaved = $recoverySaved.value;
  const recoveryCopied = $recoveryCopied.value;
  const selectedOutput = outputOrchestrator.selected();
  const selectedLabel = selectedOutput?.label ?? null;
  const activeService = selectedLabel === "Atmosphere"
    ? "atmosphere"
    : selectedLabel === "Dropbox"
    ? "dropbox"
    : null;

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
        <h1>Setup sync</h1>
        <p>
          Pick a single service to sync all your data. It's always kept locally too and you can switch later.
        </p>
      </div>

      <div class="facet__right">
        <ul class="sync-list">
          <li>
            <button
              class="sync-item ${activeService === "atmosphere"
                ? "sync-item--active"
                : ""}"
              aria-pressed="${activeService === "atmosphere"
                ? "true"
                : "false"}"
              ?disabled="${working !== null}"
              @click="${selectAtmosphere}"
            >
              <i class="ph-fill ph-cloud-moon sync-item__icon"></i>
              <span class="sync-item__info">
                <span class="sync-item__name">Atmosphere</span>
                <span class="sync-item__detail">
                  Sync your userdata and audio files with your Atmosphere account.
                </span>
              </span>
              ${working === "atmosphere"
                ? html`
                  <i
                    class="ph-bold ph-spinner animate-spin sync-item__arrow sync-item__arrow--loading"></i>
                `
                : activeService === "atmosphere"
                ? html`<i class="ph-fill ph-check-circle sync-item__arrow"></i>`
                : html`<i class="ph-fill ph-arrow-circle-right sync-item__arrow"></i>`}
            </button>
          </li>
          <li>
            <button
              class="sync-item ${activeService === "dropbox"
                ? "sync-item--active"
                : ""}"
              aria-pressed="${activeService === "dropbox" ? "true" : "false"}"
              ?disabled="${working !== null}"
              @click="${selectDropbox}"
            >
              <i class="ph-fill ph-dropbox-logo sync-item__icon"></i>
              <span class="sync-item__info">
                <span class="sync-item__name">Dropbox</span>
                <span class="sync-item__detail">
                  Sync your userdata and audio files with Dropbox.
                </span>
              </span>
              ${working === "dropbox"
                ? html`
                  <i
                    class="ph-bold ph-spinner animate-spin sync-item__arrow sync-item__arrow--loading"></i>
                `
                : activeService === "dropbox"
                ? html`<i class="ph-fill ph-check-circle sync-item__arrow"></i>`
                : html`<i class="ph-fill ph-arrow-circle-right sync-item__arrow"></i>`}
            </button>
          </li>
        </ul>

        ${error
          ? html`<div class="callout callout--danger">${error}</div>`
          : nothing}
        ${notice ? html`<p class="caption">${notice}</p>` : nothing}

        ${recovery
          ? html`
            <div class="callout recovery-callout">
              <h3>Save your recovery code</h3>
              <p class="caption">
                This is the only way to read your library on a new device, or
                after clearing this browser's data. It will not be shown again.
              </p>
              <pre class="recovery-code">${recovery}</pre>
              <div class="button-row">
                <button
                  class="button--small"
                  type="button"
                  @click="${copyRecoveryCode}"
                >
                  <i class="ph-fill ${recoveryCopied
                    ? "ph-check"
                    : "ph-copy"}"></i>
                  ${recoveryCopied ? "Copied" : "Copy"}
                </button>
                <button
                  class="button--small"
                  type="button"
                  ?disabled="${!recoverySaved}"
                  @click="${dismissRecoveryCode}"
                >
                  I saved it
                </button>
              </div>
              <label class="create-form__checkbox-row">
                <input
                  type="checkbox"
                  ?checked="${recoverySaved}"
                  @change="${onRecoverySavedChange}"
                />
                I saved the recovery code somewhere safe
              </label>
            </div>
          `
          : nothing}
      </div>

      <dialog
        id="sync-atmosphere-dialog"
        @close="${closeAtmosphereDialog}"
      >
        <div class="dialog-header">
          <strong>Connect Atmosphere</strong>
        </div>
        <form
          id="sync-atmosphere-form"
          class="dialog-body"
          @submit="${submitAtmosphereLogin}"
        >
          <label>
            Handle
            <input
              id="sync-atmosphere-handle"
              placeholder="you.bsky.social"
              autocomplete="username"
              spellcheck="false"
              required
            />
          </label>
          <p class="caption">
            You'll be redirected to your Atmosphere account to authorize Diffuse.
          </p>
        </form>
        <div class="dialog-footer">
          <button
            type="submit"
            form="sync-atmosphere-form"
            class="button--brand"
          >
            Continue
          </button>
          <button type="button" @click="${closeAtmosphereDialog}">Cancel</button>
        </div>
      </dialog>
    `,
    main,
  );
});

effect(() => {
  const open = $atmosphereDialog.value;

  const dialog = /** @type {HTMLDialogElement | null} */ (
    document.querySelector("#sync-atmosphere-dialog")
  );
  if (!dialog) return;

  if (open && !dialog.open) dialog.showModal();
  else if (!open && dialog.open) dialog.close();
});

////////////////////////////////////////////
// OAUTH CALLBACKS & PENDING SETUP
////////////////////////////////////////////

const callbackError = takeCallbackError();

const hashParams = new URLSearchParams(location.hash.slice(1));
const outputToken = hashParams.get("output_refresh_token");
const uploadToken = hashParams.get("refresh_token");
const dropboxError = hashParams.get("error");

if (outputToken || uploadToken || dropboxError) {
  history.replaceState({}, "", location.pathname + location.search);
}

async function handlePending() {
  if (callbackError) {
    clearPending();
    if (callbackError.error === "access_denied") {
      $notice.value = "Atmosphere connection was cancelled.";
    } else {
      $error.value = `Atmosphere connection failed: ${
        callbackError.description ?? callbackError.error
      }`;
    }
    return;
  }

  if (dropboxError) {
    clearPending();
    $error.value = "Dropbox authorization failed. Please try again.";
    return;
  }

  if (outputToken) {
    await finishDropboxOutputAuth(outputToken);
    return;
  }

  if (uploadToken) {
    await finishDropboxUploadAuth(uploadToken);
    return;
  }

  const pending = readPending();

  if (pending?.service === "atmosphere") {
    await configureAtmosphere();
    return;
  }

  if (pending?.service === "dropbox") {
    clearPending();
  }
}

////////////////////////////////////////////
// 🚀
////////////////////////////////////////////

foundation.ready();

void handlePending();
