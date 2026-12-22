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
  ownSpaceURI,
  SCHEME as SCHEME_ATPROTO,
} from "~/components/output/raw/atproto-spaces/files.js";
import {
  isAudioFileSuppressionKey,
} from "~/components/output/raw/atproto-spaces/hidden.js";
import {
  UPLOAD_DIRECTORY,
} from "~/components/orchestrator/file-manager/common.js";
import { NAME as DROPBOX_OUTPUT_NAME } from "~/components/output/bytes/dropbox/element.js";
import { NAME as ATPROTO_SPACES_NAME } from "~/components/output/raw/atproto-spaces/element.js";
import { takeCallbackError } from "~/components/output/raw/atproto-spaces/oauth.js";

/**
 * @import {ATProtoSpacesOutputElement} from "@specs/components/output/raw/atproto-spaces/types.d.ts"
 * @import {DropboxOutputElement} from "@specs/components/output/bytes/dropbox/types.d.ts"
 * @import {OutputOption} from "@specs/components/configurator/output/types.d.ts"
 * @import {Track} from "~/definitions/types.d.ts"
 * @typedef {{ did: string, handle: string, displayName?: string, avatar?: string }} HandleSuggestion
 */

foundation.setup({ title: "Easy sync setup" });

const PENDING_KEY = "diffuse/facets/easy-sync-setup/pending";

/** @typedef {{ service: "atmosphere" | "dropbox", stage?: "output" | "upload" }} PendingSetup */

////////////////////////////////////////////
// SETUP
////////////////////////////////////////////

const [
  inputConfigurator,
  outputOrchestrator,
  uploadConfigurator,
  fileManager,
] = await Promise.all([
  foundation.configurator.input(),
  foundation.orchestrator.output(),
  foundation.configurator.upload(),
  foundation.orchestrator.fileManager(),
]);

await Promise.all([
  customElements.whenDefined(inputConfigurator.localName),
  customElements.whenDefined(outputOrchestrator.localName),
  customElements.whenDefined(uploadConfigurator.localName),
  customElements.whenDefined(fileManager.localName),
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
const $messageService = signal(
  /** @type {"atmosphere" | "dropbox" | null} */ (null),
);
const $spaces = signal(/** @type {ATProtoSpacesOutputElement | null} */ (null));
const $spacesRestored = signal(false);
const $atmosphereDialog = signal(false);
const $recovery = signal(/** @type {string | null} */ (null));
const $recoverySaved = signal(false);
const $recoveryCopied = signal(false);
const $joinRecoveryHidden = signal(false);
const $joinRecoveryCopied = signal(false);
const $spaceWorking = signal(false);
const $inviteCode = signal(/** @type {string | null} */ (null));
const $inviteCopied = signal(false);
const $stopSharingOpen = signal(false);
const $addMemberOpen = signal(false);
const $suggestionsOpen = signal(false);
const $suggestionsActive = signal(-1);
const $suggestions = signal(/** @type {HandleSuggestion[]} */ ([]));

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

function clearMessages() {
  $error.value = null;
  $notice.value = null;
  $messageService.value = null;
}

/**
 * @param {"atmosphere" | "dropbox"} service
 * @param {string} message
 */
function setError(service, message) {
  $notice.value = null;
  $error.value = message;
  $messageService.value = service;
}

/**
 * @param {"atmosphere" | "dropbox"} service
 * @param {string} message
 */
function setNotice(service, message) {
  $error.value = null;
  $notice.value = message;
  $messageService.value = service;
}

////////////////////////////////////////////
// HANDLE TYPEAHEAD
////////////////////////////////////////////

const TYPEAHEAD_URL =
  "https://public.api.bsky.app/xrpc/app.bsky.actor.searchActorsTypeahead";
const TYPEAHEAD_DEBOUNCE_MS = 200;
const TYPEAHEAD_MIN_LENGTH = 2;

/** @type {ReturnType<typeof setTimeout> | null} */
let searchTimer = null;

/** @type {AbortController | null} */
let searchController = null;

/** @param {string} query */
function scheduleSearch(query) {
  if (searchTimer !== null) clearTimeout(searchTimer);

  searchController?.abort();
  searchController = null;

  const q = query.trim().replace(/^@/, "");

  if (q.length < TYPEAHEAD_MIN_LENGTH) {
    $suggestions.value = [];
    $suggestionsOpen.value = false;
    $suggestionsActive.value = -1;
    return;
  }

  searchTimer = setTimeout(() => void search(q), TYPEAHEAD_DEBOUNCE_MS);
}

/** @param {string} query */
async function search(query) {
  searchController?.abort();

  const controller = new AbortController();
  searchController = controller;

  try {
    const url = new URL(TYPEAHEAD_URL);
    url.searchParams.set("q", query);
    url.searchParams.set("limit", "8");

    const response = await fetch(url, { signal: controller.signal });
    if (!response.ok) throw new Error(`HTTP ${response.status}`);

    /** @type {{ actors?: Array<{ did: string, handle: string, displayName?: string, avatar?: string }> }} */
    const data = await response.json();

    if (searchController !== controller) return;

    const suggestions = (data.actors ?? [])
      .filter((actor) => typeof actor?.handle === "string")
      .map((actor) => ({
        did: actor.did,
        handle: actor.handle,
        displayName: actor.displayName,
        avatar: actor.avatar,
      }));

    $suggestions.value = suggestions;
    $suggestionsOpen.value = suggestions.length > 0;
    $suggestionsActive.value = -1;
  } catch (err) {
    if (err instanceof Error && err.name === "AbortError") return;

    // Search is a convenience; a failure must not block typing a handle.
    $suggestions.value = [];
    $suggestionsOpen.value = false;
    $suggestionsActive.value = -1;
  } finally {
    if (searchController === controller) searchController = null;
  }
}

/** @param {HandleSuggestion} suggestion */
function selectSuggestion(suggestion) {
  const input = /** @type {HTMLInputElement | null} */ (
    document.querySelector("#sync-atmosphere-handle")
  );

  if (input) {
    input.value = suggestion.handle;
    input.focus();
  }

  $suggestions.value = [];
  $suggestionsOpen.value = false;
  $suggestionsActive.value = -1;
}

function closeSuggestions() {
  if (searchTimer !== null) {
    clearTimeout(searchTimer);
    searchTimer = null;
  }

  searchController?.abort();
  searchController = null;

  $suggestionsOpen.value = false;
  $suggestionsActive.value = -1;
}

/** @param {Event} e */
function onHandleInput(e) {
  scheduleSearch(/** @type {HTMLInputElement} */ (e.currentTarget).value);
}

function onHandleFocus() {
  if ($suggestions.value.length > 0) $suggestionsOpen.value = true;
}

function onHandleBlur() {
  setTimeout(() => {
    $suggestionsOpen.value = false;
    $suggestionsActive.value = -1;
  }, 100);
}

/** @param {KeyboardEvent} e */
function onHandleKeyDown(e) {
  const suggestions = $suggestions.value;

  if (e.key === "ArrowDown" || e.key === "ArrowUp") {
    if (!suggestions.length) return;

    e.preventDefault();
    $suggestionsOpen.value = true;

    const delta = e.key === "ArrowDown" ? 1 : -1;
    $suggestionsActive.value = ($suggestionsActive.value + delta +
      suggestions.length) % suggestions.length;
    return;
  }

  if (
    e.key === "Enter" && $suggestionsOpen.value && $suggestionsActive.value >= 0
  ) {
    e.preventDefault();
    selectSuggestion(suggestions[$suggestionsActive.value]);
    return;
  }

  if (e.key === "Escape") {
    if (!$suggestionsOpen.value) return;
    e.preventDefault();
    closeSuggestions();
  }
}

/**
 * Wait until an unlocked library finishes migrating so writes can proceed.
 *
 * @param {ATProtoSpacesOutputElement} spaces
 */
async function waitForEncryptionSettled(spaces) {
  const deadline = Date.now() + 60_000;

  while (Date.now() < deadline) {
    const state = spaces.encryption().state;
    if (state === "unlocked" || state === "disabled") return;
    if (state === "locked") throw new Error("The library is locked.");
    await new Promise((resolve) => setTimeout(resolve, 100));
  }

  throw new Error("Timed out waiting for the library to unlock.");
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

  $spaces.value = spaces;
  return spaces;
}

const initialSpaces = await getSpacesElement();
void initialSpaces.whenRestored().then(() => {
  $spacesRestored.value = true;
});

/**
 * @returns {Promise<ATProtoSpacesOutputElement>}
 */
async function activeSpaces() {
  const spaces = await getSpacesElement();
  await spaces.whenRestored();

  if (!spaces.did()) {
    throw new Error("Connect your Atmosphere account first.");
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

  await fileManager.connectSource({
    scheme,
    refreshToken,
    directoryPath,
    replaceScheme: true,
  });

  clearPending();
  setNotice(
    scheme === SCHEME_ATPROTO ? "atmosphere" : "dropbox",
    notice,
  );
}

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/**
 * Run a Spaces action with shared busy and message state.
 *
 * @param {() => Promise<void>} fn
 */
async function withSpaceAction(fn) {
  if ($spaceWorking.value || $working.value) return;

  $error.value = null;
  $notice.value = null;
  $messageService.value = "atmosphere";
  $spaceWorking.value = true;

  try {
    await fn();
  } catch (err) {
    setError(
      "atmosphere",
      err instanceof Error ? err.message : "The Atmosphere action failed",
    );
  } finally {
    $spaceWorking.value = false;
  }
}

/**
 * @param {{ value: boolean }} flag
 */
function flashCopied(flag) {
  flag.value = true;
  setTimeout(() => {
    flag.value = false;
  }, 1600);
}

async function selectDropbox() {
  if ($working.value) return;

  clearMessages();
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
      await fileManager.enterSyncMode(SCHEME_DROPBOX);
      setNotice(
        "dropbox",
        "Dropbox is set up. Your userdata and audio files will sync.",
      );
      return;
    }

    await startDropboxUploadAuth();
  } catch (err) {
    clearPending();
    setError(
      "dropbox",
      err instanceof Error ? err.message : "Failed to set up Dropbox",
    );
  } finally {
    $working.value = null;
  }
}

/**
 * @param {string} token
 */
async function finishDropboxOutputAuth(token) {
  clearMessages();
  $working.value = "dropbox";

  try {
    const { option, el } = await getDropboxTargets();
    if (!el) throw new Error("Dropbox storage is not available.");

    await el.setRefreshToken(token);

    const sourceUri = await findDropboxSourceUri();
    if (sourceUri) {
      await selectOutput(option);
      await fileManager.enterSyncMode(SCHEME_DROPBOX);
      clearPending();
      setNotice(
        "dropbox",
        "Dropbox is set up. Your userdata and audio files will sync.",
      );
      return;
    }

    await startDropboxUploadAuth();
  } catch (err) {
    clearPending();
    setError(
      "dropbox",
      err instanceof Error ? err.message : "Failed to connect Dropbox",
    );
  } finally {
    $working.value = null;
  }
}

/**
 * @param {string} token
 */
async function finishDropboxUploadAuth(token) {
  clearMessages();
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
    setError(
      "dropbox",
      err instanceof Error ? err.message : "Failed to set up Dropbox sync",
    );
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
  clearMessages();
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

    const encryptionState = spaces.encryption().state;
    if (encryptionState === "locked") {
      return;
    }
    if (encryptionState === "unlocking" || encryptionState === "migrating") {
      await waitForEncryptionSettled(spaces);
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
    setError(
      "atmosphere",
      err instanceof Error ? err.message : "Failed to set up Atmosphere",
    );
  } finally {
    $working.value = null;
  }
}

/**
 * Stop syncing with Atmosphere, deselect its output and disconnect the account.
 */
async function deactivateAtmosphere() {
  if ($working.value) return;

  clearMessages();
  $working.value = "atmosphere";

  try {
    const spaces = await getSpacesElement();
    await spaces.whenRestored();

    if (outputOrchestrator.selected()?.label === "Atmosphere") {
      await outputOrchestrator.deselect();
    }
    if (fileManager.syncScheme() === SCHEME_ATPROTO) {
      await fileManager.stopSyncing();
    }

    clearPending();
    await spaces.logout();

    $recovery.value = null;
    $recoverySaved.value = false;
    $recoveryCopied.value = false;
    $inviteCode.value = null;
    $inviteCopied.value = false;
    $stopSharingOpen.value = false;
    $addMemberOpen.value = false;
    $joinRecoveryHidden.value = true;
    $joinRecoveryCopied.value = false;
  } catch (err) {
    setError(
      "atmosphere",
      err instanceof Error ? err.message : "Could not deactivate Atmosphere",
    );
  } finally {
    $working.value = null;
  }
}

/**
 * Stop syncing with Dropbox, deselect its output and forget its token.
 */
async function deactivateDropbox() {
  if ($working.value) return;

  clearMessages();
  $working.value = "dropbox";

  try {
    if (outputOrchestrator.selected()?.label === "Dropbox") {
      await outputOrchestrator.deselect();
    }
    if (fileManager.syncScheme() === SCHEME_DROPBOX) {
      await fileManager.stopSyncing();
    }

    const { el } = await getDropboxTargets();
    await el?.unsetRefreshToken?.();
    clearPending();
  } catch (err) {
    setError(
      "dropbox",
      err instanceof Error ? err.message : "Could not deactivate Dropbox",
    );
  } finally {
    $working.value = null;
  }
}

async function selectAtmosphere() {
  if ($working.value) return;

  clearMessages();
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
    setError(
      "atmosphere",
      err instanceof Error
        ? err.message
        : "Failed to check the Atmosphere session",
    );
    $working.value = null;
  }
}

/**
 * @param {SubmitEvent} e
 */
async function submitAtmosphereLogin(e) {
  e.preventDefault();

  const handleInput = document.querySelector("#sync-atmosphere-handle");
  const handle = handleInput instanceof HTMLInputElement
    ? handleInput.value.trim().replace(/^@/, "")
    : "";
  if (!handle) return;

  const inviteInput = document.querySelector("#sync-atmosphere-login-invite");
  const inviteCode = inviteInput instanceof HTMLInputElement
    ? inviteInput.value.trim()
    : "";

  clearMessages();
  $atmosphereDialog.value = false;
  $working.value = "atmosphere";

  try {
    const spaces = await getSpacesElement();
    await spaces.whenRestored();

    writePending({ service: "atmosphere" });
    if (inviteCode) {
      $joinRecoveryHidden.value = false;
      await spaces.join(handle, inviteCode);
    } else {
      await spaces.login(handle);
    }
  } catch (err) {
    clearPending();
    $working.value = null;
    setError(
      "atmosphere",
      err instanceof Error ? err.message : "Could not connect Atmosphere",
    );
  }
}

/**
 * Unlock the Atmosphere library and then continue the sync setup.
 *
 * @param {{ method: "passkey" | "recovery"; code?: string }} options
 * @returns {Promise<boolean>}
 */
async function unlockAtmosphere(options) {
  if ($working.value) return false;

  clearMessages();
  $working.value = "atmosphere";

  try {
    const spaces = await getSpacesElement();
    await spaces.whenRestored();

    await spaces.unlock(options);
    await waitForEncryptionSettled(spaces);
    await configureAtmosphere(spaces);
    return true;
  } catch (err) {
    setError(
      "atmosphere",
      err instanceof Error ? err.message : "Could not unlock the library",
    );
    return false;
  } finally {
    if ($working.value === "atmosphere") $working.value = null;
  }
}

async function unlockAtmosphereWithPasskey() {
  await unlockAtmosphere({ method: "passkey" });
}

/**
 * @param {SubmitEvent} e
 */
async function unlockAtmosphereWithRecovery(e) {
  e.preventDefault();

  const input = /** @type {HTMLInputElement | null} */ (
    /** @type {HTMLFormElement} */ (e.currentTarget).querySelector("input")
  );
  const code = input?.value?.trim();
  if (!code) return;

  if (await unlockAtmosphere({ method: "recovery", code })) {
    if (input) input.value = "";
  }
}

async function disableAtmosphereSharing() {
  await withSpaceAction(async () => {
    const spaces = await activeSpaces();
    const { recoveryCode } = await spaces.disableSharing();

    $stopSharingOpen.value = false;
    $inviteCode.value = null;
    $inviteCopied.value = false;
    $recovery.value = recoveryCode;
    $recoverySaved.value = false;
    $recoveryCopied.value = false;
    setNotice(
      "atmosphere",
      "Sharing stopped. Save the new recovery code below; add members and invite them again to reshare.",
    );
  });
}

function openStopSharing() {
  $error.value = null;
  $stopSharingOpen.value = true;
}

function cancelStopSharing() {
  $stopSharingOpen.value = false;
}

function openAddMember() {
  $error.value = null;
  $addMemberOpen.value = true;

  queueMicrotask(() => {
    const input = document.querySelector("#sync-atmosphere-member");
    if (input instanceof HTMLInputElement) {
      input.value = "";
      input.focus();
    }
  });
}

function cancelAddMember() {
  $addMemberOpen.value = false;
}

/** @param {SubmitEvent} e */
async function addAtmosphereMember(e) {
  e.preventDefault();

  const input = /** @type {HTMLInputElement | null} */ (
    /** @type {HTMLFormElement} */ (e.currentTarget).querySelector("input")
  );
  const identifier = input?.value?.trim().replace(/^@/, "");
  if (!identifier) return;

  await withSpaceAction(async () => {
    const spaces = await activeSpaces();
    await spaces.addMember(identifier);
    $addMemberOpen.value = false;
  });
}

/** @param {string} did */
async function removeAtmosphereMember(did) {
  await withSpaceAction(async () => {
    const spaces = await activeSpaces();
    await spaces.removeMember(did);
    setNotice("atmosphere", "Member removed.");
  });
}

async function createAtmosphereInvite() {
  await withSpaceAction(async () => {
    const spaces = await activeSpaces();
    const code = await spaces.createInvite();

    $inviteCode.value = code;
    $inviteCopied.value = false;

    try {
      await navigator.clipboard.writeText(code);
      flashCopied($inviteCopied);
    } catch {
      // The code is shown; the user can copy it manually.
    }
  });
}

async function copyInvite() {
  const code = $inviteCode.value;
  if (!code) return;

  try {
    await navigator.clipboard.writeText(code);
    flashCopied($inviteCopied);
  } catch {
    setError(
      "atmosphere",
      "Could not copy the code; select it manually.",
    );
  }
}

async function leaveAtmosphereShared() {
  await withSpaceAction(async () => {
    const spaces = await activeSpaces();

    if (outputOrchestrator.selected()?.label === "Atmosphere") {
      await outputOrchestrator.deselect();
    }

    await spaces.leave();
  });
}

/** @param {{ rkey: string; key: string }} item */
async function restoreHidden(item) {
  await withSpaceAction(async () => {
    const spaces = await activeSpaces();
    await spaces.unhide(item.rkey);
    setNotice("atmosphere", "Item restored.");

    const selected = outputOrchestrator.selected();
    if (selected?.label === "Atmosphere") {
      await Promise.all([
        selected.collaborations.reload?.(),
        selected.facets.reload?.(),
        selected.playlistItems.reload?.(),
        selected.tracks.reload?.(),
      ]);

      if (isAudioFileSuppressionKey(item.key)) {
        const did = spaces.did();
        const sourceUri = spaces.space() ?? (did ? ownSpaceURI(did) : null);
        if (sourceUri) await fileManager.refreshSource(sourceUri);
      }
    }
  });
}

async function addAtmospherePasskey() {
  await withSpaceAction(async () => {
    const spaces = await activeSpaces();
    await spaces.addPasskey();
    setNotice("atmosphere", "Passkey added.");
  });
}

/** @param {string | null} target */
async function selectAtmosphereLibrary(target) {
  await withSpaceAction(async () => {
    const spaces = await activeSpaces();
    await spaces.selectLibrary(target);
  });
}

function closeAtmosphereDialog() {
  closeSuggestions();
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
    setError(
      "atmosphere",
      "Could not copy the recovery code; select it manually.",
    );
  }
}

function dismissRecoveryCode() {
  if (!$recoverySaved.value) return;
  $recovery.value = null;
  $recoverySaved.value = false;
  $recoveryCopied.value = false;
}

async function copyJoinRecovery() {
  const code = $spaces.value?.joinRecovery();
  if (!code) return;

  try {
    await navigator.clipboard.writeText(code);
    $joinRecoveryCopied.value = true;
    setTimeout(() => {
      $joinRecoveryCopied.value = false;
    }, 1600);
  } catch {
    setError(
      "atmosphere",
      "Could not copy the recovery code; select it manually.",
    );
  }
}

function dismissJoinRecovery() {
  $joinRecoveryHidden.value = true;
  $joinRecoveryCopied.value = false;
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
  const messageService = $messageService.value;
  const recovery = $recovery.value;
  const recoverySaved = $recoverySaved.value;
  const recoveryCopied = $recoveryCopied.value;
  const selectedOutput = outputOrchestrator.selected();
  const selectedLabel = selectedOutput?.label ?? null;
  const spaces = $spaces.value;
  const spacesRestored = $spacesRestored.value;
  const atmosphereDid = spaces?.did() ?? null;
  const atmosphereHandle = spaces?.handle() ?? null;
  const activeService = selectedLabel === "Dropbox"
    ? "dropbox"
    : selectedLabel === "Atmosphere" || atmosphereDid
    ? "atmosphere"
    : null;
  const encryption = spaces?.encryption() ?? null;
  const spaceShared = spaces?.shared() ?? false;
  const joinedSharedLibrary = spaces?.joinedSharedLibrary() ?? null;
  const sharing = spaces?.sharing() ?? null;
  const spaceMembers = spaces?.members() ?? [];
  const hiddenItems = spaces?.hiddenItems() ?? [];
  const spaceWorking = $spaceWorking.value;
  const spaceBusy = spaceWorking || working !== null;
  const hasPasskey = encryption?.state === "locked" &&
    encryption.methods.includes("passkey");
  const inviteCode = $inviteCode.value;
  const inviteCopied = $inviteCopied.value;
  const spaceJoinRecovery = spaces?.joinRecovery() ?? null;
  const joinRecoveryHidden = $joinRecoveryHidden.value;
  const joinRecoveryCopied = $joinRecoveryCopied.value;
  const atmosphereError = messageService === "atmosphere" ? error : null;
  const atmosphereNotice = messageService === "atmosphere" ? notice : null;
  const spaceError = spaces?.problem()?.message ?? null;
  const showMembers = Boolean(spaces?.ready()) &&
    (encryption?.state === "unlocked" || encryption?.state === "disabled");
  const dropboxError = messageService === "dropbox" ? error : null;
  const dropboxNotice = messageService === "dropbox" ? notice : null;
  const showAtmospherePanel = Boolean(spaces && atmosphereDid) ||
    Boolean(atmosphereError || atmosphereNotice) ||
    Boolean(spaceError) ||
    (Boolean(spaces) && activeService === "atmosphere");
  const showDropboxPanel = Boolean(dropboxError || dropboxNotice);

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
          ${activeService !== "dropbox"
            ? html`
              <li>
                ${activeService === "atmosphere"
                  ? html`
                    <div
                      class="sync-item sync-item--active"
                      aria-pressed="true"
                    >
                      <i class="ph-fill ph-cloud-moon sync-item__icon"></i>
                      <span class="sync-item__info">
                        <span class="sync-item__name">Atmosphere</span>
                        <span class="sync-item__detail">
                          Sync your userdata and audio files with your Atmosphere
                          account.
                        </span>
                      </span>
                      ${working === "atmosphere"
                        ? html`
                          <i
                            class="ph-bold ph-spinner animate-spin sync-item__arrow sync-item__arrow--loading"
                          ></i>
                        `
                        : nothing}
                      <button
                        class="button--small sync-item__deactivate"
                        type="button"
                        ?disabled="${working !== null}"
                        @click="${deactivateAtmosphere}"
                      >
                        Deactivate
                      </button>
                    </div>
                  `
                  : html`
                    <button
                      class="sync-item"
                      aria-pressed="false"
                      ?disabled="${working !== null}"
                      @click="${selectAtmosphere}"
                    >
                      <i class="ph-fill ph-cloud-moon sync-item__icon"></i>
                      <span class="sync-item__info">
                        <span class="sync-item__name">Atmosphere</span>
                        <span class="sync-item__detail">
                          Sync your userdata and audio files with your Atmosphere
                          account.
                        </span>
                      </span>
                      <i class="ph-fill ph-arrow-circle-right sync-item__arrow"></i>
                    </button>
                  `}
              </li>
            `
            : nothing}
          ${activeService !== "atmosphere"
            ? html`
              <li>
                ${activeService === "dropbox"
                  ? html`
                    <div
                      class="sync-item sync-item--active"
                      aria-pressed="true"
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
                            class="ph-bold ph-spinner animate-spin sync-item__arrow sync-item__arrow--loading"
                          ></i>
                        `
                        : nothing}
                      <button
                        class="button--small sync-item__deactivate"
                        type="button"
                        ?disabled="${working !== null}"
                        @click="${deactivateDropbox}"
                      >
                        Deactivate
                      </button>
                    </div>
                  `
                  : html`
                    <button
                      class="sync-item"
                      aria-pressed="false"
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
                      <i class="ph-fill ph-arrow-circle-right sync-item__arrow"></i>
                    </button>
                  `}
              </li>
            `
            : nothing}
        </ul>

        ${showAtmospherePanel
          ? html`
            <div class="service-panel">
              ${spaces && atmosphereDid
                ? html`
                  <p class="caption" style="margin: 0;">
                    Atmosphere: <strong>${atmosphereHandle
                      ? `@${atmosphereHandle}`
                      : atmosphereDid}</strong>
                  </p>
                  ${joinedSharedLibrary
                    ? html`
                      <div class="library-switcher">
                        <span class="caption">Library</span>
                        <div class="button-row">
                          <button
                            class="button--small ${spaceShared
                              ? ""
                              : "button--brand"}"
                            type="button"
                            ?disabled="${spaceBusy}"
                            @click="${() => selectAtmosphereLibrary(null)}"
                          >
                            My own library
                          </button>
                          <button
                            class="button--small ${spaceShared
                              ? "button--brand"
                              : ""}"
                            type="button"
                            ?disabled="${spaceBusy}"
                            @click="${() =>
                              selectAtmosphereLibrary(joinedSharedLibrary)}"
                          >
                            Shared library
                          </button>
                        </div>
                      </div>
                    `
                    : nothing}
                  ${spaceError
                    ? html`
                      <div class="callout callout--danger">${spaceError}</div>
                    `
                    : nothing}
                  ${encryption?.state === "locked"
                    ? html`
                      <h3>Encrypted library</h3>
                      <p class="caption">
                        ${spaceShared
                          ? "This device is attached to your shared library. Unlock it with the shared-library recovery code or a passkey."
                          : "Unlock your library to continue setup. Use your passkey or recovery code."}
                      </p>
                      ${hasPasskey
                        ? html`
                          <div class="button-row">
                            <button
                              class="button--small"
                              type="button"
                              ?disabled="${working !== null}"
                              @click="${unlockAtmosphereWithPasskey}"
                            >
                              <i class="ph-bold ph-fingerprint"></i>
                              Unlock with passkey
                            </button>
                          </div>
                        `
                        : nothing}
                      <form @submit="${unlockAtmosphereWithRecovery}">
                        <label>
                          Recovery code
                          <input
                            autocomplete="off"
                            spellcheck="false"
                            required
                          />
                        </label>
                        <p class="button-row">
                          <button
                            class="button--small"
                            ?disabled="${working !== null}"
                          >
                            <i class="ph-bold ph-key"></i>
                            Unlock with recovery code
                          </button>
                        </p>
                      </form>
                    `
                    : encryption?.state === "unlocking"
                    ? html`
                      <p class="with-icon">
                        <i class="ph-bold ph-spinner animate-spin"></i>
                        Unlocking with ${encryption.method}…
                      </p>
                    `
                    : encryption?.state === "migrating"
                    ? html`
                      <p class="with-icon">
                        <i class="ph-bold ph-spinner animate-spin"></i>
                        Encrypting library… ${encryption.progress
                          .done}/${encryption.progress.total}
                      </p>
                    `
                    : nothing}
                  ${showMembers
                    ? html`
                      <h3>Members</h3>
                      ${spaceShared
                        ? html`
                          <p class="caption">
                            This is a shared library. This account writes its own
                            records; records from other members are read-only.
                          </p>
                          <div class="button-row">
                            <button
                              class="button--small"
                              type="button"
                              ?disabled="${spaceBusy}"
                              @click="${leaveAtmosphereShared}"
                            >
                              <i class="ph-bold ph-sign-out"></i>
                              Leave shared library
                            </button>
                          </div>
                        `
                        : html`
                          <p class="caption">
                            ${sharing === "members"
                              ? `Shared with ${spaceMembers.length} member${
                                spaceMembers.length === 1 ? "" : "s"
                              }.`
                              : "Add a member to share this library. The first member turns it into a shared Space."}
                            ${sharing === "members" && spaceMembers.length > 0
                              ? " Add the member before creating an invite code; the code only grants access to listed members."
                              : nothing}
                          </p>
                          ${sharing === "members" && spaceMembers.length > 0
                            ? html`
                              <ul class="connect-list">
                                ${spaceMembers.map((member) =>
                                  html`
                                    <li class="connect-item">
                                      <div class="connect-item__info">
                                        <span class="connect-item__name">
                                          ${member.handle
                                            ? `@${member.handle}`
                                            : member.did}
                                        </span>
                                      </div>
                                      <button
                                        class="button--plain button--icon"
                                        aria-label="Remove member"
                                        title="Remove member"
                                        ?disabled="${spaceBusy}"
                                        @click="${() =>
                                          removeAtmosphereMember(member.did)}"
                                      >
                                        <i class="ph-fill ph-user-minus"></i>
                                      </button>
                                    </li>
                                  `
                                )}
                              </ul>
                            `
                            : nothing}
                          <div class="button-row">
                            <button
                              class="button--brand button--small"
                              type="button"
                              ?disabled="${spaceBusy}"
                              @click="${openAddMember}"
                            >
                              <i class="ph-bold ph-user-plus"></i>
                              Add member
                            </button>
                            ${sharing === "members" && spaceMembers.length > 0
                              ? html`
                                <button
                                  class="button--small"
                                  type="button"
                                  ?disabled="${spaceBusy}"
                                  @click="${createAtmosphereInvite}"
                                >
                                  <i class="ph-bold ph-link"></i>
                                  Create invite code
                                </button>
                              `
                              : nothing}
                            ${sharing === "members"
                              ? html`
                                <button
                                  class="button--danger button--small"
                                  type="button"
                                  ?disabled="${spaceBusy}"
                                  @click="${openStopSharing}"
                                >
                                  <i class="ph-bold ph-lock-open"></i>
                                  Stop sharing
                                </button>
                              `
                              : nothing}
                          </div>
                          ${sharing === "members"
                            ? html`
                              <p class="caption">
                                Removing a member stops future access, but does not
                                change the key. Anything they already synced stays
                                readable to them. Stop sharing to create a new key.
                              </p>
                            `
                            : nothing}
                          ${inviteCode
                            ? html`
                              <p class="caption">Send this code to the member:</p>
                              <pre class="recovery-code">${inviteCode}</pre>
                              <div class="button-row">
                                <button
                                  class="button--small"
                                  type="button"
                                  @click="${copyInvite}"
                                >
                                  <i class="ph-bold ${inviteCopied
                                    ? "ph-check"
                                    : "ph-copy"}"></i>
                                  ${inviteCopied ? "Copied" : "Copy"}
                                </button>
                              </div>
                            `
                            : nothing}
                        `}
                      ${(spaceShared || sharing === "members") &&
                          hiddenItems.length > 0
                        ? html`
                          <h3>Hidden items</h3>
                          <p class="caption">
                            Items this account removed from its view of the shared
                            library. Restoring one adds it back for this account
                            only.
                          </p>
                          <ul class="connect-list">
                            ${hiddenItems.map((item) =>
                              html`
                                <li class="connect-item">
                                  <div class="connect-item__info">
                                    <span class="connect-item__name">
                                      ${item.label ?? item.key}
                                    </span>
                                  </div>
                                  <button
                                    class="button--plain button--icon"
                                    aria-label="Restore"
                                    ?disabled="${spaceBusy}"
                                    @click="${() => restoreHidden(item)}"
                                  >
                                    <i class="ph-bold ph-arrow-counter-clockwise"></i>
                                  </button>
                                </li>
                              `
                            )}
                          </ul>
                        `
                        : nothing}
                    `
                    : nothing}
                  ${!spaceShared && encryption?.state === "unlocked"
                    ? html`
                      <h3>Passkey</h3>
                      <p class="caption">
                        Use your recovery code on a new device, or add a passkey
                        as a second way in.
                      </p>
                      <div class="button-row">
                        <button
                          class="button--small"
                          type="button"
                          ?disabled="${spaceBusy}"
                          @click="${addAtmospherePasskey}"
                        >
                          <i class="ph-bold ph-fingerprint"></i>
                          Add passkey
                        </button>
                      </div>
                    `
                    : nothing}
                `
                : spaces
                ? html`
                  ${!spacesRestored
                    ? html`
                      <p class="with-icon" style="margin: 0;">
                        <i class="ph-bold ph-spinner animate-spin"></i>
                        Restoring Atmosphere session…
                      </p>
                    `
                    : spaceError
                    ? html`
                      <div class="callout callout--danger">${spaceError}</div>
                    `
                    : html`
                      <p class="caption" style="margin: 0;">
                        Atmosphere is selected, but this device is not signed in.
                      </p>
                    `}
                  <div class="button-row">
                    <button
                      class="button--small"
                      type="button"
                      ?disabled="${working !== null || !spacesRestored}"
                      @click="${selectAtmosphere}"
                    >
                      <i class="ph-bold ph-plugs-connected"></i>
                      ${spaceError ? "Sign in again" : "Connect Atmosphere"}
                    </button>
                  </div>
                `
                : nothing}
              ${atmosphereError
                ? html`
                  <div class="callout callout--danger">${atmosphereError}</div>
                `
                : nothing}
              ${atmosphereNotice
                ? html`<p class="caption" style="margin: 0;">${atmosphereNotice}</p>`
                : nothing}
              ${recovery
                ? html`
                  <div class="callout recovery-callout">
                    <h3>Save your recovery code</h3>
                    <p class="caption">
                      This is the only way to read your library on a new device,
                      or after clearing this browser's data. It will not be
                      shown again.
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
              ${spaceJoinRecovery && !joinRecoveryHidden
                ? html`
                  <div class="callout recovery-callout">
                    <h3>Save your shared-library recovery code</h3>
                    <p class="caption">
                      This recovers your access to the shared library on a new
                      device. It will not be shown again.
                    </p>
                    <pre class="recovery-code">${spaceJoinRecovery}</pre>
                    <div class="button-row">
                      <button
                        class="button--small"
                        type="button"
                        @click="${copyJoinRecovery}"
                      >
                        <i class="ph-fill ${joinRecoveryCopied
                          ? "ph-check"
                          : "ph-copy"}"></i>
                        ${joinRecoveryCopied ? "Copied" : "Copy"}
                      </button>
                      <button
                        class="button--small"
                        type="button"
                        @click="${dismissJoinRecovery}"
                      >
                        I saved it
                      </button>
                    </div>
                  </div>
                `
                : nothing}
            </div>
          `
          : nothing}

        ${showDropboxPanel
          ? html`
            <div class="service-panel">
              ${dropboxError
                ? html`
                  <div class="callout callout--danger">${dropboxError}</div>
                `
                : nothing}
              ${dropboxNotice
                ? html`<p class="caption" style="margin: 0;">${dropboxNotice}</p>`
                : nothing}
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
          <div id="sync-atmosphere-handle-field"></div>
          <label>
            <span class="caption">Invite code (optional)</span>
            <input
              id="sync-atmosphere-login-invite"
              autocomplete="off"
              spellcheck="false"
            />
          </label>
          <p class="caption">
            You'll be redirected to your Atmosphere account to authorize
            Diffuse. Leave the invite code empty to set up your own library, or
            enter one to join a shared library.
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

      <dialog
        id="sync-atmosphere-stop-sharing"
        @close="${() => ($stopSharingOpen.value = false)}"
      >
        <div class="dialog-header">
          <strong>Stop sharing this library?</strong>
        </div>
        <div class="dialog-body">
          ${atmosphereError
            ? html`<div class="callout callout--danger">${atmosphereError}</div>`
            : nothing}
          <p>
            This removes all ${spaceMembers
              .length} member${spaceMembers.length === 1
              ? ""
              : "s"}. They lose access to this library, and you will have to add them
            again and send new invite codes to share it again.
          </p>
          <p class="caption">
            Stopping sharing creates a new library key and recovery code, and
            re-encrypts the stored records, so members cannot read them any
            more. Records they added stay in their own accounts.
          </p>
          <p class="caption">
            You will be shown a new recovery code once; you do not need the
            previous one. Save it before dismissing it.
          </p>
          ${encryption?.state === "unlocked" ? nothing : html`
            <p class="caption">
              Unlock the library before stopping sharing.
            </p>
          `}
        </div>
        <div class="dialog-footer">
          <button type="button" @click="${cancelStopSharing}">Cancel</button>
          <button
            type="button"
            class="button--danger"
            ?disabled="${spaceBusy || encryption?.state !== "unlocked"}"
            @click="${disableAtmosphereSharing}"
          >
            ${spaceWorking ? "Stopping …" : "Stop sharing"}
          </button>
        </div>
      </dialog>

      <dialog
        id="sync-atmosphere-add-member"
        @close="${() => ($addMemberOpen.value = false)}"
      >
        <div class="dialog-header">
          <strong>Add a member</strong>
        </div>
        <form
          id="sync-atmosphere-add-member-form"
          class="dialog-body"
          @submit="${addAtmosphereMember}"
        >
          ${atmosphereError
            ? html`<div class="callout callout--danger">${atmosphereError}</div>`
            : nothing}
          <label>
            Handle or DID
            <input
              id="sync-atmosphere-member"
              placeholder="alice.test"
              autocomplete="off"
              spellcheck="false"
              required
            />
          </label>
          <p class="caption">
            Add the member first. The invite code only grants access to members
            on this list.
          </p>
        </form>
        <div class="dialog-footer">
          <button type="button" @click="${cancelAddMember}">Cancel</button>
          <button
            type="submit"
            form="sync-atmosphere-add-member-form"
            class="button--brand"
            ?disabled="${spaceBusy}"
          >
            Add member
          </button>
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

effect(() => {
  const open = $stopSharingOpen.value;

  const dialog = /** @type {HTMLDialogElement | null} */ (
    document.querySelector("#sync-atmosphere-stop-sharing")
  );
  if (!dialog) return;

  if (open && !dialog.open) dialog.showModal();
  else if (!open && dialog.open) dialog.close();
});

effect(() => {
  const open = $addMemberOpen.value;

  const dialog = /** @type {HTMLDialogElement | null} */ (
    document.querySelector("#sync-atmosphere-add-member")
  );
  if (!dialog) return;

  if (open && !dialog.open) dialog.showModal();
  else if (!open && dialog.open) dialog.close();
});

/**
 * The handle field is rendered separately so typing does not re-render the
 * whole page (which would also fight with the typeahead state).
 */
effect(() => {
  $atmosphereDialog.value;

  const container = /** @type {HTMLElement | null} */ (
    document.querySelector("#sync-atmosphere-handle-field")
  );
  if (!container) return;

  const open = $suggestionsOpen.value;
  const active = $suggestionsActive.value;
  const suggestions = $suggestions.value;

  litRender(
    html`
      <label class="handle-field">
        Handle
        <span class="handle-field__input">
          <input
            id="sync-atmosphere-handle"
            placeholder="you.bsky.social"
            autocomplete="username"
            spellcheck="false"
            role="combobox"
            aria-autocomplete="list"
            aria-expanded="${open}"
            aria-controls="sync-atmosphere-handle-suggestions"
            aria-activedescendant="${active >= 0
              ? `sync-atmosphere-handle-option-${active}`
              : nothing}"
            @input="${onHandleInput}"
            @keydown="${onHandleKeyDown}"
            @focus="${onHandleFocus}"
            @blur="${onHandleBlur}"
            required
          />
          ${open
            ? html`
              <ul
                id="sync-atmosphere-handle-suggestions"
                class="handle-field__suggestions"
                role="listbox"
              >
                ${suggestions.map((suggestion, index) =>
                  html`
                    <li
                      id="sync-atmosphere-handle-option-${index}"
                      class="handle-field__suggestion ${index === active
                        ? "is-active"
                        : ""}"
                      role="option"
                      aria-selected="${index === active}"
                      @mousedown="${(/** @type {MouseEvent} */ e) => {
                        e.preventDefault();
                        selectSuggestion(suggestion);
                      }}"
                    >
                      <span class="handle-field__avatar">
                        <i class="ph-bold ph-user"></i>
                        ${suggestion.avatar
                          ? html`
                            <img
                              src="${suggestion.avatar}"
                              alt=""
                              loading="lazy"
                              decoding="async"
                            />
                          `
                          : nothing}
                      </span>
                      <span class="handle-field__info">
                        <span class="handle-field__handle">
                          @${suggestion.handle}
                        </span>
                        ${suggestion.displayName
                          ? html`
                            <span class="handle-field__name">
                              ${suggestion.displayName}
                            </span>
                          `
                          : nothing}
                      </span>
                    </li>
                  `
                )}
              </ul>
            `
            : nothing}
        </span>
      </label>
    `,
    container,
  );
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
      setNotice("atmosphere", "Atmosphere connection was cancelled.");
    } else {
      setError(
        "atmosphere",
        `Atmosphere connection failed: ${
          callbackError.description ?? callbackError.error
        }`,
      );
    }
    return;
  }

  if (dropboxError) {
    clearPending();
    setError(
      "dropbox",
      "Dropbox authorization failed. Please try again.",
    );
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
