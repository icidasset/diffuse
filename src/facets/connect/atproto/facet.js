import { html, nothing, render as litRender } from "lit-html";

import foundation from "~/common/foundation.js";
import { effect, signal } from "~/common/signal.js";
import { waitForOutputOption } from "~/facets/connect/common.js";

import {
  CLASS as ATProtoPublish,
  MARKER,
  NAME as PUBLISH_NAME,
} from "~/components/supplement/atproto-publish/element.js";
import {
  NAME as ATPROTO_SPACES_NAME,
} from "~/components/output/raw/atproto-spaces/element.js";
import {
  NAME as ATPROTO_SPACES_SYNC_NAME,
} from "~/components/transformer/output/raw/atproto-spaces-sync/element.js";
import { ownSpaceURI } from "~/components/output/raw/atproto-spaces/files.js";
import {
  isAudioFileSuppressionKey,
} from "~/components/output/raw/atproto-spaces/hidden.js";
import {
  takeCallbackError,
} from "~/components/output/raw/atproto-spaces/oauth.js";

/**
 * @import {ATProtoPublishElement} from "@specs/components/supplement/atproto-publish/types.d.ts"
 * @import {ATProtoSpacesEncryptionState, ATProtoSpacesOutputElement} from "@specs/components/output/raw/atproto-spaces/types.d.ts"
 * @typedef {{ did: string, handle: string, displayName?: string, avatar?: string }} HandleSuggestion
 */

foundation.setup({ title: "Atmosphere" });

////////////////////////////////////////////
// ATMOSPHERE ACCOUNT
////////////////////////////////////////////

// The publish element owns the shared Atmosphere OAuth session. Further
// Atmosphere-powered features (e.g. spaces) can reuse the account section
// below and add their own section to the right column.
const outputOrchestrator = await foundation.orchestrator.output();
await customElements.whenDefined(outputOrchestrator.localName);

let existing = /** @type {ATProtoPublishElement | null} */ (
  /** @type {unknown} */ (document.querySelector(PUBLISH_NAME))
);

if (!existing) {
  const created = new ATProtoPublish();
  created.setAttribute(MARKER, "");
  created.setAttribute("group", foundation.GROUP);
  created.setAttribute("output-selector", outputOrchestrator.selector);
  document.body.append(created);
  existing = created;
}

const account = existing;

await account.whenRestored();

////////////////////////////////////////////
// LIBRARY SPACE
////////////////////////////////////////////

await customElements.whenDefined(ATPROTO_SPACES_NAME);

/** @type {ATProtoSpacesOutputElement} */
let spaces = /** @type {any} */ (
  outputOrchestrator.root().querySelector(ATPROTO_SPACES_NAME)
);

if (!spaces) {
  const created = document.createElement(ATPROTO_SPACES_NAME);
  created.id = "do-output__dor-atproto-spaces";
  created.setAttribute("group", foundation.GROUP);
  outputOrchestrator.append(created);
  spaces = /** @type {any} */ (created);

  const sync = document.createElement(ATPROTO_SPACES_SYNC_NAME);
  sync.id = "do-output__dc-output__atproto-spaces";
  sync.setAttribute("label", "Atmosphere");
  sync.setAttribute("connect", "facets/connect/atproto/index.tile");
  sync.setAttribute("namespace", "atproto-spaces");
  sync.setAttribute("output-selector", "#do-output__dor-atproto-spaces");
  sync.setAttribute("group", foundation.GROUP);
  outputOrchestrator.outputConfigurator.append(sync);
}

const spacesOption = await waitForOutputOption(
  outputOrchestrator,
  "Atmosphere",
);
const SPACES_OUTPUT_ID = spacesOption.id;

await spaces.whenRestored();

const $working = signal(false);
const $error = signal(/** @type {string | null} */ (null));

const $spaceWorking = signal(false);
const $spaceError = signal(/** @type {string | null} */ (null));
const $spaceNotice = signal(/** @type {string | null} */ (null));
const $recoveryCode = signal(/** @type {string | null} */ (null));
const $recoverySaved = signal(false);
const $inviteCode = signal(/** @type {string | null} */ (null));
const $joinRecoveryHidden = signal(false);
const $stopSharingOpen = signal(false);
const $addMemberOpen = signal(false);
const $recoveryCopied = signal(false);
const $joinRecoveryCopied = signal(false);
const $inviteCopied = signal(false);

/** @typedef {"storage" | "publish"} Flow */
/** @typedef {"library" | "members" | "encryption" | "publishing"} Page */

const $flow = signal(/** @type {Flow | null} */ (null));
const $page = signal(/** @type {Page} */ ("library"));
const $dialogOpen = signal(false);

const DIALOG_STATE_KEY = "diffuse/facets/connect/atproto/dialog";

/** @type {Page[]} */
const STORAGE_PAGES = ["library", "members", "encryption"];
/** @type {Page[]} */
const PUBLISH_PAGES = ["publishing"];

/** @param {Flow} flow */
function pagesFor(flow) {
  return flow === "storage" ? STORAGE_PAGES : PUBLISH_PAGES;
}

/**
 * @param {Flow} flow
 * @returns {Page}
 */
function defaultPageFor(flow) {
  return flow === "storage" ? "library" : "publishing";
}

/** @param {Flow} flow */
function isFlowConnected(flow) {
  return flow === "storage" ? Boolean(spaces.did()) : Boolean(account.did());
}

function writeDialogState() {
  const flow = $flow.value;
  if (!$dialogOpen.value || !flow) return;

  try {
    localStorage.setItem(
      DIALOG_STATE_KEY,
      JSON.stringify({ flow, page: $page.value }),
    );
  } catch {
    // Storage unavailable; the dialog still works for this page load.
  }
}

function clearDialogState() {
  try {
    localStorage.removeItem(DIALOG_STATE_KEY);
  } catch {
    // Ignore storage failures.
  }
}

/**
 * @returns {{
 *   flow: Flow,
 *   page: Page,
 * } | null}
 */
function readDialogState() {
  try {
    const raw = localStorage.getItem(DIALOG_STATE_KEY);
    if (!raw) return null;

    const parsed = JSON.parse(raw);
    if (parsed?.flow !== "storage" && parsed?.flow !== "publish") return null;

    const flow = /** @type {Flow} */ (parsed.flow);
    const pages = pagesFor(flow);
    const page = typeof parsed.page === "string" && pages.includes(parsed.page)
      ? /** @type {Page} */ (parsed.page)
      : defaultPageFor(flow);

    return { flow, page };
  } catch {
    return null;
  }
}

/** @param {Flow} flow */
function openFlow(flow) {
  $flow.value = flow;
  $page.value = defaultPageFor(flow);
  $dialogOpen.value = true;
  writeDialogState();
}

/**
 * Open the storage flow from its landing option: the user wants the library as
 * their userdata store, so select it as soon as it is usable. A locked library
 * is selected by the unlock action instead.
 */
function openStorageFlow() {
  openFlow("storage");
  void selectStorageOutput();
}

async function selectStorageOutput() {
  if (!spaces.ready() || !spaces.did()) return;

  const state = spaces.encryption().state;
  if (state === "locked" || state === "migrating") return;
  if (outputOrchestrator.selected()?.id === SPACES_OUTPUT_ID) return;

  try {
    await outputOrchestrator.select(SPACES_OUTPUT_ID);
  } catch (err) {
    $spaceError.value = err instanceof Error
      ? err.message
      : "Could not select the library for storage";
  }
}

function closeDialog() {
  $dialogOpen.value = false;
  clearDialogState();
}

function onDialogClose() {
  if (!$dialogOpen.value) return;
  $dialogOpen.value = false;
  clearDialogState();
}

function goBack() {
  const flow = $flow.value;
  if (!flow || !isFlowConnected(flow)) return;

  // The security page is reached directly from the library page, so back
  // returns there instead of following the page order through members.
  if (flow === "storage" && $page.value === "encryption") {
    goToPage("library");
    return;
  }

  const pages = pagesFor(flow);
  const index = pages.indexOf($page.value);
  if (index <= 0) return;

  $page.value = pages[index - 1];
  writeDialogState();
}

function goForward() {
  const flow = $flow.value;
  if (!flow || !isFlowConnected(flow)) return;

  const pages = pagesFor(flow);
  const index = pages.indexOf($page.value);
  if (index < 0 || index >= pages.length - 1) return;

  $page.value = pages[index + 1];
  writeDialogState();
}

/** @param {Page} page */
function goToPage(page) {
  $page.value = page;
  writeDialogState();
}

////////////////////////////////////////////
// ACTIVATION AFTER CONNECT
////////////////////////////////////////////

/**
 * Set when the user asks to store the library in a Space. The output is only
 * selected after the grant succeeds: selecting it before the redirect makes the
 * configurator read from an unauthenticated output, and a denied authorization
 * would leave it selected with nothing behind it.
 */
const USE_SPACE_KEY = "diffuse/facets/connect/atproto/use-space";

const callbackError = takeCallbackError();

if (callbackError) {
  localStorage.removeItem(USE_SPACE_KEY);

  // A denied grant must not leave the Space selected: it has no session, so
  // the configurator would read from an unauthenticated output until its own
  // fallback kicks in.
  if (outputOrchestrator.selected()?.id === SPACES_OUTPUT_ID) {
    await outputOrchestrator.deselect();
  }

  if (callbackError.error === "access_denied") {
    $spaceNotice.value = "Library storage connection was cancelled.";
  } else {
    $spaceError.value = `Library storage connection failed: ${
      callbackError.description ?? callbackError.error
    }`;
  }

  openFlow("storage");
} else if (spaces.ready()) {
  const pending = localStorage.getItem(USE_SPACE_KEY) !== null;
  localStorage.removeItem(USE_SPACE_KEY);

  if (pending) {
    const state = spaces.encryption().state;

    if (
      state !== "locked" && state !== "migrating" &&
      outputOrchestrator.selected()?.id !== SPACES_OUTPUT_ID
    ) {
      await outputOrchestrator.select(SPACES_OUTPUT_ID);
    }

    openFlow("storage");
  }
}

// Restore an open wizard across OAuth redirects and page reloads.
if (!$dialogOpen.value) {
  const savedDialog = readDialogState();
  if (savedDialog) {
    $flow.value = savedDialog.flow;
    $page.value = savedDialog.page;
    $dialogOpen.value = true;
  }
}

////////////////////////////////////////////
// DEFAULT ENCRYPTION
////////////////////////////////////////////

// Personal libraries are encrypted unless the user turned it off. The recovery
// code appears here the first time, so this runs on the connect page only.
if (spaces.did() && !spaces.shared()) {
  const defaultEncryption = await spaces.ensureDefaultEncryption().catch(() =>
    null
  );

  if (defaultEncryption) {
    $recoveryCode.value = defaultEncryption.recoveryCode;
    $recoverySaved.value = false;
    $recoveryCopied.value = false;
    $spaceNotice.value ??=
      "Security is on by default. Save the recovery code below.";

    if (!$dialogOpen.value) openFlow("storage");
  }
}

if (spaces.joinRecovery() && !$dialogOpen.value) {
  openFlow("storage");
}

////////////////////////////////////////////
// HANDLE TYPEAHEAD
////////////////////////////////////////////

const TYPEAHEAD_URL =
  "https://public.api.bsky.app/xrpc/app.bsky.actor.searchActorsTypeahead";
const TYPEAHEAD_DEBOUNCE_MS = 200;
const TYPEAHEAD_MIN_LENGTH = 2;

const $open = signal(false);
const $active = signal(-1);
const $suggestions = signal(/** @type {HandleSuggestion[]} */ ([]));

/** @type {ReturnType<typeof setTimeout> | null} */
let searchTimer = null;

/** @type {AbortController | null} */
let searchController = null;

/** @param {string} query */
function scheduleSearch(query) {
  if (searchTimer !== null) clearTimeout(searchTimer);

  // Drop any in-flight request so its results can't land for an older query.
  searchController?.abort();
  searchController = null;

  const q = query.trim().replace(/^@/, "");

  if (q.length < TYPEAHEAD_MIN_LENGTH) {
    $suggestions.value = [];
    $open.value = false;
    $active.value = -1;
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

    // A newer query superseded this one.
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
    $open.value = suggestions.length > 0;
    $active.value = -1;
  } catch (err) {
    if (err instanceof Error && err.name === "AbortError") return;

    // Search is a convenience; a failure must not block typing a handle.
    $suggestions.value = [];
    $open.value = false;
    $active.value = -1;
  } finally {
    if (searchController === controller) searchController = null;
  }
}

/** @param {HandleSuggestion} suggestion */
function selectSuggestion(suggestion) {
  const input = /** @type {HTMLInputElement | null} */ (
    document.querySelector("#atmosphere-handle-input")
  );

  if (input) {
    input.value = suggestion.handle;
    input.focus();
  }

  $suggestions.value = [];
  $open.value = false;
  $active.value = -1;
}

function closeSuggestions() {
  if (searchTimer !== null) {
    clearTimeout(searchTimer);
    searchTimer = null;
  }

  searchController?.abort();
  searchController = null;

  $open.value = false;
  $active.value = -1;
}

////////////////////////////////////////////
// UI
////////////////////////////////////////////

const main = document.querySelector("main");
if (!main) throw new Error("No <main> element");

/**
 * @param {ATProtoSpacesEncryptionState} state
 * @param {boolean} working
 * @param {boolean} shared
 * @param {boolean} canChange
 */
function encryptionSectionFor(state, working, shared, canChange) {
  if (!shared) return encryptionSection(state, working, canChange);

  if (state.state === "locked" || state.state === "unlocking") {
    return encryptionSection(state, working);
  }

  if (state.state === "migrating") return encryptionSection(state, working);

  if (state.state === "unlocked") {
    return html`
      <p class="caption">
        This shared library's key came from its invite.
      </p>
    `;
  }

  return html`
    <p class="caption">
      Security is off for this shared library. The owner controls whether it is
      on.
    </p>
  `;
}

/**
 * @param {ATProtoSpacesEncryptionState} state
 * @param {boolean} working
 * @param {boolean} [canChange]
 */
function encryptionSection(state, working, canChange = true) {
  if (state.state === "disabled") {
    return html`
      <p class="caption">
        Security is currently off, so people that maintain the server where your
        data is stored on will be able to see your audio source's authentication
        details.
      </p>
      ${canChange
        ? html`
          <div class="button-row">
            <button
              class="button--small"
              ?disabled="${working}"
              @click="${enableSpaceEncryption}"
            >
              <i class="ph-bold ph-lock"></i>
              Enable security
            </button>
          </div>
        `
        : html`
          <p class="caption">
            Security has to be enabled before the library is shared. Stop
            sharing to change it.
          </p>
        `}
    `;
  }

  if (state.state === "locked") {
    const hasPasskey = state.methods.includes("passkey");

    return html`
      <p class="caption">
        The library is locked. Unlock it before reading or saving.
      </p>
      ${hasPasskey
        ? html`
          <div class="button-row">
            <button
              class="button--small"
              ?disabled="${working}"
              @click="${unlockSpaceWithPasskey}"
            >
              <i class="ph-bold ph-fingerprint"></i>
              Unlock with passkey
            </button>
          </div>
        `
        : nothing}
      <form @submit="${unlockSpaceWithRecovery}">
        <label>
          Recovery code
          <input
            id="atproto-space-recovery-code"
            autocomplete="off"
            spellcheck="false"
            required
          />
        </label>
        <p class="button-row">
          <button class="button--small" ?disabled="${working}">
            <i class="ph-bold ph-key"></i>
            Unlock with recovery code
          </button>
        </p>
      </form>
    `;
  }

  if (state.state === "unlocking") {
    return html`
      <p class="with-icon">
        <i class="ph-bold ph-spinner animate-spin"></i>
        Unlocking with ${state.method}…
      </p>
    `;
  }

  if (state.state === "migrating") {
    return html`
      <p class="with-icon">
        <i class="ph-bold ph-spinner animate-spin"></i>
        Securing library… ${state.progress.done}/${state.progress.total}
      </p>
    `;
  }

  return html`
    <p class="caption">
      Use your recovery code on a new device, or add a passkey as a second way
      in.
    </p>
    <div class="button-row">
      <button
        class="button--small"
        ?disabled="${working}"
        @click="${addSpacePasskey}"
      >
        <i class="ph-bold ph-fingerprint"></i>
        Add passkey
      </button>
    </div>
  `;
}

effect(() => {
  const did = account.did();
  const handle = account.handle();
  const syncing = account.syncing();
  const lastSyncedAt = account.lastSyncedAt();
  const publishing = account.publishing();
  const canPublish = account.canPublish();
  const working = $working.value;
  const error = $error.value ?? account.error();

  const spaceDid = spaces.did();
  const spaceHandle = spaces.handle();
  const encryption = spaces.encryption();
  const storageLocked = encryption.state === "locked" ||
    encryption.state === "migrating";
  const spaceWorking = $spaceWorking.value;
  const spaceError = $spaceError.value ?? spaces.problem()?.message;
  const spaceNotice = $spaceNotice.value;
  const spacesSelected = outputOrchestrator.selected()?.id === SPACES_OUTPUT_ID;
  const recoveryCode = $recoveryCode.value;
  const recoverySaved = $recoverySaved.value;
  const recoveryCopied = $recoveryCopied.value;
  const joinRecoveryCopied = $joinRecoveryCopied.value;
  const inviteCopied = $inviteCopied.value;
  const sharing = spaces.sharing();
  const spaceMembers = spaces.members();
  const spaceShared = spaces.shared();
  const joinedSharedLibrary = spaces.joinedSharedLibrary();
  const sharedTarget = joinedSharedLibrary ??
    (spaceShared ? spaces.space() : null);
  const hiddenItems = spaces.hiddenItems();
  const joinRecovery = spaces.joinRecovery();
  const inviteCode = $inviteCode.value;
  const joinRecoveryHidden = $joinRecoveryHidden.value;

  const flow = $flow.value;
  const connected = flow ? isFlowConnected(flow) : false;
  const availablePages = flow && connected ? pagesFor(flow) : [];
  const page = availablePages.length > 0 && availablePages.includes($page.value)
    ? $page.value
    : flow
    ? defaultPageFor(flow)
    : "library";

  const pageIndex = availablePages.indexOf(page);
  const hasPagination = availablePages.length > 1;
  const showBack = hasPagination && pageIndex > 0;
  const showNext = hasPagination && pageIndex >= 0 &&
    pageIndex < availablePages.length - 1;

  const backLabel = showBack ? "Back to library" : null;

  let forwardLabel = "Done";
  let forwardAction = closeDialog;
  /** @type {{ label: string, icon: string, action: () => void } | null} */
  let extraAction = null;

  if (showNext) {
    forwardAction = goForward;

    if (flow === "storage") {
      if (page === "library") {
        if (storageLocked) {
          forwardLabel = "Unlock library";
          forwardAction = () => goToPage("encryption");
        } else {
          forwardLabel = spaceShared || sharing === "members"
            ? "Manage members"
            : "Share library";
          extraAction = {
            label: "Security",
            icon: "ph-lock",
            action: () => goToPage("encryption"),
          };
        }
      } else if (page === "members") {
        forwardLabel = "Done";
        forwardAction = closeDialog;
      }
    } else {
      forwardLabel = "Continue";
    }
  }

  const forwardIcon = forwardLabel === "Unlock library"
    ? "ph-lock-open"
    : forwardLabel === "Share library" || forwardLabel === "Manage members"
    ? "ph-users-three"
    : forwardLabel === "Done"
    ? "ph-check"
    : "ph-arrow-right";

  const flowTitle = flow === "storage"
    ? "Use as userdata storage"
    : flow === "publish"
    ? "Publish playlists & facets"
    : "Atmosphere";

  const connectForm = flow === "storage"
    ? html`
      <p class="caption">
        Connect your Atmosphere account to store your library in a private
        Atmosphere library.
      </p>
      <form class="atproto-connect-form" @submit="${connect}">
        <div id="atmosphere-handle-field"></div>
        <label>
          Invite code (optional)
          <input
            id="atproto-space-invite"
            autocomplete="off"
            spellcheck="false"
          />
        </label>
        <p class="caption">
          Leave the invite code empty to set up your own library, or enter one to
          join a shared library.
        </p>
        <p class="button-row">
          <button class="button--brand" ?disabled="${working}">
            <i
              class="${working
                ? "ph-bold ph-spinner animate-spin"
                : "ph-bold ph-at"}"
            ></i>
            ${working ? "Connecting …" : "Connect"}
          </button>
        </p>
      </form>
    `
    : html`
      <p class="caption">
        Connect your Atmosphere account to publish your playlists and facets.
      </p>
      <form class="atproto-connect-form" @submit="${connect}">
        <div id="atmosphere-handle-field"></div>
        <p class="button-row">
          <button class="button--brand" ?disabled="${working}">
            <i
              class="${working
                ? "ph-bold ph-spinner animate-spin"
                : "ph-bold ph-at"}"
            ></i>
            ${working ? "Connecting …" : "Connect"}
          </button>
        </p>
      </form>
    `;

  const libraryPage = html`
    <h2 class="atproto-dialog__page-title">Library</h2>
    <div class="button-row">
      <button
        class="button--small ${spaceShared ? "" : "button--brand"}"
        type="button"
        ?disabled="${spaceWorking}"
        @click="${() => selectAtmosphereLibrary(null)}"
      >
        My own library
      </button>
      <button
        class="button--small ${spaceShared ? "button--brand" : ""}"
        type="button"
        ?disabled="${spaceWorking || !sharedTarget}"
        @click="${() => selectAtmosphereLibrary(sharedTarget)}"
      >
        Shared library
      </button>
    </div>
    ${storageLocked
      ? html`<p class="caption">
        The library is locked. Unlock it to use it for storage.
      </p>`
      : nothing}

    <form class="atproto-invite-form" @submit="${joinFromLibrary}">
      <label>
        Invite code
        <input
          id="atproto-library-invite"
          placeholder="Paste an invite code"
          autocomplete="off"
          spellcheck="false"
          required
        />
      </label>
      <button class="button--small" ?disabled="${spaceWorking}">
        <i class="ph-bold ph-users-three"></i>
        Join shared library
      </button>
    </form>

    <div class="atproto-logout">
      <span class="atproto-logout__label">Logout</span>
      <div class="button-row">
        <button
          class="button--danger"
          ?disabled="${spaceWorking}"
          @click="${disconnectSpace}"
        >
          <i class="ph-bold ph-plugs-connected"></i>
          Disconnect
        </button>
      </div>
    </div>
  `;

  const membersPage = html`
    <h2 class="atproto-dialog__page-title">Members</h2>
    ${spaceShared
      ? html`
        <p class="caption">
          This is a shared library. This account writes its own records;
          records from other members are read-only.
        </p>
        <div class="button-row">
          <button ?disabled="${spaceWorking}" @click="${leaveShared}">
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
                        ${member.handle ? `@${member.handle}` : member.did}
                      </span>
                    </div>
                    <button
                      class="button--plain button--icon"
                      aria-label="Remove member"
                      title="Remove member"
                      ?disabled="${spaceWorking}"
                      @click="${() => removeMember(member.did)}"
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
            ?disabled="${spaceWorking}"
            @click="${openAddMember}"
          >
            <i class="ph-bold ph-user-plus"></i>
            Add member
          </button>
          ${sharing === "members" && spaceMembers.length > 0
            ? html`
              <button
                class="button--small"
                ?disabled="${spaceWorking}"
                @click="${createInvite}"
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
                ?disabled="${spaceWorking}"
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
              Removing a member stops future access, but does not change the
              key. Anything they already synced stays readable to them. Stop
              sharing to create a new key.
            </p>
          `
          : nothing}
        ${inviteCode
          ? html`
            <p class="caption">Send this code to the member:</p>
            <pre class="recovery-code">${inviteCode}</pre>
            <div class="button-row">
              <button @click="${copyInvite}">
                <i class="ph-bold ${inviteCopied ? "ph-check" : "ph-copy"}"></i>
                ${inviteCopied ? "Copied" : "Copy"}
              </button>
            </div>
          `
          : nothing}
      `}

    ${(spaceShared || sharing === "members") && hiddenItems.length > 0
      ? html`
        <h3>Hidden items</h3>
        <p class="caption">
          Items this account removed from its view of the shared library.
          Restoring one adds it back for this account only.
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
                  ?disabled="${spaceWorking}"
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
  `;

  const encryptionPage = html`
    <h2 class="atproto-dialog__page-title">Security</h2>
    ${encryptionSectionFor(
      encryption,
      spaceWorking,
      spaceShared,
      sharing !== "members",
    )}
  `;

  const storageContent = html`
    ${spaceError
      ? html`<div class="callout callout--danger">${spaceError}</div>`
      : nothing}
    ${spaceNotice ? html`<p class="caption">${spaceNotice}</p>` : nothing}
    ${recoveryCode
      ? recoveryPanel(recoveryCode, recoverySaved, recoveryCopied)
      : nothing}
    ${joinRecovery && !joinRecoveryHidden
      ? joinRecoveryPanel(joinRecovery, joinRecoveryCopied)
      : nothing}

    ${!spaceDid
      ? connectForm
      : page === "library"
      ? libraryPage
      : page === "encryption"
      ? encryptionPage
      : membersPage}
  `;

  const publishingContent = html`
    ${error
      ? html`<div class="callout callout--danger">${error}</div>`
      : nothing}

    ${!did ? connectForm : html`
      <p>Connected as <strong>${handle ?? did}</strong>.</p>
      <p class="caption">
        Publish a copy of your facets, playlists and collaborations to your
        Atmosphere account. This is separate from userdata storage and stays
        off until you turn it on.
      </p>

      ${lastSyncedAt
        ? html`
          <p class="caption">
            Last published ${new Date(lastSyncedAt).toLocaleString()}.
          </p>
        `
        : nothing}

      <div class="button-row">
        ${!canPublish
          ? html`
            <button ?disabled="${working}" @click="${enablePublishing}">
              <i class="ph-bold ph-shield-check"></i>
              ${publishing ? "Grant publishing permission" : "Start publishing"}
            </button>
          `
          : publishing
          ? html`
            <button ?disabled="${working}" @click="${disablePublishing}">
              <i class="ph-bold ph-pause"></i>
              Stop publishing
            </button>
          `
          : html`
            <button ?disabled="${working}" @click="${enablePublishing}">
              <i class="ph-bold ph-play"></i>
              Start publishing
            </button>
          `}
        ${publishing && !canPublish
          ? html`
            <button ?disabled="${working}" @click="${disablePublishing}">
              <i class="ph-bold ph-pause"></i>
              Stop publishing
            </button>
          `
          : nothing}
        <button ?disabled="${syncing || working}" @click="${publishNow}">
          <i
            class="ph-bold ${syncing
              ? "ph-spinner animate-spin"
              : "ph-cloud-arrow-up"}"
          ></i>
          ${syncing ? "Publishing …" : "Publish once"}
        </button>
      </div>
      <div class="atproto-logout">
        <span class="atproto-logout__label">Logout</span>
        <div class="button-row">
          <button
            class="button--danger"
            ?disabled="${working}"
            @click="${disconnect}"
          >
            <i class="ph-bold ph-plugs-connected"></i>
            Disconnect
          </button>
        </div>
      </div>
    `}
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
        <h1>Atmosphere</h1>
        <p>
          Connect your AT Protocol account for Atmosphere features: use it as
          userdata storage, or publish your playlists and facets.
        </p>
      </div>

      <div class="facet__right">
        <div class="atproto-options">
          <section class="atproto-option">
            <button class="button--brand" @click="${openStorageFlow}">
              <i class="ph-fill ph-person"></i>
              Use as userdata storage
            </button>
            <p class="caption">
              Keep your library in a private Atmosphere library and sync it
              across devices.
            </p>
            <p
              class="atproto-option__status ${spaceDid
                ? storageLocked
                  ? "atproto-option__status--warning"
                  : "atproto-option__status--on"
                : ""}"
            >
              <i
                class="ph-bold ${spaceDid
                  ? storageLocked ? "ph-lock" : "ph-check-circle"
                  : "ph-circle"}"
              ></i>
              ${spaceDid
                ? html`Connected as <strong>${
                  spaceHandle ??
                    spaceDid
                }</strong>${
                  storageLocked
                    ? " · unlock required"
                    : spacesSelected
                    ? " · in use"
                    : ""
                }`
                : "Not connected"}
            </p>
          </section>

          <section class="atproto-option">
            <button @click="${() => openFlow("publish")}">
              <i class="ph-bold ph-cloud-arrow-up"></i>
              Publish playlists & facets
            </button>
            <p class="caption">
              Publish a copy of your facets, playlists and collaborations to your
              Atmosphere account.
            </p>
            <p
              class="atproto-option__status ${did
                ? "atproto-option__status--on"
                : ""}"
            >
              <i class="ph-bold ${did ? "ph-check-circle" : "ph-circle"}"></i>
              ${did
                ? html`Connected as <strong>${
                  handle ??
                    did
                }</strong> · ${publishing ? "publishing on" : "publishing off"}`
                : "Not connected"}
            </p>
          </section>
        </div>
      </div>

      <dialog
        id="atproto-connect-dialog"
        class="atproto-dialog"
        @close="${onDialogClose}"
      >
        <div class="dialog-header">
          <strong>${flowTitle}</strong>
          <button
            type="button"
            class="button--plain button--icon"
            aria-label="Close"
            title="Close"
            @click="${closeDialog}"
          >
            <i class="ph-bold ph-x"></i>
          </button>
        </div>
        <div class="dialog-body">
          ${flow === "storage" ? storageContent : publishingContent}
        </div>
        <div class="dialog-footer atproto-dialog__footer">
          <div class="atproto-dialog__footer-left">
            ${backLabel
              ? html`
                <button type="button" @click="${goBack}">
                  <i class="ph-bold ph-arrow-left"></i>
                  ${backLabel}
                </button>
              `
              : nothing}
          </div>
          <div class="atproto-dialog__footer-right">
            <button
              type="button"
              class="${forwardLabel === "Unlock library"
                ? "button--brand"
                : ""}"
              @click="${forwardAction}"
            >
              <i class="ph-bold ${forwardIcon}"></i>
              ${forwardLabel}
            </button>
            ${extraAction
              ? html`
                <button type="button" @click="${extraAction.action}">
                  <i class="ph-bold ${extraAction.icon}"></i>
                  ${extraAction.label}
                </button>
              `
              : nothing}
          </div>
        </div>
      </dialog>

      <dialog
        id="atproto-stop-sharing"
        @close="${() => ($stopSharingOpen.value = false)}"
      >
        <div class="dialog-header">
          <strong>Stop sharing this library?</strong>
        </div>
        <div class="dialog-body">
          ${spaceError
            ? html`<div class="callout callout--danger">${spaceError}</div>`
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
            protects the stored records with the new key, so members cannot
            read them anymore. Records they added stay in their own accounts.
          </p>
          <p class="caption">
            You will be shown a new recovery code once; you do not need the
            previous one. Save it before dismissing it.
          </p>
          ${encryption.state === "unlocked" ? nothing : html`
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
            ?disabled="${spaceWorking || encryption.state !== "unlocked"}"
            @click="${disableSharing}"
          >
            ${spaceWorking ? "Stopping …" : "Stop sharing"}
          </button>
        </div>
      </dialog>

      <dialog
        id="atproto-add-member"
        @close="${() => ($addMemberOpen.value = false)}"
      >
        <div class="dialog-header">
          <strong>Add a member</strong>
        </div>
        <form
          id="atproto-add-member-form"
          class="dialog-body"
          @submit="${addMember}"
        >
          ${spaceError
            ? html`<div class="callout callout--danger">${spaceError}</div>`
            : nothing}
          <label>
            Handle or DID
            <input
              id="atproto-space-member"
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
            form="atproto-add-member-form"
            class="button--brand"
            ?disabled="${spaceWorking}"
          >
            Add member
          </button>
        </div>
      </dialog>
    `,
    main,
  );
});

/**
 * Show or hide the connect wizard dialog with the signal.
 */
effect(() => {
  const open = $dialogOpen.value;
  const dialog = /** @type {HTMLDialogElement | null} */ (
    document.querySelector("#atproto-connect-dialog")
  );

  if (!dialog) return;

  if (open && !dialog.open) dialog.showModal();
  else if (!open && dialog.open) dialog.close();
});

/**
 * Show or hide the stop-sharing confirmation with the signal.
 */
effect(() => {
  const open = $stopSharingOpen.value;
  const dialog = /** @type {HTMLDialogElement | null} */ (
    document.querySelector("#atproto-stop-sharing")
  );

  if (!dialog) return;

  if (open && !dialog.open) dialog.showModal();
  else if (!open && dialog.open) dialog.close();
});

/**
 * Show or hide the add-member dialog with the signal.
 */
effect(() => {
  const open = $addMemberOpen.value;
  const dialog = /** @type {HTMLDialogElement | null} */ (
    document.querySelector("#atproto-add-member")
  );

  if (!dialog) return;

  if (open && !dialog.open) dialog.showModal();
  else if (!open && dialog.open) dialog.close();
});

/**
 * The handle field is rendered separately so typing does not re-render the
 * whole page (which would also fight with the typeahead state).
 */
const prefilledHandleInputs = new WeakSet();

effect(() => {
  // Re-run when the dialog or flow changes so the field is rendered into the
  // newly created container when the connect form appears.
  $dialogOpen.value;
  $flow.value;
  $page.value;
  account.did();
  spaces.did();

  const container = /** @type {HTMLElement | null} */ (
    document.querySelector("#atmosphere-handle-field")
  );
  if (!container) return;

  const open = $open.value;
  const active = $active.value;
  const suggestions = $suggestions.value;
  const spacesHandle = spaces.handle();
  const accountHandle = account.handle();

  litRender(
    html`
      <label class="handle-field">
        Handle
        <span class="handle-field__input">
          <input
            id="atmosphere-handle-input"
            placeholder="you.bsky.social"
            autocomplete="username"
            spellcheck="false"
            role="combobox"
            aria-autocomplete="list"
            aria-expanded="${open}"
            aria-controls="atmosphere-handle-suggestions"
            aria-activedescendant="${active >= 0
              ? `atmosphere-handle-option-${active}`
              : nothing}"
            @input="${onInput}"
            @keydown="${onKeyDown}"
            @focus="${onFocus}"
            @blur="${onBlur}"
            required
          />
          ${open
            ? html`
              <ul
                id="atmosphere-handle-suggestions"
                class="handle-field__suggestions"
                role="listbox"
              >
                ${suggestions.map((suggestion, index) =>
                  html`
                    <li
                      id="atmosphere-handle-option-${index}"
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

  const input = /** @type {HTMLInputElement | null} */ (
    container.querySelector("#atmosphere-handle-input")
  );
  const prefill = $flow.value === "storage"
    ? accountHandle ?? spacesHandle
    : spacesHandle ?? accountHandle;
  if (input && prefill && !input.value && !prefilledHandleInputs.has(input)) {
    prefilledHandleInputs.add(input);
    input.value = prefill;
  }
});

////////////////////////////////////////////
// ACTIONS
////////////////////////////////////////////

/** @param {SubmitEvent} e */
async function connect(e) {
  e.preventDefault();
  $error.value = null;
  $spaceError.value = null;
  $spaceNotice.value = null;

  const flow = $flow.value;
  if (!flow) return;

  const handleInput = document.querySelector("#atmosphere-handle-input");
  const handle = handleInput instanceof HTMLInputElement
    ? handleInput.value.trim().replace(/^@/, "")
    : "";
  if (!handle) return;

  const inviteInput = document.querySelector("#atproto-space-invite");
  const inviteCode = inviteInput instanceof HTMLInputElement
    ? inviteInput.value.trim()
    : "";

  $working.value = true;

  try {
    $page.value = defaultPageFor(flow);
    writeDialogState();

    if (flow === "storage") {
      localStorage.setItem(USE_SPACE_KEY, "true");
      if (inviteCode) $joinRecoveryHidden.value = false;

      if (inviteCode) await spaces.join(handle, inviteCode);
      else await spaces.login(handle);
    } else {
      await account.login(handle);
    }
  } catch (err) {
    if (flow === "storage") localStorage.removeItem(USE_SPACE_KEY);
    writeDialogState();

    if (flow === "storage") {
      $spaceError.value = err instanceof Error
        ? err.message
        : "Could not connect";
    } else {
      $error.value = err instanceof Error ? err.message : "Could not connect";
    }
  } finally {
    $working.value = false;
  }
}

/** @param {Event} e */
function onInput(e) {
  scheduleSearch(/** @type {HTMLInputElement} */ (e.currentTarget).value);
}

function onFocus() {
  if ($suggestions.value.length > 0) $open.value = true;
}

function onBlur() {
  // Let a suggestion's mousedown run before the list disappears.
  setTimeout(() => {
    $open.value = false;
    $active.value = -1;
  }, 100);
}

/** @param {KeyboardEvent} e */
function onKeyDown(e) {
  const suggestions = $suggestions.value;

  if (e.key === "ArrowDown" || e.key === "ArrowUp") {
    if (!suggestions.length) return;

    e.preventDefault();
    $open.value = true;

    const delta = e.key === "ArrowDown" ? 1 : -1;
    $active.value = ($active.value + delta + suggestions.length) %
      suggestions.length;
    return;
  }

  if (e.key === "Enter" && $open.value && $active.value >= 0) {
    e.preventDefault();
    selectSuggestion(suggestions[$active.value]);
    return;
  }

  if (e.key === "Escape") {
    if (!$open.value) return;
    e.preventDefault();
    closeSuggestions();
  }
}

/**
 * @param {string} code
 * @param {boolean} saved
 * @param {boolean} copied
 */
function recoveryPanel(code, saved, copied) {
  return html`
    <div class="callout recovery-callout">
      <h3>Save your recovery code</h3>
      <p class="caption">
        This is the only way to read your library on a new device, or after
        clearing this browser's data. It will not be shown again.
      </p>
      <pre class="recovery-code">${code}</pre>
      <div class="button-row">
        <button class="button--small" @click="${copyRecoveryCode}">
          <i class="ph-bold ${copied ? "ph-check" : "ph-copy"}"></i>
          ${copied ? "Copied" : "Copy"}
        </button>
        <button
          class="button--small"
          ?disabled="${!saved}"
          @click="${dismissRecoveryCode}"
        >
          I saved it
        </button>
      </div>
      <label class="create-form__checkbox-row">
        <input
          type="checkbox"
          ?checked="${saved}"
          @change="${onRecoverySavedChange}"
        />
        I saved the recovery code somewhere safe
      </label>
    </div>
  `;
}

/**
 * @param {string} code
 * @param {boolean} copied
 */
function joinRecoveryPanel(code, copied) {
  return html`
    <div class="callout recovery-callout">
      <h3>Save your shared-library recovery code</h3>
      <p class="caption">
        This recovers your access to the shared library on a new device. It will
        not be shown again. If you joined this library before, this code
        replaces your previous one for current records.
      </p>
      <pre class="recovery-code">${code}</pre>
      <div class="button-row">
        <button class="button--small" @click="${copyJoinRecovery}">
          <i class="ph-bold ${copied ? "ph-check" : "ph-copy"}"></i>
          ${copied ? "Copied" : "Copy"}
        </button>
        <button class="button--small" @click="${dismissJoinRecovery}">
          I saved it
        </button>
      </div>
    </div>
  `;
}

/**
 * Run a Spaces action with shared busy/error state.
 *
 * @param {() => Promise<void>} fn
 */
async function withSpaceAction(fn) {
  if ($spaceWorking.value) return;

  $spaceError.value = null;
  $spaceNotice.value = null;
  $spaceWorking.value = true;

  try {
    await fn();
  } catch (err) {
    $spaceError.value = err instanceof Error
      ? err.message
      : "The Spaces action failed";
  } finally {
    $spaceWorking.value = false;
  }
}

async function disconnectSpace() {
  await withSpaceAction(async () => {
    if (outputOrchestrator.selected()?.id === SPACES_OUTPUT_ID) {
      await outputOrchestrator.deselect();
    }
    await spaces.logout();
  });
}

async function disableSharing() {
  await withSpaceAction(async () => {
    const { recoveryCode } = await spaces.disableSharing();

    $stopSharingOpen.value = false;
    $inviteCode.value = null;
    $inviteCopied.value = false;
    $recoveryCode.value = recoveryCode;
    $recoverySaved.value = false;
    $recoveryCopied.value = false;
    $spaceNotice.value =
      "Sharing stopped. Save the new recovery code below; add members and invite them again to reshare.";
  });
}

function openStopSharing() {
  $spaceError.value = null;
  $stopSharingOpen.value = true;
}

function cancelStopSharing() {
  $stopSharingOpen.value = false;
}

/** @param {SubmitEvent} e */
async function addMember(e) {
  e.preventDefault();

  const input = /** @type {HTMLInputElement | null} */ (
    /** @type {HTMLFormElement} */ (e.currentTarget).querySelector("input")
  );
  const identifier = input?.value?.trim().replace(/^@/, "");
  if (!identifier) return;

  await withSpaceAction(async () => {
    await spaces.addMember(identifier);
    $addMemberOpen.value = false;
    $spaceNotice.value = `Added ${identifier}.`;
  });
}

function openAddMember() {
  $spaceError.value = null;
  $addMemberOpen.value = true;

  queueMicrotask(() => {
    const input = document.querySelector("#atproto-space-member");
    if (input instanceof HTMLInputElement) {
      input.value = "";
      input.focus();
    }
  });
}

function cancelAddMember() {
  $addMemberOpen.value = false;
}

/** @param {string} did */
async function removeMember(did) {
  await withSpaceAction(async () => {
    await spaces.removeMember(did);
    $spaceNotice.value = "Member removed.";
  });
}

async function createInvite() {
  await withSpaceAction(async () => {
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
    $spaceError.value = "Could not copy the code; select it manually.";
  }
}

/** @param {SubmitEvent} e */
async function joinFromLibrary(e) {
  e.preventDefault();

  const input = /** @type {HTMLInputElement | null} */ (
    /** @type {HTMLFormElement} */ (e.currentTarget).querySelector("input")
  );
  const code = input?.value?.trim();
  if (!code) return;

  const identifier = spaces.handle() ?? spaces.did();
  if (!identifier) return;

  localStorage.setItem(USE_SPACE_KEY, "true");
  $joinRecoveryHidden.value = false;
  writeDialogState();

  await withSpaceAction(async () => {
    try {
      await spaces.join(identifier, code);
    } catch (err) {
      localStorage.removeItem(USE_SPACE_KEY);
      throw err;
    }
  });
}

/** @param {string | null} target */
async function selectAtmosphereLibrary(target) {
  await withSpaceAction(async () => {
    await spaces.selectLibrary(target);
  });
}

async function leaveShared() {
  await withSpaceAction(async () => {
    if (outputOrchestrator.selected()?.id === SPACES_OUTPUT_ID) {
      await outputOrchestrator.deselect();
    }

    await spaces.leave();
  });
}

/** @param {{ rkey: string; key: string }} item */
async function restoreHidden(item) {
  await withSpaceAction(async () => {
    await spaces.unhide(item.rkey);
    $spaceNotice.value = "Item restored.";

    // The local-first wrapper keeps a copy of the merged view. Reload it so
    // the restored foreign record reappears without a full page reload.
    const selected = outputOrchestrator.selected();
    if (selected?.id === SPACES_OUTPUT_ID) {
      await Promise.all([
        selected.collaborations.reload?.(),
        selected.facets.reload?.(),
        selected.playlistItems.reload?.(),
        selected.tracks.reload?.(),
      ]);

      if (isAudioFileSuppressionKey(item.key)) {
        const fileManager = await foundation.orchestrator.fileManager();
        await customElements.whenDefined(fileManager.localName);

        const did = spaces.did();
        const sourceUri = spaces.space() ?? (did ? ownSpaceURI(did) : null);
        if (sourceUri) await fileManager.refreshSource(sourceUri);
      }
    }
  });
}

/**
 * Flash a copy confirmation in the button instead of adding a notice, which
 * would shift the layout.
 *
 * @param {{ value: boolean }} flag
 */
function flashCopied(flag) {
  flag.value = true;
  setTimeout(() => {
    flag.value = false;
  }, 1600);
}

async function copyJoinRecovery() {
  const code = spaces.joinRecovery();
  if (!code) return;

  try {
    await navigator.clipboard.writeText(code);
    flashCopied($joinRecoveryCopied);
  } catch {
    $spaceError.value = "Could not copy the code; select it manually.";
  }
}

function dismissJoinRecovery() {
  $joinRecoveryHidden.value = true;
  $joinRecoveryCopied.value = false;
}

async function enableSpaceEncryption() {
  await withSpaceAction(async () => {
    const { recoveryCode } = await spaces.enableEncryption();

    $recoveryCode.value = recoveryCode;
    $recoverySaved.value = false;
    $recoveryCopied.value = false;
    $spaceNotice.value = "Security is on. Save the recovery code below.";

    await outputOrchestrator.select(SPACES_OUTPUT_ID);
  });
}

async function unlockSpaceWithPasskey() {
  await withSpaceAction(async () => {
    await spaces.unlock({ method: "passkey" });
    $spaceNotice.value = "Library unlocked.";
    await outputOrchestrator.select(SPACES_OUTPUT_ID);
  });
}

/** @param {SubmitEvent} e */
async function unlockSpaceWithRecovery(e) {
  e.preventDefault();

  const input = /** @type {HTMLInputElement | null} */ (
    /** @type {HTMLFormElement} */ (e.currentTarget).querySelector("input")
  );
  const code = input?.value?.trim();
  if (!code) return;

  await withSpaceAction(async () => {
    await spaces.unlock({ method: "recovery", code });
    if (input) input.value = "";
    $spaceNotice.value = "Library unlocked.";
    await outputOrchestrator.select(SPACES_OUTPUT_ID);
  });
}

async function addSpacePasskey() {
  await withSpaceAction(async () => {
    await spaces.addPasskey();
    $spaceNotice.value = "Passkey added.";
  });
}

async function copyRecoveryCode() {
  const code = $recoveryCode.value;
  if (!code) return;

  try {
    await navigator.clipboard.writeText(code);
    flashCopied($recoveryCopied);
  } catch {
    $spaceError.value = "Could not copy the code; select it manually.";
  }
}

/** @param {Event} e */
function onRecoverySavedChange(e) {
  $recoverySaved.value = /** @type {HTMLInputElement} */ (e.currentTarget)
    .checked;
}

function dismissRecoveryCode() {
  if (!$recoverySaved.value) return;
  $recoveryCode.value = null;
  $recoverySaved.value = false;
  $recoveryCopied.value = false;
  $spaceNotice.value = null;
}

async function publishNow() {
  $error.value = null;
  $working.value = true;

  try {
    await account.publish();
  } catch (err) {
    $error.value = err instanceof Error ? err.message : "Could not publish";
  } finally {
    $working.value = false;
  }
}

async function enablePublishing() {
  $error.value = null;
  $working.value = true;

  try {
    await account.enablePublishing();
  } catch (err) {
    $error.value = err instanceof Error
      ? err.message
      : "Could not start publishing";
  } finally {
    $working.value = false;
  }
}

function disablePublishing() {
  account.disablePublishing();
}

async function disconnect() {
  $error.value = null;
  $working.value = true;

  try {
    await account.logout();
  } catch (err) {
    $error.value = err instanceof Error ? err.message : "Could not disconnect";
  } finally {
    $working.value = false;
  }
}

////////////////////////////////////////////
// 🚀
////////////////////////////////////////////

foundation.ready();
