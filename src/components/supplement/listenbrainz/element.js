import { BroadcastableDiffuseElement, defineElement } from "~/common/element.js";
import { computed, signal } from "~/common/signal.js";
import { clearSession, readSession, saveSession } from "../session.js";

/**
 * @import {Track} from "~/definitions/types.d.ts"
 * @import {ScrobbleElement, ScrobbleStatus} from "@specs/components/supplement/types.d.ts"
 */

////////////////////////////////////////////
// CONSTANTS
////////////////////////////////////////////

const API_BASE = "https://api.listenbrainz.org/1/";
const STORAGE_KEY = "diffuse/supplement/listenbrainz/session";

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * @implements {ScrobbleElement}
 */
class ListenBrainzScrobbler extends BroadcastableDiffuseElement {
  static NAME = "diffuse/supplement/listenbrainz";

  // SIGNALS

  #handle = signal(/** @type {string | null} */ (null));
  #userToken = signal(/** @type {string | null} */ (null));
  #status = signal(/** @type {ScrobbleStatus} */ ("idle"));
  #isAuthenticating = signal(false);

  // STATE

  handle = this.#handle.get;
  isAuthenticated = computed(() => this.#userToken.value !== null);
  isAuthenticating = this.#isAuthenticating.get;
  status = this.#status.get;

  // LIFECYCLE

  /** @override */
  connectedCallback() {
    if (this.hasAttribute("group")) {
      const actions = this.broadcast(this.identifier, {
        nowPlaying: { strategy: "leaderOnly", fn: this.nowPlaying },
        scrobble: { strategy: "leaderOnly", fn: this.scrobble },

        setHandle: { strategy: "replicate", fn: this.#handle.set },
        setUserToken: { strategy: "replicate", fn: this.#userToken.set },
        setStatus: { strategy: "replicate", fn: this.#status.set },
      });

      if (actions) {
        this.nowPlaying = actions.nowPlaying;
        this.scrobble = actions.scrobble;

        this.#handle.set = actions.setHandle;
        this.#userToken.set = actions.setUserToken;
        this.#status.set = actions.setStatus;
      }
    }

    super.connectedCallback();

    this.#tryRestore();
  }

  async #tryRestore() {
    await this.whenConnected();

    const stored = await readSession(this, STORAGE_KEY);

    if (stored) {
      try {
        const { token, username } = JSON.parse(stored);

        if (await this.isLeader()) {
          this.#userToken.set(token);
          this.#handle.set(username);
          this.#status.set("connected");
        } else {
          this.#userToken.value = token;
          this.#handle.value = username;
          this.#status.value = "connected";
        }
      } catch {
        await clearSession(this, STORAGE_KEY);
        this.#status.value = "disconnected";
      }
    } else {
      this.#status.value = "disconnected";
    }
  }

  // AUTH

  /**
   * Validate a ListenBrainz user token and store the session.
   *
   * @param {string} token
   */
  async signIn(token) {
    this.#isAuthenticating.set(true);
    try {
      const username = await this.#validateToken(token);
      this.#userToken.set(token);
      this.#handle.set(username);
      this.#status.set("connected");
      await saveSession(this, STORAGE_KEY, JSON.stringify({ token, username }));
    } catch (err) {
      console.warn("listenbrainz: failed to authenticate", err);
      throw err;
    } finally {
      this.#isAuthenticating.set(false);
    }
  }

  /**
   * Clear the stored session.
   */
  async signOut() {
    this.#userToken.set(null);
    this.#handle.set(null);
    this.#status.set("disconnected");
    await clearSession(this, STORAGE_KEY);
  }

  // SCROBBLE ACTIONS

  /**
   * @param {Track} track
   */
  async nowPlaying(track) {
    return this.#submit("playing_now", [
      { track_metadata: this.#trackMetadata(track) },
    ]);
  }

  /**
   * @param {Track} track
   * @param {number} startedAt Unix timestamp in milliseconds
   * @param {{ duration?: number }} [options] duration in milliseconds
   */
  async scrobble(track, startedAt, options) {
    return this.#submit("single", [
      {
        listened_at: Math.floor(startedAt / 1000),
        track_metadata: this.#trackMetadata(track, options?.duration),
      },
    ]);
  }

  // API

  /**
   * @param {Track} track
   * @param {number} [durationMs]
   * @returns {Record<string, unknown>}
   */
  #trackMetadata(track, durationMs) {
    const tags = track.tags ?? {};
    /** @type {Record<string, unknown>} */
    const additional_info = { submission_client: "Diffuse" };

    const duration = track.stats?.duration ?? durationMs;
    if (duration != null) {
      additional_info.duration_ms = duration;
    }
    if (tags.track?.no != null) {
      additional_info.tracknumber = tags.track.no;
    }

    /** @type {Record<string, unknown>} */
    const metadata = { additional_info };

    if (tags.title) metadata.track_name = tags.title;
    if (tags.artist) metadata.artist_name = tags.artist;
    if (tags.album) metadata.release_name = tags.album;

    return metadata;
  }

  /**
   * @param {string} token
   * @returns {Promise<string>} username
   */
  async #validateToken(token) {
    const response = await fetch(`${API_BASE}validate-token`, {
      headers: { Authorization: `Token ${token}` },
    });
    const data = await response.json();

    if (!data.valid) {
      throw new Error(
        `listenbrainz: invalid token — ${data.message ?? "unknown error"}`,
      );
    }

    return data.user_name;
  }

  /**
   * @param {string} listen_type
   * @param {unknown[]} payload
   * @returns {Promise<any>}
   */
  async #submit(listen_type, payload) {
    const token = this.#userToken.value;
    if (!token) throw new Error("Not authenticated with ListenBrainz");

    const response = await fetch(`${API_BASE}submit-listens`, {
      method: "POST",
      headers: {
        Authorization: `Token ${token}`,
        "Content-Type": "application/json",
      },
      body: JSON.stringify({ listen_type, payload }),
    });

    const data = await response.json();

    if (response.status === 401 || data.code === 401) {
      this.#status.value = "reauth-required";
    }

    if (data.code && data.code !== 200) {
      throw new Error(`listenbrainz error ${data.code}: ${data.error}`);
    }

    return data;
  }
}

export default ListenBrainzScrobbler;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ListenBrainzScrobbler;
export const NAME = "ds-listenbrainz-scrobbler";

defineElement(NAME, CLASS);
