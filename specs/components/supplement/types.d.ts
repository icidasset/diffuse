import type { DiffuseElement } from "~/common/element.js";
import type { SignalReader } from "~/common/signal.d.ts";
import type { Track } from "~/definitions/types.d.ts";

/**
 * `idle` means no restore has completed yet, `connected` means a usable
 * credential is present, `reauth-required` means a credential used to exist
 * but is no longer usable, and `disconnected` means the user never connected
 * or signed out on purpose.
 */
export type ScrobbleStatus =
  | "idle"
  | "connected"
  | "reauth-required"
  | "disconnected";

export type ScrobbleElement = DiffuseElement & ScrobbleActions & {
  isAuthenticated: SignalReader<boolean>;
  isAuthenticating: SignalReader<boolean>;
  handle: SignalReader<string | null>;
  status: SignalReader<ScrobbleStatus>;
};

export type ScrobbleActions = {
  nowPlaying(track: Track): Promise<unknown>;

  /**
   * @param {Track} track
   * @param {number} startedAt Unix timestamp in milliseconds
   * @param {{ duration?: number }} [options] duration in milliseconds
   */
  scrobble(track: Track, startedAt: number, options?: { duration?: number }): Promise<unknown>;
};
