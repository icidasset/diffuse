import type { SignalReader } from "~/common/signal.d.ts";
import type { DiffuseElement } from "~/common/element.js";

export type ATProtoPublishElement = DiffuseElement & {
  canPublish: SignalReader<boolean>;
  did: SignalReader<string | null>;
  error: SignalReader<string | null>;
  handle: SignalReader<string | null>;
  lastSyncedAt: SignalReader<number | null>;
  publishing: SignalReader<boolean>;
  ready: SignalReader<boolean>;
  syncing: SignalReader<boolean>;

  /**
   * Publish the selected output's playlist items, facets and collaborations
   * to the account now. Resolves without doing anything while unauthenticated
   * or offline. When the session lacks the publish scope, starts the
   * re-authorization flow and publishes after the redirect instead.
   */
  publish(): Promise<void>;

  /**
   * Turn automatic publishing on for the current account. Signs-in alone never
   * publish anything; this is the explicit opt-in. When the session only has
   * identity scope, starts a re-authorization flow and resumes after the
   * redirect.
   */
  enablePublishing(): Promise<void>;

  /**
   * Turn automatic publishing off. Already published records stay in the
   * account.
   */
  disablePublishing(): void;

  /** Initiate the shared AT Protocol OAuth flow. */
  login(handle: string): Promise<void>;

  /** Sign out and revoke the shared AT Protocol session. */
  logout(): Promise<void>;

  /** Resolves once the initial session restore has settled. */
  whenRestored(): Promise<void>;
};
