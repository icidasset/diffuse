import type { SignalReader } from "~/common/signal.d.ts";
import type { AudioFile } from "~/definitions/types.d.ts";
import type {
  OutputElement,
  OutputProblem,
} from "@specs/components/output/types.d.ts";

/**
 * How the library's data key was unlocked.
 *
 * `device` is the prompt-free path: a non-extractable device key wraps the
 * epoch keys in IndexedDB. `passkey` is an optional PRF passkey, `recovery` is
 * the one-time recovery code, and `passphrase` is the password fallback.
 */
export type ATProtoSpacesEncryptionMethod =
  | "device"
  | "passkey"
  | "recovery"
  | "passphrase";

/**
 * Key-wrapping mode.
 *
 * `convenience` (the default) stores passkey wraps in the space keyring so a
 * synced passkey works on a new device immediately; it relies on the PRF being
 * a symmetric secret. `pq-strict` keeps passkey-wrapped copies of the data key
 * in local device storage, so the space keyring contains only symmetric
 * recovery/passphrase wraps.
 */
export type ATProtoSpacesEncryptionMode = "pq-strict" | "convenience";

/** A member of a shared library Space. */
export type ATProtoSpacesMember = {
  did: string;
  read: boolean;
  write: boolean;
  handle?: string | null;
};

/** A record the account removed from its shared-library view. */
export type ATProtoSpacesHiddenItem = {
  rkey: string;
  key: string;
  collection?: string;
  repo?: string;
  label?: string;
  createdAt?: string;
};

/**
 * Encryption state for the library.
 *
 * - `disabled`: the library is stored in plaintext.
 * - `locked`: a keyring exists, but this session has no data key in memory.
 * - `unlocking`: a passkey/recovery prompt is in progress.
 * - `unlocked`: the data key is available; collections can be read/written.
 * - `migrating`: existing sensitive fields are being encrypted; reads must
 *   tolerate a mixture of plaintext and ciphertext.
 *
 * `ready` is false while `locked`, `unlocking`, or `migrating`.
 */
export type ATProtoSpacesEncryptionState =
  | { state: "disabled" }
  | {
    state: "locked";
    mode: ATProtoSpacesEncryptionMode;
    methods: ATProtoSpacesEncryptionMethod[];
  }
  | {
    state: "unlocking";
    mode: ATProtoSpacesEncryptionMode;
    method: ATProtoSpacesEncryptionMethod;
  }
  | {
    state: "unlocked";
    mode: ATProtoSpacesEncryptionMode;
    method: ATProtoSpacesEncryptionMethod;
  }
  | {
    state: "migrating";
    mode: ATProtoSpacesEncryptionMode;
    progress: { done: number; total: number };
  };

/**
 * The private per-account settings Space. `disabled` means it has not been set
 * up; `locked` means the keyring exists but this device cannot unwrap it yet.
 */
export type ATProtoSpacesSettingsEncryptionState =
  | "disabled"
  | "locked"
  | "unlocked";

/**
 * An audio file stored in the library Space by the File Manager.
 *
 * Derived from the `sh.diffuse.output.audioFile` lexicon record: `rkey` is the
 * record key and `cid` is extracted from the `blob` reference.
 */
export type ATProtoAudioFileRecord =
  & Omit<AudioFile, "$type" | "blob">
  & {
    rkey: string;
    cid: string;
    /** DID of the repo that owns the record in a shared library. */
    repo?: string;
  };

/**
 * A Diffuse output that persists the user's library in a personal AT Protocol
 * Space.
 *
 * The standard `OutputElement`/`OutputManager` surface (`facets`,
 * `playlistItems`, `settings`, `tracks`, `collaborations`, `ready`) is backed by
 * the `sh.diffuse.output.library` space type. The extra surface below is the
 * AT Protocol connection state and lifecycle.
 *
 * See `SPEC.md` in this directory for the space model, bundled record mapping,
 * OAuth scope, and the passkey-first encryption design. The v1 element
 * implements the connection, output, mandatory encryption, and 2A sharing
 * surface.
 */
export type ATProtoSpacesOutputElement = OutputElement & {
  /** The signed-in account's DID, or `null` while signed out. */
  did: SignalReader<string | null>;

  /** The signed-in account's handle, when known. */
  handle: SignalReader<string | null>;

  /**
   * The space URI, e.g.
   * `at:space/did:plc:.../sh.diffuse.output.library/self`.
   */
  space: SignalReader<string | null>;

  /**
   * The most recent user-facing problem, or `null`.
   *
   * Set when the PDS does not support Spaces, the session lacks the space
   * scope, or a read/write fails in a way the caller should surface. It is
   * cleared on the next successful operation.
   */
  problem: SignalReader<OutputProblem | null>;

  /**
   * Encryption state. `ready` stays true while connected; the UI should use
   * this signal to show an unlock or migration prompt instead of treating a
   * locked library as empty or disconnected.
   */
  encryption: SignalReader<ATProtoSpacesEncryptionState>;

  /**
   * Encryption state of the private per-account settings Space. Settings stay
   * readable/writable from the local store while this is `locked` or
   * `disabled`; `disabled` means the account has not set it up.
   */
  settingsEncryption: SignalReader<ATProtoSpacesSettingsEncryptionState>;

  /** `"personal"`, `"members"`, or `null` before the space is inspected. */
  sharing: SignalReader<string | null>;

  /** The member list of the account's own shared library. */
  members: SignalReader<ATProtoSpacesMember[]>;

  /** Whether the output is pointed at another account's shared space. */
  shared: SignalReader<boolean>;

  /**
   * The shared library Space URI this account is joined to, even while its
   * personal library is active. Null when no shared library is known.
   */
  joinedSharedLibrary: SignalReader<string | null>;

  /**
   * Switch the active library to the personal Space (`null`) or a joined shared
   * Space URI, then reload so the Space, keyring, and local cache reset.
   */
  selectLibrary(target: string | null): Promise<void>;

  /** The recovery code generated when joining an encrypted shared library. */
  joinRecovery: SignalReader<string | null>;

  /** Items this account removed from its shared-library view, newest first. */
  hiddenItems: SignalReader<ATProtoSpacesHiddenItem[]>;

  /** Initiate the AT Protocol OAuth flow for the given handle. */
  login(handle: string): Promise<void>;

  /** Sign out, revoke the space OAuth session, and forget the cached data key. */
  logout(): Promise<void>;

  /** Resolves once the initial session restore and space lookup settle. */
  whenRestored(): Promise<void>;

  /**
   * Upload an audio file: upload its bytes as a PDS blob and store the metadata
   * record in the library Space.
   */
  uploadAudioFile(file: File): Promise<ATProtoAudioFileRecord>;

  /**
   * List the audio-file records in the library Space. In a shared library,
   * lists every writer's repo and sets each record's `repo`.
   */
  listAudioFiles(): Promise<ATProtoAudioFileRecord[]>;

  /**
   * Read one audio-file metadata record by its rkey, optionally from another
   * member's repo in a shared library.
   */
  getAudioFileRecord(
    rkey: string,
    repo?: string,
  ): Promise<ATProtoAudioFileRecord>;

  /**
   * Build a service-worker proxy URL for streaming an audio file blob through
   * the authenticated `com.atproto.space.getBlob` endpoint. Pass `repo` to
   * stream a member's blob in a shared library.
   */
  getAudioFileURL(
    cid: string,
    repo?: string,
    size?: number,
  ): Promise<{ url: string; expiresAt: number }>;

  /**
   * Delete an audio-file metadata record. Pass `repo` to delete another
   * member's file in a shared library, which hides it from this account's view
   * instead (only the author can delete the record).
   */
  deleteAudioFile(rkey: string, repo?: string): Promise<void>;

  /** Turn the account's own library into a shared memberspace. */
  enableSharing(): Promise<{ recoveryCode?: string }>;

  /**
   * Restore the personal policy and drop the member list.
   *
   * Creates a new epoch key and a new recovery code, re-encrypts tracks and
   * settings with it, and keeps the previous epoch in the keyring's history.
   * Resolves with the new recovery code, which the UI must show and require the
   * user to save: the previous code stays in history but no longer opens the
   * current epoch. Losing the previous code therefore does not block rotation
   * as long as a device or passkey can unlock the library. Re-sharing keeps the
   * new epoch: members must be added again and sent new invite codes.
   */
  disableSharing(): Promise<{ recoveryCode: string }>;

  /** Reload the member list. */
  refreshMembers(): Promise<ATProtoSpacesMember[]>;

  /** Add a member by handle or DID. Resolves with the DID. */
  addMember(
    identifier: string,
    options?: { read?: boolean; write?: boolean },
  ): Promise<string>;

  /** Remove a member by DID. */
  removeMember(did: string): Promise<void>;

  /** Build an invite code, including the current epoch key when encrypted. */
  createInvite(): Promise<string>;

  /**
   * Start joining a shared library from an invite code.
   *
   * A re-invite after the owner stopped sharing carries the new epoch: the
   * member keeps older epochs in history and receives a fresh recovery code.
   */
  join(identifier: string, code: string): Promise<void>;

  /** Leave a joined shared library and revoke its grant. */
  leave(): Promise<void>;

  /** Reload the suppression list from the account's own repo. */
  refreshHidden(): Promise<void>;

  /** Restore a suppressed item by its suppression record key. */
  unhide(rkey: string): Promise<void>;

  /**
   * Enable encryption (device key + recovery code).
   *
   * Generates a random data key, wraps it for a non-extractable device key so
   * reloads do not prompt, stores a recovery wrap in the keyring, and starts
   * encrypting existing records in the background. Resolves with the one-time
   * recovery code, which the UI must show and require the user to save.
   */
  enableEncryption(): Promise<{ recoveryCode: string }>;

  /**
   * Enable encryption automatically for a personal library. Returns the
   * recovery code when it enabled encryption, or `null`.
   */
  ensureDefaultEncryption(): Promise<{ recoveryCode: string } | null>;

  /**
   * Unlock a locked library.
   *
   * With no `method`, the element chooses the preferred available method
   * (normally `passkey`). `code` is required for `recovery`; `passphrase` is
   * required for `passphrase`. Resolves after the data key is unwrapped and
   * kept in memory for the session.
   */
  unlock(options?: {
    method?: ATProtoSpacesEncryptionMethod;
    code?: string;
    passphrase?: string;
  }): Promise<void>;

  /** Forget the in-memory data key until the next unlock. */
  lock(): Promise<void>;

  /**
   * Unlock the private per-account settings Space with the library recovery
   * code. Normally `unlock({ method: "recovery", code })` does this
   * automatically; there is no separate settings setup step.
   */
  unlockSettings(code: string): Promise<void>;

  /**
   * Enrol another passkey for the already-unlocked data key. Use this after
   * unlocking with a recovery code on a new device, or to add a hardware key.
   */
  addPasskey(): Promise<void>;
};
