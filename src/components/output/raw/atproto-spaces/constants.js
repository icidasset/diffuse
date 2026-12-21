/**
 * Constants shared by the AT Protocol Spaces output.
 *
 * The space type lives in `lexicons/space/library.json`. It is kept out of
 * `lexicons/output/` so the existing `gen:defs:types` task (which targets
 * `lexicons/output/*.json`) does not have to understand `type: "space"`.
 */

/** The personal space type that holds the library collections. */
export const SPACE_TYPE = "sh.diffuse.output.library";

/** The private, per-account Space that holds synced settings. */
export const SETTINGS_SPACE_TYPE = "sh.diffuse.output.settings";

/** The baseline policy for a personal (single-authority) Space. */
export const PERSONAL_SPACE_POLICY = "com.atproto.personalspace.policy";

/** The policy for a shared Space with a member list. */
export const MEMBER_SPACE_POLICY = "com.atproto.memberspace.policy";

/** Defaults for a shared library: no public access, no published member list. */
export const MEMBER_POLICY = {
  publicRead: false,
  publicWrite: false,
  publishPolicy: false,
  publishMembers: false,
};

/** Our space type uses `key: "literal:self"`. */
export const SPACE_KEY = "self";

/** How many records to request per page from `com.atproto.space.listRecords`. */
export const LIST_RECORDS_LIMIT = 1000;

/** How many writes to submit per `com.atproto.space.applyWrites` call. */
export const APPLY_WRITES_BATCH_SIZE = 50;

/** Output collection name -> record collection NSID. */
export const COLLECTIONS = {
  collaborations: "sh.diffuse.output.collaboration",
  facets: "sh.diffuse.output.facet",
  playlistItems: "sh.diffuse.output.playlistItem",
  settings: "sh.diffuse.output.setting",
  tracks: "sh.diffuse.output.track",
};

/** The settings Space is a single Space at `self`. */
export const SETTINGS_SPACE_KEY = "self";

/** Bundle collection for playlist items. */
export const PLAYLIST_ITEM_BUNDLE = "sh.diffuse.output.playlistItemBundle";

/** Bundle collection for tracks. */
export const TRACK_BUNDLE = "sh.diffuse.output.trackBundle";

/** The optional encryption keyring record. */
export const KEYRING_COLLECTION = "sh.diffuse.output.keyring";

/** The keyring is a single record at `self`. */
export const KEYRING_KEY = "self";

/**
 * The shared-library epoch manifest. Only the copy in the authority's repo is
 * meaningful; see `lexicons/space/epoch.json`.
 */
export const EPOCH_COLLECTION = "sh.diffuse.output.epoch";

/** The manifest is a single record at `self`. */
export const EPOCH_KEY = "self";

/**
 * Per-account suppressions: records the account removed from its shared-library
 * view. Stored in the account's own repo so the hide follows it across devices.
 */
export const HIDDEN_COLLECTION = "sh.diffuse.output.hidden";

/**
 * Audio files uploaded by the File Manager. Stored in the library Space as one
 * record per file, with the audio bytes in a PDS blob.
 */
export const AUDIO_FILE_COLLECTION = "sh.diffuse.output.audioFile";

/** Per-DID key for the space this account's output is pointed at. */
export const TARGET_PREFIX = "diffuse/output/raw/atproto-spaces/target";

/** Stored target value meaning the account chose its personal library. */
export const PERSONAL_TARGET = "personal";

/** Set before an OAuth redirect so the callback can resume the join. */
export const PENDING_TARGET_KEY =
  "diffuse/output/raw/atproto-spaces/pending-target";

/** Set before an OAuth redirect so the callback can adopt the invite key. */
export const PENDING_INVITE_KEY =
  "diffuse/output/raw/atproto-spaces/pending-invite";

/**
 * @typedef {{ authority: string; type: string; skey: string }} SpaceRef
 */

/**
 * Parse a space reference.
 *
 * @example Splits an at:space URI
 * ```js
 * import { parseSpaceRef } from "~/components/output/raw/atproto-spaces/constants.js";
 *
 * const ref = parseSpaceRef("at:space/did:plc:a/sh.diffuse.output.library/self");
 * if (ref.authority !== "did:plc:a") throw new Error("unexpected authority");
 * if (ref.skey !== "self") throw new Error("unexpected skey");
 * ```
 *
 * @param {string} space
 * @returns {SpaceRef}
 */
export const parseSpaceRef = (space) => {
  const match = /^at:space\/([^/]+)\/([^/]+)\/([^/]+)$/.exec(space);

  if (!match) throw new Error(`Invalid space reference: ${space}`);

  return { authority: match[1], type: match[2], skey: match[3] };
};
