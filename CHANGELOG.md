# Changelog

<!-- Prefix an item with **Breaking:** to flag it as a breaking change in the upgrade dialog. -->

## 4.0.0-alpha.9

- **Breaking:** The AT Protocol publish OAuth client was renamed to `atproto-publish`; existing publish sessions must reauthorize.
- Atmosphere audio files are now stored as plaintext PDS blobs and streamed directly with HTTP range requests, enabling native playback and seeking; Atmosphere tracks are also cached locally for seekable playback.
- Audio metadata and artwork extraction now use ranged reads with a streaming fallback for servers without range support, including Atmosphere streams.
- Reworked the sync setup facet for Atmosphere: search for a handle, connect or join a shared Space, unlock with a passkey or recovery code, and deactivate sync; the active service is now marked and the Connect page recommends Atmosphere instead of Firkin.
- Library passkey wraps are now stored in the Space keyring, defaulting to convenience mode so a synced passkey can unlock the library on a new device; existing keyrings migrate on unlock.
- File Manager now extracts audio metadata before upload, shows Atmosphere synced tracks, scopes local-cache processing to the affected sources, and uses its own orchestrator component.
- Added a Terrain dashboard view that turns facets into an interactive voxel landscape with labelled towers, signposts, a magnifying lens and a favourites legend.
- Added keyboard navigation to the Winamp playlist, browser and explorer.
- Fixed detaching Atmosphere inputs and resolving cached Atmosphere tracks.
- Removed the standalone setup facet, swapped Albums.app's queue and history icons, centered spinning loading icons, and refreshed the featured facets and starting set.


## 4.0.0-alpha.8

- Added support for Atmosphere (AT Protocol) spaces.
- Added notifications, including scrobbler reconnect alerts, plus an opt-in OS notifications prelude.
- Added an Apple iTunes artwork provider, dropped Last.fm from the default artwork bundle.
- Added a File explorer window to the Winamp theme.
- Firkin files are now addressed by host and CID, so they can be resolved outside the owner's session; the File Manager can now create the account source.
- Unavailable outputs now notify instead of being deselected, and S3/Dropbox sync problems are reported with clearer details and retries.
- Firkin outputs recover from an instance that no longer has their session delegation by re-publishing it instead of asking for a new sign-in; throttled retries stay connected, session writes are serialized across tabs and workers, and inline-proof replay rejections get one bounded retry.
- The Loro output engine now runs in a SharedWorker, keeping applies and imports off the main thread; decrypted Record Sync fields are cached.
- Record Sync now persists freshly listed tracks, and File Manager source processing is scoped to the affected source.
- File Manager now shows local and remote track groups as summary cards with filterable full-list dialogs, supports selecting folders recursively, and hides deleted tracks immediately.
- Path playlists now skip cached ephemeral tracks and Firkin blob URIs.
- Added a sync setup flow for choosing a single service (Atmosphere or Dropbox) for userdata and audio file sync, or configuring the two separately.
- Added an Atmosphere audio uploader and input that store encrypted files in the library Space using official AT Protocol Spaces URIs, including playback from shared libraries.
- Choosing Dropbox in sync setup now configures both the userdata output and File Manager sync.
- Fixed duplicate scrobbles from retry storms, Albums.app queue clicks, missing artwork caching, and Teal.fm scrobbles leaking private track URIs.
- Facet content now waits for its styles before revealing, avoiding an unstyled flash on load.
- The refiner no longer persists ephemeral tracks and restores cached tracks correctly.
- AT Protocol components no longer sign out on a transient token refresh failure, and scrobblers no longer spend rotating refresh tokens on every page load.
- Upgraded the AT Protocol libraries to atcute 6 / lexicons 3 / client 6, including the OAuth browser client 6.0.1 and lexicon CLI 4.
- Added an upgrade dialog that shows the changelog and highlights breaking changes before upgrading.


## 4.0.0-alpha.7

- **Breaking:** The Firkin userdata output now runs on Loro instead of Automerge. Its output setting id, local cache and remote log namespace changed; existing Automerge data is not migrated.
- Added the Record Sync output: a local-first, multi-device userdata format with encrypted fields, tombstones and a full history, running in a SharedWorker.
- Added versioned Record Sync writes using a hybrid logical clock, so edits made after seeing another device's change are ordered consistently.
- Added the Firkin + Loro output, with encrypted storage and much faster large-library imports and saves.
- Added source-aware bundles and a bundles transformer, and restored the Firkin + WNFS output with one file per bundle.
- Added the Teal.fm scrobbler and grouped scrobble facets under a Scrobble category.
- Added AT Protocol publishing and a new Atmosphere connect facet.
- Made the Firkin input generic, with long-lived sessions and automatic token refresh.
- Improved Firkin sync reliability: resume interrupted syncs, fall back to local storage when the selected output no longer exists, keep local facets when selecting an output, and validate sessions on real reads.
- Improved large-library performance: incremental persistence, CAR DAG log syncs, fewer requests per save and read, and worker-based bulk imports.
- Excluded ephemeral items from exports.
- Fixed Firkin output selection, output-key activation, encryption key reactivity, File Manager uploads and passkey handling.


## 4.0.0

- **Breaking:** Rewrite from scratch. Malleable edition!
