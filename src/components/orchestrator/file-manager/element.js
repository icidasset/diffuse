import * as TID from "@atcute/tid";
import * as IDB from "idb-keyval";

import * as Output from "~/common/output.js";
import { defineElement, DiffuseElement, query } from "~/common/element.js";
import { signal } from "~/common/signal.js";
import {
  CACHE_KEY_PREFIX,
  SCHEME as SCHEME_EPHEMERAL_CACHE,
} from "~/components/input/ephemeral-cache/constants.js";
import {
  CLASS as AudioFileMetadata,
  NAME as AUDIO_FILE_NAME,
} from "~/components/metadata/audio-file/element.js";
import {
  belongsToSource,
  CID_NAMES_KEY,
  cidFromUri,
  extOf,
  PENDING_DELETE_KEY,
  SCHEME_LABELS,
  SYNC_SCHEME_KEY,
  UPLOAD_DIRECTORY,
  uriScheme,
  withUploadedMetadata,
} from "./common.js";

/**
 * @import {Track} from "~/definitions/types.d.ts"
 * @import {InputElement} from "@specs/components/input/types.d.ts"
 * @import {UploadElement} from "@specs/components/upload/types.d.ts"
 * @import {OutputElement} from "@specs/components/output/types.d.ts"
 */

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * Orchestrates File Manager operations over tracks and storage: caching local
 * files, uploading them to a sync destination, listing remote files, removing
 * tracks, and tracking sync state. Facets (File Manager, Easy sync setup) call this
 * instead of manipulating the tracks collection themselves.
 */
class FileManagerOrchestrator extends DiffuseElement {
  static NAME = "diffuse/orchestrator/file-manager";

  // DEPENDENCIES

  /** @type {import("~/common/signal.d.ts").Signal<import("~/components/configurator/input/element.js").CLASS | undefined>} */
  #input = signal(
    /** @type {import("~/components/configurator/input/element.js").CLASS | undefined} */ (undefined),
  );

  /** @type {import("~/common/signal.d.ts").Signal<import("~/components/configurator/upload/element.js").CLASS | undefined>} */
  #upload = signal(
    /** @type {import("~/components/configurator/upload/element.js").CLASS | undefined} */ (undefined),
  );

  /** @type {import("~/common/signal.d.ts").Signal<OutputElement | undefined>} */
  #output = signal(/** @type {OutputElement | undefined} */ (undefined));

  /** @type {import("~/common/signal.d.ts").Signal<import("~/components/orchestrator/sources/element.js").CLASS | undefined>} */
  #sources = signal(
    /** @type {import("~/components/orchestrator/sources/element.js").CLASS | undefined} */ (undefined),
  );

  /** @type {import("~/common/signal.d.ts").Signal<import("~/components/orchestrator/process-tracks/element.js").CLASS | undefined>} */
  #process = signal(
    /** @type {import("~/components/orchestrator/process-tracks/element.js").CLASS | undefined} */ (undefined),
  );

  /** @type {import("~/common/signal.d.ts").Signal<import("~/components/configurator/metadata/element.js").CLASS | undefined>} */
  #metadata = signal(
    /** @type {import("~/components/configurator/metadata/element.js").CLASS | undefined} */ (undefined),
  );

  /** @type {PromiseWithResolvers<void>} */
  #depsReady = Promise.withResolvers();

  // SIGNALS

  #syncScheme = signal(/** @type {string | null} */ (null));
  #uploadState = signal(
    /** @type {"idle" | "caching" | "uploading"} */ ("idle"),
  );
  #pendingRemovals = signal(/** @type {Set<string>} */ (new Set()));
  #namesVersion = signal(0);

  syncScheme = this.#syncScheme.get;
  uploadState = this.#uploadState.get;
  pendingRemovals = this.#pendingRemovals.get;
  namesVersion = this.#namesVersion.get;

  // STATE

  /** Maps ephemeral cache URIs to their original filename. */
  /** @type {Map<string, string>} */
  ephemeralNames = new Map();

  /** Maps a content CID to its original filename. Persisted to IDB so the label
   * is available for remote tracks (after upload) and across reloads. */
  /** @type {Map<string, string>} */
  cidNames = new Map();

  /** @type {Promise<void> | null} */
  #restorePromise = null;

  // LIFECYCLE

  /**
   * @override
   */
  async connectedCallback() {
    super.connectedCallback();

    /** @type {import("~/components/configurator/input/element.js").CLASS} */
    const input = query(this, "input-selector");

    /** @type {import("~/components/configurator/upload/element.js").CLASS} */
    const upload = query(this, "upload-selector");

    /** @type {OutputElement} */
    const output = query(this, "output-selector");

    /** @type {import("~/components/orchestrator/sources/element.js").CLASS} */
    const sources = query(this, "sources-selector");

    /** @type {import("~/components/orchestrator/process-tracks/element.js").CLASS} */
    const process = query(this, "process-selector");

    /** @type {import("~/components/configurator/metadata/element.js").CLASS} */
    const metadata = query(this, "metadata-selector");

    await Promise.all([
      customElements.whenDefined(input.localName),
      customElements.whenDefined(upload.localName),
      customElements.whenDefined(output.localName),
      customElements.whenDefined(sources.localName),
      customElements.whenDefined(process.localName),
      customElements.whenDefined(metadata.localName),
    ]);

    this.#input.value = input;
    this.#upload.value = upload;
    this.#output.value = output;
    this.#sources.value = sources;
    this.#process.value = process;
    this.#metadata.value = metadata;

    this.#depsReady.resolve();
  }

  // STATE RESTORE

  /**
   * Wait for dependencies and restore persisted File Manager state (sync
   * scheme, CID → filename map, ephemeral names). Idempotent.
   *
   * @returns {Promise<void>}
   */
  async restore() {
    await this.whenConnected();
    await this.#depsReady.promise;

    if (!this.#restorePromise) {
      this.#restorePromise = this.#restoreState();
    }

    await this.#restorePromise;
  }

  async #restoreState() {
    const persisted = await IDB.get(CID_NAMES_KEY);
    if (persisted) {
      for (const [cid, name] of Object.entries(persisted)) {
        this.cidNames.set(cid, name);
      }
    }

    const tracks = await Output.data(
      /** @type {OutputElement} */ (this.#output.value).tracks,
    );
    const ephemeralUris = tracks
      .filter((t) => t.uri.startsWith("ephemeral+cache://"))
      .map((t) => t.uri);

    await Promise.all(
      ephemeralUris.map(async (uri) => {
        if (this.ephemeralNames.has(uri)) return;
        const blob = await IDB.get(CACHE_KEY_PREFIX + uri);
        if (blob?.name) {
          this.ephemeralNames.set(uri, blob.name);
          const cid = cidFromUri(uri);
          if (cid) this.cidNames.set(cid, blob.name);
        }
      }),
    );

    this.#namesVersion.value++;

    // Load persisted sync scheme. Drop schemes this build no longer provides
    // (e.g. the old `wnfs+firkin` scheme).
    const scheme = await IDB.get(SYNC_SCHEME_KEY);
    if (scheme && scheme in SCHEME_LABELS) {
      this.#syncScheme.value = scheme;
    } else if (scheme) {
      await IDB.del(SYNC_SCHEME_KEY);
    }
  }

  async #ensureReady() {
    await this.restore();
  }

  // SYNC STATE

  /**
   * Finds the first enabled (non-disabled) source URI for the given scheme.
   *
   * @param {string} scheme
   * @returns {string | null}
   */
  enabledSourceUri(scheme) {
    const sources = this.#sources.value;
    if (!sources) return null;

    const sourcesRecord = sources.sources();
    const matching = (sourcesRecord[scheme] ?? []).filter(
      (s) => s.canSync !== false && !sources.isDisabled(s.uri),
    );
    return matching.length > 0 ? matching[0].uri : null;
  }

  /**
   * Enters sync mode for the given scheme: arms auto-uploading of new local
   * tracks and persists the scheme so it survives reloads.
   *
   * @param {string} scheme
   */
  async enterSyncMode(scheme) {
    await this.#ensureReady();

    this.#syncScheme.value = scheme;
    await IDB.set(SYNC_SCHEME_KEY, scheme);
  }

  /**
   * Stops syncing: clears the sync state so new local tracks are no longer
   * auto-uploaded. Does NOT disable the input source or remove the remote
   * tracks — they stay in the output and remain visible (and deletable).
   */
  async stopSyncing() {
    await this.#ensureReady();

    const scheme = this.#syncScheme.value;
    if (!scheme) return;

    this.#syncScheme.value = null;
    await IDB.del(SYNC_SCHEME_KEY);
  }

  // TRACK OPERATIONS

  /**
   * Cache local files into the ephemeral cache, extract their metadata and,
   * when in sync mode, upload them.
   *
   * @param {File[]} files
   */
  async cacheFiles(files) {
    await this.#ensureReady();
    this.#uploadState.value = "caching";

    try {
      const input =
        /** @type {import("~/components/configurator/input/element.js").CLASS} */ (
          this.#input.value
        );
      const output = /** @type {OutputElement} */ (this.#output.value);

      const uris = await Promise.all(
        files.map((file) => input.cacheBlob(file)),
      );
      files.forEach((file, i) => {
        const uri = uris[i];
        this.ephemeralNames.set(uri, file.name);
        const cid = cidFromUri(uri);
        if (cid) this.cidNames.set(cid, file.name);
      });
      // Persist the CID → filename map so labels survive upload and reloads.
      await IDB.set(CID_NAMES_KEY, Object.fromEntries(this.cidNames));
      this.#namesVersion.value++;

      const now = new Date().toISOString();
      const existingTracks = await Output.data(output.tracks);
      const existingUris = new Set(existingTracks.map((t) => t.uri));
      const newUris = uris.filter((uri) => !existingUris.has(uri));

      const metadata = await this.#audioFileMetadata();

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
          return await this.#withAudioFileMetadata(track, metadata);
        }),
      );

      await output.tracks.save([...existingTracks, ...newTracks]);

      if (newTracks.length > 0) {
        // Trigger the automatic process-tracks pass for the local cache now
        // that the track metadata is ready, and wait for it to finish before
        // remote uploading. Scope it to the ephemeral cache: an unscoped
        // process would re-list every other enabled source too.
        await this.#process.value?.process([`${SCHEME_EPHEMERAL_CACHE}://`]);
      }

      if (this.#syncScheme.value) {
        await this.syncUpload();
      }
    } finally {
      // Only reset if we're still in "caching" state — if syncUpload ran, it
      // manages its own upload state ("uploading" → "idle").
      if (this.#uploadState.value === "caching") {
        this.#uploadState.value = "idle";
      }
    }
  }

  /**
   * @param {string} uri
   */
  async removeLocalEntry(uri) {
    this.#markPendingRemoval(uri);
    await this.#ensureReady();

    try {
      const input =
        /** @type {import("~/components/configurator/input/element.js").CLASS} */ (
          this.#input.value
        );
      const output = /** @type {OutputElement} */ (this.#output.value);
      const tracks = await Output.data(output.tracks);
      const detachedTracks = await input.detach({
        fileUriOrScheme: uri,
        tracks,
      });

      if (detachedTracks) {
        await output.tracks.save(detachedTracks);
        this.ephemeralNames.delete(uri);
        const cid = cidFromUri(uri);
        if (cid && this.cidNames.delete(cid)) {
          await IDB.set(CID_NAMES_KEY, Object.fromEntries(this.cidNames));
        }
        this.#namesVersion.value++;
      }

      this.#clearPendingRemoval(uri);
    } catch (err) {
      this.#clearPendingRemoval(uri);
      throw err;
    }
  }

  /**
   * Deletes a remote track: first deletes the file from the cloud, then
   * detaches the track from the output.
   *
   * @param {string} uri
   */
  async removeRemoteEntry(uri) {
    this.#markPendingRemoval(uri);
    await this.#ensureReady();

    const upload =
      /** @type {import("~/components/configurator/upload/element.js").CLASS} */ (
        this.#upload.value
      );
    const output = /** @type {OutputElement} */ (this.#output.value);

    // Whether the file is gone from the cloud. Once it is, the row must stay
    // hidden even if a follow-up re-listing fails.
    let cloudDeleted = false;

    try {
      // Delete the file from the cloud first.
      await upload.delete(uri);
      cloudDeleted = true;

      // Drop the stored label for this CID; the file is gone.
      const cid = cidFromUri(uri);
      if (cid && this.cidNames.delete(cid)) {
        await IDB.set(CID_NAMES_KEY, Object.fromEntries(this.cidNames));
      }

      // Then remove just this track from the output (not the entire source —
      // `inputConfigurator.detach` would remove all tracks for the account).
      const tracks = await Output.data(output.tracks);
      const filteredTracks = tracks.filter((t) => t.uri !== uri);
      await output.tracks.save(filteredTracks);

      // Re-list from the cloud and save the result. Pass the unfiltered tracks
      // so the input still knows about the source (placeholder) while the
      // deleted track is gone from the cloud.
      const sourceTrack = tracks.find((t) =>
        t.kind === "placeholder" && belongsToSource(uri, t.uri)
      );
      const listed = await this.#listSource(sourceTrack?.uri ?? uri, tracks);
      await output.tracks.save(listed);

      this.#clearPendingRemoval(uri);
    } catch (err) {
      const msg = err instanceof Error ? err.message : "Failed to remove entry";
      if (msg.includes("expired")) {
        // Token expired — store the file path so the delete can be retried
        // after reconnection, then trigger OAuth. The row stays hidden.
        try {
          const path = new URL(uri).pathname;
          await IDB.set(PENDING_DELETE_KEY, path);
        } catch {
          // If path extraction fails, the user can retry manually after
          // reconnection.
        }
        this.#reconnectSync();
        return;
      }
      // Restore the row only when the cloud still has the file.
      if (!cloudDeleted) this.#clearPendingRemoval(uri);
      throw err;
    }
  }

  // UPLOAD & SYNC

  /**
   * Uploads all ephemeral cache tracks to the selected source's cloud storage,
   * then removes them from the ephemeral cache.
   *
   * @param {string} sourceUri
   * @returns {Promise<boolean>} Whether there was anything to upload.
   */
  async uploadTracks(sourceUri) {
    await this.#ensureReady();
    this.#uploadState.value = "uploading";

    try {
      const { tracks, ephemeralTracks, uploads } = await this
        .#prepareAndUploadEphemeral(sourceUri);
      if (ephemeralTracks.length === 0) return false;

      const input =
        /** @type {import("~/components/configurator/input/element.js").CLASS} */ (
          this.#input.value
        );
      const output = /** @type {OutputElement} */ (this.#output.value);

      // Remove the ephemeral cache tracks (they're now in the cloud).
      const detachedTracks = await input.detach({
        fileUriOrScheme: SCHEME_EPHEMERAL_CACHE,
        tracks,
      });
      await output.tracks.save(detachedTracks);

      // Clean up the filename map for the now-removed ephemeral tracks.
      for (const track of ephemeralTracks) {
        this.ephemeralNames.delete(track.uri);
      }
      this.#namesVersion.value++;

      const listed = await this.#listSource(sourceUri, detachedTracks);
      await output.tracks.save(withUploadedMetadata(listed, uploads));

      return true;
    } catch (err) {
      const msg = err instanceof Error
        ? err.message
        : "Failed to upload tracks";
      if (msg.includes("expired")) this.#reconnectSync();
      throw err;
    } finally {
      this.#uploadState.value = "idle";
    }
  }

  /**
   * Uploads all ephemeral cache tracks to the sync source, draining any new
   * ephemeral tracks that appeared during the upload.
   */
  async syncUpload() {
    await this.#ensureReady();
    if (this.#uploadState.value === "uploading") return;
    if (!this.#syncScheme.value) return;

    const sourceUri = this.enabledSourceUri(this.#syncScheme.value);
    if (!sourceUri) return;

    await this.uploadTracks(sourceUri);

    // Drain: check if there are new ephemeral tracks (e.g. from concurrent
    // drops) and upload them too.
    if (this.#syncScheme.value) {
      const output = /** @type {OutputElement} */ (this.#output.value);
      const tracks = await Output.data(output.tracks);
      const hasEphemeral = tracks.some((t) =>
        t.uri.startsWith("ephemeral+cache://")
      );
      if (hasEphemeral) await this.syncUpload();
    }
  }

  /**
   * Re-lists one source and replaces its tracks in the library. Works even
   * when the library currently has no track for the source (e.g. after
   * reconnecting): a placeholder seeds the listing.
   *
   * @param {string} sourceUri
   */
  async refreshSource(sourceUri) {
    await this.#ensureReady();

    const output = /** @type {OutputElement} */ (this.#output.value);
    const tracks = await Output.data(output.tracks);
    const hasSource = tracks.some((track) =>
      belongsToSource(track.uri, sourceUri)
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

    await output.tracks.save(await this.#listSource(sourceUri, seed));
  }

  /**
   * Arms syncing for the given source and uploads all pending local tracks to
   * it. When there is nothing new to upload, the source is listed anyway so
   * all of its existing files show up.
   *
   * @param {string} scheme
   * @param {string} sourceUri
   */
  async beginSync(scheme, sourceUri) {
    await this.#ensureReady();
    await this.enterSyncMode(scheme);

    const uploaded = await this.uploadTracks(sourceUri);
    if (!uploaded) await this.refreshSource(sourceUri);
  }

  /**
   * Ensures a source exists for the scheme, uploads any pending local files to
   * it, and lists its remote files. Used by Easy sync setup and by the File Manager
   * OAuth callback.
   *
   * @param {{
   *   scheme: string;
   *   refreshToken?: string;
   *   directoryPath?: string;
   *   sourceUri?: string;
   *   sourceTrack?: Track;
   *   retryPendingDelete?: boolean;
   *   replaceScheme?: boolean;
   * }} options
   * @returns {Promise<Track[]>}
   */
  async connectSource({
    scheme,
    refreshToken = "",
    directoryPath = UPLOAD_DIRECTORY,
    sourceUri,
    sourceTrack,
    retryPendingDelete = false,
    replaceScheme = false,
  }) {
    await this.#ensureReady();
    this.#uploadState.value = "uploading";

    try {
      await this.enterSyncMode(scheme);

      const output = /** @type {OutputElement} */ (this.#output.value);
      const input =
        /** @type {import("~/components/configurator/input/element.js").CLASS} */ (
          this.#input.value
        );
      const upload =
        /** @type {import("~/components/configurator/upload/element.js").CLASS} */ (
          this.#upload.value
        );

      // A local-first output may still be pulling remote tracks on a new
      // device. Wait for its sync before reading tracks so existing tracks (and
      // their metadata) are kept when re-listing the source.
      const selected = /** @type {{ sync?: () => Promise<void> } | null} */ (
        /** @type {any} */ (output).selected?.()
      );
      await selected?.sync?.();

      // Build the placeholder track — its URI is the account URI we upload to.
      // Routed through the configurator so it reaches the correct upload
      // component by scheme, unless the caller already knows the source URI.
      const now = new Date().toISOString();
      const placeholderTrack = sourceTrack ??
        (sourceUri
          ? /** @type {Track} */ ({
            $type: "sh.diffuse.output.track",
            id: TID.now(),
            createdAt: now,
            updatedAt: now,
            kind: "placeholder",
            uri: sourceUri,
          })
          : await upload.createSource({
            scheme,
            refreshToken,
            directoryPath,
          }));
      const uri = placeholderTrack.uri;

      const { tracks, ephemeralTracks, uploads } = await this
        .#prepareAndUploadEphemeral(uri);

      // Replace previous tracks for this scheme when establishing a fresh
      // connection (OAuth); otherwise keep other sources/accounts. A new
      // token/account creates a different source identity, so stale tracks
      // from another source must not linger. Tracks that already belong to
      // this exact source (e.g. an output synced to a new device) are kept so
      // re-listing preserves their metadata.
      const kept = replaceScheme
        ? tracks.filter((t) =>
          uriScheme(t.uri) !== scheme || belongsToSource(t.uri, uri)
        )
        : tracks;
      const hasPlaceholder = kept.some((t) =>
        t.kind === "placeholder" && belongsToSource(t.uri, uri)
      );
      const withPlaceholder = hasPlaceholder
        ? kept
        : [...kept, placeholderTrack];
      await output.tracks.save(withPlaceholder);

      // Remove the ephemeral cache tracks if any were uploaded.
      let nextTracks = withPlaceholder;
      if (ephemeralTracks.length > 0) {
        nextTracks = await input.detach({
          fileUriOrScheme: SCHEME_EPHEMERAL_CACHE,
          tracks: withPlaceholder,
        });
        await output.tracks.save(nextTracks);

        for (const track of ephemeralTracks) {
          this.ephemeralNames.delete(track.uri);
        }
        this.#namesVersion.value++;
      }

      const listed = await this.#listSource(uri, nextTracks);
      await output.tracks.save(withUploadedMetadata(listed, uploads));

      if (retryPendingDelete) await this.#retryPendingDelete(uri, listed);

      return listed;
    } catch (err) {
      const msg = err instanceof Error
        ? err.message
        : "Failed to upload tracks";
      if (msg.includes("expired")) this.#reconnectSync();
      throw err;
    } finally {
      this.#uploadState.value = "idle";
    }
  }

  /**
   * Resumes the sync flow after returning from an OAuth redirect.
   *
   * @param {string} scheme
   * @param {string} refreshToken
   */
  async resumeUpload(scheme, refreshToken) {
    await this.#ensureReady();
    await this.connectSource({
      scheme,
      refreshToken,
      directoryPath: UPLOAD_DIRECTORY,
      retryPendingDelete: true,
      replaceScheme: true,
    });
  }

  /**
   * On load, upload pending ephemeral tracks if sync mode is active.
   */
  async resumePendingUploads() {
    await this.#ensureReady();
    if (!this.#syncScheme.value || this.#uploadState.value === "uploading") {
      return;
    }

    const output = /** @type {OutputElement} */ (this.#output.value);
    const tracks = await Output.data(output.tracks);
    const hasEphemeral = tracks.some((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );
    if (hasEphemeral) await this.syncUpload();
  }

  // INTERNALS

  /**
   * @param {string} sourceUri
   * @returns {Promise<{ tracks: Track[]; ephemeralTracks: Track[]; uploads: Array<{ uri: string; track: Track }> }>}
   */
  async #prepareAndUploadEphemeral(sourceUri) {
    const output = /** @type {OutputElement} */ (this.#output.value);
    const input =
      /** @type {import("~/components/configurator/input/element.js").CLASS} */ (
        this.#input.value
      );
    const upload =
      /** @type {import("~/components/configurator/upload/element.js").CLASS} */ (
        this.#upload.value
      );

    let tracks = await Output.data(output.tracks);
    let ephemeralTracks = tracks.filter((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );

    if (ephemeralTracks.length === 0) {
      return { tracks, ephemeralTracks, uploads: [] };
    }

    tracks = await this.#prepareLocalTracks();
    ephemeralTracks = tracks.filter((t) =>
      t.uri.startsWith("ephemeral+cache://")
    );
    if (ephemeralTracks.length === 0) {
      return { tracks, ephemeralTracks, uploads: [] };
    }

    // Reconstruct Files from the IDB-cached blobs. The uploaded file is named
    // after its content ID with the original extension preserved (e.g.
    // "bafy…foo.mp3"), so duplicate uploads don't clobber each other and the
    // filename is stable across re-uploads. The cached blob is itself a `File`
    // and retains its `.name` across IDB round-trips, so it's a reliable
    // fallback when `ephemeralNames` hasn't been seeded yet (e.g. right after
    // an OAuth redirect).
    const files = await Promise.all(
      ephemeralTracks.map(async (track) => {
        const blob = await IDB.get(CACHE_KEY_PREFIX + track.uri);
        const original = this.ephemeralNames.get(track.uri) ?? blob?.name ??
          "audio";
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
        uri: await upload.upload({ file, uri: sourceUri }),
        track: /** @type {Track} */ (ephemeralTracks[index]),
      })),
    );

    // For backends that cannot stream/range, keep the uploaded bytes cached
    // under the new remote URI. The ephemeral cache entry is detached after
    // the upload, so copy it first to avoid re-downloading on first playback.
    const uploader = upload.uploaders()[uriScheme(sourceUri)];
    if (uploader?.CACHE_UPLOADS) {
      await input.copyCachedBlobs(
        uploads.map(({ uri, track }) => ({
          fromUri: track.uri,
          toUri: uri,
        })),
      );
    }

    return { tracks, ephemeralTracks, uploads };
  }

  /**
   * Ensure ephemeral local tracks have metadata and let the process-tracks
   * orchestrator settle for those tracks before they are uploaded.
   *
   * @returns {Promise<Track[]>}
   */
  async #prepareLocalTracks() {
    const output = /** @type {OutputElement} */ (this.#output.value);
    const tracks = await Output.data(output.tracks);
    const missing = tracks.filter((track) =>
      track.uri.startsWith("ephemeral+cache://") &&
      (!track.tags || !track.stats)
    );

    if (missing.length === 0) return tracks;

    const metadata = await this.#audioFileMetadata();
    const patched = await Promise.all(
      missing.map((track) => this.#withAudioFileMetadata(track, metadata)),
    );
    const patchedById = new Map(patched.map((track) => [track.id, track]));

    await output.tracks.save(
      tracks.map((track) => patchedById.get(track.id) ?? track),
    );

    await this.#process.value?.process([`${SCHEME_EPHEMERAL_CACHE}://`]);

    return await Output.data(output.tracks);
  }

  /**
   * Get the audio-file metadata element, attaching it to the metadata
   * configurator if the metadata-bundle prelude hasn't done so yet.
   *
   * @returns {Promise<InstanceType<typeof AudioFileMetadata>>}
   */
  async #audioFileMetadata() {
    const metadata = this.#metadata.value;
    const input = this.#input.value;
    if (!metadata || !input) {
      throw new Error("File Manager metadata dependencies are unavailable.");
    }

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
  async #withAudioFileMetadata(track, metadata) {
    try {
      return await metadata.patch(track);
    } catch (err) {
      console.warn("file-manager metadata error", err);
      return track;
    }
  }

  /**
   * Re-lists a single source and merges the result with untouched tracks from
   * every other source.
   *
   * @param {string} sourceUri
   * @param {Track[]} tracks
   * @returns {Promise<Track[]>}
   */
  async #listSource(sourceUri, tracks) {
    const input =
      /** @type {import("~/components/configurator/input/element.js").CLASS} */ (
        this.#input.value
      );
    const scoped = tracks.filter((t) => belongsToSource(t.uri, sourceUri));
    const others = tracks.filter((t) => !belongsToSource(t.uri, sourceUri));

    if (scoped.length === 0) return tracks;

    const listed = await input.list(scoped);
    return [...others, ...listed];
  }

  /**
   * @param {string} sourceUri
   * @param {Track[]} listed
   */
  async #retryPendingDelete(sourceUri, listed) {
    // Retry a pending delete if one was stored (e.g. the user tried to delete
    // a track but the token had expired — after reconnection the track is
    // re-listed with a fresh token, so we retry the delete now).
    const pendingPath = await IDB.get(PENDING_DELETE_KEY);
    if (!pendingPath) return;

    await IDB.del(PENDING_DELETE_KEY);
    const target = listed.find((t) => {
      try {
        return new URL(t.uri).pathname === pendingPath;
      } catch {
        return false;
      }
    });
    if (!target) return;

    const upload =
      /** @type {import("~/components/configurator/upload/element.js").CLASS} */ (
        this.#upload.value
      );
    const output = /** @type {OutputElement} */ (this.#output.value);

    await upload.delete(target.uri);
    // Re-list from the cloud so deleting the last track of a source leaves a
    // placeholder behind (keeping the source available for future uploads)
    // instead of dropping the source entirely. Pass the pre-delete tracks so
    // their accounts are still known to the input component.
    const afterDelete = await this.#listSource(sourceUri, listed);
    await output.tracks.save(afterDelete);
  }

  /**
   * Triggers the OAuth flow to get a fresh access token for the current sync
   * scheme. Throws with a user-facing message so the calling facet can display
   * it.
   */
  #reconnectSync() {
    const scheme = this.#syncScheme.value;
    if (!scheme) throw new Error("No sync scheme is active.");

    const upload =
      /** @type {import("~/components/configurator/upload/element.js").CLASS} */ (
        this.#upload.value
      );
    const uploadElement = upload.uploaders()[scheme];
    if (!uploadElement?.authorize) {
      throw new Error(
        `Upload component "${
          SCHEME_LABELS[scheme] ?? scheme
        }" does not support reconnection.`,
      );
    }

    const url = new URL(location.href);
    url.searchParams.set("uploading", scheme);
    history.replaceState({}, "", url);

    uploadElement.authorize();
    throw new Error("Token expired. Reconnecting…");
  }

  /**
   * @param {string} uri
   */
  #markPendingRemoval(uri) {
    const next = new Set(this.#pendingRemovals.value);
    next.add(uri);
    this.#pendingRemovals.value = next;
  }

  /**
   * @param {string} uri
   */
  #clearPendingRemoval(uri) {
    if (!this.#pendingRemovals.value.has(uri)) return;
    const next = new Set(this.#pendingRemovals.value);
    next.delete(uri);
    this.#pendingRemovals.value = next;
  }
}

export default FileManagerOrchestrator;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = FileManagerOrchestrator;
export const NAME = "do-file-manager";

defineElement(NAME, CLASS);
