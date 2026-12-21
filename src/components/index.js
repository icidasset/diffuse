import * as _ArtworkAudioMetadata from "./artwork/audio-metadata/element.js"
import * as _ArtworkInput from "./artwork/input/element.js"
import * as _ArtworkItunes from "./artwork/itunes/element.js"
import * as _ArtworkLastFm from "./artwork/last.fm/element.js"
import * as _ArtworkMusicbrainz from "./artwork/musicbrainz/element.js"
import * as _CollaborationAtproto from "./collaboration/atproto/element.js"
import * as _ConfiguratorArtwork from "./configurator/artwork/element.js"
import * as _ConfiguratorCollaboration from "./configurator/collaboration/element.js"
import * as _ConfiguratorInput from "./configurator/input/element.js"
import * as _ConfiguratorMetadata from "./configurator/metadata/element.js"
import * as _ConfiguratorOutput from "./configurator/output/element.js"
import * as _ConfiguratorScrobbles from "./configurator/scrobbles/element.js"
import * as _ConfiguratorUpload from "./configurator/upload/element.js"
import * as _EngineAudio from "./engine/audio/element.js"
import * as _EngineNotifications from "./engine/notifications/element.js"
import * as _EngineQueue from "./engine/queue/element.js"
import * as _EngineRepeatShuffle from "./engine/repeat-shuffle/element.js"
import * as _EngineScope from "./engine/scope/element.js"
import * as _InputAtproto from "./input/atproto/element.js"
import * as _InputFirkin from "./input/firkin/element.js"
import * as _InputDropbox from "./input/dropbox/element.js"
import * as _InputEphemeralCache from "./input/ephemeral-cache/element.js"
import * as _InputHttps from "./input/https/element.js"
import * as _InputHttpsJson from "./input/https-json/element.js"
import * as _InputIcecast from "./input/icecast/element.js"
import * as _InputLocal from "./input/local/element.js"
import * as _InputOpensubsonic from "./input/opensubsonic/element.js"
import * as _InputS3 from "./input/s3/element.js"
import * as _InputWebdav from "./input/webdav/element.js"
import * as _MetadataAudioFile from "./metadata/audio-file/element.js"
import * as _MetadataSpectrogram from "./metadata/spectrogram/element.js"
import * as _OrchestratorArtwork from "./orchestrator/artwork/element.js"
import * as _OrchestratorAutoQueue from "./orchestrator/auto-queue/element.js"
import * as _OrchestratorController from "./orchestrator/controller/element.js"
import * as _OrchestratorCooperativePlaylists from "./orchestrator/cooperative-playlists/element.js"
import * as _OrchestratorCoverGroups from "./orchestrator/cover-groups/element.js"
import * as _OrchestratorFavourites from "./orchestrator/favourites/element.js"
import * as _OrchestratorFileManager from "./orchestrator/file-manager/element.js"
import * as _OrchestratorMediaSession from "./orchestrator/media-session/element.js"
import * as _OrchestratorNotificationsOutput from "./orchestrator/notifications/output/element.js"
import * as _OrchestratorNotificationsScrobbling from "./orchestrator/notifications/scrobbling/element.js"
import * as _OrchestratorOutput from "./orchestrator/output/element.js"
import * as _OrchestratorProcessTracks from "./orchestrator/process-tracks/element.js"
import * as _OrchestratorQueueAudio from "./orchestrator/queue-audio/element.js"
import * as _OrchestratorScopedTracks from "./orchestrator/scoped-tracks/element.js"
import * as _OrchestratorScrobbleAudio from "./orchestrator/scrobble-audio/element.js"
import * as _OrchestratorSources from "./orchestrator/sources/element.js"
import * as _OrchestratorSpectrogramAudio from "./orchestrator/spectrogram-audio/element.js"
import * as _OutputBytesDropbox from "./output/bytes/dropbox/element.js"
import * as _OutputBytesS3 from "./output/bytes/s3/element.js"
import * as _OutputPolymorphicIndexedDb from "./output/polymorphic/indexed-db/element.js"
import * as _OutputRawFirkinEncryptedIncrementalLoro from "./output/raw/firkin/encrypted/incremental-loro/element.js"
import * as _OutputRawFirkinEncryptedRecordSync from "./output/raw/firkin/encrypted/record-sync/element.js"
import * as _OutputRawFirkinEncryptedWnfs from "./output/raw/firkin/encrypted/wnfs/element.js"
import * as _SupplementAtprotoPublish from "./supplement/atproto-publish/element.js"
import * as _SupplementLastFm from "./supplement/last.fm/element.js"
import * as _SupplementListenbrainz from "./supplement/listenbrainz/element.js"
import * as _SupplementRocksky from "./supplement/rocksky/element.js"
import * as _SupplementTealFm from "./supplement/teal.fm/element.js"
import * as _TransformerOutputBundles from "./transformer/output/bundles/element.js"
import * as _TransformerOutputBytesDaslSync from "./transformer/output/bytes/dasl-sync/element.js"
import * as _TransformerOutputBytesJson from "./transformer/output/bytes/json/element.js"
import * as _TransformerOutputRefinerDefault from "./transformer/output/refiner/default/element.js"
import * as _TransformerOutputRefinerInitialContents from "./transformer/output/refiner/initial-contents/element.js"
import * as _TransformerOutputRefinerPathCollections from "./transformer/output/refiner/path-collections/element.js"
import * as _TransformerOutputStringJson from "./transformer/output/string/json/element.js"
import * as _UploadAtproto from "./upload/atproto/element.js"
import * as _UploadFirkin from "./upload/firkin/element.js"
import * as _UploadDropbox from "./upload/dropbox/element.js"
import * as _UploadS3 from "./upload/s3/element.js"
import * as _UploadWebdav from "./upload/webdav/element.js"

export const artwork = {
  audioMetadata: _ArtworkAudioMetadata,
  input: _ArtworkInput,
  itunes: _ArtworkItunes,
  lastFm: _ArtworkLastFm,
  musicbrainz: _ArtworkMusicbrainz,
}

export const collaboration = {
  atproto: _CollaborationAtproto,
}

export const configurator = {
  artwork: _ConfiguratorArtwork,
  collaboration: _ConfiguratorCollaboration,
  input: _ConfiguratorInput,
  metadata: _ConfiguratorMetadata,
  output: _ConfiguratorOutput,
  scrobbles: _ConfiguratorScrobbles,
  upload: _ConfiguratorUpload,
}

export const engine = {
  audio: _EngineAudio,
  notifications: _EngineNotifications,
  queue: _EngineQueue,
  repeatShuffle: _EngineRepeatShuffle,
  scope: _EngineScope,
}

export const input = {
  atproto: _InputAtproto,
  firkin: _InputFirkin,
  dropbox: _InputDropbox,
  ephemeralCache: _InputEphemeralCache,
  https: _InputHttps,
  httpsJson: _InputHttpsJson,
  icecast: _InputIcecast,
  local: _InputLocal,
  opensubsonic: _InputOpensubsonic,
  s3: _InputS3,
  webdav: _InputWebdav,
}

export const metadata = {
  audioFile: _MetadataAudioFile,
  spectrogram: _MetadataSpectrogram,
}

export const orchestrator = {
  artwork: _OrchestratorArtwork,
  autoQueue: _OrchestratorAutoQueue,
  controller: _OrchestratorController,
  cooperativePlaylists: _OrchestratorCooperativePlaylists,
  coverGroups: _OrchestratorCoverGroups,
  favourites: _OrchestratorFavourites,
  fileManager: _OrchestratorFileManager,
  mediaSession: _OrchestratorMediaSession,
  notifications: {
    output: _OrchestratorNotificationsOutput,
    scrobbling: _OrchestratorNotificationsScrobbling,
  },
  output: _OrchestratorOutput,
  processTracks: _OrchestratorProcessTracks,
  queueAudio: _OrchestratorQueueAudio,
  scopedTracks: _OrchestratorScopedTracks,
  scrobbleAudio: _OrchestratorScrobbleAudio,
  sources: _OrchestratorSources,
  spectrogramAudio: _OrchestratorSpectrogramAudio,
}

export const output = {
  bytes: {
    dropbox: _OutputBytesDropbox,
    s3: _OutputBytesS3,
  },
  polymorphic: {
    indexedDb: _OutputPolymorphicIndexedDb,
  },
  raw: {
    firkin: {
      encrypted: {
        incrementalLoro: _OutputRawFirkinEncryptedIncrementalLoro,
        recordSync: _OutputRawFirkinEncryptedRecordSync,
        wnfs: _OutputRawFirkinEncryptedWnfs,
      },
    },
  },
}

export const supplement = {
  atprotoPublish: _SupplementAtprotoPublish,
  lastFm: _SupplementLastFm,
  listenbrainz: _SupplementListenbrainz,
  rocksky: _SupplementRocksky,
  tealFm: _SupplementTealFm,
}

export const transformer = {
  output: {
    bundles: _TransformerOutputBundles,
    bytes: {
      daslSync: _TransformerOutputBytesDaslSync,
      json: _TransformerOutputBytesJson,
    },
    refiner: {
      default: _TransformerOutputRefinerDefault,
      initialContents: _TransformerOutputRefinerInitialContents,
      pathCollections: _TransformerOutputRefinerPathCollections,
    },
    string: {
      json: _TransformerOutputStringJson,
    },
  },
}

export const upload = {
  atproto: _UploadAtproto,
  firkin: _UploadFirkin,
  dropbox: _UploadDropbox,
  s3: _UploadS3,
  webdav: _UploadWebdav,
}
