import { walk } from "@std/fs/walk";

const srcDir = new URL("../", import.meta.url).pathname;
/** @type {Record<string, string>} */
const sources = {};

for await (
  const entry of walk(srcDir + "components", { match: [/element\.js$/] })
) {
  const content = await Deno.readTextFile(entry.path);
  const key = entry.path.slice(srcDir.length);
  sources[key] = content;
}

export default {
  sources,

  artwork: [
    {
      url: "components/artwork/audio-metadata/element.js",
      title: "Audio Metadata",
      desc:
        "Extracts embedded artwork from audio files using the music-metadata library.",
    },
    {
      url: "components/artwork/input/element.js",
      title: "Input",
      desc:
        "Fetches artwork by delegating to the configured input element's artwork method.",
    },
    {
      url: "components/artwork/itunes/element.js",
      title: "Apple iTunes",
      desc:
        "Fetches cover art from the iTunes Search API using track artist and album tags.",
    },
    {
      url: "components/artwork/last.fm/element.js",
      title: "Last.fm",
      desc:
        "Fetches cover art from the Last.fm API using track artist and album tags. Not part of the default artwork bundle: Last.fm now requires a Pro subscription for the bundled API key.",
    },
    {
      url: "components/artwork/musicbrainz/element.js",
      title: "MusicBrainz",
      desc:
        "Fetches cover art from MusicBrainz and the Cover Art Archive using track artist and album tags.",
    },
  ],

  collaboration: [
    {
      url: "components/collaboration/atproto/element.js",
      title: "AT Protocol",
      desc:
        "Resolves `atproto/handle` and `atproto/did` collaborators and reads their collaboration records and playlist bundles from their PDS.",
    },
  ],

  configurators: [
    {
      url: "components/configurator/artwork/element.js",
      title: "Artwork",
      desc:
        "Takes artwork components as children and tries each in sequence, returning the first non-null result.",
    },
    {
      url: "components/configurator/collaboration/element.js",
      title: "Collaboration",
      desc:
        "Holds collaboration sources as children. Each source declares the hint prefix it handles, so the cooperative-playlists orchestrator can resolve collaborators across protocols.",
    },
    {
      url: "components/configurator/input/element.js",
      title: "Input",
      desc: "Allows for multiple inputs to be used at once.",
    },
    {
      url: "components/configurator/metadata/element.js",
      title: "Metadata",
      desc:
        "Takes metadata components as children and chains their patches in sequence.",
    },
    {
      url: "components/configurator/output/element.js",
      title: "Output",
      desc:
        "Enables the user to configure a specific output. If no default output is set, it creates a temporary session by storing everything in memory.",
    },
    {
      url: "components/configurator/scrobbles/element.js",
      title: "Scrobbles",
      desc: "Configure multiple scrobblers (music trackers).",
    },
    {
      url: "components/configurator/upload/element.js",
      title: "Upload",
      desc:
        "Takes upload components as children and enables configuring one or more upload destinations.",
    },
  ],

  engines: [
    {
      url: "components/engine/audio/element.js",
      title: "Audio",
      desc: "Plays audio through audio elements.",
    },
    {
      url: "components/engine/notifications/element.js",
      title: "Notifications",
      desc:
        "Holds notifications keyed by id, shared across tabs. A notification carries a message, a kind, and an optional action link.",
    },
    {
      url: "components/engine/queue/element.js",
      title: "Queue",
      desc: "A queue for tracks.",
    },
    {
      url: "components/engine/repeat-shuffle/element.js",
      title: "Repeat & Shuffle",
      desc:
        "Signals synced with local storage (classified by group) that decide if audio should be repeated and if the queue should be shuffled when filling it.",
    },
    {
      url: "components/engine/scope/element.js",
      title: "Scope",
      desc: "Signals that could influence the scope of a set of tracks.",
    },
  ],

  input: [
    {
      url: "components/input/atproto/element.js",
      title: "Atmosphere",
      desc:
        "Audio files in the user's Atmosphere library Space. Lists audioFile records, uploads PDS blobs, and resolves files to signed service-worker-proxied Range-streamable blob URLs.",
    },
    {
      url: "components/input/dropbox/element.js",
      title: "Dropbox",
      desc: "Dropbox, using the Dropbox v2 HTTP API.",
    },
    {
      url: "components/input/ephemeral-cache/element.js",
      title: "Ephemeral Cache",
      desc:
        "Device-local file cache in IndexedDB. Cached local files are re-provided as ephemeral track records on load; resolving creates temporary Blob URLs.",
    },
    {
      url: "components/input/firkin/element.js",
      title: "Firkin",
      desc:
        "Firkin account files plus generic CID-addressed blobs. Account files are listed from the registry and addressed by CID, so shared libraries can play them. Blobs resolve anonymously via RASL by default; a read token in the URI opts into authenticated access.",
    },
    {
      url: "components/input/https/element.js",
      title: "HTTPS",
      desc: "HTTPS URLs to audio files or streams.",
    },
    {
      url: "components/input/https-json/element.js",
      title: "HTTPS + JSON",
      desc: "HTTPS servers with JSON directory listings.",
    },
    {
      url: "components/input/icecast/element.js",
      title: "Icecast",
      desc:
        "Icecast internet radio streams. Fetches ICY metadata to populate track information.",
    },
    {
      url: "components/input/local/element.js",
      title: "Local",
      desc:
        "Audio files or directories from your local device, using the browser's File System Access API.",
    },
    {
      url: "components/input/opensubsonic/element.js",
      title: "Opensubsonic",
      desc: "(Open)subsonic audio servers.",
    },
    {
      url: "components/input/s3/element.js",
      title: "S3",
      desc:
        "AWS S3 and services that provide the same surface API such as Cloudflare R2.",
    },
    {
      url: "components/input/webdav/element.js",
      title: "WebDAV",
      desc:
        "WebDAV servers. Depends on a service worker handling the `diffuse:basic-auth` query parameter and converting it to a `Authorization` header.",
    },
  ],

  metadata: [
    {
      url: "components/metadata/audio-file/element.js",
      title: "Audio File",
      desc:
        "Extracts tags and audio stats from audio files using the music-metadata library.",
    },
    {
      url: "components/metadata/spectrogram/element.js",
      title: "Spectrogram",
      desc:
        "Decodes a track's audio, computes a spectrogram and stores the derived spectral descriptors (centroid, rolloff, spread, flatness, flux) on the track's stats.",
    },
  ],

  orchestrators: [
    {
      url: "components/orchestrator/artwork/element.js",
      title: "Artwork",
      desc:
        "Fetches cover art for a given set of tracks, stored locally in indexedDB. Uses the artwork configurator to try each configured source in sequence.",
    },
    {
      url: "components/orchestrator/auto-queue/element.js",
      title: "Automatic Queue",
      desc:
        "Fill the queue automatically with non-manual items (shuffled or regular, based on repeat-shuffle engine).",
    },
    {
      url: "components/orchestrator/controller/element.js",
      title: "Controller",
      desc:
        "Provides commonly used computed signals derived from the audio engine, queue engine, and output. Exposes currentTrack(), isPlaying(), and references to the underlying engines.",
    },
    {
      url: "components/orchestrator/cooperative-playlists/element.js",
      title: "Cooperative Playlists",
      desc:
        "Exposes the cohesive view of playlists shared with collaborators. Reads collaboration records from the given output, resolves collaborators through registered collaboration sources, and provides merged `playlistItems` and `playlists` signals. An AT Protocol source is included. Collaborator items are never written back, so each account only edits its own items.",
    },
    {
      url: "components/orchestrator/cover-groups/element.js",
      title: "Cover Groups",
      desc: "Groups tracks by cover art to form collections.",
    },
    {
      url: "components/orchestrator/favourites/element.js",
      title: "Favourites",
      desc:
        "Mark tracks as favourites. Automatically creates an unordered 'Favourites' playlist.",
    },
    {
      url: "components/orchestrator/file-manager/element.js",
      title: "File Manager",
      desc:
        "Owns File Manager operations over tracks and storage: caching local files, uploading them to a sync destination, listing remote files, removing tracks, and tracking sync state.",
    },
    {
      url: "components/orchestrator/media-session/element.js",
      title: "Media Session",
      desc:
        "Keeps the browser/os media session in sync with queue and audio state. Adds handlers for previous, next, seek to, etc.",
    },
    {
      url: "components/orchestrator/notifications/output/element.js",
      title: "Notifications / Output",
      desc:
        "Watches the selected userdata output and adds a notification when it can't sync, instead of deselecting it. Cached data stays available until the user reconnects.",
    },
    {
      url: "components/orchestrator/notifications/scrobbling/element.js",
      title: "Notifications / Scrobbling",
      desc:
        "Watches the scrobbler configurator and adds a notification when a scrobbler needs to be reconnected.",
    },
    {
      url: "components/orchestrator/output/element.js",
      title: "Output",
      desc:
        "A default output configuration. Contains all the outputs provided here along with the relevant transformers.",
    },
    {
      url: "components/orchestrator/process-tracks/element.js",
      title: "Process Inputs Into Tracks",
      desc:
        "Whenever the cached tracks are initially loaded through the passed output element it will list tracks by using the passed input element. Afterwards it loops over all tracks and checks if metadata needs to be fetched. If anything has changed, it'll pass the results to the output element.",
    },
    {
      url: "components/orchestrator/queue-audio/element.js",
      title: "Queue + Audio",
      desc: "Connects the given queue engine to the given audio engine.",
    },
    {
      url: "components/orchestrator/scoped-tracks/element.js",
      title: "Scoped Tracks",
      desc:
        "Watches the given output's tracks collection and runs them through a built-in search index. Can perform a search and other ways to reduce the scope of tracks based on the given scope engine. Provides a tracks signal similar to output.tracks.collection.",
    },
    {
      url: "components/orchestrator/scrobble-audio/element.js",
      title: "Scrobble + Audio",
      desc:
        "Connects the audio engine with a scrobbler element. Calls nowPlaying when a track starts playing and scrobble once the user has listened long enough.",
    },
    {
      url: "components/orchestrator/sources/element.js",
      title: "Sources",
      desc:
        "Monitor tracks from the given output to form a list of sources based on the input's sources return value.",
    },
    {
      url: "components/orchestrator/spectrogram-audio/element.js",
      title: "Spectrogram + Audio",
      desc:
        "When a track starts playing and is missing spectrogram-derived stats, analyses it via the spectrogram metadata element and persists the result to the output. Only the leader tab performs the analysis.",
    },
  ],

  output: [
    {
      url: "components/output/bytes/dropbox/element.js",
      title: "Bytes / Dropbox",
      desc:
        "Store output data as raw bytes in the Dropbox app folder.",
    },
    {
      url: "components/output/bytes/s3/element.js",
      title: "Bytes / S3",
      desc:
        "Store output data on AWS S3 or compatible services such as Cloudflare R2.",
    },
    {
      url: "components/output/polymorphic/indexed-db/element.js",
      title: "Polymorphic / IndexedDB",
      desc:
        "Stores output into the local indexedDB. Supports any type of data that indexedDB supports.",
    },
    {
      url: "components/output/raw/atproto-spaces/element.js",
      title: "Raw / AT Protocol Spaces",
      desc:
        "Stores output data in a personal AT Protocol Space using the sh.diffuse.output.* lexicons. Bundles tracks and playlist items into CBOR blob records, keeps facets/collaborations per item, and encrypts track URIs with a device/recovery key. Settings live in a separate private settings Space.",
    },
    {
      url: "components/output/raw/firkin/encrypted/incremental-loro/element.js",
      title: "Raw / Firkin / Encrypted / Incremental Loro",
      desc:
        "The complete Firkin userdata output: an append-only log of encrypted Loro changes on a Firkin instance. Each save appends only the changes since the log last saw them (a whole snapshot every 32 saves), entries are sealed per save, and per-device manifests are signed by the writer's session key.",
    },
    {
      url: "components/output/raw/firkin/encrypted/record-sync/element.js",
      title: "Raw / Firkin / Encrypted / Record Sync",
      desc:
        "The Firkin userdata output backed by Record Sync: last-writer-wins records with tombstones, saved as patches (a full snapshot every 32 saves) to the same signed Firkin log. Sensitive fields are sealed per record before being stored and opened when read.",
    },
    {
      url: "components/output/raw/firkin/encrypted/wnfs/element.js",
      title: "Raw / Firkin / Encrypted / WNFS",
      desc:
        "Stores user data in a private WNFS on a Firkin instance, with all blocks held by the account. Playlist items and tracks are written as one file per bundle (per playlist or input source), so a save only rewrites the bundle that changed. Requires a passkey-backed Firkin account.",
    },
  ],

  supplements: [
    {
      url: "components/supplement/last.fm/element.js",
      title: "Last.fm Scrobbler",
      desc: "Scrobbles track plays to Last.fm.",
    },
    {
      url: "components/supplement/listenbrainz/element.js",
      title: "ListenBrainz Scrobbler",
      desc: "Scrobbles track plays to ListenBrainz.",
    },
    {
      url: "components/supplement/atproto-publish/element.js",
      title: "Publish on the Atmosphere",
      desc:
        "Publishes playlist items, facets and collaborations to the user's AT Protocol account beside whichever output is selected. Owns the shared AT Protocol publish session and only writes changed records.",
    },
    {
      url: "components/supplement/rocksky/element.js",
      title: "Rocksky Scrobbler",
      desc: "Scrobbles track plays to Rocksky.",
    },
    {
      url: "components/supplement/teal.fm/element.js",
      title: "Teal.fm Scrobbler",
      desc: "Scrobbles track plays to Teal.fm.",
    },
  ],

  transformers: [
    {
      url: "components/transformer/output/bundles/element.js",
      title: "Output / Bundles",
      desc:
        "Exposes an output's collections as bundles: one per playlist, and one per track source (an S3 bucket, a Subsonic server, a directory, …). Without an input to name the source, tracks fall back to their URI scheme. Other collections pass through unchanged, and saving bundles flattens them back into the wrapped output.",
    },
    {
      url: "components/transformer/output/bytes/dasl-sync/element.js",
      title: "Output / Bytes / DASL Sync",
      desc:
        "Syncs data between local and remote using CID-based diffing and performs union merges with tombstone tracking when both sides have diverged.",
    },
    {
      url:
        "components/transformer/output/raw/atproto-spaces-sync/element.js",
      title: "Output / Raw / AT Protocol Spaces Sync",
      desc:
        "Wraps the AT Protocol Spaces output with a local IndexedDB copy and union-merges it with the Space by record id, using updatedAt as a tiebreaker. Settings pass through to the raw output's private settings Space instead of the library cache.",
    },
    {
      url: "components/transformer/output/bytes/json/element.js",
      title: "Output / Bytes / JSON",
      desc: "Raw data schema output to and from JSON Uint8Array.",
    },
    {
      url: "components/transformer/output/refiner/default/element.js",
      title: "Output / Refiner / Default",
      desc:
        "Keeps ephemeral (derived) records in memory only, never writing them to a real output, publishing, or exports. Their owners re-provide them. Ideally part of every theme.",
    },
    {
      url: "components/transformer/output/refiner/initial-contents/element.js",
      title: "Output / Refiner / Initial Contents",
      desc: "Sets the initial contents for an output on first load.",
    },
    {
      url:
        "components/transformer/output/refiner/path-collections/element.js",
      title: "Output / Refiner / Path Collections",
      desc:
        "Generates ephemeral playlists from the durable library tracks on every read. Ephemeral tracks and Firkin's flat blob URIs are skipped, so playlists only take their name from real folder structure. The 1-based path part can be set using the `path-part` attribute (defaults to the first); percent-encoded parts are decoded. Items are never stored.",
    },
    {
      url: "components/transformer/output/string/json/element.js",
      title: "Output / String / JSON",
      desc: "Raw data schema output to and from JSON UTF8 string.",
    },
  ],

  upload: [
    {
      url: "components/upload/atproto/element.js",
      title: "Atmosphere",
      desc:
        "Uploads audio files as PDS blobs plus audioFile records in the user's Atmosphere library Space.",
    },
    {
      url: "components/upload/dropbox/element.js",
      title: "Dropbox",
      desc:
        "Uploads and deletes files on Dropbox using the Dropbox v2 HTTP API.",
    },
    {
      url: "components/upload/firkin/element.js",
      title: "Firkin",
      desc:
        "Uploads files to Firkin and records them in the account's file registry.",
    },
    {
      url: "components/upload/s3/element.js",
      title: "S3",
      desc:
        "Uploads and deletes files in an S3-compatible bucket using the S3 HTTP API. Buckets are connected on the S3 connect page.",
    },
    {
      url: "components/upload/webdav/element.js",
      title: "WebDAV",
      desc:
        "Uploads and deletes files on a WebDAV server using PUT and DELETE requests.",
    },
  ],

  definitions: [
    {
      url: "definitions/output/collaboration.json",
      title: "Output / Collaboration",
      desc:
        "Represents a collaboration between multiple collaborators on a subject, such as a playlist.",
    },
    {
      url: "definitions/output/facet.json",
      title: "Output / Facet",
      desc: "A MASL manifest (`resources` + `blocks`), or a pointer (`uri`) to an `.html` file or `.tile` CAR.",
    },
    {
      url: "definitions/output/playlistItem.json",
      title: "Output / Playlist Item",
      desc:
        "Represents a single item in a playlist. Tracks are matched based on the given criteria. A playlist is formed by grouping items by their playlist property.",
    },
    {
      url: "definitions/output/playlistItemBundle.json",
      title: "Output / Playlist Item Bundle",
      desc: "A bundle of playlist items.",
    },
    {
      url: "definitions/output/setting.json",
      title: "Output / Setting",
      desc:
        "Represents a single application setting as a key-value pair.",
    },
    {
      url: "definitions/output/track.json",
      title: "Output / Track",
      desc:
        "Represents audio that can be played, or a placeholder for a source of tracks. Contains a URI that will resolve to the audio.",
    },
    {
      url: "definitions/output/trackBundle.json",
      title: "Output / Track Bundle",
      desc: "A bundle of tracks.",
    },
    {
      url: "definitions/space/library.json",
      title: "Space / Library",
      desc:
        "The personal AT Protocol Space type that holds the Diffuse library collections.",
    },
    {
      url: "definitions/space/settings.json",
      title: "Space / Settings",
      desc:
        "The private per-account AT Protocol Space type that holds synced settings and their keyring. It is never shared with library members.",
    },
    {
      url: "definitions/space/epoch.json",
      title: "Space / Epoch",
      desc:
        "The current key epoch for a shared library, written by the Space authority.",
    },
    {
      url: "definitions/output/keyring.json",
      title: "Space / Keyring",
      desc:
        "Wrapped data-key entries for optional library encryption.",
    },
    {
      url: "definitions/output/hidden.json",
      title: "Space / Hidden",
      desc:
        "Per-account suppressions: records removed from a shared-library view.",
    },
  ],
};
