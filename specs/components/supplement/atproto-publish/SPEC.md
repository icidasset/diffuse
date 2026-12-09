# Publish on the Atmosphere

This element publishes a copy of the user's playlist items, facets and
collaborations to their AT Protocol account. It is **not** an output: it reads
from whichever output is selected and publishes the data beside it. A prelude
facet mounts it, so it can run alongside S3, Dropbox, the local output, and so
on.

## Requirements

- It must not require being selected as the user's output, and it must not
  change the selected output.
- It owns the shared AT Protocol publish session. The connect facet is the UI
  for signing in and out; the prelude facet runs headlessly beside any output.
  Running the element without a session is a no-op.
- Signing in only connects a session; it must not publish. Publishing is a
  separate per-account opt-in (`enablePublishing()` / `disablePublishing()`),
  persisted in `localStorage` per DID. Turning it on publishes the current
  library once and then keeps syncing; turning it off leaves already published
  records in the account. An account with a non-empty publish state from before
  the opt-in is treated as opted in, so existing setups keep syncing.
- The session uses the stable OAuth client metadata at
  `components/output/raw/atproto-passkey/oauth-client-metadata.json`. That path
  must keep serving the same metadata even though there is no longer an output
  element there, because its URL is the `client_id` of existing sessions.
- Playlist items are stored as `sh.diffuse.output.playlistItemBundle` records,
  one per playlist, with the items CBOR-encoded into a blob. The record key is
  derived from the playlist name, so it matches what other Diffuse clients
  write.
- Facets are stored as `sh.diffuse.output.facet` records keyed by their `id`.
- Collaborations are stored as `sh.diffuse.output.collaboration` records keyed
  by their `id`, so other accounts can discover shared playlists even when the
  user's own output is not AT Protocol.
- Ephemeral playlist items are never published.
- Only changed records are written. The element remembers what it published in
  `localStorage`, per account, so a reload does not re-upload blobs.
- Deleting locally deletes the corresponding record remotely, but **only** for
  records this element published itself. Records written by another client are
  never deleted.
- Saves are debounced, and writes are serialised, so a burst of local changes
  cannot flood the PDS.

## OAuth scope

Connecting an account and publishing are separate grants:

- Connect (`login(handle)`) requests `atproto` only: the session can identify
  the account but cannot write anything.
- Turning publishing on requests the full client scope
  (`atproto blob:application/octet-stream repo?collection=sh.diffuse.output.collaboration
  &collection=sh.diffuse.output.facet&collection=sh.diffuse.output.playlistItem
  &collection=sh.diffuse.output.playlistItemBundle`) via a second
  authorization flow. `atproto` OAuth has no incremental authorization, but a
  request may ask for a subset of the client metadata scopes, and
  `@atcute/oauth-browser-client` stores one session per DID, so finalizing the
  wider grant replaces the identity-only session.
- `canPublish` reflects the granted scopes (`repo` present). Publishing, manual
  `publish()` included, is a no-op that starts the re-authorization flow when
  the scope is missing.
- The intent (`enable` or `once`) is recorded in `localStorage` before the
  redirect and consumed when the new session restores. If the grant comes back
  without `repo` (declined or cancelled), the intent is dropped.
- Scope narrowing on the consent screen is tolerated only at the whole-resource
  level. The element checks for `repo`; a grant limited to some collections
  fails per-write and surfaces the PDS error.
- Grants are per device and per session. A second device starts publishing with
  its own consent, and a session that only identifies the account shows the
  "Grant publishing permission" prompt instead of syncing.
