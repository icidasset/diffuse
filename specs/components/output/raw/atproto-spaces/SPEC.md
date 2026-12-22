# AT Protocol Spaces output

**Status:** draft. AT Protocol Spaces entered public beta on 2026-12-01 and the
protocol is still changing. This spec targets the beta and should be treated as
provisional.

**Proposed element:** `diffuse/output/raw/atproto-spaces`
(`<dor-atproto-spaces>`).

**Implementation status:** the v1 personal-space output lives in
`src/components/output/raw/atproto-spaces/`. It bundles tracks and playlist
items, supports mandatory passkey/recovery encryption, and keeps its OAuth module
in the same directory. 2A sharing is implemented: membership and policy
management, invite codes (with the epoch key), joining a shared library,
multi-repo reads with read-only foreign records, and stop-sharing rotation (a
new epoch, re-encrypted tracks, and re-invites on the next share). The
configurator option is a local-first sync transformer with its own IndexedDB
copy. Audio files uploaded by the File Manager are stored as PDS blobs with
`sh.diffuse.output.audioFile` records in the library Space, and streamed through
a service-worker signed proxy to `com.atproto.space.getBlob` with HTTP Range
requests. Settings
live in a separate private per-account Space
(`sh.diffuse.output.settings`) with their own DEK/keyring, so they sync across
the account's devices even while a library is shared and never use the library
group key. Epoch manifests are constructed by `epochs.js` but not written or
read at runtime yet. 2B (Atmosphere Groups) remains a follow-up.

## Summary

Persist the library collections — `facets`, `playlistItems`, `tracks`, and
`collaborations` — in a **personal library Space** owned by the signed-in user,
and `settings` in a separate private **settings Space** owned by the same
account. The element implements the standard
[`OutputElement`](../../types.d.ts) surface, stores facets/collaborations as
records, and bundles tracks/playlist items into CBOR blobs using the existing
`sh.diffuse.output.*` lexicons. Splitting settings out keeps scrobbler tokens
and other secrets off the shared library key.

A Space is the right container for this data: the records stay on the user's PDS,
keep atproto identity and lexicon interoperability, and are **not** broadcast on
the public firehose. The user's library is private by default rather than
published to the whole network.

## Decisions at a glance

| Question | Decision |
| --- | --- |
| Container? | **A personal AT Protocol Space**, so records stay on the user's PDS under atproto identity and lexicons. |
| Which policy? | **`com.atproto.personalspace.policy`** in v1: one authority, no members, no public reads. |
| One space or many? | **Two per account**: the library at `at:space/{did}/sh.diffuse.output.library/self`, and a private settings Space at `at:space/{did}/sh.diffuse.output.settings/self`. The settings Space is always personal and is never shared. |
| One record or a blob per collection? | **Hybrid.** Facets, settings and collaborations are one record per item. Tracks are one CBOR blob per URI scheme (`trackBundle`); playlist items are one CBOR blob per playlist (`playlistItemBundle`). This keeps large libraries to a handful of writes and avoids PDS rate limits. |
| Which SDK? | **atcute**, using `@atcute/client` + the space lexicons from `@atcute/atproto` v5. Do *not* use `@atcute/space` directly for CRUD; it is a primitives package. The official `@atproto/lex-space` is a valid alternative but would add a second OAuth/identity stack. See [SDK choice](#sdk-choice). |
| Encryption? | **Mandatory.** A non-extractable device key in IndexedDB wraps the data keys, so reloads never prompt; a 256-bit recovery code is the cross-device path; passkeys are optional. Library keyrings default to **convenience** mode (passkey wraps stored in the Space so synced passkeys unlock on new devices); PQ-strict mode remains supported in the format. Symmetric wrapping only. Field-level encryption of `tracks.uri`; settings values are encrypted with a separate settings-Space DEK. Library keyrings are epoch-aware (`v: 2`) with per-epoch unlock and epoch-tagged envelopes. Scrobbler sessions sync through the private settings Space, never through a shared library key. There is no way to turn encryption off. Audio file blobs are the exception: they are stored unencrypted and streamed through the service-worker signed proxy. See [Encryption and secrets](#encryption-and-secrets). |
| Shared libraries? | **Phase 2.** Start with a plain memberspace; use Atmosphere Groups (`org.atgrp.*`) when a group identity, roles, invites, and moderation are needed. Encryption uses per-epoch group keys with per-member wraps ([details](#shared-libraries-and-epochs-2a)). |
| Offline? | **Local-first.** The library collections read from an IndexedDB wrapper and settings read from a per-account local store; both sync when the relevant Space is online and unlocked. |

## Background: the Spaces trust model

Worth stating explicitly because it drives the encryption decision:

- A Space is a named access boundary over records that stay in each author's own
  repo on their own PDS. Each record belongs to exactly one Space.
- Access is enforced by **space credentials**, issued by the space host
  (the authority's PDS) and checked by each repo host.
- **Spaces are not end-to-end encrypted.** The repo host (the user's PDS) can
  read the plaintext. A credentialed syncer can read it. The space host can mint
  a credential for itself and read it too.
- The cryptography in Spaces (LtHash, HPKE secret export, HMAC response MACs,
  credential binding signatures) is about **integrity, completeness, and
  deniability**, not confidentiality. HPKE's AEAD is export-only; nothing is
  encrypted.
- Records are **not** signed with the account's public signing key, so a leaked
  record does not prove authorship to an outsider. That is deliberate.

This means a Space gives "private by default, shared only with the people/apps
the authority admits", not "the server cannot read it". That is the property we
want for a music library, which is why encryption is mandatory.

## Why a Space

A Space keeps the library on the user's PDS under their atproto identity and the
existing `sh.diffuse.output.*` lexicons. Access is controlled by the space
authority rather than by a storage-provider account, and records are not
broadcast to relays. Another application authorized to read the Space can build
its own view of the same library. The library is private user data, so a
personal Space is the right container.

## Non-goals

- Publishing to the public network.
- End-to-end encryption in v1.
- Storing arbitrary non-audio blobs; audio files are handled by the File Manager uploader/input pair.
- Shared/multi-writer libraries in v1.
- Being the only output or the default offline store.

## Space model

### Space type

Add two **space type** lexicons: one for the library and one for the private
settings Space. The library type lists:

```json
{
  "lexicon": 1,
  "id": "sh.diffuse.output.library",
  "defs": {
    "main": {
      "type": "space",
      "key": "literal:self",
      "title": "Diffuse library",
      "collections": [
        "sh.diffuse.output.audioFile",
        "sh.diffuse.output.collaboration",
        "sh.diffuse.output.facet",
        "sh.diffuse.output.hidden",
        "sh.diffuse.output.keyring",
        "sh.diffuse.output.playlistItem",
        "sh.diffuse.output.playlistItemBundle",
        "sh.diffuse.output.track",
        "sh.diffuse.output.trackBundle"
      ]
    }
  }
}
```

`key: "literal:self"` means one Space of this type per account, at the
deterministic URI:

```text
at:space/{did}/sh.diffuse.output.library/self
```

### Settings space

Settings are not part of the library Space. A second, always-personal Space
holds them:

```json
{
  "lexicon": 1,
  "id": "sh.diffuse.output.settings",
  "defs": {
    "main": {
      "type": "space",
      "key": "literal:self",
      "title": "Diffuse settings",
      "collections": [
        "sh.diffuse.output.setting",
        "sh.diffuse.output.keyring"
      ]
    }
  }
}
```

```text
at:space/{did}/sh.diffuse.output.settings/self
```

Every account has its own settings Space, regardless of which library Space it
is using. Sharing a library changes the library Space policy; the settings Space
stays personal. It has its own keyring and settings DEK, so a shared library's
epoch key can never decrypt scrobbler sessions or API tokens. The settings
keyring's recovery wrap mirrors the library keyring's current recovery entry
(salt and iterations), so the **library recovery code unlocks both** and a
rotated library code rewraps settings with it. There is no separate settings
recovery code.

The individual record lexicons already exist in `lexicons/output/`; this spec
adds the two space types, the optional `sh.diffuse.output.keyring` record, and
the private settings Space. The keyring is only written when encryption is
enabled, but it is listed from the start so enabling encryption later is a
compatible change rather than a new space type. The lexicon toolchain must
support `type: "space"` and the `collections` array (see [Toolchain
prerequisite](#toolchain-prerequisite)).

### Policy

v1 uses the baseline personal policy:

```json
{ "$type": "com.atproto.personalspace.policy" }
```

- Only the authority (the signed-in user) can read or write.
- There are no members and no public read.
- It avoids the "someone added by accident" risk of an empty memberspace.

Creating the Space:

```text
com.atproto.space.createSpace({
  spaceType: "sh.diffuse.output.library",
  policy: { "$type": "com.atproto.personalspace.policy" }
})
```

`skey` is omitted because the type fixes it to `self`. Treat
`SpaceAlreadyExists` as success and continue with the deterministic URI. This
avoids depending on `listSpaces` for personal libraries and makes first-run and
subsequent runs the same code path. When a device restores a session with no
local shared-library target, it reads the pointer from the account's synced
private settings keyring; the deterministic personal Space is used when none is
found.

### Phase 2: shared libraries

There are two levels. They are easy to conflate because both end up as "other
people can read and write the library", but they have very different machinery.

2a is the baseline model the atproto Spaces guide explicitly recommends as the
default for multi-user apps. 2b is an ecosystem/working-group spec built on
Spaces; it is not a core atproto spec and is still beta. Use the baseline for
simple sharing, and add the group spec only when its group semantics justify the
extra machinery.

#### 2a. Plain memberspace (no group identity)

Switch the policy to `com.atproto.memberspace.policy`:

```json
{
  "$type": "com.atproto.memberspace.policy",
  "publicRead": false,
  "publicWrite": false,
  "publishPolicy": false,
  "publishMembers": false
}
```

The authority's account owns the Space; the member list is the membership. Each
member is `{ did, read, write }`, and the two flags are independent:

- `read` controls whether the space host will issue a credential.
- `write` controls whether the account is tracked in the writer set and its
  records are synced.
- The authority always reads and writes its own Space.
- A `write: true, read: false` member can contribute without seeing everyone
  else's records (useful for a submissions/tip-line space).
- A `read: true, write: false` member is a viewer.

Reading other writers' repos requires the credential exchange
(`getDelegationToken` + `authorizeSpaceSync`) and a syncer, which is where
`@atcute/space-client` becomes useful. The authority's app also needs a local
mirror: the space's records are spread across each member's own repo.

OAuth: the authority's session needs `manage=update` on the space type (use a
step-up session for membership changes); a member's session needs
`authority=*` or the specific authority, plus the read/write actions. A
browser-only public client cannot use `allowedApps`, because a client
attestation requires a private key kept on a server.

##### Membership management

The authority manages membership with an OAuth session that has `manage=update`:

| Method | What it does |
| --- | --- |
| `com.atproto.memberspace.listMembers` | Paginated list. Authority only. Members see the list only when `publishMembers` is set. |
| `com.atproto.memberspace.putMembers` | Add or replace up to 100 entries in one commit. A DID listed twice takes its last entry. `write: false` removes the account from the writer set; losing `read` also loses outstanding credentials in `atproto-pds`. |
| `com.atproto.memberspace.removeMembers` | Remove up to 100 DIDs. The member leaves the list and the writer set together; `atproto-pds` revokes their credentials unless the Space is `publicRead`. A DID that is not a member is ignored. |
| `com.atproto.space.removeWriter` | Remove one account from the writer set without removing membership. Useful to stop syncing someone's contributions while they remain a reader. |

##### Revoking membership

Yes, the authority can revoke membership or downgrade a member. What actually
happens is a sequence, not one switch:

1. **No new credentials.** A removed member, or one with `read: false`, is
   refused by `authorizeSpaceSync`.
2. **Existing credentials expire.** A credential lasts 10 minutes by default and
   60 at most. `atproto-pds` revokes outstanding credentials immediately on
   removal unless the Space is `publicRead`. For a faster cross-host cutoff the
   space host can send `com.atproto.space.notifyCredentialsRevoked` to repo hosts
   with the credential `jti`s; a repo host must reject a revoked `jti` for at
   least 60 minutes.
3. **Writer set changes.** Removing write access or membership advances
   `spaceRev` and sends `#repoRemoved` to syncers. The app stops treating that
   repo as part of the Space. If `publicWrite` is true, the account is tracked
   again as soon as it writes unless it is on the member list with
   `write: false`.
4. **Records are not deleted.** The member's records stay in their own repo on
   their own PDS; the authority cannot delete them. After confirming the removal
   with `listWriters` or the `#repoRemoved` notification, the app should stop
   serving that writer's records and either hard-delete them from its local view
   or soft-delete them and show a tombstone until they are garbage-collected.
5. **Already-fetched data is not recalled.** Revocation stops future reads. It
   does not recall what the member already downloaded. The protocol asks the app
   to stop showing the Space to the removed user; an app that already holds a
   credential through another member must enforce that itself.

Caveats:

- `publicRead: true` means removing a member does not stop them reading; set
  `publicRead: false` as well to close reads.
- `publicWrite: true` means a removed writer can rejoin the writer set by writing
  again. Add them with `write: false` or turn off `publicWrite` to keep them out.
- There is no member-initiated `leave` in the baseline memberspace API. The
  authority removes members (`putMembers` / `removeMembers`). Atmosphere Groups
  adds `leaveGroup`.
- There is no standard invite/confirmation flow in 2a. `putMembers` is
  authority-initiated and does not require the member's confirmation. For
  portable invites and bidirectional membership, use 2b.

This is enough for "share my library with these DIDs". It is deliberately out of
scope for v1 because it changes the OAuth scope (`authority=*`), the read path
(cross-PDS sync), and the privacy story. Encryption for a memberspace is
specified in [Shared libraries and epochs](#shared-libraries-and-epochs-2a):
per-epoch group keys, per-member wraps in the member's own repo, invite-secret
distribution, and settings kept out of the shared space.

#### 2b. Atmosphere Groups (group identity, roles, invites, moderation)

[Atmosphere Groups](https://www.atmospheregroups.org/spec/) is an open spec for
groups whose identity, presence, and data carry across applications. It builds
on Spaces and defines `org.atgrp.*` lexicons for membership, roles, presence,
moderation, and invites. It is a better fit than 2a when the shared library needs
a group identity, roles, invitations, and moderation that other apps can
understand.

The model that matters for this output:

- **A group is its own atproto identity (DID)** with a set of permissioned
  Spaces. It runs on a **group host** that implements the `org.atgrp.policy`
  space policy. The group host acts like a PDS for the group account, hosts and
  signs its repos and space repos, and is the OAuth authorization server for the
  group. Most PDSes are not expected to implement `org.atgrp.policy`, so a group
  needs a compatible host; members keep their own accounts and PDSes.
- **Two standard Spaces** exist per group: `meta` (`org.atgrp.meta/self`) for
  presence (`about`, `config`) and `members` (`org.atgrp.members/self`) for
  membership, roles, admin state, and an index of modality spaces.
- **The library is a modality space.** The group creates an
  `sh.diffuse.output.library` space under the group account with
  `org.atgrp.policy`, and the group's `members` space indexes it. Members write
  their own records into that space from their own PDSes; the group account can
  author shared records (for example a pinned playlist) and moderation labels.
- **Membership is bidirectional.** The group writes a `membership` record in the
  `members` space; the member writes a `confirmation` record in the same space.
  Apps ignore a `confirmation` without a matching `membership`. The group account
  is implicitly a member with all permissions. Roles are granted in the
  `membership` record.
- **Roles are flat RBAC.** A role grants access to spaces and OAuth permissions
  on the group account; a member's authorization is the union of their roles.
  There are no deny rules. A role also has a `canAssign` list controlling which
  roles its holders may grant or revoke. Hosts create `admin` and `member` roles
  by default; apps may special-case `admin`/`member`/`moderator`. For a shared
  library, a practical mapping is `admin` (manage the group and policy),
  `editor`/`member` (read/write the library space), and `viewer` (read-only).
  The group's `org.atgrp.policy` grants `read`/`write` per role.
- **Invites go to the invitee's own inbox Space.** Each user who wants to receive
  invites hosts `org.atgrp.inbox/self` under their own account, created with the
  baseline `com.atproto.memberspace.policy`, `publicWrite: true`, and no members.
  Any group may write an `invite` record into that Space, but only the user (and
  authorized apps) can read it. The group's host notifies the user's PDS, which
  forwards the update to apps registered for the Space. Deleting the invite
  revokes it. Alternatively, a user can `requestJoin` to create a private join
  request; an admin lists or denies it, and writing a `membership` approves it.
- **Moderation is labels, reports, and appeals.** The group is a moderation
  service over its content: `com.atproto.label.record` labels live in the same
  Space as their subject, `org.atgrp.mod.submitReport` opens a report, and
  `mod.submitAppeal` reopens a subject. A `!takedown` label removes content from
  the Space. The group defines its label values in a `labeler` record.
- **Group governance is out of scope.** Voting, holding periods, and similar
  rules can be implemented by a host or app without changing the lexicons.

This is more machinery than 2a: a group account on a compatible group host, the
two-sided group OAuth flow (the app authorizes the group account; the group host
authenticates the user through their personal PDS and checks their roles), and an
HTTPS notification endpoint for the user's inbox Space. A browser-only app can
poll instead of registering for notifications, but the invite experience is much
better with a backend or service worker that can answer
`confirmRegistration` / `notifySpaceUpdate`.

**Recommendation:** build 2a first for "share with these DIDs". Add 2b when the
library needs a persistent group identity, roles, invitations, and moderation
that other applications can read. Do not invent a third membership model; use
`com.atproto.memberspace.policy` for the simple case and `org.atgrp.*` for the
group case.

## Record mapping

| Collection | Record lexicon | Record key | Notes |
| --- | --- | --- | --- |
| `facets` | `sh.diffuse.output.facet` | `recordKey(facet.id)` | Persist all. Facet content is inline in `blocks`/`resources`. |
| `playlistItems` | `sh.diffuse.output.playlistItemBundle` | `bundleId(playlist)` | One CBOR blob per playlist. The blob contains `sh.diffuse.output.playlistItem` records; skip `ephemeral: true`. Order is carried by `positionedAfter`. |
| `settings` | `sh.diffuse.output.setting` | `recordKey(setting.id)` | Stored in the private settings Space, not the library Space. Persist all, including scrobbler sessions; `key` remains a field and `value` is encrypted with the settings DEK. |
| `tracks` | `sh.diffuse.output.trackBundle` | `bundleId(uriScheme)` | One CBOR blob per URI scheme. The blob contains `sh.diffuse.output.track` records; skip `ephemeral: true`. |
| `collaborations` | `sh.diffuse.output.collaboration` | `recordKey(collab.id)` | Persist all. |

Bundle records have `data` as a blob and `scheme`/`playlist` as the group key.
The item lexicons are unchanged and are used inside the blob.

### Record keys

AT Protocol record keys are `^[A-Za-z0-9._~:\-]{1,512}$`. Use the item's `id`
when it already satisfies that syntax; otherwise derive a stable key:

```text
rkey = /^[A-Za-z0-9._~:\-]{1,512}$/.test(id)
  ? id
  : lowercaseHex(sha256(utf8(id)))   // 64 chars, valid rkey
```

The derived key is opaque but stable. Any other client that wants to write the
same record must use the same rule, so document it in the element README and
keep it in one shared helper.

`settings` uses `setting.id`, not `setting.key`, as the rkey. `key` is a
lookup field and is not guaranteed to be unique or rkey-safe; `id` is the
record's identity. The records live in the private settings Space; the library
Space no longer lists `sh.diffuse.output.setting`.

### `$type` and ordering

- On write, force `$type` to the collection NSID (the value from the table).
  Nested types such as `sh.diffuse.output.collaboration#playlist` are preserved.
- On read, return values as stored, including `$type`. The generated Diffuse
  types already accept it.
- Array order is not meaningful for any collection. `playlistItems` order is
  the `positionedAfter` chain (`~/common/playlist.js`). Return a stable read
  order (e.g. `createdAt`/`updatedAt` then rkey) so the UI does not churn.
- **Ephemeral records are never written to the Space.** Use
  `~/common/ephemeral.js` semantics: a playlist item or track with
  `ephemeral: true` is not written to the Space. Ephemeral describes the
  record's relationship to the shared output, not its device scope: its owner
  re-provides it from a source. Path-derived items reproduce wherever their
  tracks exist; cached local tracks only exist on the device that holds the
  cache.

### Why bundles for tracks and playlist items

Facets, settings and collaborations are small and independently edited, so one
record per item is the right unit: a change touches one record, and another app
can read or index it directly.

Tracks and playlist items are different. A library can contain thousands of
them, and one record per item turns an initial sync into thousands of
`applyWrites` calls, which is exactly where PDS rate limits bite. The output
therefore groups tracks by URI scheme and playlist items by playlist, encodes
each group as one CBOR blob, and stores one `trackBundle` / `playlistItemBundle`
record per group. A full sync is a few writes per source or playlist; a single
item change rewrites one blob and one record. That is a good trade for a
personal library.

## Element API

The element implements `OutputElement` (and therefore `OutputManager`) and adds
the AT Protocol connection surface. See [`types.d.ts`](./types.d.ts).

```js
class ATProtoSpacesOutput extends BroadcastedOutputElement {
  static NAME = "diffuse/output/raw/atproto-spaces";

  // OutputElement: collaborations, facets, playlistItems, settings, tracks,
  // ready — backed by outputManager().

  // Additional signals
  did;        // string | null
  handle;     // string | null
  space;      // string | null  (at:space/...)
  problem;    // OutputProblem | null (auth, config, network, …)
  encryption; // disabled | locked | unlocking | unlocked | migrating
  settingsEncryption; // disabled | locked | unlocked
  ready;      // connected; encryption may still be locked

  login(handle);      // start OAuth
  logout();           // revoke + forget session
  whenRestored();     // resolves after initial session restore

  enableEncryption(); // resolves with the recovery code
  unlock({ method?, code?, passphrase? });
  unlockSettings(code); // library recovery code (same code as unlock)
  lock();
  addPasskey();

  // Sharing (2A)
  enableSharing();              // { recoveryCode? } if encryption was off
  disableSharing();             // { recoveryCode } new key, new code, re-encrypt
  addMember(identifier, { read, write });
  removeMember(did);
  createInvite();
  join(identifier, code);
  leave();
}
```

Implementation notes:

- Use `BroadcastedOutputElement` and call `replicateSavedData(manager)` in
  `connectedCallback`, following the broadcastable-output pattern.
- Pass `init: () => this.whenConnected()` to `outputManager` so the collections
  wait for the element to connect and restore the session.
- `ready` is false until the session is restored, the PDS is known to support
  Spaces, and the space has been created or found. Once connected it stays true;
  `encryption()` may still be `locked` or `migrating`, so the UI should use that
  signal to show an unlock/progress prompt. `collection()` is
  `{ state: "loading" }` until a read is attempted, then
  `{ state: "loaded", data }` or `{ state: "error" }`.
- The `namespace` attribute is **not supported** in v1: one account has one
  library space. Document this; if namespacing is needed later, change the
  space type key from `literal:self` to a TID key and store the namespace in a
  manifest record.

## UI integration

- The output orchestrator registers the raw element as
  `do-output__dor-atproto-spaces` and the local-first sync transformer
  (`src/components/transformer/output/raw/atproto-spaces-sync/`) as the
  configurator option `do-output__dc-output__atproto-spaces` with the label
  **Atmosphere** and `connect="facets/connect/atproto/index.tile"`, so the
  userdata page can link to its connect facet. The transformer renders its own
  IndexedDB output; the option is the wrapper, not the raw element. It is an
  option, not the default; Local remains the default and offline store.
- `src/facets/connect/atproto/facet.js` shows two options on the page, each
  with a short description and current status: **Use as userdata storage**
  (brand button, same style as other connect facets) and **Publish playlists &
  facets**. Each button opens the configuration modal directly on that feature.
  If the corresponding account is not connected, the feature page shows a
  compact inline connect form (handle input; an optional invite code when
  setting up storage joins a shared library), and the primary action starts
  OAuth and returns to the same configuration page. Once connected, the storage
  flow has Library, Members and Security pages with contextual footer actions
  (for example `Unlock library`, `Share library`, `Manage members`, and
  `Done`) instead of generic next/previous buttons, and the publish flow has a
  single publishing page. The open flow and page are persisted across OAuth
  redirects and reloads. The common handle input is not on the page. The storage
  flow authorizes the Spaces grant directly and selects the output when opened
  from the landing option; the publish flow authorizes the publish account (the
  grants stay independent even though the account is shared). The storage pages
  connect/disconnect Spaces OAuth, enable/unlock encryption, add a passkey,
  manage members, and display the one-time recovery code with an explicit saved
  acknowledgement. The output is
  selected only **after** the grant succeeds: the flow records an intent, starts
  the OAuth flow, and the next load selects the output once it is `ready`. A
  denied callback is surfaced as a notice and clears both the intent and a stale
  selection, so nothing ever reads from an unauthenticated space.
- The storage **Members** page has member management: for the owner, add/remove members and create
  an invite code; for a joined member, leave the shared library. There is no
  separate "share" toggle: the library becomes a memberspace on the first
  **Add member** or **Create invite code**, because flipping the policy switches
  reads to the multi-repo credential path and is pointless while the library is
  still single-account. Joining uses an invite code plus the connected account
  and an OAuth request that includes the shared library permission. The invite
  code carries the current epoch key wrapped to a one-time secret and is
  rejected once the account already has a keyring for that epoch; other devices
  read the shared Space pointer from the synced settings keyring and unlock it
  with the recovery code or a passkey. **Stop sharing**
  creates a new epoch and a new recovery code, shows the code once, and
  re-encrypts tracks before restoring the personal policy; re-sharing requires
  adding members again and creating new invite codes. Settings are unaffected:
  they live in the private settings Space.
- There is no separate **Settings sync** section. The settings Space and its
  keyring are created together with the library encryption or join, so the same
  action that shows the recovery code also sets settings sync up. There is no
  separate settings code: the settings keyring mirrors the library recovery
  entry, and a recovery or passkey unlock opens both. If the settings Space
  request failed during setup, the next recovery unlock retries it
  automatically with the same KEK.
- A **Hidden items** list appears once the account has suppressed foreign
  records, with a Restore button per item. It is the undo for "delete" on a
  record the account does not own.
- `ready` stays true while connected even when encryption is locked, so the
  configurator does not fall back to Local merely because the user needs to
  unlock. The connect facet keeps the library deselected while locked and
  re-selects it after a successful unlock.
- Selecting the output for the first time lets the output configurator carry
  over the local library; the element then writes it to the Space with the
  chosen encoding and encryption state.

## Authentication and OAuth

The output needs its own OAuth grant because the existing publish client's scope
does not include spaces.

### Scope

```text
atproto
blob:application/octet-stream
blob:audio/aac
blob:audio/aiff
blob:audio/mp4
blob:audio/flac
blob:audio/mpeg
blob:audio/ogg
blob:audio/wav
blob:audio/webm
blob:audio/x-ms-wma
space:sh.diffuse.output.library?authority=self&skey=self
  &action=read&action=create&action=update&action=delete
  &manage=create&manage=update
  &collection=… (library collections except setting + keyring + hidden + epoch)
space:sh.diffuse.output.library?authority=*&skey=self
  &action=read&action=create&action=update&action=delete
  &collection=… (library collections except setting + keyring + hidden)
space:sh.diffuse.output.settings?authority=self&skey=self
  &action=read&action=create&action=update&action=delete
  &manage=create&manage=update
  &collection=sh.diffuse.output.setting
  &collection=sh.diffuse.output.keyring
```

All three permission strings are **declared verbatim** in the client metadata and
requested verbatim by `spaceScope()`:

- Every session requests both library strings (`authority=self` with
  management + epoch, and `authority=*`) plus the settings `authority=self`
  string. `read` (not `read_self`) is required so members can read other
  writers' repos in a shared library. The wildcard library permission lets a
  new device open a shared Space the account already belongs to; the space
  host's member list still decides what the account can actually reach. The
  settings permission always targets the member's own Space, and its keyring
  carries the shared Space pointer used to reattach a device without an invite.
- The library permissions **do not** include `sh.diffuse.output.setting`; that
  collection belongs only to the settings permission.

Authorization servers do **not** necessarily treat a specific `authority=self`
request as covered by a declared `authority=*`. A single wildcard permission was
rejected with `invalid_scope`, which is why both exact strings are declared.

### Client metadata

Add `src/components/output/raw/atproto-spaces/oauth-client-metadata.json` with a
**stable public URL** as its `client_id`, e.g.:

```json
{
  "client_id": "https://diffuse.sh/latest/components/output/raw/atproto-spaces/oauth-client-metadata.json",
  "client_name": "Diffuse",
  "client_uri": "https://diffuse.sh",
  "redirect_uris": ["https://diffuse.sh/oauth/callback"],
  "scope": "<SPACES_SCOPE generated by oauth.js: personal library + shared library + settings Space permissions>",
  "grant_types": ["authorization_code", "refresh_token"],
  "response_types": ["code"],
  "token_endpoint_auth_method": "none",
  "application_type": "web",
  "dpop_bound_access_tokens": true
}
```

Follow the `atproto-publish` precedent: the URL is part of users' OAuth
sessions, so **never move or rename the file** once shipped.

### Shared OAuth library

`@atcute/oauth-browser-client` keeps its database and client id in module
globals, and the codebase serialises access with
`~/oauth/lock.js` (`withOAuthContext`). Do not configure it ad hoc.

`src/oauth/atproto.js` is the shared publish client. The Spaces output has its
own module at `src/components/output/raw/atproto-spaces/oauth.js`, built on the
same `withOAuthContext` lock and parameterised by:

- `owner` / `clientKey` (`diffuse/output/raw/atproto-spaces`)
- `storageKey` (`diffuse/output/raw/atproto-spaces/did`)
- `storageName` (`diffuse/output/raw/atproto-spaces/atcute/oauth`)
- `scope` (above)
- `clientId` (metadata URL, or the localhost inline client id in dev)

It lives next to the output because only this element uses it. The spaces output
and the publish supplement can be signed in independently, with separate
least-privilege grants.

A future consolidation into one client with a superset scope is possible, but it
would force every existing user to re-consent. Keep them separate for now.

## Read and write flow

All calls target the user's own PDS and use the OAuth session. For a personal
space there is no credential exchange, no MAC, and no cross-PDS sync.

### First run / reconnect

1. Restore or finalize the OAuth session.
2. Probe `com.atproto.space.getSpace`; on `SpaceNotFound`, call
   `com.atproto.space.createSpace` with the personal policy. Treat
   `SpaceAlreadyExists` as success. An existing space then costs a read rather
   than a failed write on every page load.
3. Set `space = at:space/{did}/sh.diffuse.output.library/self`, `ready = true`.
4. Read the keyring. If absent, `encryption = disabled`; if present,
   `encryption = locked` until the user unlocks.
5. Collection reads proceed lazily. The configurator's local-first wrapper
   serves its IndexedDB copy; the raw output's reads while locked return an
   error and the UI shows the unlock prompt.

If the PDS answers `MethodNotImplemented`, `UnsupportedPolicy`, a 404 for the
namespace, or another "spaces unsupported" error, set `problem` and keep
`ready = false`. The user can select a different output.

### Reading a collection

The raw output's read (the local-first wrapper calls this from its `reload()`):

```text
records = []
cursor = undefined
do:
  page = com.atproto.space.listRecords({
    space, repo: did, collection, limit: 1000, cursor
  })
  records.push(...page.records)
  cursor = page.cursor
while cursor

snapshot[collection] = Map(rkey -> cid)   // from page.records
return records.map(r => r.value)
```

- `listRecords` returns `{ collection, rkey, cid, value }` entries. The `cid`
  is the change detector for the next save.
- Paginate until there is no cursor.
- An empty collection and a not-yet-created space both yield `[]`.
- For bundled collections, `listRecords` returns bundle records. Fetch each
  `data` blob with `com.atproto.space.getBlob`, CBOR-decode it, decrypt fields if
  needed, and flatten the items. The snapshot is keyed by bundle rkey, not item
  id.

### Local copy

`src/components/transformer/output/raw/atproto-spaces-sync/` wraps the raw
output before it reaches the configurator:

- Reads come from a local `dop-indexed-db` copy (namespace `atproto-spaces`).
  The library opens from IndexedDB and refreshes from the Space in the
  background.
- When the Space is `ready` and unlocked, `reload()` lists the remote
  collections and union-merges them by record `id`; `updatedAt` breaks ties.
  Deletes are held as tombstones so a pull cannot resurrect them.
- Saves update the local copy first and push to the Space afterward. A failed
  push leaves the dirty flag set and is retried on the next ready, unlock, or
  save.
- The cache is scoped to the signed-in DID and Space. Switching accounts or
  joining a different Space clears it before the first merge, so one library's
  records cannot be pushed into another.
- `settings` is not part of the library cache. It has its own private
  per-account settings Space and settings DEK; the per-DID local store is its
  offline cache. Settings sync across the account's devices even while the
  library is shared, and never use the library group key.
- The wrapper always reports `ready`, like the DASL/S3 output, so an offline or
  locked Space still reads from the local copy. The raw element's encryption
  signals drive the unlock UI. The cache is local plaintext, like the Local
  output; the records in the Space keep their field encryption.

### Writing a collection

`OutputManager.save()` receives the **whole** collection. Do not blindly
replace the space; diff against the snapshot so another device's writes are not
resurrected or deleted:

1. Ensure the snapshot is loaded (read once if this is the first save).
2. Filter ephemeral records.
3. Normalize `$type`, derive rkeys, and compute a content hash or CID for each
   desired record.
4. `create`/`update` every desired rkey whose CID differs from the snapshot.
5. `delete` every snapshot rkey that is absent from the desired set.
6. Apply the writes in batches with `com.atproto.space.applyWrites` when
   available, falling back to individual `putRecord`/`deleteRecord` calls.
7. Replace the snapshot only after the writes succeed.

```text
desired = Map<rkey, { record, cid }>
for value in values:
  if shouldSkip(value): continue
  record = { ...value, $type: collection }
  desired.set(recordKey(value.id), { record, cid: cidOf(record) })

writes = []
for (rkey, { record, cid }) in desired:
  if snapshot.get(rkey) === cid: continue
  writes.push(snapshot.has(rkey) ? update(...) : create(...))
for rkey in snapshot:
  if !desired.has(rkey): writes.push(delete(...))

applyWritesInBatches(space, did, writes)
snapshot = desired.cids
```

Notes:

- **Only delete what this element has seen.** Diffing against the loaded
  snapshot means records another client added after our read are left alone.
  Deleting every space record not in the current array would be destructive in
  a space any app can write.
- **Last write wins per record.** Two devices editing the same record both
  `putRecord`; the later write wins. Records are small and independent, so this
  is acceptable. If stronger semantics are needed, use `swapRecord` with the
  snapshot CID for optimistic concurrency and surface a conflict.
- **Hash/CID.** The PDS validates records and returns a CID on write; the
  listing returns a CID per record. Use the CID when available. If computing a
  CID client-side is inconvenient, a stable SHA-256 over the canonical
  (DAG-CBOR or sorted-JSON) record is an acceptable local change detector.
- **Batching.** `applyWrites` limits vary by PDS; start with a conservative
  batch (e.g. 50 writes), and on `InvalidRequest` reduce or fall back to
  per-record calls. The operation must remain retryable and idempotent.
- **On failure**, keep the old snapshot so a retry recomputes the same diff.
  Do not partially update the snapshot.

### Bundled collections

Tracks and playlist items use the same snapshot/diff idea, but the unit is a
bundle:

1. Group the collection by URI scheme (tracks) or playlist (playlist items).
2. Hash the plaintext items in each bundle.
3. If the bundle is unchanged — and already encrypted when encryption is on —
   skip it.
4. Otherwise CBOR-encode the bundle (encrypting `tracks.uri` when encryption is
   on), upload the blob with `com.atproto.repo.uploadBlob`, and `putRecord` the
   `trackBundle` / `playlistItemBundle` record with `data: blob`.
5. Delete bundle records that are no longer present.

This keeps a 10k-track initial sync to a handful of record writes instead of
10k. The cost is that changing one item re-uploads that bundle's blob; for a
personal library that is the right trade, and it is much gentler on PDS rate
limits than per-item writes.

**Do not add per-item records for tracks/playlist items as a fallback.** If a
PDS rejects a large blob, split the bundle by scheme/playlist more finely rather
than reverting to thousands of record writes.

### Audio files

Files uploaded by the File Manager are stored as plaintext PDS blobs plus one
`sh.diffuse.output.audioFile` record per file in the library Space:

1. Upload the audio bytes with `com.atproto.repo.uploadBlob`, using the audio
   MIME type as the blob content type.
2. `putRecord` the `audioFile` record at the blob CID as rkey, with `name`,
   `mimeType`, `size` and the blob reference.

The output element exposes `uploadAudioFile`, `listAudioFiles`,
`getAudioFileRecord`, `getAudioFileURL` and `deleteAudioFile` for the
main-thread uploader/input elements. Playback resolves the record by rkey and
returns a generic same-origin service-worker proxy URL (`__diffuse/proxy`)
carrying the upstream URL and signed space-credential headers. Space blobs are served by
`com.atproto.space.getBlob`, which requires auth as the repo's account or a
space credential; the public `com.atproto.sync.getBlob` endpoint does not serve
space blobs (`BlobNotFound`). The service worker moves the signed headers from
the URL onto the upstream request and forwards `HEAD` and `Range`, so the
browser's audio element streams and seeks natively. The blob is not end-to-end
encrypted, but Space access control still applies. Metadata and artwork
extraction first attempts ranged reads through the proxy. If the PDS does not
support `Range`, extraction falls back to one streaming GET, passing the
response body to the parser as a `ReadableStream`. Deletes remove the metadata
record (the PDS garbage-collects the unreferenced blob).

Track/file URIs use the official SpaceRecordUri format:

```text
at:space/<spaceDid>/<spaceType>/<skey>/<repo>/sh.diffuse.output.audioFile/<rkey>
```

The input/source URI uses the official SpaceRef format:

```text
at:space/<spaceDid>/<spaceType>/<skey>
```

In a shared library, `listAudioFiles` reads every writer's repo through the
Space reader and tags each record with its owning `repo`, so members see each
other's uploads. Members can resolve each other's audio files: the input passes
the record's repo into the output element, which reads the metadata record from
that member's repo through the Space reader (space credential) and signs
headers for that member's repo. The proxy requests the blob from that member's
PDS. Deleting another member's file hides it from this account's view with a
suppression record keyed like its track entry (see [Deleting records you don't
own](#deleting-records-you-dont-own)); restoring it re-lists the source.

### Settings and scrobbler sessions

The scrobbler components persist third-party session values through
`src/components/supplement/session.js` as ordinary
`sh.diffuse.output.setting` records in the private settings Space:

| Setting key | Contains |
| --- | --- |
| `diffuse/supplement/last.fm/session` | Last.fm session key |
| `diffuse/supplement/listenbrainz/session` | ListenBrainz user token |
| `diffuse/supplement/rocksky/session`, `.../reauth` | Rocksky DID/session marker |
| `diffuse/supplement/teal.fm/session`, `.../reauth` | teal.fm DID/session marker |

These records live in the account's **private settings Space**, encrypted with
its own settings DEK rather than the library epoch key. The setting key stays
visible as metadata (it names the service), but the `value` is sealed. The same
settings Space is used regardless of which library the account is using, so the
settings sync across the account's devices even while a library is shared, and
other members cannot access the Space.

The per-DID local store is the offline cache and the first write. When the
settings Space is online and its keyring is unlocked, local changes are written
through and the Space copy refreshes the cache when there are no pending local
changes. Writes made while offline or locked set a dirty flag and are retried on
reconnect, settings unlock, or the next settings read.

When encryption is **off**, the `setting.value` is plaintext and the PDS operator
can read the token. If you plan to sync scrobbler sessions, enable encryption.
The UI should say this next to the encryption toggle or in the scrobbler setup.

If even the service name is sensitive, the whole-record profile is the later
option; v1 deliberately keeps the key readable so the app can find the session.

## Encryption and secrets

### Do we need encryption?

**For the library data: mandatory.** Spaces provide access control, not
confidentiality: the PDS and the space host can read plaintext. Encryption is
always on and cannot be turned off. V1 encryption is field-level
(`tracks.uri`), not whole-record.

**For third-party credentials in `settings`:** they live in the private settings
Space and are encrypted with its own DEK, not the library epoch/group key. The
PDS or settings Space host sees the ciphertext and the setting key (the service
name), but not the token. Library members cannot read the settings Space at all.

Encryption is **device-key-first**: a random non-extractable device key in
IndexedDB wraps the data key, so a page load unlocks with no prompt. A 256-bit
recovery code is the portability path to a new device, and passkeys are an
optional extra unlock method rather than the primary one. The implementation
uses `src/common/passkey.js` (optional passkeys) and the output's `crypto.js`,
and follows the field-encryption key separation in `specs/record-sync/SPEC.md`.

### Recommended encryption UX

The friction target is **zero prompts in everyday use**. A device key wraps the
DEK locally and unlocks automatically on reload; the recovery code is shown once
when encryption is enabled and is the only thing the user has to save. Do **not**
derive the data key directly from any credential: always wrap a random DEK, so
new devices, recovery, and optional passkeys can all be added later without
re-encrypting the library.

#### Key hierarchy

```text
device key (IndexedDB, non-extractable) ──AES-GCM wrap──> DEK   (device-local)
passkey PRF ──HKDF-SHA256──> KEK ──AEAD wrap──> DEK             (optional, local)
recovery code ──Argon2id───> KEK ──AEAD wrap──> DEK             (keyring)
passphrase ──Argon2id/PBKDF2──> KEK ──AEAD wrap──> DEK          (keyring)
                                                  │
                                                  └──AEAD──> record fields
                                                              (or whole records)
```

- **DEK**: a random 256-bit data encryption key, generated once per library.
- **Device key**: a non-extractable 256-bit AES-GCM `CryptoKey` in IndexedDB. It
  wraps every epoch key for this device, which is what makes reloads prompt-free.
  It never leaves the browser and stays symmetric, so the PQ posture holds.
- **KEK**: a 256-bit key-encryption key derived from a passkey PRF output,
  recovery code, or passphrase. Never stored.
- **wrappedDek**: `nonce || AEAD(KEK, DEK)`, stored in the keyring. The AEAD
  authenticates the wrapped key; binding it to the entry (kind, credential id,
  version) with AAD is a follow-up.
- The DEK is kept in memory for the unlocked session; the device key is what
  restores it after a reload, so there is no user-visible unlock step.
- The library is encrypted with the DEK, either directly or via a field key
  derived from it with domain separation (see `specs/record-sync/SPEC.md`).
- The default path is **symmetric-only for confidentiality**; see
  [Post-quantum posture](#post-quantum-posture).

#### Keyring record

The keyring is a normal, **unencrypted** record at `sh.diffuse.output.keyring`
with rkey `self`. It must be readable before the DEK is unlocked. It contains
only wrapped keys and public KDF parameters, so it is safe to store in the
space (the PDS learns that encryption is on and which credential ids exist, but
not the DEK). In convenience mode (the default) it also holds passkey wraps so
a synced passkey works on a new device immediately. In PQ-strict mode it holds
only the recovery/passphrase wraps; passkey wraps live in local device storage.

```json
{
  "lexicon": 1,
  "id": "sh.diffuse.output.keyring",
  "defs": {
    "main": {
      "type": "record",
      "key": "literal:self",
      "record": {
        "type": "object",
        "required": ["v", "prfSalt", "entries"],
        "properties": {
          "v": {
            "type": "integer",
            "minimum": 1,
            "maximum": 2,
            "description": "2 adds epoch metadata; 1 is treated as one implicit epoch"
          },
          "mode": {
            "type": "string",
            "enum": ["pq-strict", "convenience"],
            "default": "convenience",
            "description": "convenience stores passkey wraps in the space keyring so synced passkeys work on new devices; pq-strict keeps them device-local"
          },
          "prfSalt": {
            "type": "string",
            "description": "base64url; the PRF eval input shared by all passkey entries"
          },
          "state": {
            "type": "string",
            "enum": ["migrating", "active"],
            "default": "active",
            "description": "migrating while existing records are being encrypted"
          },
          "migratedAt": { "type": "string", "format": "datetime" },
          "currentEpoch": {
            "type": "string",
            "description": "id of the epoch whose entries are in `entries`; absent means the legacy epoch"
          },
          "entries": {
            "type": "array",
            "items": { "type": "ref", "ref": "#entry" }
          },
          "history": {
            "type": "array",
            "items": { "type": "ref", "ref": "#epoch" },
            "description": "wrapped keys for superseded epochs"
          }
        }
      }
    },
    "epoch": {
      "type": "object",
      "required": ["id", "entries"],
      "properties": {
        "id": { "type": "string" },
        "entries": {
          "type": "array",
          "items": { "type": "ref", "ref": "#entry" }
        }
      }
    },
    "entry": {
      "type": "object",
      "required": ["kind", "wrappedDek", "alg", "kdf", "createdAt"],
      "properties": {
        "kind": {
          "type": "string",
          "enum": ["passkey", "recovery", "passphrase"]
        },
        "credentialId": {
          "type": "string",
          "description": "base64url; passkey entries only"
        },
        "wrappedDek": {
          "type": "string",
          "description": "base64url; nonce || ciphertext"
        },
        "alg": {
          "type": "string",
          "enum": ["xchacha20poly1305", "aes-256-gcm"]
        },
        "kdf": {
          "type": "string",
          "enum": ["hkdf-sha256", "argon2id", "pbkdf2-sha256"]
        },
        "salt": {
          "type": "string",
          "description": "base64url; recovery/passphrase entries"
        },
        "iterations": { "type": "integer", "description": "PBKDF2 only" },
        "memory": { "type": "integer", "description": "Argon2id memory in KiB" },
        "time": { "type": "integer", "description": "Argon2id iterations" },
        "label": { "type": "string" },
        "createdAt": { "type": "string", "format": "datetime" }
      }
    }
  }
}
```

Use one `prfSalt` for the whole keyring. The PRF input must be known before the
passkey prompt, and the app does not know which credential the platform will
choose. A shared salt lets any enrolled passkey be tried in one prompt; each
credential still produces a different PRF output, so each has a different KEK.
A per-library salt also separates this library's keys from other apps that use
the same passkey. Generate a random `prfSalt` even for a passphrase-only keyring,
so adding a passkey later does not require rewriting the keyring.

The current epoch's wrapped keys are in `entries`; superseded epochs are in
`history`. A v1 keyring has neither `currentEpoch` nor `history`, and is read as
a single epoch named `v1`. This shape is deliberately downgrade-safe: an older
client that only knows `entries` can still unlock the current library and only
loses access to records written under other epochs.

Encrypted fields carry the epoch id in the envelope
(`space-encrypted://e3.<base64url>`); envelopes without an epoch segment belong
to `v1`. A read picks the key per record instead of assuming one key for the
whole library.

A newly enabled personal library writes `v: 2` with `currentEpoch: "v1"` and
keeps writing untagged envelopes, so older clients can still read it. Epoch
tagging begins with the first stop-sharing rotation.

**Device + recovery + passkey (default).** Every enable generates a
non-extractable device key in IndexedDB and wraps each epoch key with it;
reloads unlock with no prompt. The space keyring contains the `recovery` entry
(and optional `passphrase` entries), plus any `passkey` entries added while in
**convenience** mode (the default), so a synced passkey works on a new device
immediately. **PQ-strict mode** remains supported by the format: it keeps
passkey wraps device-local, so a new device needs the recovery code once and
then enrols its own device key. Existing PQ-strict keyrings are migrated to
convenience mode on their next unlock, copying any device-local passkey entries
into the space keyring.

#### Enable flow (one action)

1. Encryption is enabled automatically for a personal library, and at share
   time for a shared one.
2. Explain the trade-off in one sentence: the recovery code is the only way to
   read the library on a new device, and losing both the code and every device
   means the library cannot be recovered.
3. Generate the library DEK. Create a non-extractable device key and wrap the
   DEK with it in IndexedDB. This is the prompt-free path and requires no
   WebAuthn support.
4. Generate a recovery code, wrap the same DEK with it, and write the
   `recovery` entry to the library keyring.
5. Create the private settings Space and its own settings DEK, wrapped by the
   library recovery KEK (same salt and iterations) and this device key. There
   is no separate settings recovery code; the one code opens both keyrings.
   Settings are encrypted from creation; there is no plaintext settings
   migration.
6. Show the recovery code once. Require an explicit "I saved it" acknowledgement
   and offer a download/copy action.
7. Encrypt existing `tracks.uri` in the background with progress. New writes are
   encrypted immediately.
8. Mark migration complete in the keyring only after every record is converted.
   The `space-encrypted://` field marker makes an interrupted migration safe to
   resume and lets readers handle a mixed state.

#### Unlock flow (new device or after lock)

1. Read the keyring (it is unencrypted).
2. Default button: **Use passkey**. Call `navigator.credentials.get` with the
   keyring's `prfSalt`, `userVerification: "required"`, and no
   `allowCredentials` so the platform offers discoverable passkeys. In
   convenience mode (the default) this works on a new device with a synced
   passkey; in PQ-strict mode a new device starts with the recovery code and
   then enrols a local passkey. Optionally use conditional mediation
   (`mediation: "conditional"`) so the platform shows passkeys in the browser's
   autofill UI, but keep a visible button as the fallback.
3. Match the returned credential id to a keyring entry or a local (PQ-strict)
   entry. If found, derive the KEK, unwrap the DEK, and keep it in memory for the
   session.
4. If the user chooses a passkey that is not enrolled for this library, say so
   and offer the recovery code. Do not silently derive a different key.
5. Secondary button: **Use recovery code** (and, if offered, **Use
   passphrase**). Derive the KEK from the code/passphrase, unwrap the DEK, and
   enrol this device's passkey by wrapping the same DEK. In convenience mode
   (the default) the entry is added to the space keyring; in PQ-strict mode it
   is stored locally.
6. Keep the DEK in memory for this session. The non-extractable device key also
   wraps it in IndexedDB, so a normal reload unlocks without a prompt; `lock()`
   drops the in-memory copy.
7. The private settings Space has its own keyring and settings DEK, but its
   recovery entry mirrors the library recovery entry. A recovery-code or passkey
   unlock of the library therefore opens settings too; there is no separate
   settings code. If a device unlocked the library with its device key and has
   no settings device wrap (or the settings wrap predates the one-code rule),
   the connect UI asks for the **library recovery code**. Settings remain
   readable/writable from the local store until that keyring is unlocked.

#### Adding a passkey / second device

- **Synced platform passkey** (iCloud Keychain, Google Password Manager,
  Windows Hello): in convenience mode the existing keyring entry just works on
  the new device. In PQ-strict mode the passkey wrap is local, so the new device
  uses the recovery code once and then enrols a local passkey.
- **Hardware key or a different platform**: unlock with the recovery code or an
  existing passkey, then choose **Add a passkey on this device**. This creates a
  new passkey and wraps the already-unlocked DEK with it. In convenience mode
  the keyring gains an entry; in PQ-strict mode the entry stays local to the
  device. The data is not re-encrypted.
- This is the main convenience win of the DEK/keyring model over deriving the
  key directly from one passkey.

#### Recovery and locking

- A recovery code is **256 bits** encoded as base32 and grouped for readability
  (52+ characters, or a 24-word mnemonic). 256 bits leaves ~128-bit security
  under Grover; a 128-bit code would leave only ~64 bits. Derive its KEK with
  Argon2id (preferred) or PBKDF2-SHA256 with the existing 600,000-iteration
  floor. Store only the salt and parameters in the recovery entry.
- Recovery rotates by re-wrapping the DEK; no data re-encryption. Removing a lost
  passkey means deleting its keyring entry (or its local entry in PQ-strict
  mode).
- **Key lifetime**: the raw DEK is kept in memory for the unlocked session. The
  device key wraps it in IndexedDB, so a page load unlocks automatically. The
  element still exposes `lock()` to drop the in-memory key, but the UI does not
  surface it: with a device key, locking is a page-local hide rather than a
  security boundary. A new device (or one whose IndexedDB was cleared) needs the
  recovery code once, then enrols its own device key.
- Unlocking with a passkey or recovery code also **enrols the current device**:
  every unlocked epoch is wrapped with the device key, so the next load is
  prompt-free. Existing passkey-only libraries are migrated this way on their
  next unlock.
- `ready` stays true while connected. `encryption` distinguishes `disabled`,
  `locked`, `unlocking`, `unlocked`, and `migrating`; the UI uses it to show the
  unlock/progress prompt. `collection()` returns `{ state: "error" }` while
  locked, so a locked library is not mistaken for an empty one.

#### What gets encrypted

There are two profiles; the UX is the same.

| Profile | What is hidden | What leaks | Cost |
| --- | --- | --- | --- |
| **Field-level** (implemented) | Sensitive values `tracks.uri` in the library Space, and `settings.value` in the private settings Space using its own DEK, all with the `space-encrypted://` AES-256-GCM string envelope | Record ids, timestamps, field names, titles/artists and other plaintext fields; the setting key/service name | Cheap, preserves per-record merge and indexing |
| **Whole-record** | The entire record content, via an encrypted wrapper record or an encrypted collection bundle | Record ids/rkeys, timestamps, sizes, which collection changed | Expensive for large libraries; no server-side indexing/merge |

Start with field-level encryption of `tracks.uri` and the settings Space's
`settings.value`. It fixes the concrete leak (local file paths and third-party
tokens) without changing the record lexicons or the diff/merge model. The
settings Space is private and independently keyed, so the library epoch/group
key cannot decrypt it. If the threat model includes hiding titles, artists,
timestamps, or the service names from the PDS, add a whole-record profile later.
Do not describe field-level encryption as end-to-end confidentiality for the
whole library.

#### Shared libraries and epochs (2a)

**Implementation status:** the epoch layer is implemented in `epochs.js` and
`crypto.js`: v2 keyrings, epoch-tagged envelopes, per-epoch unlock, wrapping a
newly added passkey for every epoch, invite-secret wrapping, member-set hashing,
and manifest construction. The cross-PDS protocol layer is implemented in
`credentials.js` (P-256 did:key, RFC 9421 request signatures) and `reader.js`
(delegation token exchange, `listWriters`/`listRecords`/`getBlob` with a
credential). The app wiring is implemented too: membership RPCs and UI, the
multi-repo merge/write-routing model, and a separate private settings Space that
keeps settings out of every shared library. Epoch manifests are not written or
read at runtime yet.

Membership and encryption are separate systems. The Space decides who can fetch
records; the keyring decides who can read them. A memberspace whose content is
not encrypted is readable by the authority and the space host, so "private"
only means "not public". Revocation removes access to future records; it cannot
recall what a member already decrypted.

The model is one **epoch key** per sharing generation:

```text
epoch N key ──wrapped──> member A passkey/recovery KEK   (A's own keyring)
            ──wrapped──> member B passkey/recovery KEK   (B's own keyring)
            └── AEAD ──> fields and bundle blobs
```

- The **shared space holds encrypted records** (and, once runtime manifest
  writing lands, an epoch manifest). It never holds the epoch key or anyone's
  wrapped copy.
- **Each member's wraps live in their own repo's keyring** (the same
  `sh.diffuse.output.keyring` record), or local device storage in PQ-strict mode.
  A shared space is readable by every member, so other members can fetch that
  record: they see the wrapped keys and credential ids but cannot unwrap them.
  Moving the keyring to a private personal space is a hardening follow-up.
- Encrypted records or bundles carry the epoch id they were written with, so a
  reader knows which key to unwrap.
- New writes always use the current epoch; older records keep theirs.

Keyring shape for the member's private keyring (implemented):

```json
{
  "v": 2,
  "currentEpoch": "e7",
  "prfSalt": "…",
  "entries": [
    { "kind": "recovery", "wrappedDek": "…", "alg": "xchacha20poly1305", "kdf": "pbkdf2-sha256", "salt": "…", "iterations": 600000 }
  ],
  "history": [
    {
      "id": "v1",
      "entries": [
        { "kind": "recovery", "wrappedDek": "…", "alg": "xchacha20poly1305", "kdf": "pbkdf2-sha256", "salt": "…", "iterations": 600000 }
      ]
    }
  ]
}
```

`entries` is the current epoch, kept under the v1 field name so older clients
can still unlock the current library. Superseded epochs live in `history`. local
PQ-strict passkey entries also carry an `epoch` field, because local storage is
a flat list rather than one array per epoch. One passkey prompt unwraps every
epoch entry the credential can open, so adding a passkey wraps the new KEK
around each unlocked epoch key.

Epoch manifest, defined for the authority to write into the shared space
(`sh.diffuse.output.epoch`; the shape is implemented, but runtime writing is a
follow-up):

```json
{
  "$type": "sh.diffuse.output.epoch",
  "id": "e7",
  "previous": "e6",
  "createdAt": "…",
  "memberSetHash": "base32-sha256",
  "authority": "did:plc:…"
}
```

- There is no detached signature. Authenticity comes from the repo the record
  lives in: members must read the manifest from the authority's repo inside the
  Space and ignore member-written copies. atproto identity keys are not PQ-safe,
  so a separate signature would add another weak primitive for no gain.
- Do **not** list member DIDs in the manifest. That would leak membership when
  `publishMembers` is `false`. Publish a salted `memberSetHash` instead; each
  member verifies their inclusion from their own wrap, and the authority can
  prove a set without naming it.
- The manifest is the CAS point for rotation: make the authority the only writer
  of the current epoch id.

##### Joining

2a has no invite flow, so the owner passes the invitee a one-time link:

1. The owner generates a 256-bit invite secret and wraps the current epoch key
   to it with XChaCha20-Poly1305, binding the epoch id as AAD.
2. `putMembers` adds the invitee. The link carries the wrapped key, never the
   key itself.
3. On acceptance the invitee unwraps it and re-wraps it under their own
   passkey/recovery KEK, stored in their own keyring.
4. The invite is single-use per account: once the member's keyring contains that
   epoch, reusing the invite is rejected and the device must unlock with the
   recovery code or a passkey instead. Key rotation makes old invites useless
   for future epochs.

This stays symmetric-only, so it keeps the PQ posture. Adding member public keys
would enable a keyless flow but needs a hybrid X25519 + ML-KEM wrap; do not use
plain X25519.

A re-invite after the owner stopped sharing carries a new epoch. The member's
existing keyring keeps the old epoch in `history`, makes the new epoch current,
and stores a fresh recovery code (shown once). An invite for an epoch the member
already has is rejected as already used; it does not unlock or replace the
keyring.

##### Rotation on stop sharing

Individual removal (`removeMembers` or `read: false`) stops future access but
does not rotate, because the remaining members would have to be handed a new key
through new invite secrets. Stop sharing is the rotation point:

1. The authority creates epoch N+1 and moves epoch N's entries to `history`.
2. It generates a fresh recovery code and salt, wraps N+1 with the new KEK,
   shows the code once, and saves a device wrap for N+1. The previous recovery
   code stays in `history` for old epochs but no longer opens the current one, so
   losing it does not block the rotation: an unlocked device or passkey is
   enough.
3. Tracks are re-encrypted from N to N+1. This is what makes a later re-share
   safe: new members only receive N+1, so records left under N would otherwise
   be unreadable to them. Settings are not in the library Space and do not
   rotate; only their recovery wrap follows the new library recovery code.
4. The policy changes to `com.atproto.personalspace.policy`, so members lose
   access immediately.

Re-sharing keeps the new epoch. Add members and create new invite codes; each
invite carries N+1. A removed member keeps epoch ≤ N and can still read anything
they already synced or cached. Re-encryption closes future reads of the records
the member did not copy, but it cannot recall copies. If re-encryption is
interrupted, the keyring still lists N and the interrupted epoch in `history`
and the device keeps its wraps, so the rotation can be retried; the retry mints
and shows another new recovery code.

##### Deleting records you don't own

A member cannot delete another member's record: it lives in that member's repo,
and only their session may remove it. No policy type grants this. "Authority
deletes it" would be moderation (labels/takedowns), not a delete.

"Delete" on a foreign record therefore means **remove it from this account's
view**. The output writes one suppression record in the account's own repo
inside the space:

```json
{
  "$type": "sh.diffuse.output.hidden",
  "key": "sh.diffuse.output.facet|id:did:plc:author/facet-id",
  "collection": "sh.diffuse.output.facet",
  "repo": "did:plc:author",
  "rkey": "…",
  "label": "…",
  "createdAt": "…"
}
```

- Keyed by the item's stable identity: the namespaced `id` for records and
  playlist items, `uri` plus repo for tracks, and `repo` plus rkey for audio
  files. Track entries whose URI points at an audio file use the audio-file
  key, so hiding a file also hides its track view. The record key is a hash of
  that key, so hiding the same item twice updates one record.
- Merged reads drop foreign items whose key is suppressed. Own records are never
  suppressed.
- When a save omits a foreign item that was present in the last merged read, a
  suppression is written. If an item with the same key is saved again, its
  suppression is deleted.
- Undo is deleting the suppression: the connect facet lists them under **Hidden
  items** with a Restore button, and re-adding the item also restores it.
- Suppressions sync across the account's devices because they live in its repo,
  but they do not affect other members.

This is per-account, like muting a post. Global removal is the labels/moderation
model described under 2B.

##### Encryption is library-wide and mandatory

One epoch key decrypts the library. Shared libraries are **always encrypted**:
`enableSharing()` enables encryption first when it is off (returning the recovery
code), then changes the policy, so every invite can carry the epoch key. A member
receives the key through their invite code and wraps it for their own device and
recovery code; no prompt is involved. Sharing is **lazy**: the element calls
`enableSharing()` on the first member add or invite creation, not at connect
time, because a memberspace with no members still costs the multi-repo read path.

- It cannot be disabled. There is no plaintext fallback and no opt-out: the
  library is always encrypted. Stopping sharing rotates the key and re-encrypts
  the library; re-sharing invites members to the new epoch (see [rotation on
  stop sharing](#rotation-on-stop-sharing)).

##### Settings stay personal

`sh.diffuse.output.setting` does not live in any library Space. Every account has
its own private settings Space (`sh.diffuse.output.settings/self`) with a
personal policy and its own settings DEK/keyring. Sharing a library only changes
the library Space; members cannot access the settings Space, and the library
epoch/group key cannot decrypt settings. The settings Space is used in both
personal and shared modes, so settings sync across the account's devices even
while a library is shared. The per-DID local store is the offline cache and the
first write. The settings keyring can be unlocked with a device key, a passkey,
or the **library recovery code**: its recovery wrap mirrors the library
keyring's current recovery entry (salt and iterations), so there is no separate
settings recovery code. A library recovery-code rotation re-wraps the settings
recovery entry but does not re-encrypt settings data.

The settings keyring is created during encryption or the first join with the
same recovery entry as the library. A recovery unlock (or passkey unlock) of the
library opens settings automatically. If the automatic settings-Space setup was
denied or failed, the next recovery unlock retries it automatically with the
recovery KEK, so there is no separate setup form. The settings keyring also
stores `sharedLibrary`, the shared Space URI the account is joined to, so
another device can reattach without reusing an invite code or needing a broad
Space-listing scope.

##### Scope

A shared library needs a different grant from the personal one:

- member: `space:sh.diffuse.output.library?authority=<did>&action=read&action=create&action=update&action=delete`
- owner: the same plus `manage=update` for membership changes
- add `collection=sh.diffuse.output.epoch` for the manifests, on top of the
  library collections
- every session also requests the private settings Space permission:
  `space:sh.diffuse.output.settings?authority=self&skey=self&action=read&action=create&action=update&action=delete&manage=create&manage=update&collection=sh.diffuse.output.setting&collection=sh.diffuse.output.keyring`
- the library permission **does not** include `sh.diffuse.output.setting`
- `read_self` is not enough: records are spread across member repos
- cross-repo reads need `@atcute/space-client` and a syncer

The settings permission is declared on both the personal and shared grant, so a
joining member can create and unlock their own private settings Space. It is a
separate permission string, not a widening of the library permission; do not add
the setting collection to the library scope.

##### Failure modes

| Condition | Behaviour |
| --- | --- |
| Member has no wrap for a record's epoch | Treat the record as undecryptable, not empty; surface "locked by an old key". |
| Client sees an unknown epoch id | Fail closed; require an app update or fetch the manifest. |
| Invite link reused | Reject: AAD binds the wrap to the epoch id and the invite is single-use. |
| Member removed mid-write | The write may still land on their own PDS; readers stop serving it once membership/epoch updates. |
| Two admins rotate at once | Serialise on the authority's epoch record (CAS); discard the losing rotation. |
| Authority loses its keys | Membership and rotation stop; members keep reading the current epoch. Give the authority its own multi-device wraps. |

##### Recovery

Recovery codes recover the member's own wrap, not the group key. A member who
loses every credential needs the authority (or another member) to re-wrap the
current epoch key and hand it over through a new invite secret. There is no
group-wide escrow by default; an escrow holder can read the library.

The private settings Space has its own keyring and settings DEK, but no separate
recovery code: its recovery wrap mirrors the library recovery entry, so the
library recovery code unlocks settings too, as does a passkey enrolled through
the output. Losing the library recovery code affects both; there is no second
code to lose.

#### Post-quantum posture

The default design is **symmetric-only for confidentiality**, so it does not rely
on RSA, ECDH, or another primitive that Shor's algorithm breaks. The target is
~128-bit post-quantum security, which means 256-bit symmetric keys because
Grover halves the effective key length.

| Primitive | Use here | PQ status |
| --- | --- | --- |
| AES-256-GCM | alternative AEAD for wraps/fields | ~128-bit PQ security with a 256-bit key |
| XChaCha20-Poly1305 | preferred AEAD (192-bit nonce) | ~128-bit PQ security with a 256-bit key |
| HKDF-SHA256 | PRF/recovery output → KEK | Symmetric; SHA-256 gives ~128-bit PQ security |
| Argon2id / PBKDF2-SHA256 | recovery code / passphrase → KEK | Symmetric and quantum-resistant; use a 256-bit generated code |
| SHA-256 | hashes, AAD, HKDF | ~128-bit PQ security |
| 256-bit random DEK | data encryption | ~128-bit PQ security |
| Ed25519 / ECDSA / P-256 / X25519 / RSA | WebAuthn login, atproto identity/repo signatures | **Not PQ-safe**; never use for content-key wrapping |

Rules:

- Use 256-bit random values for the DEK, recovery code, salts, and nonces where
  applicable. A **128-bit recovery code would give only ~64-bit PQ security**;
  use 256 bits (or a 24-word mnemonic) so Grover leaves ~128 bits.
- Prefer **XChaCha20-Poly1305** for key wrapping and field encryption because its
  192-bit nonce removes nonce-reuse concerns. AES-256-GCM with a 96-bit random
  nonce is acceptable at personal-library scale; never reuse a nonce with the
  same key.
- Do **not** wrap the DEK with RSA, ECDH, or plain HPKE/X25519. If a future
  multi-device or shared-space flow needs asymmetric wrapping, use a hybrid
  **X25519 + ML-KEM-768** (or ML-KEM-768 alone) construction and keep the
  symmetric DEK as the data key. `@noble/post-quantum` is the pure-JS option
  already noted in `specs/record-sync/SPEC.md`.
- The passkey PRF is treated as a **256-bit symmetric secret**. WebAuthn PRF is
  normally implemented with a symmetric `hmac-secret` stored by the
  authenticator, which is PQ-safe. Verify this for the authenticators you
  support. **Convenience mode** (the default) stores passkey wraps in the space
  keyring so synced passkeys work on new devices; this relies on the symmetric
  PRF assumption. If an authenticator derives PRF from an asymmetric credential,
  or if you do not want to rely on that assumption, use **PQ-strict mode**: keep
  passkey-wrapped entries device-local and store only the 256-bit recovery (and
  optional high-entropy passphrase) entry in the space keyring. A new device
  then needs the recovery code once before it can enrol a local passkey. Do not
  claim PQ confidentiality from a space-stored passkey entry alone. PQ-strict
  protects the keyring in the space; a local passkey wrap is still a local
  convenience. If local device compromise is in scope, require the recovery
  code or passphrase on every unlock and do not cache a passkey wrap.
- WebAuthn, OAuth, and atproto signatures authenticate the user/account/records;
  they are not used to encrypt the library and are not PQ-safe. A quantum
  adversary could forge an authentication or record signature, but that does
  not decrypt the ciphertext. If PQ authenticity is in scope, use a hybrid
  Ed25519 + ML-DSA-65 (or SLH-DSA) signature where the platform/protocol
  supports it; atproto does not currently.
- The Spaces protocol's own HPKE/P-256 handshake and HMAC response MACs are not
  PQ-safe. They authenticate sync responses; they do not encrypt or wrap the
  library's DEK. A quantum adversary could forge or deny sync authentication,
  but not decrypt the PQ-safe content layer. Transport PQ security depends on
  the PDS/protocol adding a PQ-hybrid KEM; it is outside this output's control.
- The human passphrase fallback is the weakest link because its entropy is
  user-chosen. Argon2id slows guessing, but it is not a substitute for the
  256-bit generated recovery code when PQ confidentiality matters.

#### Reuse in this codebase

- `src/common/passkey.js`: `createPasskey`, `adoptPasskeyPrfResult`, and
  `deriveCipherKey`. The helpers now accept an optional `prfSalt` so this
  library uses a per-library PRF input; existing callers keep the fixed input.
- `src/components/output/raw/atproto-spaces/crypto.js`: the implemented DEK,
  passkey/recovery wrapping, 256-bit base32 recovery code, AES-256-GCM field
  envelope with epoch tagging, and local passkey-entry storage.
- `src/components/output/raw/atproto-spaces/epochs.js`: v1→v2 keyring
  normalization, per-epoch entries and history, invite-secret wrapping, and
  epoch manifest/member-set helpers. Used by the element for multi-epoch unlock
  and by the sharing flow for invites and stop-sharing rotation.
- `src/components/transformer/output/raw/atproto-spaces-sync/`: the
  local-first IndexedDB wrapper. It serves the cached library collections,
  union-merges with the Space on ready/unlock, and passes settings through to
  the raw output's private settings Space.
- `src/common/firkin/output-key.js`: useful prior art for non-extractable
  `CryptoKey` caching and the passphrase fallback. V1 here keeps the DEK in
  memory instead of caching it; caching is a follow-up.
- `specs/record-sync/SPEC.md`: field-encryption key separation and the rule to
  reuse stable ciphertext for unchanged values. V1 uses a simple
  `space-encrypted://` AEAD envelope; COSE with AAD binding is a future
  strengthening.

Remaining encryption follow-ups:

- If registration does not return a PRF result, immediately assert with the same
  passkey to obtain it. Some authenticators only return PRF material on
  assertion, and failing at registration would unnecessarily hide the option.
- Add the passphrase-only fallback (the `output-key.js` model).
- Optionally cache a non-extractable DEK for reload convenience.

#### Browser support and fallbacks

- **No WebAuthn required.** The default path is a non-extractable AES-GCM device
  key in IndexedDB; it works in every browser that supports WebCrypto and
  IndexedDB. PRF is only needed for the optional passkey unlock, so feature-detect
  it from `getClientExtensionResults()` before offering that button.
- A synced passkey works across devices; hardware keys do not. The recovery code
  is the portability guarantee for the library, not passkey sync.
- A synced passkey puts the platform's passkey sync service in the trust
  boundary: it holds the credential and could evaluate PRF on another device.
  If that is unacceptable, use the recovery code or a hardware key.
- The device key is origin-bound: it cannot be exported, but script on the same
  origin can use it. It protects against the PDS and other members, not against
  XSS.
- Use platform language in the UI ("Use Touch ID / Windows Hello / your phone")
  rather than asking users to understand passkeys or credentials.
- If the user loses this device, every other device, and the recovery code, the
  data is unrecoverable. Say so before enabling and again when showing the code.

#### Security notes

- Never store the PRF output or the raw DEK. Only the wrapped DEK and public KDF
  parameters go in the keyring.
- Use AEAD (XChaCha20-Poly1305 for key wrapping, AES-256-GCM for fields) with a
  fresh nonce. V1 does not bind AAD; adding COSE-style AAD
  (collection/rkey/field) is a follow-up.
- Clear the in-memory DEK on sign-out and on **Lock**. A shared-space member
  should not inherit another user's unlocked key.
- If the space becomes a memberspace, use the epoch model in
  [Shared libraries and epochs](#shared-libraries-and-epochs-2a): wrapped epoch
  keys per member in each member's own keyring, rotation on removal, and
  settings kept out of the shared space.

## SDK choice

### What is available

| Package | Role |
| --- | --- |
| `@atcute/atproto` v5 | Generated `com.atproto.*` lexicons, including the space lexicons. |
| `@atcute/client` v6 | Generic XRPC client. Works for own-repo space CRUD. |
| `@atcute/space` v0.1 | **Low-level primitives**: LtHash, STAR archives, HPKE/MACs, space tokens, credentials, checkpoints. Not a record CRUD client. |
| `@atcute/space-client` v0.1 | Cross-PDS reader/syncer, credential resolver, notification verification. Needed only for shared spaces/other writers. |
| `@atproto/lex` + `@atproto/lex-space` v0.1 | Official high-level `SpaceClient` (create/open/put/get/list) plus a separate lex/OAuth stack. Node >= 22. |

### Recommendation

**Use atcute.** For v1's personal space, the only thing needed is
`@atcute/client` plus the space lexicons from `@atcute/atproto` v5:

- The repo already uses atcute for OAuth (`@atcute/oauth-browser-client`),
  identity resolution, CBOR/CID, and the generic client.
- It avoids a second OAuth client, a second session store, and a second identity
  resolver. The official `SpaceClient` expects an `@atproto/lex` agent; bridging
  the existing atcute session to it is extra work.
- `@atcute/space-client` is there when phase 2 needs cross-PDS sync.

The current `@atcute/space-client@0.1` requires `@atcute/atproto@^5`,
`@atcute/client@^6`, `@atcute/lexicons@^3`, and
`@atcute/identity-resolver@^3`, i.e. the major upgrade listed under
[Toolchain prerequisite](#toolchain-prerequisite). Rather than force that
upgrade for phase 2, the repo implements the needed surface directly in
`credentials.js` and `reader.js`: P-256 did:key credentials, RFC 9421 request
signatures, the delegation-token exchange, and signed `listWriters` /
`listRecords` / `getBlob` calls. Re-evaluate swapping in `space-client` when
the rest of the stack moves to atcute v5/v6.

The linked `@atcute/space` package is **not** a replacement for a client. It is
the crypto/codec layer that `@atcute/space-client` and a PDS/syncer use. Don't
build record CRUD directly on it.

The official SDK is the better choice if you were starting from scratch, want a
turnkey high-level `SpaceClient`, or need a Node-side syncer. It is the
reference implementation and is maintained by Bluesky. For this browser app,
the cost of running both stacks outweighs the convenience.

### Toolchain prerequisite

v1 does not require an atcute major upgrade. The generic `@atcute/client` can
call `com.atproto.space.*` by method string, the same way the existing AT
Protocol code calls `com.atproto.repo.*`. The space type lexicon lives in
`lexicons/space/`, outside the `gen:defs:types` glob, so the current lex-cli
does not need to understand `type: "space"`.

A later upgrade to the typed space lexicons is optional:

```text
@atcute/atproto              ^4.0.4  -> ^5.0.0
@atcute/client               ^5.1.1  -> ^6.0.0
@atcute/identity-resolver    ^2.0.1  -> ^3.0.0
@atcute/lexicons             ^2.1.1  -> ^3.0.0
@atcute/oauth-browser-client ^5.1.0  -> ^6.0.0
```

That is a coordinated major upgrade, not an additive dependency. **Status:** this
upgrade has been applied — the repo now pins `@atcute/atproto ^5.0.0`,
`@atcute/client ^6.0.0`, `@atcute/identity-resolver ^3.0.1`,
`@atcute/lexicons ^3.0.0`, `@atcute/oauth-browser-client ^6.0.1`, and
`@atcute/lex-cli ^4.0.0`. When upgrading further, verify `Client`,
`OAuthUserAgent`, `configureOAuth`, `createAuthorizationUrl`, and the identity
resolver APIs against `src/common/atproto.js`, `src/oauth/atproto.js`,
`src/components/output/raw/atproto-spaces/oauth.js`, and the Rocksky/teal.fm
OAuth modules. Pin exact versions while Spaces is beta.

If the upgrade proves too disruptive, the fallback is to isolate the official
`@atproto/lex-space` client behind an adapter module with its own OAuth session.
Do not mix the two clients inside one output.

## Error handling and feature detection

| Condition | Behaviour |
| --- | --- |
| No session / signed out | `ready = false`; `collection()` stays loading. UI offers `login(handle)`. |
| Session restored offline | `ready = false`; reads/saves fail with a clear error. |
| PDS lacks Spaces (`MethodNotImplemented`, `UnsupportedPolicy`, 404) | `problem = { kind: "config", message: "This PDS does not support AT Protocol Spaces yet." }`; keep `ready = false`. |
| Library encrypted and locked | `ready` stays true (connected); `encryption = locked`; `collection()` returns `error`; the UI shows the unlock prompt. |
| Encryption migration in progress | `ready` stays true; `encryption = migrating` with progress; writes are encrypted; the UI shows progress. |
| `SpaceAlreadyExists` on create | Continue with the deterministic URI. |
| `SpaceNotFound` on read | Create the space, then return `[]`. |
| `NotAuthorized` / scope missing | Set `problem`; prompt the user to sign in again (the grant is stale). |
| `RepoNotFound` / `RecordNotFound` | Normal empty state. |
| 429 / 5xx / network | Retry with backoff; do not drop the snapshot. |
| Record too large / validation error | Surface the error with the collection and rkey; do not silently drop data. |

Do not infer membership or space existence from an error name alone; the
protocol deliberately returns `SpaceNotFound` in place of some authorization
failures.

## Broadcast and namespace

- Extend `BroadcastedOutputElement`; call `replicateSavedData` so tabs in the
  same `group` replicate saves. Only the leader writes to the Space; followers
  update their signals.
- Encryption state is per tab: the DEK is in memory, so each tab unlocks
  separately. A locked follower can still replicate a save to the leader; the
  leader encrypts if it is unlocked.
- The `namespace` attribute is unsupported in v1. Explain this in the element
  docs. The output orchestrator's default local output still uses a namespace;
  the Spaces output ignores it rather than silently mixing namespaces in one
  space.

## Testing

- **Unit**
  - `recordKey()`: valid ids pass through, invalid ids hash stably.
  - `$type` normalization and ephemeral filtering. Scrobbler session settings
    are durable and must survive a round-trip.
  - Diff: create, update, delete, no-op, and "another device added a record"
    (must not delete it).
  - Batch splitting and retry/idempotency.
  - Bundle grouping by playlist/scheme, bundle hash stability, and blob CID
    extraction.
  - Pagination in `listRecords`.
- **Encryption**
  - Wrap/unwrap a DEK with a fixed test KEK.
  - Tampering with a wrapped DEK fails XChaCha20-Poly1305 authentication.
  - Recovery code derives the same DEK as the passkey entry.
  - Base32 recovery code round-trips through normalization.
  - Field encryption/decryption round-trips; ciphertext has the
    `space-encrypted://` prefix.
  - Lock clears the in-memory key; unlock restores it; sign-out clears it.
  - An interrupted migration resumes and reads a mixed plaintext/ciphertext
    state.
  - Adding a passkey wraps the existing DEK without rewriting records.
- **Integration (mock XRPC)**
  - First run creates the space, second run treats `SpaceAlreadyExists` as
    success.
  - Save → read round-trip for all five collections.
  - Tracks/playlist items round-trip through one bundle blob per group.
  - Enable encryption → migrate → unlock with a device key, then with the
    recovery code on a fresh profile.
  - A second device's changes survive a save from the first device.
  - Unsupported-PDS errors set `ready = false`.
- **Manual (beta PDS)**
  - First-run space creation, reload/restore, second device, revoke session,
    offline, and delete the space from another client.
- **Type/build**
  - `deno check src`, `deno check specs`, `deno task build`.
  - Browser integration tests only where Chromium is available.

## Rollout

1. Add the space type lexicon and keyring lexicon (separate change). An atcute
   major upgrade is optional; v1 uses string XRPC calls.
2. Wire the implemented element as an output option, not the default.
3. Label it "AT Protocol (beta)" and show a short warning that Spaces are in
   public beta.
4. Ship it as an option, not the default.
5. Scrobbler sessions sync as settings. Surface the trade-off in the UI: their
   `value` is plaintext to the PDS unless encryption is enabled.
6. Encryption is implemented: keyring + PRF passkey + 256-bit recovery code,
   convenience mode by default (PQ-strict still supported and migrated),
   field-level `tracks.uri`/`settings.value`, bundle blobs for tracks/playlist
   items. Follow-ups: passphrase fallback, DEK caching, whole-record profile.

## Open questions

- Does the reference PDS accept `createSpace` with an explicit `skey: "self"`
  for a `literal:self` type, and return the deterministic URI? What exact error
  does a second call return?
- Does the PDS require resolving the custom `sh.diffuse.output.library` space
  type at `createSpace`? If so, where must the type lexicon be hosted? The v1
  element passes `skey` and explicit OAuth collections so it does not depend on
  resolution, but the host may still check the type.
- Does the OAuth authorization server accept `manage=create` with explicit
  `collection` parameters for a custom space type without resolving its type
  declaration?
- What is the `applyWrites` batch limit for space writes in the beta PDS?
- Does `listSpaces` add enough value over the deterministic URI + `createSpace`
  path to justify the extra call?
- Should large facet payloads move to blobs (requires a lexicon change) or is
  the PDS record-size limit acceptable for real facets?
- Do we need per-record `swapRecord` CAS, or is last-write-wins acceptable for
  tracks/settings?
- Do we eventually consolidate the spaces and publish OAuth clients into one
  consent, or keep least-privilege separate grants?
- Should a whole-record encryption profile be added beyond the implemented
  field-level `tracks.uri`/`settings.value`? Whole-record hides more metadata
  but cannot be indexed or merged server-side.
- Which PRF-capable browsers/authenticators are common enough to make passkey
  the default, and when should the passphrase fallback ship?
- Is the keyring safe and acceptable in the space, or should a copy also live in
  a public repo for recovery when the space is unavailable?
- Should recovery move from PBKDF2-SHA256 600k to Argon2id parameters?
- Cache the unlocked DEK across reloads (convenient) or require unlock every
  session (stricter, and what v1 does today)?
- For tracks, is one bundle per URI scheme the right granularity, or should the
  composition layer provide per-bucket/server/directory sources to keep bundles
  smaller? The output is headless, so it currently uses `byUriScheme()`.
- What is the PDS blob size limit and rate limit for `uploadBlob`? A single huge
  scheme bundle should be split further if blobs hit a limit.
- Do playlist item criterion values ever contain track URIs or local paths? V1
  seals `tracks.uri` and `settings.value`; if criteria can carry a URI, seal
  those `value` fields too (or move to a whole-record profile).
- Should the UI also offer a device-local-only option for scrobbler sessions, or
  always sync them as encrypted settings? The default here is to sync.
- Phase 2: should 2a (plain memberspace) and 2b (Atmosphere Groups) be separate
  elements, or one output with a group mode and a space selector?
- For 2b, does Diffuse run its own group host, or rely on an existing `org.atgrp`
  host? Who operates the group OAuth authorization server?
- How does the output keep a group OAuth session alongside the user's personal
  session, and which actions use which session?
- Can the app create and manage the user's `org.atgrp.inbox/self` space and the
  HTTPS notification endpoint, or is that a separate service?
- Does a group host accept `sh.diffuse.output.library` as a modality space with a
  `literal:self` key, and how is it surfaced in the `members` space index?
- 2a encryption: is rotation automatic on membership removal or an explicit
  "revoke access" action, and do we offer background re-encryption of history?
- Where does the 2a invite link live (URL fragment, QR, message), and how is
  single-use enforced after the member list changes?
- Does `action=read` with `authority=<did>` work for member sessions against the
  narrowed `skey=self` scope, or does a shared library need `skey=*`?
- Is a salted `memberSetHash` enough for members to verify inclusion, or is a
  verifiable data structure (Merkle tree) needed for larger libraries?
- Product question: is excluding `setting` records from shared spaces acceptable,
  or do shared libraries need per-member encrypted settings in one space?

## References

- [AT Protocol Spaces guide](https://atproto.com/guides/spaces)
- [Spaces Data guide](https://atproto.com/guides/spaces-data)
- [AT Protocol Spaces: A Field Guide](https://atproto.how/atproto-spaces-field-guide)
  - [Orientation / access control, not confidentiality](https://atproto.how/atproto-spaces-field-guide/1-orientation)
  - [Cryptography in depth](https://atproto.how/atproto-spaces-field-guide/5-cryptography)
  - [Access control and credentials](https://atproto.how/atproto-spaces-field-guide/6-access-control)
  - [Sync](https://atproto.how/atproto-spaces-field-guide/7-sync)
  - [Policies](https://atproto.how/atproto-spaces-field-guide/8-policies)
  - [OAuth and consent](https://atproto.how/atproto-spaces-field-guide/9-oauth-and-consent)
  - [XRPC methods](https://atproto.how/atproto-spaces-field-guide/a-xrpc-methods)
- [Atmosphere Groups spec](https://www.atmospheregroups.org/spec/) — useful
  reference for the group/membership/roles model that phase 2 could follow.
- [`@atcute/space`](https://tangled.org/mary.my.id/atcute/tree/trunk/packages/utilities/space)
  and
  [`@atcute/space-client`](https://tangled.org/mary.my.id/atcute/tree/trunk/packages/clients/space-client)
- [`@atproto/lex-space`](https://www.npmjs.com/package/@atproto/lex-space)
