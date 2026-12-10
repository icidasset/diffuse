import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/transformer/output/refiner/default", () => {
  it("ready returns false when no output is connected", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );
      const t = new mod.CLASS();
      return t.ready();
    });

    expect(result).toBe(false);
  });

  it("tracks.collection is loading when no output is connected", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );
      const t = new mod.CLASS();
      return t.tracks.collection().state;
    });

    expect(result).toBe("loading");
  });

  it("non-ephemeral tracks are saved to backing output and appear in collection", async () => {
    const result = await testWeb(async () => {
      const idbMod = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );

      const output = new idbMod.CLASS();
      output.id = "test-idb";
      document.body.append(output);

      const t = new mod.CLASS();
      t.setAttribute("output-selector", "#test-idb");
      document.body.append(t);

      await t.tracks.save([
        {
          $type: "sh.diffuse.output.track",
          id: "track-1",
          uri: "https://example.com/track1.mp3",
        },
      ]);

      const col = t.tracks.collection();
      if (col.state !== "loaded") return null;
      return (col.data as Array<{ id: string }>).map((tr) => tr.id);
    });

    expect(result).toEqual(["track-1"]);
  });

  it("ephemeral tracks appear in transformer collection but not in backing output", async () => {
    const result = await testWeb(async () => {
      const idbMod = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );

      const output = new idbMod.CLASS();
      output.id = "test-idb-eph";
      document.body.append(output);

      const t = new mod.CLASS();
      t.setAttribute("output-selector", "#test-idb-eph");
      document.body.append(t);

      await t.tracks.save([
        {
          $type: "sh.diffuse.output.track",
          id: "regular",
          uri: "https://example.com/regular.mp3",
        },
        {
          $type: "sh.diffuse.output.track",
          id: "eph",
          uri: "https://example.com/eph.mp3",
          ephemeral: true,
        },
      ]);

      const transformerCol = t.tracks.collection();
      const backingCol = output.tracks.collection();

      if (transformerCol.state !== "loaded") return null;
      if (backingCol.state !== "loaded") return null;

      return {
        transformerIds: (transformerCol.data as Array<{ id: string }>)
          .map((tr) => tr.id)
          .sort(),
        backingIds: (backingCol.data as Array<{ id: string }>)
          .map((tr) => tr.id)
          .sort(),
      };
    });

    expect(result?.transformerIds).toEqual(["eph", "regular"]);
    expect(result?.backingIds).toEqual(["regular"]);
  });

  it("settings.collection delegates to backing output unchanged", async () => {
    const result = await testWeb(async () => {
      const idbMod = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );

      const output = new idbMod.CLASS();
      output.id = "test-idb-settings";
      document.body.append(output);

      const t = new mod.CLASS();
      t.setAttribute("output-selector", "#test-idb-settings");
      document.body.append(t);

      await t.settings.save([
        {
          $type: "sh.diffuse.output.setting",
          id: "s1",
          key: "sh.diffuse.input.disabled.uris",
          value: "",
        },
      ]);

      const col = t.settings.collection();
      if (col.state !== "loaded") return null;
      return (col.data as Array<{ id: string }>).map((s) => s.id);
    });

    expect(result).toEqual(["s1"]);
  });

  it("ephemeral playlist items appear in transformer collection but not in backing output", async () => {
    const result = await testWeb(async () => {
      const idbMod = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );

      const output = new idbMod.CLASS();
      output.id = "test-idb-pl";
      document.body.append(output);

      const t = new mod.CLASS();
      t.setAttribute("output-selector", "#test-idb-pl");
      document.body.append(t);

      await t.playlistItems.save([
        {
          $type: "sh.diffuse.output.playlistItem",
          id: "pl-1",
          playlist: "My Playlist",
          criteria: [],
        },
        {
          $type: "sh.diffuse.output.playlistItem",
          id: "pl-eph",
          playlist: "Ephemeral Playlist",
          criteria: [],
          ephemeral: true,
        },
      ]);

      const transformerCol = t.playlistItems.collection();
      const backingCol = output.playlistItems.collection();

      if (transformerCol.state !== "loaded") return null;
      if (backingCol.state !== "loaded") return null;

      return {
        transformerIds: (transformerCol.data as Array<{ id: string }>)
          .map((pl) => pl.id)
          .sort(),
        backingIds: (backingCol.data as Array<{ id: string }>)
          .map((pl) => pl.id)
          .sort(),
      };
    });

    expect(result?.transformerIds).toEqual(["pl-1", "pl-eph"]);
    expect(result?.backingIds).toEqual(["pl-1"]);
  });

  it("does not persist ephemeral tracks to indexeddb", async () => {
    const result = await testWeb(async () => {
      const { data } = await import("~/common/output.js");
      const idbMod = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );

      const outputA = new idbMod.CLASS();
      outputA.id = "test-idb-nopersist-tracks-a";
      document.body.append(outputA);

      const a = new mod.CLASS();
      a.setAttribute("output-selector", "#test-idb-nopersist-tracks-a");
      document.body.append(a);

      await a.tracks.save([
        {
          $type: "sh.diffuse.output.track",
          id: "eph-not-cached",
          uri: "ephemeral+cache://not-cached",
          ephemeral: true,
        },
      ]);

      const outputB = new idbMod.CLASS();
      outputB.id = "test-idb-nopersist-tracks-b";
      document.body.append(outputB);

      const b = new mod.CLASS();
      b.setAttribute("output-selector", "#test-idb-nopersist-tracks-b");
      document.body.append(b);

      const tracks = await data(b.tracks);
      return (tracks as Array<{ id: string }>).map((track) => track.id);
    });

    expect(result).toEqual([]);
  });

  it("does not persist ephemeral playlist items to indexeddb", async () => {
    const result = await testWeb(async () => {
      const { data } = await import("~/common/output.js");
      const idbMod = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );

      const outputA = new idbMod.CLASS();
      outputA.id = "test-idb-nopersist-playlists-a";
      document.body.append(outputA);

      const a = new mod.CLASS();
      a.setAttribute("output-selector", "#test-idb-nopersist-playlists-a");
      document.body.append(a);

      await a.playlistItems.save([
        {
          $type: "sh.diffuse.output.playlistItem",
          id: "pl-eph-persisted",
          playlist: "Ephemeral",
          criteria: [],
          ephemeral: true,
        },
      ]);

      const outputB = new idbMod.CLASS();
      outputB.id = "test-idb-nopersist-playlists-b";
      document.body.append(outputB);

      const b = new mod.CLASS();
      b.setAttribute("output-selector", "#test-idb-nopersist-playlists-b");
      document.body.append(b);

      const items = await data(b.playlistItems);
      return (items as Array<{ id: string }>).map((item) => item.id);
    });

    expect(result).toEqual([]);
  });

  it("rebuilds ephemeral tracks from the ephemeral cache", async () => {
    const result = await testWeb(async () => {
      const IDB = await import("idb-keyval");
      const { CACHE_KEY_PREFIX } = await import(
        "~/components/input/ephemeral-cache/constants.js"
      );
      const { data } = await import("~/common/output.js");
      const idbMod = await import(
        "~/components/output/polymorphic/indexed-db/element.js"
      );
      const mod = await import(
        "~/components/transformer/output/refiner/default/element.js"
      );

      const uri = "ephemeral+cache://bafkregenerated";
      await IDB.set(CACHE_KEY_PREFIX + uri, new Blob(["audio"]));

      const output = new idbMod.CLASS();
      output.id = "test-idb-regenerated";
      document.body.append(output);

      const t = new mod.CLASS();
      t.setAttribute("output-selector", "#test-idb-regenerated");
      document.body.append(t);

      const tracks = await data(t.tracks);
      await IDB.del(CACHE_KEY_PREFIX + uri);

      return (tracks as Array<{ ephemeral?: boolean; id: string; uri: string }>)
        .map((track) => ({
          ephemeral: track.ephemeral,
          id: track.id,
          uri: track.uri,
        }));
    });

    expect(result).toEqual([
      {
        ephemeral: true,
        id: "ephemeral+cache://bafkregenerated",
        uri: "ephemeral+cache://bafkregenerated",
      },
    ]);
  });
});
