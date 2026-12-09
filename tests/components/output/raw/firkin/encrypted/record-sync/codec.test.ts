import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import {
  decodePatch,
  decodeState,
  emptyState,
  encodePatch,
  encodeState,
  stripUndefined,
} from "~/components/output/raw/firkin/encrypted/record-sync/codec.js";

const AT = "2026-01-01T00:00:00.000Z";
const DEVICE = "device";

describe("record-sync codec", () => {
  it("strips undefined recursively and keeps other falsy values", () => {
    expect(
      stripUndefined({
        a: undefined,
        b: 0,
        c: false,
        d: null,
        e: "",
        f: { g: undefined, h: "x" },
        i: [undefined, 1],
      }),
    ).toEqual({
      b: 0,
      c: false,
      d: null,
      e: "",
      f: { h: "x" },
      i: [null, 1],
    });
  });

  it("encodes state whose records carry undefined fields", () => {
    const state = emptyState();
    state.records["a"] = {
      at: AT,
      n: 1,
      device: DEVICE,
      record: {
        id: "a",
        uri: "https://example.com/a.mp3",
        stats: undefined,
        tags: undefined,
      },
    };
    state.order = { value: ["a"], at: AT, n: 1, device: DEVICE };

    const decoded = decodeState(encodeState(state));

    expect(decoded.records["a"]?.record).toEqual({
      id: "a",
      uri: "https://example.com/a.mp3",
    });
  });

  it("encodes patches whose records carry undefined fields", () => {
    const decoded = decodePatch(
      encodePatch({
        v: 1,
        at: AT,
        n: 1,
        device: DEVICE,
        put: { a: { id: "a", stats: undefined } },
      }),
    );

    if (!("put" in decoded)) throw new Error("expected a delta patch");
    expect(decoded.put?.a).toEqual({ id: "a" });
  });
});
