import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { bundleHash } from "~/components/output/raw/atproto-spaces/common.js";

describe("components/output/raw/atproto-spaces/common", () => {
  it("hashes bundled items independently of order", () => {
    const a = { id: "a", uri: "at://a", tags: { title: "A" } };
    const b = { id: "b", uri: "at://b", tags: { title: "B" } };

    expect(bundleHash([a, b])).toBe(bundleHash([b, a]));
    expect(bundleHash([a, b])).not.toBe(bundleHash([a]));
    expect(
      bundleHash([{ ...a, tags: { title: "A2" } }, b]),
    ).not.toBe(bundleHash([a, b]));
  });
});
