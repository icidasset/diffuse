import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { buildAuthProxyURL, parseAuthProxyURL } from "~/common/auth-proxy.js";

const TARGET =
  "https://pds.example/xrpc/com.atproto.space.getBlob?space=at%3Aspace%2Fdid%3Aplc%3Aabc%2Fsh.diffuse.output.library%2Fself&repo=did%3Aplc%3Aabc&cid=bafyblob";
const HEADERS = {
  "Authorization": "Atproto-Space-Credential jwt",
  "Atproto-Space-Audience": "did:plc:abc",
  "Signature-Input": 'sig=("authorization" "atproto-space-audience");tag="x"',
  "Signature": "sig=:abc:",
};

describe("common/auth-proxy", () => {
  it("round-trips a proxied authenticated request", () => {
    const url = buildAuthProxyURL("https://diffuse.sh/latest/l/", {
      url: TARGET,
      headers: HEADERS,
      size: 1234,
    });

    const proxy = new URL(url);
    expect(proxy.origin).toBe("https://diffuse.sh");
    expect(proxy.pathname).toBe("/latest/l/__diffuse/proxy");

    const parsed = parseAuthProxyURL(url);
    if (!parsed) throw new Error("expected a parsed proxy URL");
    expect(parsed.url).toBe(TARGET);
    expect(parsed.headers).toEqual(HEADERS);
    expect(parsed.size).toBe(1234);
  });

  it("rejects non-proxy URLs and incomplete parameters", () => {
    expect(parseAuthProxyURL("https://pds.example/xrpc/foo")).toBe(null);
    expect(
      parseAuthProxyURL("https://diffuse.sh/__diffuse/proxy"),
    ).toBe(null);
  });
});
