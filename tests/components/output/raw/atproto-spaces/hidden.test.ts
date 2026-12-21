import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import {
  audioFileSuppressionKey,
  isAudioFileSuppressionKey,
  suppressionKey,
} from "~/components/output/raw/atproto-spaces/hidden.js";

const SPACE = "at:space/did:plc:library/sh.diffuse.output.library/self";
const REPO = "did:plc:member";
const RKEY = "bafyblobcid";
const FILE_URI = `${SPACE}/${REPO}/sh.diffuse.output.audioFile/${RKEY}`;

describe("components/output/raw/atproto-spaces/hidden", () => {
  it("keys ordinary tracks by repo and URI", () => {
    const uri = "at://did:plc:other/something/track-1";
    const key = suppressionKey("tracks", { $repo: REPO, uri });
    expect(key).toBe(`${REPO}|sh.diffuse.output.track|uri:${uri}`);
    expect(isAudioFileSuppressionKey(key ?? "")).toBe(false);
  });

  it("shares the audio file key between files and their track entries", () => {
    const key = audioFileSuppressionKey(REPO, RKEY);
    expect(key).toBe(`${REPO}|sh.diffuse.output.audioFile|rkey:${RKEY}`);
    expect(isAudioFileSuppressionKey(key)).toBe(true);
    expect(suppressionKey("tracks", { $repo: REPO, uri: FILE_URI })).toBe(key);
  });

  it("does not remap a track entry authored by another member", () => {
    const uri = `${SPACE}/did:plc:owner/sh.diffuse.output.audioFile/${RKEY}`;
    expect(suppressionKey("tracks", { $repo: REPO, uri })).toBe(
      `${REPO}|sh.diffuse.output.track|uri:${uri}`,
    );
  });
});
