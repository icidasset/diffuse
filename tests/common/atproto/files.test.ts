import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import {
  AUDIO_MIME_TYPES,
  buildBlobURL,
  buildFileURI,
  buildSpaceURI,
  mimeType,
  parseFileURI,
  parseSourceURI,
} from "~/common/atproto/files.js";

const DID = "did:plc:abc123";
const SPACE = `at:space/${DID}/sh.diffuse.output.library/self`;

describe("common/atproto/files", () => {
  it("round-trips official SpaceRef source URIs", () => {
    expect(buildSpaceURI(DID)).toBe(SPACE);
    expect(parseSourceURI(SPACE)).toEqual({
      space: SPACE,
      spaceDid: DID,
      spaceType: "sh.diffuse.output.library",
      skey: "self",
    });
    expect(parseSourceURI(`${SPACE}/`)).toBe(null);
    expect(
      parseSourceURI(`${SPACE}/${DID}/sh.diffuse.output.audioFile/rkey`),
    ).toBe(null);
    expect(parseSourceURI("https://example.com/a.mp3")).toBe(null);
  });

  it("round-trips official SpaceRecordUri file URIs", () => {
    const uri = buildFileURI({ space: SPACE, repo: DID, rkey: "rkey-1" });

    expect(uri).toBe(
      `${SPACE}/${DID}/sh.diffuse.output.audioFile/rkey-1`,
    );
    expect(parseFileURI(uri)).toEqual({
      space: SPACE,
      spaceDid: DID,
      spaceType: "sh.diffuse.output.library",
      skey: "self",
      repo: DID,
      collection: "sh.diffuse.output.audioFile",
      rkey: "rkey-1",
    });
    expect(parseFileURI(SPACE)).toBe(null);
    expect(parseFileURI(`${SPACE}/${DID}/sh.diffuse.output.track/rkey`)).toBe(
      null,
    );
  });

  it("derives an audio mime type from the filename", () => {
    expect(mimeType("Track.MP3")).toBe("audio/mpeg");
    expect(mimeType("Track.flac")).toBe("audio/flac");
    expect(mimeType("Track.aif")).toBe("audio/aiff");
    expect(mimeType("Track.unknown")).toBe("application/octet-stream");
    expect(AUDIO_MIME_TYPES).toContain("audio/mpeg");
    expect(AUDIO_MIME_TYPES).toContain("audio/x-ms-wma");
  });

  it("builds a public PDS blob URL for direct streaming", () => {
    expect(
      buildBlobURL("https://pds.example", { repo: DID, cid: "bafyblob" }),
    ).toBe(
      "https://pds.example/xrpc/com.atproto.sync.getBlob?did=did%3Aplc%3Aabc123&cid=bafyblob",
    );
  });
});
