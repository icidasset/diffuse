import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import {
  belongsToSource,
  cidFromUri,
} from "~/components/orchestrator/file-manager/common.js";

const CID = "bafkreiaotppuhoqsvr7cm67taksfclhtuzeaymmu47yxpivsdkukh7dbfm";
const DID = "did:plc:abc123";
const SPACE = `at:space/${DID}/sh.diffuse.output.library/self`;

describe("components/orchestrator/file-manager/common", () => {
  it("extracts content CIDs from content-addressed URIs", () => {
    expect(cidFromUri(`ephemeral+cache://${CID}`)).toBe(CID);
    expect(
      cidFromUri(
        `${SPACE}/${DID}/sh.diffuse.output.audioFile/${CID}`,
      ),
    ).toBe(CID);
    expect(cidFromUri(`firkin://host/blob/${CID}/Track.flac`)).toBe(CID);
    expect(cidFromUri(`https://example.com/files/${CID}.mp3`)).toBe(CID);
    expect(cidFromUri(SPACE)).toBe("");
  });

  it("matches hierarchical tracks to their source by authority and query", () => {
    const source =
      "s3://key:secret@host?bucketName=music&bucketPath=/&region=eu";
    expect(belongsToSource(source, source)).toBe(true);
    expect(
      belongsToSource(
        `s3://key:secret@host/${CID}.mp3?bucketName=music&bucketPath=/&region=eu`,
        source,
      ),
    ).toBe(true);
    expect(
      belongsToSource(
        `s3://key:secret@host/${CID}.mp3?bucketName=other&bucketPath=/&region=eu`,
        source,
      ),
    ).toBe(false);
  });

  it("matches opaque tracks to their source by path prefix", () => {
    expect(belongsToSource(SPACE, SPACE)).toBe(true);
    expect(
      belongsToSource(
        `${SPACE}/${DID}/sh.diffuse.output.audioFile/${CID}`,
        SPACE,
      ),
    ).toBe(true);
    expect(
      belongsToSource(
        `at:space/${DID}/sh.diffuse.output.settings/self`,
        SPACE,
      ),
    ).toBe(false);
  });
});
