import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { S3Errors } from "@bradenmacdonald/s3-lite-client";

import {
  classifyS3Error,
  isMissingS3Error,
} from "~/components/output/bytes/s3/problem.js";

describe("components/output/bytes/s3/problem", () => {
  it("treats NoSuchKey as a missing object, not a problem", () => {
    const err = new S3Errors.ServerError(404, "NoSuchKey", "missing");

    expect(isMissingS3Error(err)).toBe(true);
  });

  it("does not treat a missing bucket as a missing object", () => {
    const err = new S3Errors.ServerError(404, "NoSuchBucket", "missing");

    expect(isMissingS3Error(err)).toBe(false);
    expect(classifyS3Error(err).kind).toBe("config");
  });

  it("classifies access denied as auth", () => {
    const err = new S3Errors.ServerError(403, "AccessDenied", "denied");

    expect(classifyS3Error(err).kind).toBe("auth");
  });

  it("classifies a server error", () => {
    const err = new S3Errors.ServerError(503, "ServiceUnavailable", "down");

    expect(classifyS3Error(err).kind).toBe("server");
  });

  it("classifies a network failure", () => {
    expect(classifyS3Error(new TypeError("fetch failed")).kind).toBe("network");
  });
});
