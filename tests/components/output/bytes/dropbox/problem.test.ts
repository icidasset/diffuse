import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import {
  DropboxOutputError,
  classifyDropboxResponse,
  problemFromDropboxError,
} from "~/components/output/bytes/dropbox/problem.js";

describe("components/output/bytes/dropbox/problem", () => {
  it("treats path/not_found as a missing file", async () => {
    const resp = new Response(
      JSON.stringify({ error_summary: "path/not_found/.." }),
      { status: 409 },
    );

    const result = await classifyDropboxResponse(resp, "fallback");

    expect("missing" in result).toBe(true);
  });

  it("classifies an expired connection as auth", async () => {
    const resp = new Response(
      JSON.stringify({ error_summary: "invalid_access_token/.." }),
      { status: 401 },
    );

    const result = await classifyDropboxResponse(resp, "fallback");

    expect("problem" in result && result.problem.kind).toBe("auth");
  });

  it("classifies insufficient space as quota", async () => {
    const resp = new Response(
      JSON.stringify({
        error_summary: "path/insufficient_space/..",
      }),
      { status: 507 },
    );

    const result = await classifyDropboxResponse(resp, "fallback");

    expect("problem" in result && result.problem.kind).toBe("quota");
  });

  it("classifies a network failure", () => {
    expect(problemFromDropboxError(new TypeError("fetch failed")).kind).toBe(
      "network",
    );
  });

  it("keeps a DropboxOutputError problem", () => {
    const err = new DropboxOutputError({
      kind: "auth",
      message: "Reconnect Dropbox.",
    });

    expect(problemFromDropboxError(err).message).toBe("Reconnect Dropbox.");
  });
});
