import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/output/bytes/s3", () => {
  it("ready returns false when no bucket is configured", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);
      return output.ready();
    });

    expect(result).toBe(false);
  });

  it("bucket returns undefined initially", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);
      return output.bucket() ?? null;
    });

    expect(result).toBe(null);
  });

  it("getBucket returns undefined when no bucket is stored", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);
      return (await output.getBucket()) ?? null;
    });

    expect(result).toBe(null);
  });

  it("setBucket updates the bucket signal", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);

      await output.setBucket({
        accessKey: "myKey",
        secretKey: "mySecret",
        host: "s3.amazonaws.com",
        bucketName: "my-bucket",
        path: "/",
        region: "us-east-1",
      });

      return output.bucket();
    });

    expect(result?.bucketName).toBe("my-bucket");
    expect(result?.accessKey).toBe("myKey");
  });

  it("ready returns true after setBucket when online", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);

      await output.setBucket({
        accessKey: "myKey",
        secretKey: "mySecret",
        host: "s3.amazonaws.com",
        bucketName: "my-bucket",
        path: "/",
        region: "us-east-1",
      });

      // ready = bucket !== undefined && isOnline
      // isOnline follows navigator.onLine which is true in headless Chromium
      return output.ready();
    });

    expect(result).toBe(true);
  });

  it("unsetBucket clears the bucket signal", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);

      await output.setBucket({
        accessKey: "myKey",
        secretKey: "mySecret",
        host: "s3.amazonaws.com",
        bucketName: "my-bucket",
        path: "/",
        region: "us-east-1",
      });

      await output.unsetBucket();
      return output.bucket() ?? null;
    });

    expect(result).toBe(null);
  });

  it("ready returns false after unsetBucket", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);

      await output.setBucket({
        accessKey: "myKey",
        secretKey: "mySecret",
        host: "s3.amazonaws.com",
        bucketName: "my-bucket",
        path: "/",
        region: "us-east-1",
      });

      await output.unsetBucket();
      return output.ready();
    });

    expect(result).toBe(false);
  });

  it("reports a read problem and clears it on success", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);

      const proxy: any = {
        get: async () => ({
          ok: false,
          problem: {
            kind: "auth",
            message: "Your S3 credentials are no longer valid.",
          },
        }),
        put: async () => ({ ok: true, data: undefined }),
      };

      (output as any).proxy = proxy;

      await output.setBucket({
        accessKey: "myKey",
        secretKey: "mySecret",
        host: "s3.amazonaws.com",
        bucketName: "my-bucket",
        path: "/",
        region: "us-east-1",
      });

      await output.tracks.reload();

      const problem = output.problem();
      const ready = output.ready();

      proxy.get = async () => ({ ok: true, data: undefined });
      await output.tracks.reload();

      return {
        problem,
        ready,
        clearedProblem: output.problem(),
        readyAfter: output.ready(),
      };
    });

    expect(result.problem?.kind).toBe("auth");
    expect(result.problem?.message).toBe(
      "Your S3 credentials are no longer valid.",
    );
    expect(result.ready).toBe(false);
    expect(result.clearedProblem).toBe(null);
    expect(result.readyAfter).toBe(true);
  });

  it("reports a write problem", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/output/bytes/s3/element.js");
      const output = new mod.CLASS();
      document.body.append(output);

      (output as any).proxy = {
        get: async () => ({ ok: true, data: undefined }),
        put: async () => ({
          ok: false,
          problem: {
            kind: "quota",
            message: "The bucket is out of space.",
          },
        }),
      };

      await output.setBucket({
        accessKey: "myKey",
        secretKey: "mySecret",
        host: "s3.amazonaws.com",
        bucketName: "my-bucket",
        path: "/",
        region: "us-east-1",
      });

      await output.tracks.save(new Uint8Array([1, 2, 3])).catch(() => {});

      return {
        problem: output.problem(),
        ready: output.ready(),
      };
    });

    expect(result.problem?.kind).toBe("quota");
    expect(result.problem?.message).toBe("The bucket is out of space.");
    expect(result.ready).toBe(true);
  });
});
