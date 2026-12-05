import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

// NOTE: The `testWeb` callback is serialized and evaluated inside the browser,
// so it can't reference module-scope values. Keys are inlined on purpose.

describe("components/engine/notifications", () => {
  it("starts empty", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/engine/notifications/element.js");
      const el = new mod.CLASS();
      document.body.append(el);
      return el.notifications().length;
    });

    expect(result).toBe(0);
  });

  it("adds a notification and fills in createdAt", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/engine/notifications/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      el.add({ id: "a", kind: "info", message: "hello" });

      return el.notifications();
    });

    expect(result.length).toBe(1);
    expect(result[0].id).toBe("a");
    expect(result[0].message).toBe("hello");
    expect(typeof result[0].createdAt).toBe("number");
  });

  it("replaces an entry with the same id instead of duplicating it", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/engine/notifications/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      el.add({ id: "a", kind: "info", message: "one" });
      el.add({ id: "a", kind: "warning", message: "two" });

      return el.notifications();
    });

    expect(result.length).toBe(1);
    expect(result[0].kind).toBe("warning");
    expect(result[0].message).toBe("two");
  });

  it("dismisses a notification by id", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/engine/notifications/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      el.add({ id: "a", kind: "info", message: "one" });
      el.add({ id: "b", kind: "info", message: "two" });
      el.dismiss("a");

      return el.notifications().map((n) => n.id);
    });

    expect(result).toEqual(["b"]);
  });

  it("clears every notification", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/engine/notifications/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      el.add({ id: "a", kind: "info", message: "one" });
      el.clear();

      return el.notifications().length;
    });

    expect(result).toBe(0);
  });

  it("dismisses a notification after its timeout", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/engine/notifications/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      el.add({ id: "a", kind: "info", message: "bye", timeout: 50 });

      const immediate = el.notifications().length;
      await new Promise((r) => setTimeout(r, 200));
      const later = el.notifications().length;

      return { immediate, later };
    });

    expect(result.immediate).toBe(1);
    expect(result.later).toBe(0);
  });

  it("keeps a notification without a timeout", async () => {
    const result = await testWeb(async () => {
      const mod = await import("~/components/engine/notifications/element.js");
      const el = new mod.CLASS();
      document.body.append(el);

      el.add({ id: "a", kind: "info", message: "stay" });
      await new Promise((r) => setTimeout(r, 100));

      return el.notifications().length;
    });

    expect(result).toBe(1);
  });
});
