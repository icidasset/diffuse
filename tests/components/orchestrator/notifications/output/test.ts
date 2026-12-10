import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

// NOTE: The `testWeb` callback is serialized and evaluated inside the browser,
// so it can't reference module-scope values. Keys are inlined on purpose.

describe("components/orchestrator/notifications/output", () => {
  it("reports an output problem and dismisses it when the problem clears", async () => {
    const result = await testWeb(async () => {
      const { signal } = await import("~/common/signal.js");
      const { CLASS: Configurator } = await import(
        "~/components/configurator/output/element.js"
      );
      const { CLASS: Notifications } = await import(
        "~/components/engine/notifications/element.js"
      );
      const { CLASS: Orchestrator } = await import(
        "~/components/orchestrator/notifications/output/element.js"
      );

      const problem = signal<{ kind: "auth"; message: string } | null>(null);

      class FakeOutput extends HTMLElement {
        identifier = "fake-output";
        collaborations = FakeOutput.collection();
        facets = FakeOutput.collection();
        playlistItems = FakeOutput.collection();
        settings = FakeOutput.collection();
        tracks = FakeOutput.collection();
        ready = () => true;
        problem = problem.get;

        static collection() {
          return {
            collection: () => ({ state: "loaded", data: [] }),
            save: async () => {},
            reload: async () => {},
          };
        }
      }

      customElements.define("test-output-notify-error", FakeOutput);

      const configurator = new Configurator();
      configurator.id = "notify-configurator";

      const output = new FakeOutput();
      output.id = "notify-error-output";
      output.setAttribute("label", "Firkin (Loro)");
      output.setAttribute("connect", "facets/connect/firkin/index.tile");
      configurator.append(output);
      document.body.append(configurator);

      const notifications = new Notifications();
      notifications.id = "notify-engine";
      document.body.append(notifications);

      const orchestrator = new Orchestrator();
      orchestrator.setAttribute("configurator-selector", "#notify-configurator");
      orchestrator.setAttribute("notifications-selector", "#notify-engine");
      document.body.append(orchestrator);

      await configurator.select(output.id);

      problem.value = {
        kind: "auth",
        message: "Your AT Protocol session expired. Sign in again.",
      };

      await new Promise((resolve) => setTimeout(resolve, 50));

      const added = notifications.notifications();

      problem.value = null;

      await new Promise((resolve) => setTimeout(resolve, 50));

      return {
        added,
        remaining: notifications.notifications(),
      };
    });

    expect(result.added.length).toBe(1);
    expect(result.added[0].id).toBe("output:notify-error-output:connection");
    expect(result.added[0].message).toBe(
      "Your AT Protocol session expired. Sign in again.",
    );
    expect(result.added[0].action?.href).toBe(
      `l/?path=${encodeURIComponent("facets/connect/firkin/index.tile")}`,
    );
    expect(result.remaining.length).toBe(0);
  });

  it("uses the problem kind to choose the reconnect vs paused notification", async () => {
    const result = await testWeb(async () => {
      const { signal } = await import("~/common/signal.js");
      const { CLASS: Configurator } = await import(
        "~/components/configurator/output/element.js"
      );
      const { CLASS: Notifications } = await import(
        "~/components/engine/notifications/element.js"
      );
      const { CLASS: Orchestrator } = await import(
        "~/components/orchestrator/notifications/output/element.js"
      );

      const problem = signal<{
        kind: "auth" | "network";
        message: string;
      } | null>(null);

      class FakeOutput extends HTMLElement {
        identifier = "fake-output";
        collaborations = FakeOutput.collection();
        facets = FakeOutput.collection();
        playlistItems = FakeOutput.collection();
        settings = FakeOutput.collection();
        tracks = FakeOutput.collection();
        ready = () => true;
        problem = problem.get;

        static collection() {
          return {
            collection: () => ({ state: "loaded", data: [] }),
            save: async () => {},
            reload: async () => {},
          };
        }
      }

      customElements.define("test-output-notify-problem", FakeOutput);

      const configurator = new Configurator();
      configurator.id = "problem-configurator";

      const output = new FakeOutput();
      output.id = "problem-output";
      output.setAttribute("label", "Dropbox");
      output.setAttribute("connect", "facets/connect/dropbox/index.tile");
      configurator.append(output);
      document.body.append(configurator);

      const notifications = new Notifications();
      notifications.id = "problem-engine";
      document.body.append(notifications);

      const orchestrator = new Orchestrator();
      orchestrator.setAttribute(
        "configurator-selector",
        "#problem-configurator",
      );
      orchestrator.setAttribute("notifications-selector", "#problem-engine");
      document.body.append(orchestrator);

      await configurator.select(output.id);

      problem.value = {
        kind: "auth",
        message: "Your Dropbox connection expired.",
      };
      await new Promise((resolve) => setTimeout(resolve, 50));
      const auth = notifications.notifications();

      problem.value = {
        kind: "network",
        message: "Could not reach Dropbox.",
      };
      await new Promise((resolve) => setTimeout(resolve, 50));
      const network = notifications.notifications();

      problem.value = null;
      await new Promise((resolve) => setTimeout(resolve, 50));

      return {
        auth,
        network,
        remaining: notifications.notifications(),
      };
    });

    expect(result.auth.length).toBe(1);
    expect(result.auth[0].title).toBe("Reconnect Dropbox");
    expect(result.auth[0].action?.href).toBe(
      `l/?path=${encodeURIComponent("facets/connect/dropbox/index.tile")}`,
    );
    expect(result.network.length).toBe(1);
    expect(result.network[0].title).toBe("Dropbox sync paused");
    expect(result.network[0].action).toBe(undefined);
    expect(result.remaining.length).toBe(0);
  });

  it("waits for the startup grace before reporting a silently unready output", async () => {
    const result = await testWeb(async () => {
      const { signal } = await import("~/common/signal.js");
      const { CLASS: Configurator } = await import(
        "~/components/configurator/output/element.js"
      );
      const { CLASS: Notifications } = await import(
        "~/components/engine/notifications/element.js"
      );
      const { CLASS: Orchestrator } = await import(
        "~/components/orchestrator/notifications/output/element.js"
      );

      const ready = signal(false);

      class FakeOutput extends HTMLElement {
        identifier = "fake-output";
        collaborations = FakeOutput.collection();
        facets = FakeOutput.collection();
        playlistItems = FakeOutput.collection();
        settings = FakeOutput.collection();
        tracks = FakeOutput.collection();
        ready = ready.get;

        static collection() {
          return {
            collection: () => ({ state: "loaded", data: [] }),
            save: async () => {},
            reload: async () => {},
          };
        }
      }

      customElements.define("test-output-notify-grace", FakeOutput);

      const configurator = new Configurator();
      configurator.id = "grace-configurator";

      const output = new FakeOutput();
      output.id = "grace-output";
      output.setAttribute("label", "Firkin (Loro)");
      configurator.append(output);
      document.body.append(configurator);

      const notifications = new Notifications();
      notifications.id = "grace-engine";
      document.body.append(notifications);

      const orchestrator = new Orchestrator();
      orchestrator.setAttribute("configurator-selector", "#grace-configurator");
      orchestrator.setAttribute("notifications-selector", "#grace-engine");
      orchestrator.setAttribute("notify-after", "50");
      document.body.append(orchestrator);

      await configurator.select(output.id);

      await new Promise((resolve) => setTimeout(resolve, 20));

      const beforeGrace = notifications.notifications().length;

      ready.value = true;

      await new Promise((resolve) => setTimeout(resolve, 100));

      return {
        beforeGrace,
        afterReady: notifications.notifications().length,
        selected: configurator.selected()?.id ?? null,
      };
    });

    expect(result.beforeGrace).toBe(0);
    expect(result.afterReady).toBe(0);
    expect(result.selected).toBe("grace-output");
  });

  it("reports an output that stays unready and keeps it selected", async () => {
    const result = await testWeb(async () => {
      const { signal } = await import("~/common/signal.js");
      const { CLASS: Configurator } = await import(
        "~/components/configurator/output/element.js"
      );
      const { CLASS: Notifications } = await import(
        "~/components/engine/notifications/element.js"
      );
      const { CLASS: Orchestrator } = await import(
        "~/components/orchestrator/notifications/output/element.js"
      );

      const ready = signal(false);

      class FakeOutput extends HTMLElement {
        identifier = "fake-output";
        collaborations = FakeOutput.collection();
        facets = FakeOutput.collection();
        playlistItems = FakeOutput.collection();
        settings = FakeOutput.collection();
        tracks = FakeOutput.collection();
        ready = ready.get;

        static collection() {
          return {
            collection: () => ({ state: "loaded", data: [] }),
            save: async () => {},
            reload: async () => {},
          };
        }
      }

      customElements.define("test-output-notify-late", FakeOutput);

      const configurator = new Configurator();
      configurator.id = "late-configurator";

      const output = new FakeOutput();
      output.id = "late-output";
      output.setAttribute("label", "Firkin (Loro)");
      configurator.append(output);
      document.body.append(configurator);

      const notifications = new Notifications();
      notifications.id = "late-engine";
      document.body.append(notifications);

      const orchestrator = new Orchestrator();
      orchestrator.setAttribute("configurator-selector", "#late-configurator");
      orchestrator.setAttribute("notifications-selector", "#late-engine");
      orchestrator.setAttribute("notify-after", "20");
      document.body.append(orchestrator);

      await configurator.select(output.id);

      await new Promise((resolve) => setTimeout(resolve, 80));

      const added = notifications.notifications();

      ready.value = true;

      await new Promise((resolve) => setTimeout(resolve, 50));

      return {
        added,
        remaining: notifications.notifications(),
        selected: configurator.selected()?.id ?? null,
        hasSelected: configurator.hasSelected(),
      };
    });

    expect(result.added.length).toBe(1);
    expect(result.added[0].id).toBe("output:late-output:connection");
    expect(result.added[0].title).toBe("Reconnect Firkin (Loro)");
    expect(result.added[0].message).toContain(
      "Your library is saved locally",
    );
    expect(result.remaining.length).toBe(0);
    expect(result.selected).toBe("late-output");
    expect(result.hasSelected).toBe(true);
  });
});
