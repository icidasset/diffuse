import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

// NOTE: The `testWeb` callback is serialized and evaluated inside the browser,
// so it can't reference module-scope values. Keys are inlined on purpose.

describe("components/orchestrator/notifications/scrobbling", () => {
  it("adds a reconnect notification for a scrobbler that needs reauth", async () => {
    const result = await testWeb(async () => {
      const { signal } = await import("~/common/signal.js");
      const { CLASS: Configurator } = await import(
        "~/components/configurator/scrobbles/element.js"
      );
      const { CLASS: Notifications } = await import(
        "~/components/engine/notifications/element.js"
      );
      const { CLASS: Orchestrator } = await import(
        "~/components/orchestrator/notifications/scrobbling/element.js"
      );

      const status = signal("reauth-required");

      class FakeScrobbler extends HTMLElement {
        static NAME = "diffuse/supplement/rocksky";

        status = status.get;
        isAuthenticated = () => false;
        nowPlaying = async () => {};
        scrobble = async () => {};
      }

      customElements.define("test-rocksky-scrobbler", FakeScrobbler);

      const config = new Configurator();
      config.id = "test-scrobbles";
      document.body.append(config);

      const notifications = new Notifications();
      notifications.id = "test-notifications";
      document.body.append(notifications);

      config.append(new FakeScrobbler());

      const orchestrator = new Orchestrator();
      orchestrator.setAttribute("scrobble-selector", "#test-scrobbles");
      orchestrator.setAttribute(
        "notifications-selector",
        "#test-notifications",
      );
      document.body.append(orchestrator);

      await new Promise((r) => setTimeout(r, 50));

      const added = notifications.notifications();

      status.value = "connected";
      await new Promise((r) => setTimeout(r, 20));

      return { added, remaining: notifications.notifications() };
    });

    expect(result.added.length).toBe(1);
    expect(result.added[0].id).toBe("scrobble:rocksky:reauth");
    expect(result.added[0].title).toBe("Reconnect Rocksky");
    expect(result.added[0].action?.href).toBe(
      `l/?path=${
        encodeURIComponent("facets/misc/scrobble/rocksky/index.tile")
      }`,
    );
    expect(result.remaining.length).toBe(0);
  });

  it("does nothing for a scrobbler that was never connected", async () => {
    const result = await testWeb(async () => {
      const { signal } = await import("~/common/signal.js");
      const { CLASS: Configurator } = await import(
        "~/components/configurator/scrobbles/element.js"
      );
      const { CLASS: Notifications } = await import(
        "~/components/engine/notifications/element.js"
      );
      const { CLASS: Orchestrator } = await import(
        "~/components/orchestrator/notifications/scrobbling/element.js"
      );

      const status = signal("disconnected");

      class FakeScrobbler extends HTMLElement {
        status = status.get;
        isAuthenticated = () => false;
        nowPlaying = async () => {};
        scrobble = async () => {};
      }

      customElements.define("test-idle-scrobbler", FakeScrobbler);

      const config = new Configurator();
      config.id = "test-scrobbles";
      document.body.append(config);

      const notifications = new Notifications();
      notifications.id = "test-notifications";
      document.body.append(notifications);

      config.append(new FakeScrobbler());

      const orchestrator = new Orchestrator();
      orchestrator.setAttribute("scrobble-selector", "#test-scrobbles");
      orchestrator.setAttribute(
        "notifications-selector",
        "#test-notifications",
      );
      document.body.append(orchestrator);

      await new Promise((r) => setTimeout(r, 50));

      return notifications.notifications().length;
    });

    expect(result).toBe(0);
  });
});
