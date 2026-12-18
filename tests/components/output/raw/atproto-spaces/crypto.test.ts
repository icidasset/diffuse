// @ts-nocheck -- the evaluated browser function intentionally uses untyped JS

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { testWeb } from "@tests/common/index.ts";

describe("components/output/raw/atproto-spaces crypto", () => {
  it("encrypts and decrypts raw audio bytes", async () => {
    const result = await testWeb(async () => {
      const mod = await import(
        "~/components/output/raw/atproto-spaces/crypto.js"
      );

      const key = await mod.importDek(mod.generateDek());
      const plaintext = new TextEncoder().encode("audio bytes");
      const encrypted = await mod.encryptBytes(key, plaintext);
      const decrypted = await mod.decryptBytes(key, encrypted);

      let wrongKeyFails = false;
      try {
        const wrong = await mod.importDek(mod.generateDek());
        await mod.decryptBytes(wrong, encrypted);
      } catch {
        wrongKeyFails = true;
      }

      return {
        encryptedDiffers: encrypted.length === plaintext.length + 12 + 16,
        plaintextDiffers: !plaintext.every((byte, index) =>
          encrypted[index] === byte
        ),
        decrypted: new TextDecoder().decode(decrypted),
        wrongKeyFails,
      };
    });

    expect(result.encryptedDiffers).toBe(true);
    expect(result.plaintextDiffers).toBe(true);
    expect(result.decrypted).toBe("audio bytes");
    expect(result.wrongKeyFails).toBe(true);
  });
});
