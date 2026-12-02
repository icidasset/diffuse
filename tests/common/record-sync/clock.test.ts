// @ts-nocheck -- the clock is plain JS with JSDoc types

import { describe, it } from "@std/testing/bdd";
import { expect } from "@std/expect";

import { createClock, isClockState } from "~/common/record-sync/clock.js";

/** @param {number} millis */
const iso = (millis) => new Date(millis).toISOString();

describe("common/record-sync clock", () => {
  it("increments the counter within one millisecond", () => {
    const now = 1_000;
    const clock = createClock({ millis: now, now: () => now });

    expect(clock.send()).toEqual({ millis: 1_000, n: 1 });
    expect(clock.send()).toEqual({ millis: 1_000, n: 2 });
    expect(clock.send()).toEqual({ millis: 1_000, n: 3 });
  });

  it("does not go backwards when the wall clock does", () => {
    let now = 2_000;
    const clock = createClock({ millis: 2_000, n: 3, now: () => now });

    now = 1_000;

    expect(clock.send()).toEqual({ millis: 2_000, n: 4 });
  });

  it("jumps to the wall clock instead of counting", () => {
    let now = 1_000;
    const clock = createClock({ millis: 1_000, now: () => now });

    clock.send();
    now = 5_000;

    expect(clock.send()).toEqual({ millis: 5_000, n: 0 });
  });

  it("orders the next write after a received future version", () => {
    const now = 1_000;
    const clock = createClock({ millis: now, now: () => now });

    clock.receive({ at: iso(9_000), n: 4 });

    const next = clock.send();
    expect(next.millis).toBe(9_000);
    expect(next.n).toBeGreaterThan(4);
  });

  it("advances past a received version in the same millisecond", () => {
    const clock = createClock({ millis: 1_000, n: 2 });

    clock.receive({ at: iso(1_000), n: 7 });

    expect(clock.state).toEqual({ millis: 1_000, n: 8 });
  });

  it("only advances the counter for an older received version", () => {
    const clock = createClock({ millis: 5_000, n: 2 });

    clock.receive({ at: iso(1_000), n: 9 });

    expect(clock.state).toEqual({ millis: 5_000, n: 3 });
  });

  it("ignores a version without a usable timestamp", () => {
    const clock = createClock({ millis: 5_000, n: 2 });

    clock.receive({ at: "not a date", n: 9 });

    expect(clock.state).toEqual({ millis: 5_000, n: 2 });
  });

  it("merges a persisted clock without going backwards", () => {
    const clock = createClock({ millis: 5_000, n: 1 });

    clock.merge({ millis: 4_000, n: 9 });
    expect(clock.state).toEqual({ millis: 5_000, n: 1 });

    clock.merge({ millis: 5_000, n: 4 });
    expect(clock.state).toEqual({ millis: 5_000, n: 4 });

    clock.merge({ millis: 6_000, n: 0 });
    expect(clock.state).toEqual({ millis: 6_000, n: 0 });
  });

  it("round-trips the persisted state and validates it", () => {
    const clock = createClock({ millis: 5_000, n: 2 });

    expect(isClockState(clock.state)).toBe(true);
    expect(isClockState({ millis: 5_000, n: -1 })).toBe(false);
    expect(isClockState({ millis: Infinity, n: 0 })).toBe(false);
    expect(isClockState(undefined)).toBe(false);

    clock.reset({ millis: 1_000, n: 7 });
    expect(clock.state).toEqual({ millis: 1_000, n: 7 });

    clock.reset(undefined);
    expect(isClockState(clock.state)).toBe(true);
  });
});
