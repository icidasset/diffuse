/**
 * Hybrid logical clock for Record Sync versions.
 *
 * Physical time is only a lower bound: a local event always produces a version
 * greater than the local wall clock *and* every version this engine has
 * received, even if the wall clock goes backwards or another device's clock is
 * ahead. The logical counter disambiguates events within one millisecond.
 */

/**
 * @typedef {{ millis: number; n: number }} ClockState
 * @typedef {{ at?: string; n?: number }} VersionTime
 */

/**
 * @param {unknown} value
 * @returns {value is ClockState}
 */
export function isClockState(value) {
  if (typeof value !== "object" || value === null) return false;

  const state = /** @type {ClockState} */ (value);

  return Number.isFinite(state.millis) &&
    Number.isInteger(state.n) &&
    state.n >= 0;
}

/**
 * @param {{ millis?: number; n?: number; now?: () => number }} [options]
 */
export function createClock({ millis, n = 0, now = Date.now } = {}) {
  /** @type {number} */
  let currentMillis = Number.isFinite(millis)
    ? /** @type {number} */ (millis)
    : now();
  /** @type {number} */
  let currentN = Number.isInteger(n) && n >= 0 ? n : 0;

  return {
    /** @returns {ClockState} */
    get state() {
      return { millis: currentMillis, n: currentN };
    },

    /** The physical component of the clock, for persistence bookkeeping. */
    get millis() {
      return currentMillis;
    },

    /**
     * Advance for a local event.
     *
     * @returns {ClockState}
     */
    send() {
      const next = Math.max(currentMillis, now());

      currentN = next === currentMillis ? currentN + 1 : 0;
      currentMillis = next;

      return { millis: currentMillis, n: currentN };
    },

    /**
     * Observe a version produced elsewhere (or loaded from storage).
     *
     * @param {VersionTime} version
     */
    receive(version) {
      const remoteMillis = typeof version?.at === "string"
        ? Date.parse(version.at)
        : NaN;

      if (!Number.isFinite(remoteMillis)) return;

      const counter = version?.n;
      const remoteN = typeof counter === "number" &&
          Number.isInteger(counter) && counter >= 0
        ? counter
        : 0;
      const next = Math.max(currentMillis, remoteMillis);

      if (next === currentMillis && next === remoteMillis) {
        currentN = Math.max(currentN, remoteN) + 1;
      } else if (next === currentMillis) {
        currentN += 1;
      } else {
        currentN = remoteN + 1;
      }

      currentMillis = next;
    },

    /**
     * Move forward to a state observed elsewhere (e.g. another tab's persisted
     * clock) without counting it as a local event.
     *
     * @param {unknown} state
     */
    merge(state) {
      if (!isClockState(state)) return;

      if (state.millis > currentMillis) {
        currentMillis = state.millis;
        currentN = state.n;
        return;
      }

      if (state.millis === currentMillis) {
        currentN = Math.max(currentN, state.n);
      }
    },

    /**
     * Replace the clock, e.g. when loading another account's state.
     *
     * @param {unknown} [state]
     */
    reset(state) {
      if (isClockState(state)) {
        currentMillis = state.millis;
        currentN = state.n;
        return;
      }

      currentMillis = now();
      currentN = 0;
    },
  };
}
