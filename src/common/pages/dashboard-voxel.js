import { Heerich } from "~/vendor/heerich/heerich.js";

const FACET_SCULPTURE_CACHE = new Map();

/**
 * Stable FNV-1a hash for seeding deterministic geometry.
 * @param {string} value
 */
function hashString(value) {
  let hash = 2166136261;
  for (let i = 0; i < value.length; i++) {
    hash ^= value.charCodeAt(i);
    hash = Math.imul(hash, 16777619);
  }
  return hash >>> 0;
}

/**
 * Tiny deterministic PRNG (mulberry32).
 * @param {number} seed
 */
function seededRandom(seed) {
  let state = seed >>> 0;
  return () => {
    state = (state + 0x6d2b79f5) >>> 0;
    let t = state;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

/**
 * @param {() => number} rand
 * @param {number} min
 * @param {number} max
 */
function randInt(rand, min, max) {
  return min + Math.floor(rand() * (max - min + 1));
}

const STROKE_WIDTH = 0.5;

const SCULPTURE_DEFAULT_STYLE = {
  fill: "var(--voxel-front)",
  stroke: "var(--voxel-stroke)",
  strokeWidth: STROKE_WIDTH,
};

const SCULPTURE_STYLE = {
  default: SCULPTURE_DEFAULT_STYLE,
  top: {
    fill: "var(--voxel-top)",
    stroke: "var(--voxel-stroke)",
    strokeWidth: STROKE_WIDTH,
  },
  bottom: {
    fill: "var(--voxel-bottom)",
    stroke: "var(--voxel-stroke)",
    strokeWidth: STROKE_WIDTH,
  },
  left: {
    fill: "var(--voxel-side)",
    stroke: "var(--voxel-stroke)",
    strokeWidth: STROKE_WIDTH,
  },
  right: {
    fill: "var(--voxel-side)",
    stroke: "var(--voxel-stroke)",
    strokeWidth: STROKE_WIDTH,
  },
  front: {
    fill: "var(--voxel-front)",
    stroke: "var(--voxel-stroke)",
    strokeWidth: STROKE_WIDTH,
  },
  back: {
    fill: "var(--voxel-side)",
    stroke: "var(--voxel-stroke)",
    strokeWidth: STROKE_WIDTH,
  },
};

/**
 * Coordinates are measured from the sculpture's bottom: `from` is the layer
 * height above the ground, `height` is the number of layers.
 * @param {Heerich} h
 * @param {{x?: number, z?: number, w: number, d: number, from?: number, height?: number, mode?: "union" | "subtract"}} opts
 */
function box(h, { x = 0, z = 0, w, d, from = 0, height = 1, mode = "union" }) {
  h.applyGeometry(/** @type {any} */ ({
    type: "box",
    position: [x, -(from + height - 1), z],
    size: [w, height, d],
    mode,
    style: mode === "union" ? SCULPTURE_STYLE : undefined,
  }));
}

/**
 * @param {() => number} rand
 * @param {number} max
 */
function pickSide(rand, max) {
  return rand() < 0.5 ? 0 : max;
}

/** @param {Heerich} h @param {() => number} rand */
function portalSculpture(h, rand) {
  const w = 3 + 2 * randInt(rand, 0, 1); // 3 or 5
  const height = 4 + randInt(rand, 0, 1); // 4 or 5
  const d = 1 + randInt(rand, 0, 1); // 1 or 2
  const doorW = w === 3 ? 1 : rand() < 0.4 ? 1 : 3;
  const doorH = height - 1 - randInt(rand, 0, 1);

  // Plinth
  box(h, { x: -1, z: -1, w: w + 2, d: d + 2, from: 0, height: 1 });
  // Wall
  box(h, { x: 0, z: 0, w, d, from: 1, height });
  // Doorway
  box(h, {
    x: Math.floor((w - doorW) / 2),
    z: -1,
    w: doorW,
    d: d + 2,
    from: 1,
    height: doorH,
    mode: "subtract",
  });
  // Optional upper square window
  if (height >= 5 && doorH <= 2 && rand() < 0.6) {
    box(h, {
      x: Math.floor(w / 2),
      z: -1,
      w: 1,
      d: d + 2,
      from: 1 + doorH,
      height: 1,
      mode: "subtract",
    });
  }
  // Side buttress on the plinth
  if (rand() < 0.7) {
    const side = pickSide(rand, w + 1);
    box(h, {
      x: side === 0 ? -1 : w,
      z: 0,
      w: 1,
      d,
      from: 1,
      height: Math.max(1, height - randInt(rand, 0, 2)),
    });
  }
  // Top corner notch
  if (rand() < 0.5) {
    const notchW = randInt(rand, 1, Math.max(1, w - 2));
    box(h, {
      x: rand() < 0.5 ? 0 : w - notchW,
      z: 0,
      w: notchW,
      d,
      from: height,
      height: 1,
      mode: "subtract",
    });
  }
}

/** @param {Heerich} h @param {() => number} rand */
function arcadeSculpture(h, rand) {
  const pairs = rand() < 0.35 ? 3 : 2;
  const openingW = pairs === 2 && rand() < 0.45 ? 2 : 1;
  const pillarW = 1;
  const w = pairs * openingW + (pairs + 1) * pillarW;
  const height = 3 + randInt(rand, 0, 2); // 3-5
  const d = 1 + randInt(rand, 0, 1);

  // Plinth
  box(h, { x: -1, z: -1, w: w + 2, d: d + 2, from: 0, height: 1 });
  // Wall
  box(h, { x: 0, z: 0, w, d, from: 1, height });
  // Cut openings between pillars
  for (let i = 0; i < pairs; i++) {
    box(h, {
      x: (i + 1) * pillarW + i * openingW,
      z: -1,
      w: openingW,
      d: d + 2,
      from: 1,
      height: height - 1,
      mode: "subtract",
    });
  }
  // Optional corner tower
  if (rand() < 0.55) {
    const side = rand() < 0.5;
    box(h, {
      x: side ? w - 1 : 0,
      z: 0,
      w: 1,
      d,
      from: 1,
      height: height + randInt(rand, 1, 2),
    });
  }
  // Optional roof block
  if (rand() < 0.35) {
    box(h, {
      x: 0,
      z: 0,
      w: Math.max(2, w - 1),
      d,
      from: 1 + height,
      height: 1,
    });
  }
}

/** @param {Heerich} h @param {() => number} rand */
function cornerSculpture(h, rand) {
  const w = 4 + randInt(rand, 0, 1);
  const d = 3 + randInt(rand, 0, 1);
  const height = 3 + randInt(rand, 0, 2);

  // Plinth
  box(h, { x: -1, z: -1, w: w + 2, d: d + 2, from: 0, height: 1 });
  // Back wall
  box(h, { x: 0, z: d - 1, w, d: 1, from: 1, height });
  // Side wall
  box(h, {
    x: 0,
    z: 0,
    w: 1,
    d,
    from: 1,
    height: Math.max(2, height - 1),
  });
  // Window in the back wall
  const windowW = randInt(rand, 1, Math.max(1, w - 2));
  const windowX = rand() < 0.5 ? 1 : w - 1 - windowW;
  box(h, {
    x: windowX,
    z: d - 1,
    w: windowW,
    d: 1,
    from: 1 + randInt(rand, 1, Math.max(1, height - 3)),
    height: randInt(rand, 1, 2),
    mode: "subtract",
  });
  // Inner block / bench
  if (rand() < 0.7) {
    box(h, {
      x: 1,
      z: 1,
      w: randInt(rand, 1, 2),
      d: 1,
      from: 1,
      height: randInt(rand, 1, 2),
    });
  }
  // Corner notch
  if (rand() < 0.45) {
    box(h, {
      x: w - 1,
      z: d - 1,
      w: 1,
      d: 1,
      from: height,
      height: 1,
      mode: "subtract",
    });
  }
}

/** @param {Heerich} h @param {() => number} rand */
function towerSculpture(h, rand) {
  const baseW = 3 + randInt(rand, 0, 1);
  const baseD = 2 + randInt(rand, 0, 1);
  const towerW = 1 + randInt(rand, 0, 1);
  const towerD = 1 + randInt(rand, 0, 1);
  const towerH = 4 + randInt(rand, 0, 2); // 4-6

  // Plinth
  box(h, { x: -1, z: -1, w: baseW + 2, d: baseD + 2, from: 0, height: 1 });
  // Base block
  box(h, { x: 0, z: 0, w: baseW, d: baseD, from: 1, height: 1 });
  // Tower
  const tx = Math.floor((baseW - towerW) / 2);
  const tz = Math.floor((baseD - towerD) / 2);
  box(h, { x: tx, z: tz, w: towerW, d: towerD, from: 2, height: towerH });

  // Vertical slit through the tower
  if (towerW === 2 && towerH >= 4 && rand() < 0.75) {
    box(h, {
      x: tx + 1,
      z: tz - 1,
      w: 1,
      d: towerD + 2,
      from: 3,
      height: towerH - 2,
      mode: "subtract",
    });
  }
  // Side fin
  if (rand() < 0.7) {
    const side = rand() < 0.5;
    const fw = 1;
    box(h, {
      x: side ? baseW : -fw,
      z: randInt(rand, 0, Math.max(0, baseD - 1)),
      w: fw,
      d: 1,
      from: 1,
      height: randInt(rand, 1, 3),
    });
  }
  // Crossbar
  if (rand() < 0.5) {
    const crossW = towerW + 2;
    box(h, {
      x: tx - 1,
      z: tz,
      w: crossW,
      d: towerD,
      from: 2 + Math.floor(towerH / 2),
      height: 1,
    });
  }
  // Top cap
  if (rand() < 0.5) {
    box(h, {
      x: tx,
      z: tz,
      w: 1,
      d: 1,
      from: 2 + towerH,
      height: randInt(rand, 1, 2),
    });
  }
}

/** @param {Heerich} h @param {() => number} rand */
function crossSculpture(h, rand) {
  const armW = 5 + 2 * randInt(rand, 0, 1); // 5 or 7
  const pillarW = 1 + randInt(rand, 0, 1); // 1 or 2
  const armLayer = 3 + randInt(rand, 0, 1); // 3 or 4
  const topHeight = 1 + randInt(rand, 0, 1);
  const depth = 1 + randInt(rand, 0, 1);

  // Plinth
  box(h, { x: 0, z: -1, w: armW, d: depth + 2, from: 0, height: 1 });
  // Vertical pillar
  const px = Math.floor((armW - pillarW) / 2);
  box(h, {
    x: px,
    z: 0,
    w: pillarW,
    d: depth,
    from: 1,
    height: armLayer + topHeight,
  });
  // Cross arm
  box(h, {
    x: 0,
    z: 0,
    w: armW,
    d: depth,
    from: armLayer,
    height: 1 + randInt(rand, 0, 1),
  });
  // Niche below the arm
  if (armLayer >= 3 && rand() < 0.6) {
    box(h, {
      x: px + Math.floor(pillarW / 2),
      z: 0,
      w: 1,
      d: depth,
      from: 1,
      height: Math.min(2, armLayer - 1),
      mode: "subtract",
    });
  }
  // Offset cap
  if (rand() < 0.5) {
    box(h, {
      x: rand() < 0.5 ? px : px + pillarW - 1,
      z: 0,
      w: 1,
      d: depth,
      from: 1 + armLayer + topHeight,
      height: 1,
    });
  }
}

/** @param {Heerich} h @param {() => number} rand */
function stepsSculpture(h, rand) {
  const layers = 3;
  let w = 5;
  let d = 2 + randInt(rand, 0, 1);
  let x = 0;
  let z = 0;
  let from = 0;

  for (let i = 0; i < layers; i++) {
    const height = i === 0 ? 1 : 1 + randInt(rand, 0, 1);
    box(h, { x, z, w, d, from, height });
    from += height;
    const nextW = Math.max(1, w - 1 - randInt(rand, 0, 1));
    const nextD = Math.max(1, d - randInt(rand, 0, 1));
    x += rand() < 0.5 ? 0 : w - nextW;
    z += Math.floor((d - nextD) / 2);
    w = nextW;
    d = nextD;
  }
  // Carve a slot in the bottom block
  if (rand() < 0.6) {
    box(h, {
      x: 1 + randInt(rand, 0, 1),
      z: -1,
      w: 1,
      d: d + 2,
      from: 1,
      height: 1,
      mode: "subtract",
    });
  }
}

/**
 * Build a deterministic Heerich scene for a facet and return its SVG markup.
 * @param {{ id: string, kind?: string }} facet
 * @returns {string}
 */
export function facetSculpture(facet) {
  const cacheKey = `${facet.kind ?? "interface"}:${facet.id}`;
  const cached = FACET_SCULPTURE_CACHE.get(cacheKey);
  if (cached) return cached;

  const seed = hashString(cacheKey);
  const rand = seededRandom(seed);
  const isPrelude = facet.kind === "prelude";

  const h = new Heerich({
    tile: 10,
    camera: { type: "oblique", angle: 315, distance: 16 },
    style: SCULPTURE_DEFAULT_STYLE,
  });

  const variant = Math.floor(rand() * 3);
  if (isPrelude) {
    if (variant === 0) towerSculpture(h, rand);
    else if (variant === 1) crossSculpture(h, rand);
    else stepsSculpture(h, rand);
  } else {
    if (variant === 0) portalSculpture(h, rand);
    else if (variant === 1) arcadeSculpture(h, rand);
    else cornerSculpture(h, rand);
  }

  const svg = h.toSVG({
    padding: 6,
    dataAttributes: false,
  });

  FACET_SCULPTURE_CACHE.set(cacheKey, svg);
  return svg;
}
