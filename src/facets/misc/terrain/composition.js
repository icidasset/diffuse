import { Heerich } from "~/vendor/heerich/heerich.js";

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

/** @param {string} value */
function escapeXml(value) {
  return value.replace(/[&<>"']/g, (ch) => {
    switch (ch) {
      case "&":
        return "&amp;";
      case "<":
        return "&lt;";
      case ">":
        return "&gt;";
      case '"':
        return "&quot;";
      default:
        return "&apos;";
    }
  });
}

/**
 * @param {string} name
 * @param {number} maxChars
 * @returns {string[]}
 */
function wrapTowerLabel(name, maxChars) {
  /** @type {string[]} */
  const lines = [];
  let current = "";
  for (const word of name.split(/\s+/).filter(Boolean)) {
    if (!current) {
      current = word;
    } else if ((current + " " + word).length <= maxChars) {
      current += " " + word;
    } else {
      lines.push(current);
      current = word;
    }
  }
  if (current) lines.push(current);
  /** @type {string[]} */
  const wrapped = [];
  for (const line of lines) {
    if (line.length <= maxChars) {
      wrapped.push(line);
      continue;
    }
    for (let i = 0; i < line.length; i += maxChars) {
      wrapped.push(line.slice(i, i + maxChars));
    }
  }
  return wrapped.length ? wrapped : [name];
}

/**
 * Deterministic PRNG (mulberry32).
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
 * @param {number} value
 * @param {number} min
 * @param {number} max
 */
function clamp(value, min, max) {
  return Math.min(max, Math.max(min, value));
}

/**
 * @param {number} edge0
 * @param {number} edge1
 * @param {number} value
 */
function smoothstep(edge0, edge1, value) {
  const t = clamp((value - edge0) / (edge1 - edge0), 0, 1);
  return t * t * (3 - 2 * t);
}

const GRAD2 = Array.from({ length: 256 }, (_, i) => {
  const angle = (i / 256) * Math.PI * 2;
  return [Math.cos(angle), Math.sin(angle)];
});

/**
 * Seeded 2D simplex noise, returning roughly -1..1.
 * @param {number} seed
 */
function makeNoise2D(seed) {
  const rand = seededRandom(seed);
  const perm = Array.from({ length: 256 }, (_, i) => i);
  for (let i = 255; i > 0; i--) {
    const j = Math.floor(rand() * (i + 1));
    const swap = perm[i];
    perm[i] = perm[j];
    perm[j] = swap;
  }
  const p = new Uint8Array(512);
  for (let i = 0; i < 512; i++) p[i] = perm[i & 255];

  const F2 = 0.5 * (Math.sqrt(3) - 1);
  const G2 = (3 - Math.sqrt(3)) / 6;

  /** @param {number} xin @param {number} yin */
  return (xin, yin) => {
    const s = (xin + yin) * F2;
    const i = Math.floor(xin + s);
    const j = Math.floor(yin + s);
    const t = (i + j) * G2;
    const x0 = xin - (i - t);
    const y0 = yin - (j - t);
    const i1 = x0 > y0 ? 1 : 0;
    const j1 = x0 > y0 ? 0 : 1;
    const x1 = x0 - i1 + G2;
    const y1 = y0 - j1 + G2;
    const x2 = x0 - 1 + 2 * G2;
    const y2 = y0 - 1 + 2 * G2;
    const ii = i & 255;
    const jj = j & 255;

    let n0 = 0;
    let t0 = 0.5 - x0 * x0 - y0 * y0;
    if (t0 > 0) {
      const g = GRAD2[p[ii + p[jj]]];
      t0 *= t0;
      n0 = t0 * t0 * (g[0] * x0 + g[1] * y0);
    }

    let n1 = 0;
    let t1 = 0.5 - x1 * x1 - y1 * y1;
    if (t1 > 0) {
      const g = GRAD2[p[ii + i1 + p[jj + j1]]];
      t1 *= t1;
      n1 = t1 * t1 * (g[0] * x1 + g[1] * y1);
    }

    let n2 = 0;
    let t2 = 0.5 - x2 * x2 - y2 * y2;
    if (t2 > 0) {
      const g = GRAD2[p[ii + 1 + p[jj + 1]]];
      t2 *= t2;
      n2 = t2 * t2 * (g[0] * x2 + g[1] * y2);
    }

    return 70 * (n0 + n1 + n2);
  };
}

const VOXEL_SCALE = 2;
const TILE = 20 / VOXEL_SCALE;
const CAMERA_ANGLE = 315;

const STROKE_WIDTH = 0.3;
const TERRAIN_STROKE_WIDTH = 0.15;
const MAX_HEIGHT = 5;
const LOWLAND_HEIGHT = 1;
const MAX_LEVEL = MAX_HEIGHT * VOXEL_SCALE;
const ISLAND_MARGIN = 2;
const ISLAND_SHAPE = 2.2;

const WING_GAP = 4;
const NOISE_SCALE = 7;
const PADDING = 14;

/**
 * @param {string} name
 */
function solidStyle(name) {
  const stroke = `var(--comp-${name}-stroke)`;
  return {
    default: {
      fill: `var(--comp-${name}-front)`,
      stroke,
      strokeWidth: STROKE_WIDTH,
    },
    top: {
      fill: `var(--comp-${name}-top)`,
      stroke,
      strokeWidth: STROKE_WIDTH,
    },
    bottom: {
      fill: `var(--comp-${name}-side)`,
      stroke,
      strokeWidth: STROKE_WIDTH,
    },
    left: {
      fill: `var(--comp-${name}-side)`,
      stroke,
      strokeWidth: STROKE_WIDTH,
    },
    right: {
      fill: `var(--comp-${name}-side)`,
      stroke,
      strokeWidth: STROKE_WIDTH,
    },
    front: {
      fill: `var(--comp-${name}-front)`,
      stroke,
      strokeWidth: STROKE_WIDTH,
    },
    back: {
      fill: `var(--comp-${name}-side)`,
      stroke,
      strokeWidth: STROKE_WIDTH,
    },
  };
}

/**
 * @param {string} name
 */
function ghostStyle(name) {
  return {
    default: {
      fill: `var(--comp-${name}-ghost-fill)`,
      stroke: `var(--comp-${name}-ghost-stroke)`,
      strokeWidth: STROKE_WIDTH,
      strokeDasharray: "1.2 1.2",
    },
  };
}

const INTERFACE_STYLE = solidStyle("interface");
const FEATURE_STYLE = solidStyle("feature");
const INTERFACE_GHOST_STYLE = ghostStyle("interface");
const FEATURE_GHOST_STYLE = ghostStyle("feature");

/** @param {string} name @param {boolean} [dashed] */
function glassStyle(name, dashed = false) {
  const stroke = `var(--comp-${name}-glass-stroke)`;
  const top = `var(--comp-${name}-glass-top)`;
  const front = `var(--comp-${name}-glass-front)`;
  const side = `var(--comp-${name}-glass-side)`;
  /** @param {string} fill */
  const face = (fill) => ({
    fill,
    stroke,
    strokeWidth: STROKE_WIDTH,
    ...(dashed ? { strokeDasharray: "1.2 1.2" } : {}),
  });
  return {
    default: face(front),
    top: face(top),
    bottom: face(side),
    left: face(side),
    right: face(side),
    front: face(front),
    back: face(side),
  };
}

const INTERFACE_GLASS_STYLE = glassStyle("interface");
const FEATURE_GLASS_STYLE = glassStyle("feature");
const INTERFACE_GLASS_GHOST_STYLE = glassStyle("interface", true);
const FEATURE_GLASS_GHOST_STYLE = glassStyle("feature", true);

/** @param {boolean} dashed */
function transparentVoxelStyle(dashed) {
  /** @param {string} fill */
  const face = (fill) => ({
    fill: `var(--comp-transparent-${fill})`,
    stroke: "var(--comp-transparent-stroke)",
    strokeWidth: STROKE_WIDTH,
    ...(dashed ? { strokeDasharray: "1.2 1.2" } : {}),
  });
  return {
    default: face("side"),
    top: face("top"),
    bottom: face("side"),
    left: face("side"),
    right: face("side"),
    front: face("side"),
    back: face("side"),
  };
}

const TRANSPARENT_VOXEL_STYLE = transparentVoxelStyle(false);
const TRANSPARENT_VOXEL_DASHED_STYLE = transparentVoxelStyle(true);

/** @param {string} fill */
function shadeFill(fill) {
  return `color-mix(in oklab, var(--comp-terrain-shade) 7%, ${fill})`;
}

/** @type {Map<number, any>} */
const TERRAIN_STYLE_CACHE = new Map();

/** @param {number} level */
function terrainStyle(level) {
  const key = clamp(level, 1, MAX_LEVEL);
  const cached = TERRAIN_STYLE_CACHE.get(key);
  if (cached) return cached;

  const fill = "var(--comp-terrain-base)";
  const style = {
    default: {
      fill: shadeFill(fill),
      stroke: "var(--comp-terrain-stroke)",
      strokeWidth: TERRAIN_STROKE_WIDTH,
    },
    top: {
      fill,
      stroke: "var(--comp-terrain-stroke)",
      strokeWidth: TERRAIN_STROKE_WIDTH,
    },
    slope: {
      fill,
      stroke: "var(--comp-terrain-stroke)",
      strokeWidth: TERRAIN_STROKE_WIDTH,
    },
  };
  TERRAIN_STYLE_CACHE.set(key, style);
  return style;
}

const LIGHT = (() => {
  const v = [-0.45, -1, -0.35];
  const len = Math.hypot(v[0], v[1], v[2]);
  return [v[0] / len, v[1] / len, v[2] / len];
})();
const LIT_STRENGTH = 0.35;

/** @type {Map<string, any>} */
const TINT_CACHE = new Map();

/**
 * Tint a slanted terrain face by how far it turns toward the light.
 * @param {any} style
 * @param {number[]} normal
 */
function litStyle(style, normal) {
  if (!style || !style.fill) return style;
  const dot = normal[0] * LIGHT[0] + normal[1] * LIGHT[1] +
    normal[2] * LIGHT[2] + LIGHT[1];
  const p = Math.round(
    clamp(Math.abs(dot) * 160 * LIT_STRENGTH, 0, 48 * LIT_STRENGTH) / 6,
  ) * 6;
  if (!p) return style;

  const litUp = dot > 0;
  const cacheKey = `${style.fill}|${p}|${litUp ? 1 : 0}`;
  const cached = TINT_CACHE.get(cacheKey);
  if (cached) return cached;

  const fill = litUp
    ? `color-mix(in oklab, white ${p}%, ${style.fill})`
    : `color-mix(in oklab, var(--comp-terrain-shade) ${p}%, ${style.fill})`;
  const lit = { ...style, fill };
  TINT_CACHE.set(cacheKey, lit);
  return lit;
}

/**
 * Place a box by absolute cell coordinate.
 * @param {Heerich} h
 * @param {{x?: number, z?: number, w?: number, d?: number, y: number, height?: number, style?: any, meta?: any, slope?: any, scale?: [number, number, number], scaleOrigin?: [number, number, number]}} opts
 */
function box(
  h,
  {
    x = 0,
    z = 0,
    w = 1,
    d = 1,
    y,
    height = 1,
    style,
    meta,
    slope,
    scale,
    scaleOrigin,
  },
) {
  h.applyGeometry(
    /** @type {any} */ ({
      type: "box",
      position: [x, y, z],
      size: [w, height, d],
      style,
      meta,
      slope,
      scale,
      scaleOrigin,
    }),
  );
}

const BIRD_SIZE = 0.06;
const BIRD_FLAP = 0.01;
const BIRD_CLEARANCE = 1.5;
const BIRD_RULES = {
  see: 1.6,
  neighbours: 7,
  blind: -0.55,
  space: 0.45,
  separation: 4.5,
  alignment: 0.9,
  cohesion: 2.5,
  wander: 8,
  wanderRate: 2.5,
  goal: 0.35,
  avoid: 9,
  feel: 1.3,
  climb: 1.4,
  minSpeed: 1.4,
  maxSpeed: 5.8,
  maxForce: 18,
};

/**
 * @typedef {{
 *   x: number, y: number, z: number,
 *   vx: number, vz: number,
 *   flock: number, k: number, id: number
 * }} Bird
 */

const BIRD_WARMUP_STEPS = 200;
const BIRD_WARMUP_DT = 0.05;

/**
 * @typedef {{
 *   seed: number, cx: number, cz: number, rx: number, rz: number, count: number,
 *   groundAt: (x: number, z: number) => number,
 *   surfAt: (x: number, z: number) => number
 * }} BirdFlockOptions
 */

/**
 * Live boids flock, after Craig Reynolds: separation, alignment and cohesion
 * with a few nearest neighbours, a weak pull toward a drifting goal, and
 * obstacle steering around terrain and canopies.
 * @param {BirdFlockOptions} opts
 */
function createBirdFlock({
  seed,
  cx,
  cz,
  rx,
  rz,
  count,
  groundAt,
  surfAt,
}) {
  const rand = seededRandom(seed);
  const wind = makeNoise2D(hashString(`${seed}:wind`));
  const FLOCKS = 2;
  const firstCount = Math.max(
    1,
    Math.min(count - 1, Math.round(count * (0.42 + rand() * 0.16))),
  );
  const flockSizes = [firstCount, Math.max(0, count - firstCount)];
  const flyRx = rx * 0.62;
  const flyRz = rz * 0.62;
  const flockParams = Array.from({ length: FLOCKS }, (_, index) => ({
    orbit: 0.38 + rand() * 0.16,
    dir: index % 2 === 0 ? 1 : -1,
    omega: 0.26 + rand() * 0.12,
    phase: rand() * Math.PI * 2,
  }));

  /** @type {Bird[]} */
  const birds = [];
  let id = 0;
  const flapSeed = hashString(`${seed}:flap`) % 1000;
  for (let flock = 0; flock < FLOCKS; flock++) {
    const size = flockSizes[flock];
    if (!size) continue;
    const params = flockParams[flock];
    const gx = cx + Math.cos(params.phase) * flyRx * params.orbit;
    const gz = cz + Math.sin(params.phase) * flyRz * params.orbit;
    const tangent = params.phase + params.dir * Math.PI * 0.5;
    const dirX = Math.cos(tangent);
    const dirZ = Math.sin(tangent);
    const speed = 2.4 + rand() * 1.4;
    const spread = 1.2 + Math.sqrt(size) * 0.32;
    for (let i = 0; i < size; i++) {
      const angle = rand() * Math.PI * 2;
      const distance = Math.sqrt(rand()) * spread;
      const x = gx + Math.cos(angle) * distance;
      const z = gz + Math.sin(angle) * distance;
      const height = Math.max(
        groundAt(x, z) + BIRD_CLEARANCE,
        surfAt(x, z) + 0.3,
      );
      birds.push({
        x,
        y: MAX_HEIGHT + 1 - height,
        z,
        vx: dirX * speed + (rand() - 0.5),
        vz: dirZ * speed + (rand() - 0.5),
        flock,
        k: id * 3.1 + flapSeed * 0.05,
        id: id++,
      });
    }
  }

  let clock = 0;

  /** @param {number} dt */
  function step(dt) {
    clock += dt;
    const goals = flockParams.map((params) => {
      const angle = params.phase + params.dir * params.omega * clock;
      return {
        x: cx + Math.cos(angle) * flyRx * params.orbit,
        z: cz + Math.sin(angle) * flyRz * params.orbit,
      };
    });
    const ax = new Float32Array(birds.length);
    const az = new Float32Array(birds.length);

    for (let i = 0; i < birds.length; i++) {
      const b = birds[i];
      const speed = Math.hypot(b.vx, b.vz) || 1;
      const hx = b.vx / speed;
      const hz = b.vz / speed;

      /** @type {{ o: Bird, d: number, ddx: number, ddz: number }[]} */
      const near = [];
      for (let j = 0; j < birds.length; j++) {
        if (i === j) continue;
        const o = birds[j];
        const ddx = o.x - b.x;
        const ddz = o.z - b.z;
        const d = Math.hypot(ddx, ddz);
        if (d > BIRD_RULES.see || d < 1e-6) continue;
        if ((ddx * hx + ddz * hz) / d < BIRD_RULES.blind) continue;
        if (
          near.length === BIRD_RULES.neighbours &&
          d >= near[near.length - 1].d
        ) continue;
        let k = near.length;
        if (k === BIRD_RULES.neighbours) k--;
        while (k > 0 && near[k - 1].d > d) {
          near[k] = near[k - 1];
          k--;
        }
        near[k] = { o, d, ddx, ddz };
      }

      let fx = 0;
      let fz = 0;
      if (near.length) {
        let cxSum = 0;
        let czSum = 0;
        let hxSum = 0;
        let hzSum = 0;
        for (const { o, d, ddx, ddz } of near) {
          cxSum += ddx;
          czSum += ddz;
          hxSum += o.vx;
          hzSum += o.vz;
          if (d < BIRD_RULES.space) {
            const push = (BIRD_RULES.space / d - 1) * BIRD_RULES.separation;
            fx -= (ddx / d) * push;
            fz -= (ddz / d) * push;
          }
        }
        const n = near.length;
        fx += (cxSum / n) * BIRD_RULES.cohesion;
        fz += (czSum / n) * BIRD_RULES.cohesion;
        fx += (hxSum / n - b.vx) * BIRD_RULES.alignment;
        fz += (hzSum / n - b.vz) * BIRD_RULES.alignment;
      }

      const wander = wind(clock * BIRD_RULES.wanderRate, b.k + 31) *
        BIRD_RULES.wander;
      fx += -hz * wander;
      fz += hx * wander;

      const goal = goals[b.flock];
      const gdx = goal.x - b.x;
      const gdz = goal.z - b.z;
      const gd = Math.hypot(gdx, gdz) || 1;
      const pull = BIRD_RULES.goal * clamp((gd - 3) / 4, 0, 1.5);
      fx += (gdx / gd) * pull;
      fz += (gdz / gd) * pull;

      // Stay over the diorama rather than drifting out of frame.
      const nx = (b.x - cx) / (rx * 0.92);
      const nz = (b.z - cz) / (rz * 0.92);
      const edge = Math.pow(Math.abs(nx), ISLAND_SHAPE) +
        Math.pow(Math.abs(nz), ISLAND_SHAPE);
      if (edge > 0.72) {
        const push = (edge - 0.72) * 5;
        fx -= nx * push;
        fz -= nz * push;
      }

      // Steer around anything taller than the bird (trees and cliffs).
      const alt = MAX_HEIGHT + 1 - b.y;
      const tx0 = Math.floor(b.x);
      const tz0 = Math.floor(b.z);
      for (let ox = -1; ox <= 1; ox++) {
        for (let oz = -1; oz <= 1; oz++) {
          const wx = tx0 + ox;
          const wz = tz0 + oz;
          const over = surfAt(wx + 0.5, wz + 0.5) + 0.3 - alt;
          if (over <= 0) continue;
          const ddx = b.x - (wx + 0.5);
          const ddz = b.z - (wz + 0.5);
          const d = Math.hypot(ddx, ddz);
          if (d < 1.4 && d > 1e-6) {
            const w = ((1.4 - d) / 1.4) * BIRD_RULES.avoid *
              Math.min(1, over + 0.3);
            fx += (ddx / d) * w;
            fz += (ddz / d) * w;
          }
        }
      }
      /** @param {number} turn */
      const feel = (turn) => {
        const c = Math.cos(turn);
        const sn = Math.sin(turn);
        const dx = hx * c - hz * sn;
        const dz = hx * sn + hz * c;
        return surfAt(
          b.x + dx * BIRD_RULES.feel,
          b.z + dz * BIRD_RULES.feel,
        ) + 0.3 - alt;
      };
      const ahead = feel(0);
      const left = feel(-0.6);
      const right = feel(0.6);
      if (Math.max(ahead, left, right) > 0) {
        const side = left < right ? -1 : 1;
        const w = BIRD_RULES.avoid *
          Math.min(1, Math.max(ahead, 0) + 0.4);
        fx += -hz * side * w;
        fz += hx * side * w;
        if (ahead > 0) {
          fx -= hx * w * 0.4;
          fz -= hz * w * 0.4;
        }
      }

      const force = Math.hypot(fx, fz);
      if (force > BIRD_RULES.maxForce) {
        fx *= BIRD_RULES.maxForce / force;
        fz *= BIRD_RULES.maxForce / force;
      }
      ax[i] = fx;
      az[i] = fz;
    }

    for (let i = 0; i < birds.length; i++) {
      const b = birds[i];
      b.vx += ax[i] * dt;
      b.vz += az[i] * dt;
      const speed = Math.hypot(b.vx, b.vz) || 1;
      const clamped = clamp(speed, BIRD_RULES.minSpeed, BIRD_RULES.maxSpeed) /
        speed;
      b.vx *= clamped;
      b.vz *= clamped;
      b.x += b.vx * dt;
      b.z += b.vz * dt;

      const ground = Math.max(
        groundAt(b.x, b.z),
        groundAt(b.x + b.vx * 0.4, b.z + b.vz * 0.4),
      );
      const want = MAX_HEIGHT + 1 - ground - BIRD_CLEARANCE;
      let dy = (want - b.y) * (1 - Math.exp(-dt / 0.6));
      dy = clamp(dy, -BIRD_RULES.climb * dt, BIRD_RULES.climb * 1.5 * dt);
      b.y += dy;
      const floor = MAX_HEIGHT + 1 - surfAt(b.x, b.z) - 0.3;
      if (b.y > floor) b.y = floor;
    }
  }

  return {
    birds,
    step,
    get clock() {
      return clock;
    },
  };
}

/**
 * @param {Bird} bird
 * @param {(point: [number, number, number]) => { x: number, y: number }} project
 * @param {number} clock
 */
function birdPath(bird, project, clock) {
  const speed = Math.hypot(bird.vx, bird.vz) || 1;
  const hx = bird.vx / speed;
  const hz = bird.vz / speed;
  const s = BIRD_SIZE;
  const flap = Math.sin(clock * 13 + bird.k) * BIRD_FLAP;
  const tip = project([bird.x + hx * s, bird.y, bird.z + hz * s]);
  const left = project([
    bird.x - hx * s * 0.6 - hz * s * 0.8,
    bird.y - flap,
    bird.z - hz * s * 0.6 + hx * s * 0.8,
  ]);
  const right = project([
    bird.x - hx * s * 0.6 + hz * s * 0.8,
    bird.y - flap,
    bird.z - hz * s * 0.6 - hx * s * 0.8,
  ]);
  return `M${tip.x.toFixed(1)} ${tip.y.toFixed(1)}L${left.x.toFixed(1)} ${
    left.y.toFixed(1)
  }L${right.x.toFixed(1)} ${right.y.toFixed(1)}Z`;
}

/**
 * @typedef {{ facet: import("~/definitions/types.d.ts").Facet, x: number, z: number, kind: "interface" | "feature", row: number, baseLevel?: number, topLevel?: number }} TreePlacement
 */

/**
 * @param {import("~/definitions/types.d.ts").Facet[]} facets
 */
function compositionKey(facets) {
  return facets
    .map((c) =>
      `${c.kind ?? ""}:${c.id}:${c.favourite ? 1 : 0}:${
        c.enabled === false ? 0 : 1
      }`
    )
    .join("|");
}

/** @type {{ key: string, result: { svg: string, aspect: number }, scene?: BirdFlockOptions } | null} */
let cache = null;

/**
 * Build one shared voxel terrain from a collection of facets.
 * @param {import("~/definitions/types.d.ts").Facet[]} facets
 * @returns {{ svg: string, aspect: number }}
 */
export function facetComposition(facets) {
  const key = compositionKey(facets);
  if (cache && cache.key === key) return cache.result;

  const interfaces = facets.filter((c) => c.kind !== "prelude");
  const features = facets.filter((c) => c.kind === "prelude");
  const total = interfaces.length + features.length;
  if (total === 0) {
    const empty = { svg: "", aspect: 1 };
    cache = { key, result: empty };
    return empty;
  }

  const seed = facets
    .map((c) => `${c.kind ?? ""}:${c.id}`)
    .sort()
    .join("|");
  const rand = seededRandom(hashString(seed));
  /** @param {number} min @param {number} max */
  const randInt = (min, max) => min + Math.floor(rand() * (max - min + 1));

  const rows = Math.max(1, Math.round(Math.sqrt(total / 1.5)));
  /** @param {number} count */
  const rowCountsFor = (count) => {
    const base = Math.floor(count / rows);
    const extra = count % rows;
    return Array.from(
      { length: rows },
      (_, row) => base + (row < extra ? 1 : 0),
    );
  };

  /**
   * Scatter one wing into rows with randomized spacing and jitter, keeping
   * every pair of 3x3 landmark pads from overlapping.
   * @param {import("~/definitions/types.d.ts").Facet[]} items
   * @param {number[]} rowCounts
   * @param {"interface" | "feature"} kind
   * @returns {TreePlacement[]}
   */
  const scatterWing = (items, rowCounts, kind) => {
    if (items.length === 0) return [];
    /** @type {TreePlacement[]} */
    const wing = [];
    /** @type {TreePlacement[][]} */
    const rowGroups = [];
    let index = 0;
    let rowBaseZ = randInt(0, 2);

    for (let row = 0; row < rows; row++) {
      const count = rowCounts[row];
      if (!count) continue;
      let cursorX = randInt(0, 2);
      /** @type {TreePlacement[]} */
      const rowItems = [];
      for (let i = 0; i < count; i++) {
        const x = cursorX;
        const desiredZ = rowBaseZ + randInt(-1, 1);
        let z = rowBaseZ;
        for (
          const candidate of [desiredZ, rowBaseZ, rowBaseZ + 1, rowBaseZ - 1]
        ) {
          const collides = wing.some((other) =>
            Math.abs(other.x - x) < 3 && Math.abs(other.z - candidate) < 3
          );
          if (!collides) {
            z = candidate;
            break;
          }
        }
        const placement = { facet: items[index++], x, z, kind, row };
        rowItems.push(placement);
        wing.push(placement);
        cursorX = x + randInt(3, 4);
      }
      rowGroups.push(rowItems);
      let rowMaxZ = rowBaseZ;
      for (const p of rowItems) {
        if (p.z > rowMaxZ) rowMaxZ = p.z;
      }
      rowBaseZ = rowMaxZ + randInt(3, 4);
    }

    // Center each row horizontally in the wing's widest row.
    let maxWidth = 0;
    const bounds = rowGroups.map((group) => {
      let min = Infinity;
      let max = -Infinity;
      for (const p of group) {
        if (p.x < min) min = p.x;
        if (p.x > max) max = p.x;
      }
      maxWidth = Math.max(maxWidth, max - min);
      return { min, max };
    });
    rowGroups.forEach((group, i) => {
      const shift = Math.floor(
        (maxWidth - (bounds[i].max - bounds[i].min)) / 2,
      );
      for (const p of group) p.x += shift;
    });
    return wing;
  };

  /** @type {TreePlacement[]} */
  let leftPlacements;
  /** @type {TreePlacement[]} */
  let rightPlacements;
  if (interfaces.length > 0 && features.length > 0) {
    leftPlacements = scatterWing(
      interfaces,
      rowCountsFor(interfaces.length),
      "interface",
    );
    rightPlacements = scatterWing(
      features,
      rowCountsFor(features.length),
      "feature",
    );
  } else {
    // One shared clearing between two groves, even when every facet is the
    // same kind.
    const items = interfaces.length ? interfaces : features;
    const kind = interfaces.length ? "interface" : "feature";
    const half = Math.ceil(items.length / 2);
    leftPlacements = scatterWing(
      items.slice(0, half),
      rowCountsFor(half),
      kind,
    );
    const rest = items.slice(half);
    rightPlacements = scatterWing(rest, rowCountsFor(rest.length), kind);
  }

  if (rightPlacements.length > 0) {
    const maxLeftX = leftPlacements.length
      ? Math.max(...leftPlacements.map((p) => p.x))
      : 0;
    const minRightX = Math.min(...rightPlacements.map((p) => p.x));
    const shift = maxLeftX + WING_GAP - minRightX;
    for (const p of rightPlacements) p.x += shift;
  }

  const placements = [...leftPlacements, ...rightPlacements];

  let minX = Infinity;
  let maxX = -Infinity;
  let minZ = Infinity;
  let maxZ = -Infinity;
  for (const p of placements) {
    minX = Math.min(minX, p.x - 1);
    maxX = Math.max(maxX, p.x + 1);
    minZ = Math.min(minZ, p.z - 1);
    maxZ = Math.max(maxZ, p.z + 1);
  }
  minX -= ISLAND_MARGIN;
  maxX += ISLAND_MARGIN;
  minZ -= ISLAND_MARGIN;
  maxZ += ISLAND_MARGIN;

  const islandCx = (minX + maxX + 1) / 2;
  const islandCz = (minZ + maxZ + 1) / 2;
  const islandRx = (maxX - minX + 1) / 2;
  const islandRz = (maxZ - minZ + 1) / 2;

  const terrainNoise = makeNoise2D(hashString(`${seed}:terrain`));
  const detailNoise = makeNoise2D(hashString(`${seed}:detail`));
  const fineNoise = makeNoise2D(hashString(`${seed}:fine`));
  const coastNoise = makeNoise2D(hashString(`${seed}:coast`));
  const noiseFreq = 1 / (NOISE_SCALE * 2);

  /** @param {number} x @param {number} z */
  const islandRadius = (x, z) => {
    const nx = (x - islandCx) / islandRx;
    const nz = (z - islandCz) / islandRz;
    const base = Math.pow(
      Math.pow(Math.abs(nx), ISLAND_SHAPE) +
        Math.pow(Math.abs(nz), ISLAND_SHAPE),
      1 / ISLAND_SHAPE,
    );
    if (base === 0) return 0;
    const wobble = coastNoise(nx * 2.6 + 3.7, nz * 2.6 - 6.1) * 0.1;
    return base * (1 + wobble);
  };

  /**
   * Smooth height in levels, 1..MAX_HEIGHT. Positive noise rises toward
   * peaks, negative noise dips into lowland valleys, and the island rim
   * falls away toward the lowest ground.
   * @param {number} x
   * @param {number} z
   */
  const field = (x, z) => {
    const xf = x * noiseFreq;
    const zf = z * noiseFreq;
    const broad = terrainNoise(xf, zf);
    const rolling = detailNoise(xf * 2.2 + 5.3, zf * 2.2 - 7.1);
    const crags = fineNoise(xf * 5.1 - 3.7, zf * 5.1 + 9.2);
    const combined = broad * 0.5 + rolling * 0.33 + crags * 0.17;
    const n = clamp(combined * 1.85 + 0.06, -1, 1);
    const low = Math.min(LOWLAND_HEIGHT, MAX_HEIGHT - 1);
    const t = Math.pow(Math.abs(n), 1.15);
    const base = n >= 0
      ? low + 0.4 + t * (MAX_HEIGHT - low - 0.4)
      : Math.max(1, low + 0.4 - t * (low - 0.4));
    const edge = 1 - smoothstep(0.84, 1, islandRadius(x, z));
    return clamp(1 + (base - 1) * edge, 1, MAX_HEIGHT);
  };

  const cellMinX = minX * VOXEL_SCALE;
  const cellMaxX = (maxX + 1) * VOXEL_SCALE - 1;
  const cellMinZ = minZ * VOXEL_SCALE;
  const cellMaxZ = (maxZ + 1) * VOXEL_SCALE - 1;
  const cornerCols = cellMaxX - cellMinX + 2;
  const cornerRows = cellMaxZ - cellMinZ + 2;
  const cornerGrid = new Float32Array(cornerCols * cornerRows);
  /** @param {number} x @param {number} z */
  const cornerIndex = (x, z) => (x - cellMinX) * cornerRows + (z - cellMinZ);
  /** @param {number} x @param {number} z */
  const getCorner = (x, z) => cornerGrid[cornerIndex(x, z)];
  /** @param {number} x @param {number} z @param {number} value */
  const setCorner = (x, z, value) => {
    cornerGrid[cornerIndex(x, z)] = value;
  };

  for (let x = cellMinX; x <= cellMaxX + 1; x++) {
    for (let z = cellMinZ; z <= cellMaxZ + 1; z++) {
      const height = field(x / VOXEL_SCALE, z / VOXEL_SCALE) * VOXEL_SCALE;
      setCorner(x, z, Math.round(height * 8) / 8);
    }
  }

  const plotCellOffset = Math.floor(VOXEL_SCALE / 2);

  // Spike smoothing from The Sentinel, repeated until nothing moves: no
  // corner may stand more than one level above the lowest corner of its tile.
  // Run this on the natural terrain before flattening pads so the pads cannot
  // be eroded back down afterwards.
  for (let changed = true; changed;) {
    changed = false;
    for (let x = cellMinX; x <= cellMaxX; x++) {
      for (let z = cellMinZ; z <= cellMaxZ; z++) {
        const a = getCorner(x, z);
        const b = getCorner(x + 1, z);
        const c = getCorner(x, z + 1);
        const d = getCorner(x + 1, z + 1);
        const top = Math.floor(Math.min(a, b, c, d)) + 1;
        if (a > top) {
          setCorner(x, z, top);
          changed = true;
        }
        if (b > top) {
          setCorner(x + 1, z, top);
          changed = true;
        }
        if (c > top) {
          setCorner(x, z + 1, top);
          changed = true;
        }
        if (d > top) {
          setCorner(x + 1, z + 1, top);
          changed = true;
        }
      }
    }
  }

  // Marker cells in voxel coordinates: each facet is a single-cell tower.
  /** @param {TreePlacement} placement @returns {[number, number][]} */
  const markerCells = (placement) => {
    const cx = placement.x * VOXEL_SCALE + plotCellOffset;
    const cz = placement.z * VOXEL_SCALE + plotCellOffset;
    return [[cx, cz]];
  };

  // Level a pad under each marker so it sits on flat ground.
  /** @type {{ placement: TreePlacement, level: number, cx: number, cz: number, maxX: number, maxZ: number }[]} */
  const pads = placements.map((placement) => {
    const cells = markerCells(placement);
    const cx = placement.x * VOXEL_SCALE + plotCellOffset;
    const cz = placement.z * VOXEL_SCALE + plotCellOffset;
    let maxX = cx;
    let maxZ = cz;
    for (const [x, z] of cells) {
      if (x + 1 > maxX) maxX = x + 1;
      if (z + 1 > maxZ) maxZ = z + 1;
    }
    let sum = 0;
    let count = 0;
    for (let x = cx; x <= maxX; x++) {
      for (let z = cz; z <= maxZ; z++) {
        sum += getCorner(x, z);
        count++;
      }
    }
    const level = clamp(
      Math.round(sum / count),
      VOXEL_SCALE,
      MAX_LEVEL,
    );
    return { placement, level, cx, cz, maxX, maxZ };
  });

  // A transparent voxel sits on a free camera-facing neighbour cell beside
  // each favourited marker.
  const markerCellKeys = new Set();
  for (const pad of pads) {
    for (const [x, z] of markerCells(pad.placement)) {
      markerCellKeys.add(`${x},${z}`);
    }
  }
  /** @type {{ x: number, z: number, level: number, disabled: boolean }[]} */
  const transparentVoxels = [];
  const transparentCellKeys = new Set();
  for (const pad of pads) {
    if (pad.placement.facet.favourite !== true) continue;
    /** @type {[number, number][]} */
    const candidates = [];
    for (const [x, z] of markerCells(pad.placement)) {
      for (const [dx, dz] of [[1, 0], [0, -1]]) {
        const nx = x + dx;
        const nz = z + dz;
        const key = `${nx},${nz}`;
        if (markerCellKeys.has(key) || transparentCellKeys.has(key)) continue;
        if (candidates.some(([cx, cz]) => cx === nx && cz === nz)) continue;
        candidates.push([nx, nz]);
      }
    }
    if (!candidates.length) continue;
    const hash = hashString(`${pad.placement.kind}:${pad.placement.facet.id}`);
    const [vx, vz] = candidates[(hash >>> 8) % candidates.length];
    transparentCellKeys.add(`${vx},${vz}`);
    transparentVoxels.push({
      x: vx,
      z: vz,
      level: pad.level,
      disabled: pad.placement.facet.enabled === false,
    });
  }

  // Pin the marker pads and transparent voxels flat, blending them into the
  // hills around them with an apron that changes at most one level per cell.
  /** @type {{ minX: number, maxX: number, minZ: number, maxZ: number, level: number }[]} */
  const flatPins = pads.map(({ level, cx, cz, maxX, maxZ }) => ({
    minX: cx,
    maxX,
    minZ: cz,
    maxZ,
    level,
  }));
  for (const voxel of transparentVoxels) {
    flatPins.push({
      minX: voxel.x,
      maxX: voxel.x + 1,
      minZ: voxel.z,
      maxZ: voxel.z + 1,
      level: voxel.level,
    });
  }
  for (let x = cellMinX; x <= cellMaxX + 1; x++) {
    for (let z = cellMinZ; z <= cellMaxZ + 1; z++) {
      let lo = -Infinity;
      let hi = Infinity;
      for (const pin of flatPins) {
        const dx = Math.max(pin.minX - x, 0, x - pin.maxX);
        const dz = Math.max(pin.minZ - z, 0, z - pin.maxZ);
        const dist = Math.max(dx, dz);
        lo = Math.max(lo, pin.level - dist);
        hi = Math.min(hi, pin.level + dist);
      }
      const current = getCorner(x, z);
      setCorner(
        x,
        z,
        lo <= hi ? clamp(current, lo, hi) : Math.round((lo + hi) / 2),
      );
    }
  }
  for (const { placement, level } of pads) placement.baseLevel = level;

  const h = new Heerich({
    tile: TILE,
    camera: { type: "isometric", angle: CAMERA_ANGLE },
    style: terrainStyle(1).default,
  });

  for (let x = cellMinX; x <= cellMaxX; x++) {
    for (let z = cellMinZ; z <= cellMaxZ; z++) {
      if (
        islandRadius((x + 0.5) / VOXEL_SCALE, (z + 0.5) / VOXEL_SCALE) > 1
      ) continue;
      const corners = [
        getCorner(x, z),
        getCorner(x + 1, z),
        getCorner(x, z + 1),
        getCorner(x + 1, z + 1),
      ];
      const minCorner = Math.min(...corners);
      const lower = Math.floor(minCorner);
      const top = corners.map((value) => value - lower);

      if (lower > 0) {
        h.addGeometry(
          /** @type {any} */ ({
            type: "box",
            position: [x, MAX_LEVEL - lower + 1, z],
            size: [1, lower, 1],
            style: terrainStyle(lower),
          }),
        );
      }

      if (top.some((value) => value > 0)) {
        h.addGeometry(
          /** @type {any} */ ({
            type: "box",
            position: [x, MAX_LEVEL - lower, z],
            size: 1,
            style: terrainStyle(lower + 1),
            slope: { corners: top },
          }),
        );
      }
    }
  }

  for (const voxel of transparentVoxels) {
    box(h, {
      x: voxel.x,
      z: voxel.z,
      w: 1,
      d: 1,
      y: MAX_LEVEL - voxel.level,
      height: 1,
      style: voxel.disabled
        ? TRANSPARENT_VOXEL_DASHED_STYLE
        : TRANSPARENT_VOXEL_STYLE,
    });
  }

  /** @type {{ origin: { x: number, y: number }, u: { x: number, y: number }, v: { x: number, y: number }, name: string, accent: string }[]} */
  const towerLabels = [];

  /**
   * @param {TreePlacement} placement
   */
  const addStructure = (placement) => {
    const baseLevel = placement.baseLevel ?? VOXEL_SCALE;
    const groundCellY = MAX_LEVEL - baseLevel;
    const hash = hashString(`${placement.kind}:${placement.facet.id}`);
    const baseHeight = 1 + ((hash >>> 4) % 5);
    const disabled = placement.facet.enabled === false;
    const isFeature = placement.kind === "feature";
    const kindStyle = isFeature ? FEATURE_STYLE : INTERFACE_STYLE;
    const ghost = isFeature ? FEATURE_GHOST_STYLE : INTERFACE_GHOST_STYLE;
    const glass = isFeature ? FEATURE_GLASS_STYLE : INTERFACE_GLASS_STYLE;
    const dashedGlass = isFeature
      ? FEATURE_GLASS_GHOST_STYLE
      : INTERFACE_GLASS_GHOST_STYLE;
    const capStyle = disabled ? ghost : kindStyle;
    const baseStyle = disabled ? dashedGlass : glass;
    const meta = { facet: placement.facet.id, kind: placement.kind };
    const cx = placement.x * VOXEL_SCALE + plotCellOffset;
    const cz = placement.z * VOXEL_SCALE + plotCellOffset;
    let topY = groundCellY;

    /**
     * @param {number} dx
     * @param {number} dz
     * @param {number} y
     * @param {number} height
     * @param {any} style
     * @param {any} [slope]
     */
    const block = (dx, dz, y, height, style, slope) => {
      box(h, {
        x: cx + dx,
        z: cz + dz,
        w: 1,
        d: 1,
        y,
        height,
        style,
        meta,
        slope,
      });
      if (y < topY) topY = y;
    };

    // Towers: a random neutral base matching the text color, with a
    // quarter-height accent cap on top.
    block(0, 0, groundCellY - (baseHeight - 1), baseHeight, baseStyle);
    box(h, {
      x: cx,
      z: cz,
      w: 1,
      d: 1,
      y: groundCellY - baseHeight,
      height: 1,
      style: capStyle,
      meta,
      scale: [1, 0.25, 1],
      scaleOrigin: [0.5, 1, 0.5],
    });
    topY = Math.min(topY, groundCellY - baseHeight + 0.75);
    placement.topLevel = MAX_LEVEL + 1 - topY;

    // Label the topmost base block on its camera-facing right side face.
    const labelY = groundCellY - baseHeight + 1;
    const origin = h.project([cx + 1, labelY, cz]);
    const uEnd = h.project([cx + 1, labelY, cz + 1]);
    const vEnd = h.project([cx + 1, labelY + 1, cz]);
    towerLabels.push({
      origin,
      u: { x: (uEnd.x - origin.x) / 100, y: (uEnd.y - origin.y) / 100 },
      v: { x: (vEnd.x - origin.x) / 100, y: (vEnd.y - origin.y) / 100 },
      name: placement.facet.name ?? placement.facet.id,
      accent: isFeature
        ? "var(--comp-feature-base)"
        : "var(--comp-interface-base)",
    });
  };

  for (const placement of placements) addStructure(placement);

  // Light slanted terrain faces from the upper left, as in the demo. Scenery
  // and markers keep their own colours.
  const baseFaces = h.getFaces();
  const faces = baseFaces.map((face) => {
    const meta = /** @type {any} */ (face.voxel?.meta);
    if (face.type !== "slope" || !face.n || meta?.facet) return face;
    return { ...face, style: litStyle(face.style, face.n) };
  });

  // ─── Overlay: birds and magnifying lens ───
  const area = (maxX - minX + 1) * (maxZ - minZ + 1);
  const birdCount = clamp(Math.round(Math.sqrt(area) * 1.3), 18, 52);
  /** @type {Map<string, number>} */
  const structureObstacleLevels = new Map();
  for (const placement of placements) {
    const top = (placement.topLevel ?? MAX_LEVEL) / VOXEL_SCALE;
    for (let dx = -1; dx <= 1; dx++) {
      for (let dz = -1; dz <= 1; dz++) {
        const cellKey = `${placement.x + dx},${placement.z + dz}`;
        const previous = structureObstacleLevels.get(cellKey);
        if (previous === undefined || top > previous) {
          structureObstacleLevels.set(cellKey, top);
        }
      }
    }
  }
  /** @param {number} x @param {number} z */
  const groundAt = (x, z) => field(x, z);
  /** @param {number} x @param {number} z */
  const surfAt = (x, z) => {
    const ground = groundAt(x, z);
    const structure = structureObstacleLevels.get(
      `${Math.floor(x)},${Math.floor(z)}`,
    );
    return structure !== undefined ? Math.max(ground, structure) : ground;
  };
  /** @type {BirdFlockOptions} */
  const flockOptions = {
    seed: hashString(`${seed}:birds`),
    cx: islandCx,
    cz: islandCz,
    rx: islandRx,
    rz: islandRz,
    count: birdCount,
    groundAt,
    surfAt,
  };
  const flock = createBirdFlock(flockOptions);
  for (let i = 0; i < BIRD_WARMUP_STEPS; i++) flock.step(BIRD_WARMUP_DT);
  const birds = flock.birds;
  /** @type {(point: [number, number, number]) => { x: number, y: number }} */
  const project = (point) =>
    h.project([
      point[0] * VOXEL_SCALE,
      point[1] * VOXEL_SCALE - (VOXEL_SCALE - 1),
      point[2] * VOXEL_SCALE,
    ]);

  let birdsPath = "";
  for (const bird of birds) {
    birdsPath += birdPath(bird, project, flock.clock);
  }

  const layerId = hashString(key).toString(36);
  const lensClipId = `composition-lens-clip-${layerId}`;
  const sceneLayerId = `composition-scene-${layerId}`;
  const birdsLayerId = `composition-birds-${layerId}`;

  const faceBounds = h.getBounds(0, faces);
  // Leave a little sky around the birds as they wheel around the scene.
  const boxMinX = faceBounds.x;
  const boxMaxX = faceBounds.x + faceBounds.w;
  const boxMinY = faceBounds.y - 10;
  const boxMaxY = faceBounds.y + faceBounds.h;
  /** @type {[number, number, number, number]} */
  const viewBox = [
    boxMinX - PADDING,
    boxMinY - PADDING,
    boxMaxX - boxMinX + PADDING * 2,
    boxMaxY - boxMinY + PADDING * 2,
  ];
  const birdsOverlay =
    `<svg class="composition-birds-svg" xmlns="http://www.w3.org/2000/svg" viewBox="${
      viewBox.join(" ")
    }" style="width:100%; height:100%;" aria-hidden="true">
    <g class="composition-overlay composition-overlay--birds" pointer-events="none">
      <g class="composition-birds"><path id="${birdsLayerId}" class="composition-bird" style="fill:var(--comp-bird-fill);stroke:var(--comp-bird-stroke);stroke-linejoin:round;stroke-width:0.5;vector-effect:non-scaling-stroke" d="${birdsPath}"/></g>
    </g>
  </svg>`;
  const lensOverlay =
    `<svg class="composition-lens-svg" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="${
      viewBox.join(" ")
    }" style="width:100%; height:100%;" aria-hidden="true">
    <defs>
      <clipPath id="${lensClipId}" clipPathUnits="userSpaceOnUse">
        <circle cx="0" cy="0" r="1"/>
      </clipPath>
    </defs>
    <g class="composition-lens">
      <g class="composition-lens__body">
        <circle class="composition-lens__glass" cx="0" cy="0" r="1"/>
        <g clip-path="url(#${lensClipId})">
          <g class="composition-lens__content">
            <use href="#${sceneLayerId}" xlink:href="#${sceneLayerId}"/>
            <use href="#${birdsLayerId}" xlink:href="#${birdsLayerId}"/>
          </g>
        </g>
        <circle class="composition-lens__ring" cx="0" cy="0" r="1"/>
        <line class="composition-lens__handle" x1="0.72" y1="0.72" x2="1.4" y2="1.4"/>
      </g>
    </g>
  </svg>`;

  /** @param {any} face */
  const faceAttributes = (face) => {
    const meta = /** @type {any} */ (face.voxel?.meta);
    return meta?.facet != null ? { "data-facet": meta.facet } : null;
  };
  const facesSvg = h.toSVG({
    faces,
    viewBox,
    dataAttributes: false,
    faceAttributes,
  });
  const openTag = '<g transform="translate(0, 0)">';
  const facesStart = facesSvg.indexOf(openTag);
  const facesEnd = facesSvg.lastIndexOf("</g>");
  const facesMarkup = facesStart >= 0 && facesEnd > facesStart
    ? facesSvg.slice(facesStart + openTag.length, facesEnd)
    : "";
  let labelsMarkup = "";
  for (const label of towerLabels) {
    const lines = wrapTowerLabel(label.name.toUpperCase(), 10);
    const fontSize = 14;
    const lineHeight = fontSize * 1.25;
    const blockHeight = (lines.length - 1) * lineHeight + fontSize * 0.72;
    const top = 50 - blockHeight / 2;
    const baseline0 = top + fontSize * 0.72;
    const matrix = `matrix(${label.u.x.toFixed(4)} ${label.u.y.toFixed(4)} ${
      label.v.x.toFixed(4)
    } ${label.v.y.toFixed(4)} ${label.origin.x.toFixed(2)} ${
      label.origin.y.toFixed(2)
    })`;
    let texts = "";
    for (let i = 0; i < lines.length; i++) {
      const y = baseline0 + i * lineHeight;
      texts += `<text x="50" y="${
        y.toFixed(1)
      }" text-anchor="middle" style="fill:${label.accent};font-family:ui-sans-serif,system-ui,sans-serif;font-size:${fontSize}px;font-weight:700;letter-spacing:0.01em">${
        escapeXml(lines[i])
      }</text>`;
    }
    labelsMarkup +=
      `<g class="composition-tower-label" transform="${matrix}" pointer-events="none">${texts}</g>`;
  }
  const svg =
    `<svg class="composition-scene-svg" xmlns="http://www.w3.org/2000/svg" viewBox="${
      viewBox.join(" ")
    }" style="width:100%; height:100%;"><g id="${sceneLayerId}" transform="translate(0, 0)">${facesMarkup}${labelsMarkup}</g></svg>${birdsOverlay}${lensOverlay}`;
  const aspect = viewBox[2] / viewBox[3];

  const result = { svg, aspect };
  cache = { key, result, scene: flockOptions };
  return result;
}

const LENS_ZOOM = 4.4;
const LENS_RADIUS_PX = 74;

/**
 * Move and show the magnifying lens under a pointer.
 * @param {HTMLElement} container
 * @param {number} clientX
 * @param {number} clientY
 */
export function updateCompositionLens(container, clientX, clientY) {
  const svg = container.querySelector(".composition-lens-svg");
  const lens = container.querySelector(".composition-lens");
  const body = container.querySelector(".composition-lens__body");
  const content = container.querySelector(".composition-lens__content");
  if (!svg || !lens || !body || !content) return;
  const rect = svg.getBoundingClientRect();
  if (
    !rect.width || !rect.height ||
    clientX < rect.left || clientX > rect.right ||
    clientY < rect.top || clientY > rect.bottom
  ) {
    lens.classList.remove("is-visible");
    return;
  }
  const parts = (svg.getAttribute("viewBox") ?? "").trim().split(/[\s,]+/)
    .map(Number);
  if (parts.length !== 4 || parts.some((value) => !Number.isFinite(value))) {
    return;
  }
  const [vx, vy, vw, vh] = parts;
  const pxPerUnit = rect.width / vw;
  const radius = LENS_RADIUS_PX / pxPerUnit;
  const x = vx + ((clientX - rect.left) / rect.width) * vw;
  const y = vy + ((clientY - rect.top) / rect.height) * vh;
  body.setAttribute(
    "transform",
    `translate(${x.toFixed(2)} ${y.toFixed(2)}) scale(${radius.toFixed(3)})`,
  );
  content.setAttribute(
    "transform",
    `scale(${(LENS_ZOOM / radius).toFixed(5)}) translate(${(-x).toFixed(2)} ${
      (-y).toFixed(2)
    })`,
  );
  lens.classList.add("is-visible");
}

/** @param {HTMLElement} container */
export function hideCompositionLens(container) {
  const lens = container.querySelector(".composition-lens");
  if (lens) lens.classList.remove("is-visible");
}

/**
 * Set the composition's birds moving as a live boids flock.
 * @param {HTMLElement} container
 * @param {import("~/definitions/types.d.ts").Facet[]} facets
 * @returns {() => void} Stop function
 */
export function animateCompositionBirds(container, facets) {
  const key = compositionKey(facets);
  if (!cache || cache.key !== key) facetComposition(facets);
  const scene = cache && cache.key === key ? cache.scene : undefined;
  if (!scene) return () => {};
  const group = container.querySelector(".composition-birds");
  if (!group) return () => {};
  const path = group.querySelector("path.composition-bird");
  if (!path) return () => {};
  if (
    typeof matchMedia === "function" &&
    matchMedia("(prefers-reduced-motion: reduce)").matches
  ) return () => {};

  const flock = createBirdFlock(scene);
  for (let i = 0; i < BIRD_WARMUP_STEPS; i++) flock.step(BIRD_WARMUP_DT);
  const projector = new Heerich({
    tile: TILE,
    camera: { type: "isometric", angle: CAMERA_ANGLE },
  });
  /** @param {[number, number, number]} point */
  const project = (point) =>
    projector.project([
      point[0] * VOXEL_SCALE,
      point[1] * VOXEL_SCALE - (VOXEL_SCALE - 1),
      point[2] * VOXEL_SCALE,
    ]);
  let raf = 0;
  let last = 0;
  let stopped = false;
  /** @param {number} now */
  const frame = (now) => {
    if (stopped) return;
    const dt = Math.min(0.1, (now - (last || now)) / 1000);
    last = now;
    flock.step(dt);
    const clock = flock.clock;
    const current = flock.birds;
    let d = "";
    for (let i = 0; i < current.length; i++) {
      d += birdPath(current[i], project, clock);
    }
    path.setAttribute("d", d);
    raf = requestAnimationFrame(frame);
  };
  raf = requestAnimationFrame(frame);
  return () => {
    stopped = true;
    cancelAnimationFrame(raf);
  };
}
