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

const STROKE_WIDTH = 0.5;
const TERRAIN_STROKE_WIDTH = 0.4;
const MAX_HEIGHT = 7;
const TOWER_SIZE = 1;
const SPINE_GAP = 3;
const TERRAIN_MARGIN = 4;
const SEA_LEVEL = 1;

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
      strokeDasharray: "1.5 1.5",
    },
  };
}

const INTERFACE_STYLE = solidStyle("interface");
const FEATURE_STYLE = solidStyle("feature");
const INTERFACE_GHOST_STYLE = ghostStyle("interface");
const FEATURE_GHOST_STYLE = ghostStyle("feature");

const TERRAIN_STYLES = new Map();
const WATER_STYLE = {
  default: {
    fill: "var(--comp-water-fill)",
    stroke: "var(--comp-water-stroke)",
    strokeWidth: TERRAIN_STROKE_WIDTH,
  },
  top: {
    fill: "var(--comp-water-fill)",
    stroke: "var(--comp-water-stroke)",
    strokeWidth: TERRAIN_STROKE_WIDTH,
  },
  slope: {
    fill: "var(--comp-water-fill)",
    stroke: "var(--comp-water-stroke)",
    strokeWidth: TERRAIN_STROKE_WIDTH,
  },
};

/**
 * @param {number} level
 */
function terrainStyle(level) {
  if (level <= SEA_LEVEL) return WATER_STYLE;
  const cached = TERRAIN_STYLES.get(level);
  if (cached) return cached;

  const landRange = Math.max(1, MAX_HEIGHT - SEA_LEVEL - 1);
  const p = Math.round(((level - SEA_LEVEL - 1) / landRange) * 100);
  const top =
    `color-mix(in oklab, var(--comp-terrain-high) ${p}%, var(--comp-terrain-low))`;
  const side = `color-mix(in oklab, var(--comp-terrain-shade) 28%, ${top})`;
  const stroke = "var(--comp-terrain-stroke)";
  const style = {
    default: { fill: side, stroke, strokeWidth: TERRAIN_STROKE_WIDTH },
    top: { fill: top, stroke, strokeWidth: TERRAIN_STROKE_WIDTH },
    slope: { fill: top, stroke, strokeWidth: TERRAIN_STROKE_WIDTH },
  };
  TERRAIN_STYLES.set(level, style);
  return style;
}

/**
 * Coordinates are measured from the sculpture's bottom: `from` is the layer
 * height above the ground, `height` is the number of layers.
 * @param {Heerich} h
 * @param {{x?: number, z?: number, w: number, d: number, from?: number, height?: number, style?: object, meta?: object, slope?: any}} opts
 */
function box(
  h,
  {
    x = 0,
    z = 0,
    w,
    d,
    from = 0,
    height = 1,
    style,
    meta,
    slope,
  },
) {
  h.applyGeometry(/** @type {any} */ ({
    type: "box",
    position: [x, -(from + height - 1), z],
    size: [w, height, d],
    style,
    meta,
    slope,
  }));
}

/**
 * Smooth 2D value noise in 0..1.
 * @param {string} seed
 */
function terrainField(seed) {
  /** @param {number} ix @param {number} iz */
  const lattice = (ix, iz) => (hashString(`${seed}:${ix}:${iz}`) & 0xffff) / 0xffff;
  /** @param {number} t */
  const smooth = (t) => t * t * (3 - 2 * t);
  /**
   * @param {number} x
   * @param {number} z
   */
  const noise = (x, z) => {
    const ix = Math.floor(x);
    const iz = Math.floor(z);
    const u = smooth(x - ix);
    const v = smooth(z - iz);
    const a = lattice(ix, iz);
    const b = lattice(ix + 1, iz);
    const c = lattice(ix, iz + 1);
    const d = lattice(ix + 1, iz + 1);
    return a * (1 - u) * (1 - v) + b * u * (1 - v) + c * (1 - u) * v +
      d * u * v;
  };

  /** @param {number} x @param {number} z */
  return (x, z) => {
    const n = noise(x * 0.24, z * 0.24) * 0.72 +
      noise(x * 0.55 + 13.7, z * 0.55 - 7.3) * 0.28;
    return Math.max(0, Math.min(1, n));
  };
}

/** @type {{ key: string, result: { svg: string, aspect: number } } | null} */
let cache = null;

/**
 * Build one shared voxel terrain from a collection of facets.
 * @param {import("~/definitions/types.d.ts").Facet[]} facets
 * @returns {{ svg: string, aspect: number }}
 */
export function facetComposition(facets) {
  const key = facets
    .map((c) =>
      `${c.kind ?? ""}:${c.id}:${c.favourite ? 1 : 0}:${
        c.enabled === false ? 0 : 1
      }`
    )
    .join("|");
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

  const rows = Math.max(1, Math.round(Math.sqrt((total / 1.5))));
  /** @param {number} count */
  const rowCountsFor = (count) => {
    const base = Math.floor(count / rows);
    const extra = count % rows;
    return Array.from(
      { length: rows },
      (_, row) => base + (row < extra ? 1 : 0),
    );
  };

  const interfaceRowCounts = rowCountsFor(interfaces.length);
  const featureRowCounts = rowCountsFor(features.length);

  /**
   * @typedef {{ facet: import("~/definitions/types.d.ts").Facet, x: number, z: number, kind: "interface" | "feature", row: number }} TowerPlacement
   */

  /**
   * Scatter one wing into rows with randomized spacing and jitter, keeping
   * every pair of 3x3 tower pads from overlapping.
   * @param {import("~/definitions/types.d.ts").Facet[]} items
   * @param {number[]} rowCounts
   * @param {"interface" | "feature"} kind
   * @returns {TowerPlacement[]}
   */
  const scatterWing = (items, rowCounts, kind) => {
    if (items.length === 0) return [];
    /** @type {TowerPlacement[]} */
    const wing = [];
    /** @type {TowerPlacement[][]} */
    const rowGroups = [];
    let index = 0;
    let rowBaseZ = randInt(0, 2);

    for (let row = 0; row < rows; row++) {
      const count = rowCounts[row];
      if (!count) continue;
      let cursorX = randInt(0, 2);
      /** @type {TowerPlacement[]} */
      const rowItems = [];
      for (let i = 0; i < count; i++) {
        const x = cursorX;
        const desiredZ = rowBaseZ + randInt(-1, 1);
        let z = rowBaseZ;
        for (const candidate of [desiredZ, rowBaseZ, rowBaseZ + 1, rowBaseZ - 1]) {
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
        cursorX = x + randInt(3, 5);
      }
      rowGroups.push(rowItems);
      let rowMaxZ = rowBaseZ;
      for (const p of rowItems) {
        if (p.z > rowMaxZ) rowMaxZ = p.z;
      }
      rowBaseZ = rowMaxZ + randInt(3, 5);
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
      const shift = Math.floor((maxWidth - (bounds[i].max - bounds[i].min)) / 2);
      for (const p of group) p.x += shift;
    });
    return wing;
  };

  const interfacePlacements = scatterWing(
    interfaces,
    interfaceRowCounts,
    "interface",
  );
  const featurePlacements = scatterWing(
    features,
    featureRowCounts,
    "feature",
  );

  /** @type {TowerPlacement[]} */
  const placements = [...interfacePlacements];
  /** @type {number | null} */
  let channelStart = null;
  /** @type {number | null} */
  let channelEnd = null;

  if (interfacePlacements.length > 0 && featurePlacements.length > 0) {
    const maxInterfaceX = Math.max(...interfacePlacements.map((p) => p.x));
    const minFeatureX = Math.min(...featurePlacements.map((p) => p.x));
    const shift = maxInterfaceX + SPINE_GAP + 3 - minFeatureX;
    for (const p of featurePlacements) p.x += shift;
    channelStart = maxInterfaceX + 2;
    channelEnd = channelStart + SPINE_GAP;
    placements.push(...featurePlacements);
  } else {
    placements.push(...featurePlacements);
  }

  let minX = Infinity;
  let maxX = -Infinity;
  let minZ = Infinity;
  let maxZ = -Infinity;
  for (const p of placements) {
    minX = Math.min(minX, p.x);
    maxX = Math.max(maxX, p.x);
    minZ = Math.min(minZ, p.z);
    maxZ = Math.max(maxZ, p.z);
  }
  minX -= TERRAIN_MARGIN;
  maxX += TERRAIN_MARGIN;
  minZ -= TERRAIN_MARGIN;
  maxZ += TERRAIN_MARGIN;

  const cx = (minX + maxX) / 2;
  const cz = (minZ + maxZ) / 2;
  const rx = (maxX - minX) / 2;
  const rz = (maxZ - minZ) / 2;
  /** @param {number} x @param {number} z */
  const onIsland = (x, z) => {
    const nx = Math.abs((x - cx) / rx);
    const nz = Math.abs((z - cz) / rz);
    return Math.pow(nx, 2.5) + Math.pow(nz, 2.5) <= 1;
  };

  const field = terrainField(seed);

  const towerCells = new Map(
    placements.map((p) => [`${p.x},${p.z}`, p]),
  );

  /** @type {Map<string, number>} */
  const heights = new Map();
  /** @type {{x: number, z: number}[]} */
  const cells = [];

  for (let x = minX; x <= maxX; x++) {
    for (let z = minZ; z <= maxZ; z++) {
      const key = `${x},${z}`;
      const isTower = towerCells.has(key);
      if (!isTower && !onIsland(x, z)) continue;
      const raw = field(x, z);
      const shaped = Math.max(
        0,
        Math.min(1, 0.5 + (raw - 0.55) * 2),
      );
      const rawLevel = 1 +
        Math.round(Math.pow(shaped, 1.45) * (MAX_HEIGHT - 1));
      const inChannel = channelStart !== null &&
        channelEnd !== null &&
        x >= channelStart && x < channelEnd;
      const level = isTower
        ? Math.min(MAX_HEIGHT - 1, Math.max(2, rawLevel))
        : inChannel
        ? SEA_LEVEL
        : Math.max(SEA_LEVEL + 1, rawLevel);
      heights.set(key, level);
      cells.push({ x, z });
    }
  }

  // Level a raised 3x3 pad around each tower so nearby hills never bury it.
  const padHeights = new Map();
  for (const p of placements) {
    let localMax = 0;
    for (let dx = -1; dx <= 1; dx++) {
      for (let dz = -1; dz <= 1; dz++) {
        const level = heights.get(`${p.x + dx},${p.z + dz}`) ?? 0;
        if (level > localMax) localMax = level;
      }
    }
    padHeights.set(
      `${p.x},${p.z}`,
      Math.min(MAX_HEIGHT, Math.max(3, localMax + 1)),
    );
  }
  for (const p of placements) {
    const padHeight = padHeights.get(`${p.x},${p.z}`) ?? 3;
    for (let dx = -1; dx <= 1; dx++) {
      for (let dz = -1; dz <= 1; dz++) {
        const x = p.x + dx;
        const z = p.z + dz;
        const key = `${x},${z}`;
        if (!heights.has(key)) cells.push({ x, z });
        heights.set(key, padHeight);
      }
    }
  }

  const columns = cells.map(({ x, z }) => ({
    x,
    z,
    height: heights.get(`${x},${z}`) ?? 2,
  }));

  const h = new Heerich({
    tile: 10,
    camera: { type: "isometric", angle: 315 },
    style: terrainStyle(1).default,
  });

  for (const col of columns) {
    box(h, {
      x: col.x,
      z: col.z,
      w: 1,
      d: 1,
      from: 0,
      height: col.height,
      style: terrainStyle(col.height),
    });
  }

  h.autoSlope({
    bottom: false,
    filter: (v) =>
      !towerCells.has(`${v.x},${v.z}`) &&
      (heights.get(`${v.x},${v.z}`) ?? 0) > SEA_LEVEL,
  });

  for (const p of placements) {
    const baseHeight = heights.get(`${p.x},${p.z}`) ?? 2;
    const hash = hashString(`${p.kind}:${p.facet.id}`);
    const disabled = p.facet.enabled === false;
    const style = disabled
      ? p.kind === "feature"
        ? FEATURE_GHOST_STYLE
        : INTERFACE_GHOST_STYLE
      : p.kind === "feature"
      ? FEATURE_STYLE
      : INTERFACE_STYLE;
    const meta = { facet: p.facet.id, kind: p.kind };

    let towerHeight = 2 + (hash % 2);
    if (p.facet.favourite) towerHeight += 1;
    const tip = (hash >>> 3) % 3 === 0 && towerHeight > 1;

    if (tip) {
      box(h, {
        x: p.x,
        z: p.z,
        w: TOWER_SIZE,
        d: TOWER_SIZE,
        from: baseHeight,
        height: towerHeight - 1,
        style,
        meta,
      });
      box(h, {
        x: p.x,
        z: p.z,
        w: TOWER_SIZE,
        d: TOWER_SIZE,
        from: baseHeight + towerHeight - 1,
        height: 1,
        style,
        meta,
        slope: "tip",
      });
    } else {
      box(h, {
        x: p.x,
        z: p.z,
        w: TOWER_SIZE,
        d: TOWER_SIZE,
        from: baseHeight,
        height: towerHeight,
        style,
        meta,
      });
    }
  }

  const svg = h.toSVG({
    padding: 12,
  });

  const viewBox = /viewBox="([^"]+)"/.exec(svg)?.[1]?.split(/\s+/).map(Number);
  const aspect = viewBox && viewBox[3] > 0 ? viewBox[2] / viewBox[3] : 1;

  const result = { svg, aspect };
  cache = { key, result };
  return result;
}
