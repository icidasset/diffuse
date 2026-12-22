import { html, nothing, render as litRender } from "lit-html";
import { unsafeHTML } from "lit-html/directives/unsafe-html.js";
import { marked } from "marked";

import * as FacetCategory from "~/common/facets/category.js";
import { facetLoadURL } from "~/common/facets/utils.js";
import * as Output from "~/common/output.js";
import foundation from "~/common/foundation.js";
import { effect } from "~/common/signal.js";
import {
  animateCompositionBirds,
  facetComposition,
  hideCompositionLens,
  updateCompositionLens,
} from "~/facets/misc/terrain/composition.js";

/**
 * @import {Facet} from "~/definitions/types.d.ts"
 */

foundation.setup({ title: "Terrain" });

////////////////////////////////////////////
// SETUP
////////////////////////////////////////////

const outputOrchestrator = await foundation.orchestrator.output();
await customElements.whenDefined(outputOrchestrator.localName);

const root = /** @type {HTMLElement | null} */ (
  document.querySelector("#terrain-root")
);
if (!root) throw new Error("Terrain root element not found");

////////////////////////////////////////////
// HELPERS
////////////////////////////////////////////

/** @param {Facet} c */
const renderDescription = (c) =>
  c.description?.trim().length
    ? unsafeHTML(marked.parse(c.description, { async: false }))
    : nothing;

/** @param {Facet} c */
const renderMeta = (c) =>
  c.uri && !c.resources
    ? html`
      <span class="with-icon">
        <i class="ph-fill ph-binoculars"></i>
        <span>Tracking the original <a href="${c.uri}">URI</a></span>
      </span>
    `
    : html`
      <span class="with-icon">
        <i class="ph-fill ph-code-simple"></i>
        <span>Custom code</span>
      </span>
    `;

/** @param {string} id */
async function toggleFacetEnabled(id) {
  const col = await Output.data(outputOrchestrator.facets);
  const facet = col.find((c) => c.id === id);
  if (!facet) return;
  await outputOrchestrator.facets.save([
    ...col.filter((c) => c.id !== id),
    {
      ...facet,
      enabled: !(facet.enabled ?? true),
      updatedAt: new Date().toISOString(),
    },
  ]);
}

/** @type {(() => void) | null} */
let stopBirds = null;

function stopCompositionAnimation() {
  if (stopBirds) {
    stopBirds();
    stopBirds = null;
  }
}

////////////////////////////////////////////
// RENDER
////////////////////////////////////////////

/** @param {Facet[]} items */
const renderComposition = (items) => {
  const { svg, aspect } = facetComposition(items);
  if (!svg) return nothing;

  const interfacesCount = items.filter((c) => c.kind !== "prelude").length;
  const featuresCount = items.length - interfacesCount;
  const disabledCount = items.filter((c) => c.enabled === false).length;
  const favouritesCount = items.filter((c) => c.favourite === true).length;
  const facetMap = new Map(items.map((c) => [c.id, c]));
  /** @type {string | null} */
  let hoveredId = null;

  /** @param {Facet} c */
  const compositionTip = (c) => {
    const color = FacetCategory.color(c);
    const enabled = c.enabled ?? true;
    const kind = c.kind === "prelude" ? "Feature" : "Interface";
    const action = c.kind === "prelude"
      ? enabled ? "disable" : "enable"
      : enabled
      ? "dim"
      : "light";
    const hint = c.kind === "prelude"
      ? `Click to ${action}`
      : `Click to open · Shift-click to ${action}`;
    return html`
      <div class="composition-view__tip-head">
        <span class="composition-view__tip-kind" style="color: ${color}">
          ${kind}
        </span>
        <span class="composition-view__tip-hint">${hint}</span>
      </div>
      <div class="composition-view__tip-title" style="color: ${color}">
        ${c.name}
      </div>
      ${c.description?.trim().length
        ? html`
          <div class="composition-view__tip-description">
            ${renderDescription(c)}
          </div>
        `
        : nothing}
      <div class="composition-view__tip-meta">
        ${renderMeta(c)}
      </div>
    `;
  };

  /** @param {Element | null} canvas */
  const clearCompositionHover = (canvas) => {
    if (!canvas) return;
    for (const poly of canvas.querySelectorAll("polygon.is-active")) {
      poly.classList.remove("is-active");
    }
    canvas.classList.remove("is-highlighting");
    hoveredId = null;
    /** @type {HTMLElement | null} */
    const tip = canvas.querySelector(".composition-view__tip");
    if (tip) {
      tip.hidden = true;
      litRender(nothing, tip);
    }
  };

  /** @param {PointerEvent} event */
  const onCompositionMove = (event) => {
    const canvas = /** @type {HTMLElement} */ (event.currentTarget);
    updateCompositionLens(canvas, event.clientX, event.clientY);
    const target = event.target instanceof Element
      ? event.target.closest("polygon[data-facet]")
      : null;
    const id = target?.getAttribute("data-facet") ?? null;

    if (id === hoveredId) return;

    clearCompositionHover(canvas);
    if (!id) return;
    const facet = facetMap.get(id);
    if (!facet) return;

    hoveredId = id;
    for (const poly of canvas.querySelectorAll("polygon[data-facet]")) {
      if (poly.getAttribute("data-facet") === id) {
        poly.classList.add("is-active");
      }
    }
    canvas.classList.add("is-highlighting");

    /** @type {HTMLElement | null} */
    const tip = canvas.querySelector(".composition-view__tip");
    if (tip) {
      litRender(compositionTip(facet), tip);
      tip.hidden = false;
    }
  };

  /** @param {Event} event */
  const onCompositionLeave = (event) => {
    const canvas = /** @type {HTMLElement} */ (event.currentTarget);
    clearCompositionHover(canvas);
    hideCompositionLens(canvas);
  };

  /** @param {MouseEvent} event */
  const onCompositionClick = (event) => {
    const target = event.target instanceof Element
      ? event.target.closest("polygon[data-facet]")
      : null;
    const id = target?.getAttribute("data-facet");
    const facet = id ? facetMap.get(id) : undefined;
    if (!facet) return;
    const canvas = /** @type {HTMLElement} */ (event.currentTarget);
    clearCompositionHover(canvas);
    hideCompositionLens(canvas);

    if (event.shiftKey || facet.kind === "prelude") {
      void toggleFacetEnabled(facet.id);
      return;
    }

    const url = new URL(facetLoadURL(facet), document.baseURI).href;
    if (event.metaKey || event.ctrlKey) {
      globalThis.open(url, "_blank", "noopener");
    } else {
      location.href = url;
    }
  };

  return html`
    <div class="composition-view">
      <div
        class="composition-view__canvas"
        role="group"
        aria-label="Interactive voxel terrain of ${items.length} facets"
        @pointermove="${onCompositionMove}"
        @pointerleave="${onCompositionLeave}"
        @click="${onCompositionClick}"
      >
        <div
          class="composition-view__stage"
          style="aspect-ratio: ${aspect}; max-width: ${(aspect * 76)
            .toFixed(1)}vh"
        >
          ${unsafeHTML(svg)}
          <div class="composition-view__tip" hidden></div>
        </div>
      </div>
      <div class="composition-view__legend">
        ${interfacesCount
          ? html`
            <span class="composition-view__legend-item">
              <span
                class="composition-view__swatch composition-view__swatch--interface"
              ></span>
              Interfaces
              <span class="composition-view__count">${interfacesCount}</span>
            </span>
          `
          : nothing}
        ${featuresCount
          ? html`
            <span class="composition-view__legend-item">
              <span
                class="composition-view__swatch composition-view__swatch--feature"
              ></span>
              Features
              <span class="composition-view__count">${featuresCount}</span>
            </span>
          `
          : nothing}
        <span class="composition-view__legend-item">
          <span
            class="composition-view__swatch composition-view__swatch--neutral"
          ></span>
          Terrain
        </span>
        ${favouritesCount
          ? html`
            <span class="composition-view__legend-item">
              <span
                class="composition-view__swatch composition-view__swatch--favourite"
              ></span>
              Favourites
              <span class="composition-view__count">${favouritesCount}</span>
            </span>
          `
          : nothing}
        ${disabledCount
          ? html`
            <span class="composition-view__legend-item">
              <span
                class="composition-view__swatch composition-view__swatch--ghost"
              ></span>
              Inactive
              <span class="composition-view__count">${disabledCount}</span>
            </span>
          `
          : nothing}
      </div>
    </div>
  `;
};

/** @param {Facet} a @param {Facet} b */
const sortByName = (a, b) =>
  a.name.toLocaleLowerCase().localeCompare(b.name.toLocaleLowerCase()) ||
  a.id.localeCompare(b.id);

effect(() => {
  stopCompositionAnimation();

  const facetsCol = outputOrchestrator.facets.collection();
  if (facetsCol.state !== "loaded") {
    litRender(
      html`
        <div class="with-icon terrain__loading">
          <i class="ph-bold ph-spinner animate-spin"></i>
          Loading your facets
        </div>
      `,
      root,
    );
    return;
  }

  const facets = facetsCol.data.filter((c) => !c.tags?.includes("base"));
  const favouriteCol = facets.filter((c) => c.favourite).sort(sortByName);
  const unfavouriteCol = facets.filter((c) => !c.favourite).sort(sortByName);
  const col = favouriteCol.concat(unfavouriteCol);

  if (!col.length) {
    litRender(
      html`
        <p class="caption">
          You haven't saved any facets yet. Add some from the
          <a href="./featured/">featured ones</a>.
        </p>
      `,
      root,
    );
    return;
  }

  const view = renderComposition(col);
  if (view === nothing) return;

  litRender(view, root);
  stopBirds = animateCompositionBirds(root, col);
});

////////////////////////////////////////////
// 🚀
////////////////////////////////////////////

foundation.ready();
