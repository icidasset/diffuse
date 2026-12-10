import foundation from "~/common/foundation.js";
import { effect } from "~/common/signal.js";

import { NAME as AUDIO_METADATA_NAME } from "~/components/artwork/audio-metadata/element.js";
import { NAME as INPUT_NAME } from "~/components/artwork/input/element.js";
import { NAME as ITUNES_NAME } from "~/components/artwork/itunes/element.js";
import { NAME as MUSICBRAINZ_NAME } from "~/components/artwork/musicbrainz/element.js";

/**
 * @import ArtworkConfigurator from "~/components/configurator/artwork/element.js"
 * @import InputOrchestrator from "~/components/configurator/input/element.js"
 */

/**
 * Setup DOM elements when needed.
 */
effect(() => {
  const artwork = foundation.signals.configurator.artwork();
  const input = foundation.signals.configurator.input();
  if (!artwork || !input) return;

  inputArtwork(artwork, input);
  audioMetadata(artwork, input);
  musicBrainz(artwork);
  itunes(artwork);
  // Last.fm is not wired by default: its API now rejects the bundled key
  // (error 33, "Pro Required"), so it can never return artwork. The
  // element remains available at components/artwork/last.fm/ for custom
  // wiring.
});

////////////////////////////////////////////
// INPUT
////////////////////////////////////////////

/**
 * @param {ArtworkConfigurator} artwork
 * @param {InputOrchestrator} input
 */
export function inputArtwork(artwork, input) {
  const el = document.createElement(INPUT_NAME);
  el.setAttribute("input-selector", input.selector);
  artwork.prepend(el);
}

////////////////////////////////////////////
// AUDIO METADATA
////////////////////////////////////////////

/**
 * @param {ArtworkConfigurator} artwork
 * @param {InputOrchestrator} input
 */
export function audioMetadata(artwork, input) {
  const el = document.createElement(AUDIO_METADATA_NAME);
  el.setAttribute("input-selector", input.selector);
  artwork.append(el);
}

////////////////////////////////////////////
// MUSICBRAINZ
////////////////////////////////////////////

/**
 * @param {ArtworkConfigurator} artwork
 */
export function musicBrainz(artwork) {
  artwork.append(document.createElement(MUSICBRAINZ_NAME));
}

////////////////////////////////////////////
// ITUNES
////////////////////////////////////////////

/**
 * @param {ArtworkConfigurator} artwork
 */
export function itunes(artwork) {
  artwork.append(document.createElement(ITUNES_NAME));
}
