import { defineElement, DiffuseElement } from "~/common/element.js";

/**
 * @import {ProxiedActions} from "~/common/worker.d.ts"
 * @import {Actions} from "@specs/components/artwork/types.d.ts"
 */

////////////////////////////////////////////
// ELEMENT
////////////////////////////////////////////

/**
 * @implements {ProxiedActions<Actions>}
 */
class ItunesArtwork extends DiffuseElement {
  static NAME = "diffuse/artwork/itunes";
  static WORKER_URL = "components/artwork/itunes/worker.js";

  constructor() {
    super();

    /** @type {ProxiedActions<Actions>} */
    const p = this.workerProxy();

    this.get = p.get;
  }
}

export default ItunesArtwork;

////////////////////////////////////////////
// REGISTER
////////////////////////////////////////////

export const CLASS = ItunesArtwork;
export const NAME = "da-itunes";

defineElement(NAME, ItunesArtwork);
