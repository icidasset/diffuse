/**
 * Compatibility entry point for the WNFS output.
 *
 * The implementation moved to
 * `components/output/raw/firkin/encrypted/wnfs/element.js`: it implements the
 * domain-collection `OutputElement` contract, not the `Uint8Array` contract of
 * its former `bytes/wnfs` sibling, so it now sits with the other raw Firkin
 * outputs. This module only re-exports the moved element so previously
 * published URLs keep resolving.
 */
export {
  CLASS,
  default,
  NAME,
} from "../../raw/firkin/encrypted/wnfs/element.js";
