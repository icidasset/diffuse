import foundation from "~/common/foundation.js";
import { effect } from "~/common/signal.js";

import { NAME as ATPROTO_NAME } from "~/components/upload/atproto/element.js";
import { NAME as DROPBOX_NAME } from "~/components/upload/dropbox/element.js";
import { NAME as FIRKIN_NAME } from "~/components/upload/firkin/element.js";
import { NAME as S3_NAME } from "~/components/upload/s3/element.js";
import { NAME as WEBDAV_NAME } from "~/components/upload/webdav/element.js";

/**
 * @import UploadConfigurator from "~/components/configurator/upload/element.js"
 */

/**
 * Setup DOM elements when needed.
 */
effect(() => {
  const upload = foundation.signals.configurator.upload();
  if (!upload) return;

  atproto(upload);
  dropbox(upload);
  firkin(upload);
  s3(upload);
  webdav(upload);
});

////////////////////////////////////////////
// ATMOSPHERE
////////////////////////////////////////////

/**
 * @param {UploadConfigurator} upload
 */
export function atproto(upload) {
  upload.append(document.createElement(ATPROTO_NAME));
}

////////////////////////////////////////////
// DROPBOX
////////////////////////////////////////////

/**
 * @param {UploadConfigurator} upload
 */
export function dropbox(upload) {
  upload.append(document.createElement(DROPBOX_NAME));
}

/**
 * @param {UploadConfigurator} upload
 */
export function firkin(upload) {
  const element = document.createElement(FIRKIN_NAME);
  element.setAttribute("group", foundation.GROUP);
  element.setAttribute("id", "du-upload__dc-upload__firkin");
  element.setAttribute("label", "Firkin");
  element.setAttribute("namespace", "firkin");

  upload.append(element);
}

/**
 * @param {UploadConfigurator} upload
 */
export function s3(upload) {
  upload.append(document.createElement(S3_NAME));
}

/**
 * @param {UploadConfigurator} upload
 */
export function webdav(upload) {
  upload.append(document.createElement(WEBDAV_NAME));
}
