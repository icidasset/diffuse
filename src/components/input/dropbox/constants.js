export const SCHEME = "dropbox";
export const DEFAULT_APP_KEY = "kwsydtrzban41zr";

/** User-facing sync problems, shared by the output element and token helper. */
export const DROPBOX_AUTH_MESSAGE =
  "Your Dropbox connection expired. Reconnect Dropbox to resume syncing.";
export const DROPBOX_NETWORK_MESSAGE =
  "Could not reach Dropbox. Your library is saved locally and will sync when it reconnects.";
export const DROPBOX_RATE_MESSAGE =
  "Dropbox is rate-limiting requests. Syncing will resume shortly.";
export const DROPBOX_SERVER_MESSAGE =
  "Dropbox is having trouble right now. Your library is saved locally and will sync when it recovers.";
export const DROPBOX_QUOTA_MESSAGE =
  "Dropbox is out of space. Free up space or reconnect a different account.";

/**
 * Dropbox short-lived access tokens last ~4 hours. We refresh a bit
 * early (5 minutes before expiry) to avoid edge-case failures where
 * the token expires between the refresh check and the API call.
 */
export const ACCESS_TOKEN_REFRESH_MARGIN_MS = 5 * 60 * 1000;

/**
 * localStorage key for the PKCE code verifier, stored during the
 * authorization-code-with-PKCE OAuth flow and consumed by the callback.
 */
export const PKCE_VERIFIER_KEY = "oauth/callback/dropbox/code_verifier";
