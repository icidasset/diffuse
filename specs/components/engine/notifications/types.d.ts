export type NotificationKind = "info" | "success" | "warning" | "error";

export type NotificationAction = {
  label: string;
  href: string;
};

export type Notification = {
  id: string;
  kind: NotificationKind;
  title?: string;
  message: string;
  action?: NotificationAction;
  dismissible?: boolean;
  /**
   * Dismiss the notification automatically after this many milliseconds.
   * Omit, or set to `0`, to keep it until the user dismisses it.
   */
  timeout?: number;
  createdAt: number;
};

/**
 * A notification as passed to the engine. `id` makes an entry unique (adding
 * the same id replaces the previous entry); `createdAt` is filled in by the
 * engine when omitted.
 */
export type NotificationInput = Omit<Notification, "createdAt"> & {
  createdAt?: number;
};
