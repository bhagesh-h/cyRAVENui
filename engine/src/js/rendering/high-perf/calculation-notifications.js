/* Drawing engine, taken from github.com/theislab/cellucid at f1ce13f and changed.
 * Copyright (c) 2025, Kemal Inecik. BSD 3-Clause, see engine/LICENSE. */
/**
 * Observational calculation-notification settlement.
 *
 * Shared by the renderer and the spatial index. Notification delivery is
 * observational, so a failure here can never invalidate completed scientific or
 * GPU publication ownership -- that rule lives in settleCalculationNotification,
 * and it is why both owners settle through this one helper.
 */

function settleCalculationNotification(
  notifications,
  notificationId,
  method,
  ...args
) {
  try {
    if (!notifications.hasNotification(notificationId)) return false;
    notifications[method](notificationId, ...args);
    return true;
  } catch {
    // Calculation notifications are observational. Eviction, dismissal, or a
    // terminal UI delivery failure cannot invalidate completed scientific or
    // GPU publication ownership.
    return false;
  }
}

export {
  settleCalculationNotification,
};
