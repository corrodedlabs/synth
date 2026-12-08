/**
 * Cookieless, zero-PII client error & WebGL context-loss beacon for 28.corrodedlabs.com (Twenty-Eight Web).
 * Sends no player ID, display name, or cookies — honors app/public/privacy/index.html.
 */
const BEACON_URL = (import.meta.env.VITE_OPS_BEACON_URL as string | undefined)?.trim() || '';
const MAX_ERRORS_PER_SESSION = 5;

let errorsSent = 0;

export function reportWebError(context: string, error: unknown): void {
  if (!BEACON_URL || errorsSent >= MAX_ERRORS_PER_SESSION) return;
  errorsSent++;
  const message =
    error instanceof Error ? error.message : typeof error === 'string' ? error : 'Unknown error';
  const body = JSON.stringify({
    appId: 'twenty-eight',
    platform: 'web',
    metricType: 'client_error',
    context,
    errorMessage: message.slice(0, 160),
  });
  try {
    if (typeof navigator !== 'undefined' && typeof navigator.sendBeacon === 'function') {
      if (navigator.sendBeacon(BEACON_URL, new Blob([body], { type: 'application/json' }))) return;
    }
    void fetch(BEACON_URL, {
      method: 'POST',
      headers: { 'content-type': 'application/json' },
      body,
      keepalive: true,
    }).catch(() => {});
  } catch {
    // Telemetry must never disturb gameplay
  }
}

export function installWebOpsHandlers(): void {
  if (!BEACON_URL || typeof window === 'undefined') return;
  window.addEventListener('error', (event) => {
    reportWebError('window.error', event.error ?? event.message);
  });
  window.addEventListener('unhandledrejection', (event) => {
    reportWebError('unhandledrejection', event.reason);
  });
  window.addEventListener('webglcontextlost', () => {
    reportWebError('webgl', 'WebGL context lost');
  });
}
