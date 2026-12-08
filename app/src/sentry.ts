import * as Sentry from '@sentry/browser';

let initialized = false;

/**
 * Privacy-first, cookieless Sentry setup for Twenty-Eight Web (28.corrodedlabs.com).
 * Uses VITE_SENTRY_DSN when set (falls back to twenty-eight-web project DSN in production),
 * disables default PII collection, and samples 5% of traces in production.
 */
export function initSentry(): void {
  if (initialized) return;
  const dsn =
    import.meta.env.VITE_SENTRY_DSN?.trim() ||
    (import.meta.env.PROD
      ? 'https://53b9d2bd9a99fc4cc84f128e5a97574a@o4512550811009024.ingest.de.sentry.io/4512550910165072'
      : '');
  if (!dsn) return;

  initialized = true;
  Sentry.init({
    dsn,
    environment: import.meta.env.MODE,
    release: import.meta.env.VITE_SENTRY_RELEASE || 'twenty-eight-web@0.1.0',
    dataCollection: { userInfo: false },
    integrations: [Sentry.browserTracingIntegration()],
    tracesSampleRate: import.meta.env.DEV ? 1.0 : 0.05,
  });
}

initSentry();
