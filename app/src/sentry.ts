import * as Sentry from '@sentry/browser';
import { scrubBreadcrumb, scrubEvent, scrubSpan } from './sentryScrub';

interface EarlyError {
  readonly at: number; // Date.now()
  readonly error: unknown;
}

let initialized = false;

/**
 * Error reports and, for 1 visit in 20, load timings. No cookies, no saved IDs, and nothing that says
 * who is playing (see sentryScrub.ts). Keep public/privacy/index.html true when changing what is sent.
 * Uses VITE_SENTRY_DSN when set, else the twenty-eight-web project in production.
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
    release: import.meta.env.VITE_SENTRY_RELEASE,
    dataCollection: {
      userInfo: false,
      cookies: false,
      httpHeaders: { request: { allow: ['user-agent'] }, response: false },
      httpBodies: [],
      urlQueryParams: false,
    },
    // Named one by one, so a new SDK version can't start collecting more. Left out on purpose: the console
    // and requests as breadcrumbs, a count of every visit, and the browser's language and time zone.
    defaultIntegrations: false,
    integrations: [
      Sentry.eventFiltersIntegration(),
      Sentry.functionToStringIntegration(),
      Sentry.browserApiErrorsIntegration(),
      Sentry.breadcrumbsIntegration({ dom: true, fetch: false, xhr: false, history: false, sentry: false }),
      Sentry.globalHandlersIntegration(),
      Sentry.linkedErrorsIntegration(),
      Sentry.dedupeIntegration(),
      Sentry.httpContextIntegration(),
      Sentry.browserTracingIntegration({ enableInp: false, traceFetch: false, traceXHR: false }),
    ],
    tracesSampleRate: import.meta.env.DEV ? 1.0 : 0.05,
    beforeSend: (event) => scrubEvent(event),
    beforeSendSpan: (span) => scrubSpan(span),
    beforeBreadcrumb: (crumb) => scrubBreadcrumb(crumb),
  });
  reportEarlyErrors();
}

// Errors from before this file loaded, kept by the first script in index.html.
function reportEarlyErrors(): void {
  const page = window as unknown as { __earlyErrors?: EarlyError[] | null };
  const early = page.__earlyErrors ?? [];
  page.__earlyErrors = null; // Sentry's own handlers take it from here
  for (const { at, error } of early) {
    Sentry.withScope((scope) => {
      scope.setTag('early', 'yes');
      scope.addEventProcessor((event) => ({ ...event, timestamp: at / 1000 }));
      Sentry.captureException(error, { mechanism: { handled: false, type: 'early' } });
    });
  }
}

initSentry();
