/// <reference types="vite/client" />

interface ImportMetaEnv {
  /** WebSocket URL of the game server, e.g. wss://my-app.fly.dev/test */
  readonly VITE_SERVER_URL?: string;
  /** Where error reports go instead of the production project, e.g. http://key@localhost:8170/1 */
  readonly VITE_SENTRY_DSN?: string;
  /** Set by vite.config.ts from the commit being built */
  readonly VITE_SENTRY_RELEASE: string;
}

interface ImportMeta {
  readonly env: ImportMetaEnv;
}
