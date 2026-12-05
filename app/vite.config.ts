import { defineConfig } from 'vite'
import { sentryVitePlugin } from '@sentry/vite-plugin'

const plugins = []
if (process.env.SENTRY_AUTH_TOKEN) {
  plugins.push(
    sentryVitePlugin({
      org: 'corrodedlabs',
      project: 'twenty-eight-web',
      authToken: process.env.SENTRY_AUTH_TOKEN,
      sourcemaps: {
        filesToDeleteAfterUpload: ['./dist/**/*.map'],
      },
    }),
  )
}

export default defineConfig({
  server: {
    host: true, // Listen on all addresses
    port: 5173
  },
  build: {
    sourcemap: 'hidden'
  },
  plugins
})
