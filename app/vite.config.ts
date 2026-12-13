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
    sourcemap: 'hidden',
    rollupOptions: {
      output: {
        manualChunks(id) {
          if (id.includes('node_modules/@sentry/')) return 'sentry'
          if (id.includes('node_modules/three/') || id.includes('node_modules/@tweenjs/')) return 'three'
          if (id.includes('node_modules/effect/') || id.includes('node_modules/fast-check/')) return 'effect'
        }
      }
    }
  },
  plugins
})
