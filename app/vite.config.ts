import { execSync } from 'node:child_process'
import { defineConfig } from 'vite'
import { sentryVitePlugin } from '@sentry/vite-plugin'

// The commit being built, which names the release in error reports. Netlify gives COMMIT_REF.
function commit(): string {
  if (process.env.COMMIT_REF) return process.env.COMMIT_REF
  try {
    return execSync('git rev-parse HEAD', { stdio: ['ignore', 'pipe', 'ignore'] }).toString().trim()
  } catch {
    return 'unknown' // built outside a git checkout
  }
}
const release = `twenty-eight-web@${commit()}`

const plugins = []
if (process.env.SENTRY_AUTH_TOKEN) {
  plugins.push(
    sentryVitePlugin({
      org: 'corrodedlabs',
      project: 'twenty-eight-web',
      authToken: process.env.SENTRY_AUTH_TOKEN,
      release: { name: release },
      sourcemaps: {
        filesToDeleteAfterUpload: ['./dist/**/*.map'],
      },
    }),
  )
}

export default defineConfig({
  define: { 'import.meta.env.VITE_SENTRY_RELEASE': JSON.stringify(release) },
  server: {
    host: true, // Listen on all addresses
    port: 5173
  },
  build: {
    // Older phones than Vite aims at by itself since version 7.
    target: ['es2020', 'edge88', 'firefox78', 'chrome87', 'safari14'],
    sourcemap: 'hidden',
    rollupOptions: {
      output: {
        manualChunks(id) {
          // What the error reporter shares with the game: in the game's own file, a game that fails to start would
          // take the reporter down with it.
          if (/\/src\/(ui\/(PlayerProfile|nameText)|game\/seatMemory|net\/playerKey)\.ts$/.test(id)) return 'names'
          if (id.includes('node_modules/@sentry/')) return 'sentry'
          if (id.includes('node_modules/three/') || id.includes('node_modules/@tweenjs/')) return 'three'
          if (id.includes('node_modules/effect/') || id.includes('node_modules/fast-check/')) return 'effect'
        }
      }
    }
  },
  plugins
})
