import { sveltekit } from '@sveltejs/kit/vite'
import { defineConfig } from 'vite'
import { awesomeLangs } from './src/lib/langs/loader.server.ts'
import { benchSources } from './src/lib/status/bench-sources.server.ts'

export default defineConfig({
  plugins: [awesomeLangs(), benchSources(), sveltekit()],
  // Prevent Vite dev dep re-optimization from loading duplicate svelte/internal/client instances.
  resolve: { dedupe: ['svelte'] },
  // DISP_DEV_HOSTS: extra hostnames the dev server answers to (scripts/dev-server.sh sets the tailnet ones)
  server: { fs: { allow: ['..'] }, allowedHosts: process.env.DISP_DEV_HOSTS?.split(',') },
  worker: {
    format: 'es'
  },
  build: {
    target: 'es2022'
  }
})
