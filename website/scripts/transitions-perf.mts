// Low-end device performance check for page-to-page transitions, run in headless
// Chromium against a built site (`website/build/`) with CDP CPU throttling.
//
// Measures both:
//   1. Swap latency (`swapMs`): click -> first animated frame of the new page
//      (captures route mount + View Transition snapshot cost).
//   2. Active animation frame pacing (`animMaxMs`, `animDropped`, `vtFrames`):
//      frame-to-frame cadence while the View Transition rise-in is running.
//   3. Main-thread blocking (`maxLongTaskMs`), layout/style cost, and functional
//      checks for deferred hydration (Learn chapters + lazy CodeMirror editors,
//      Compare matrix rows, Playground editor + mobile viewport fit, theme switch).
//
// Usage:
//   npm run transitions-perf
//   npm run transitions-perf -- --throttle 4 --json
// Env:
//   BASE_PATH (if built with a base path), CHROMIUM (browser binary path)
import { chromium } from 'playwright-core'
import { execFileSync } from 'node:child_process'
import { createServer } from 'node:http'
import { readFile } from 'node:fs/promises'
import { existsSync, readdirSync } from 'node:fs'
import { extname, join, normalize } from 'node:path'
import os from 'node:os'
import type { AddressInfo } from 'node:net'

const root = new URL('../build/', import.meta.url).pathname
if (!existsSync(join(root, 'index.html'))) {
  console.error('no build at ' + root + ': run `npm run build` (or `npm run pages && npx vite build`) first')
  process.exit(2)
}

const base = process.env.BASE_PATH ?? ''
const jsonMode = process.argv.includes('--json')
const throttleIdx = process.argv.indexOf('--throttle')
const throttleRate = throttleIdx >= 0 ? Number(process.argv[throttleIdx + 1]) : 4
if (!Number.isFinite(throttleRate) || throttleRate < 1) {
  console.error('invalid --throttle value')
  process.exit(2)
}

const TYPES: Record<string, string> = {
  '.html': 'text/html; charset=utf-8',
  '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8',
  '.css': 'text/css; charset=utf-8',
  '.json': 'application/json; charset=utf-8',
  '.svg': 'image/svg+xml',
  '.png': 'image/png',
  '.wasm': 'application/wasm',
  '.woff2': 'font/woff2',
  '.snap': 'application/octet-stream',
}

function findBrowser(): string {
  if (process.env.CHROMIUM && existsSync(process.env.CHROMIUM)) return process.env.CHROMIUM
  for (const bin of ['google-chrome', 'google-chrome-stable', 'chromium', 'chromium-browser']) {
    try {
      const resolved = execFileSync('which', [bin], { encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] }).trim()
      if (resolved && existsSync(resolved)) return resolved
    } catch {
      /* try next */
    }
  }
  for (const abs of [
    '/usr/bin/google-chrome',
    '/usr/bin/google-chrome-stable',
    '/usr/bin/chromium',
    '/usr/bin/chromium-browser',
    '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
  ]) {
    if (existsSync(abs)) return abs
  }
  const cache = join(os.homedir(), '.cache', 'ms-playwright')
  if (existsSync(cache)) {
    const entries = readdirSync(cache).sort().reverse()
    for (const dir of entries) {
      for (const rel of [
        'chrome-headless-shell-linux64/chrome-headless-shell',
        'chrome-linux64/chrome',
        'chrome-linux/chrome',
      ]) {
        const candidate = join(cache, dir, rel)
        if (existsSync(candidate)) return candidate
      }
    }
  }
  throw new Error('No Chromium/Chrome binary found. Set CHROMIUM=/path/to/chromium.')
}

interface HopSpec {
  label: string
  selector: string
  expectedPath: string
  coldHeavy?: boolean
}

const HOPS: HopSpec[] = [
  { label: 'Home -> Learn', selector: '.navlink[data-tab="/learn"]', expectedPath: '/learn/', coldHeavy: true },
  { label: 'Learn -> Compare', selector: '.navlink[data-tab="/compare"]', expectedPath: '/compare/', coldHeavy: true },
  { label: 'Compare -> Playground', selector: '.navlink[data-tab="/playground"]', expectedPath: '/playground/', coldHeavy: true },
  { label: 'Play -> Status', selector: '.navlink[data-tab="/status"]', expectedPath: '/status/' },
  { label: 'Status -> Evaluators', selector: '.navlink[data-tab="/evaluators"]', expectedPath: '/evaluators/' },
  { label: 'Eval -> Funding', selector: '.navlink[data-tab="/funding"]', expectedPath: '/funding/' },
  { label: 'Funding -> Home', selector: '.brand[data-tab="/"]', expectedPath: '/' },
  { label: 'Home -> Compare (2)', selector: '.navlink[data-tab="/compare"]', expectedPath: '/compare/' },
  { label: 'Compare -> Learn (2)', selector: '.navlink[data-tab="/learn"]', expectedPath: '/learn/' },
  { label: 'Learn -> Play (2)', selector: '.navlink[data-tab="/playground"]', expectedPath: '/playground/' },
]

// Budgets tuned for 4x CPU throttling with headroom for shared CI runners while
// still failing immediately on regressions like synchronous CodeMirror loops,
// full-DOM unregistered color-mix() recalcs, 1.9MB eager Playground chunks, or
// mobile viewport-change View Transition aborts.
const BUDGETS = {
  minVtFrames: 8,
  coldHeavySwapMs: 950,
  warmSwapMs: 700,
  maxAnimFrameMs: 180,
  maxAnimDroppedFrames: 2, // frames > 50ms during active transition after initial swap
  coldHeavyLongTaskMs: 650,
  warmLongTaskMs: 500,
}

interface HopResult {
  profile: string
  label: string
  swapMs: number
  animMaxMs: number
  animDropped: number
  vtFrames: number
  maxLongTaskMs: number
  layouts: number
  layoutMs: number
  styleMs: number
  scriptMs: number
  softNav: boolean
  failures: string[]
}

const server = createServer(async (req, res) => {
  const urlPath = decodeURIComponent(new URL(req.url ?? '/', 'http://127.0.0.1').pathname)
  if (base && !urlPath.startsWith(base + '/')) return res.writeHead(404).end()
  const rel = normalize(urlPath.slice(base.length)).replace(/^(\.\.[/\\])+/, '')
  const file = join(root, rel)
  const target = urlPath.endsWith('/') ? join(file, 'index.html') : file
  try {
    const body = await readFile(target)
    res.writeHead(200, { 'content-type': TYPES[extname(target)] ?? 'application/octet-stream' }).end(body)
  } catch {
    res.writeHead(404).end()
  }
})
await new Promise<void>((r) => server.listen(0, '127.0.0.1', r))
const site = `http://127.0.0.1:${(server.address() as AddressInfo).port}${base}`

const executablePath = findBrowser()
const env = os.tmpdir().length > 40 ? { ...process.env, TMPDIR: '/tmp' } : process.env
const browser = await chromium.launch({
  executablePath,
  env,
  args: [
    '--no-sandbox',
    '--disable-gpu-sandbox',
    '--disable-dev-shm-usage',
    '--disable-background-timer-throttling',
    '--disable-renderer-backgrounding',
  ],
})

const results: HopResult[] = []
const checks: { name: string; ok: boolean; detail?: string }[] = []
const recordCheck = (name: string, ok: boolean, detail?: string) => {
  checks.push({ name, ok, detail })
  if (!jsonMode) {
    console.log(`${ok ? 'ok  ' : 'FAIL'}  ${name}${!ok && detail ? '  (' + detail + ')' : ''}`)
  }
}

async function runProfile(name: string, viewport: { width: number; height: number }, isMobile: boolean) {
  const context = await browser.newContext({
    viewport,
    deviceScaleFactor: isMobile ? 2 : 1,
    isMobile,
    hasTouch: isMobile,
  })
  const page = await context.newPage()
  const pageErrors: string[] = []
  const consoleErrors: string[] = []
  page.on('pageerror', (err) => pageErrors.push(err.message))
  page.on('console', (msg) => {
    if (msg.type() === 'error') consoleErrors.push(msg.text())
  })

  const cdp = await context.newCDPSession(page)
  await cdp.send('Performance.enable')

  try {
    await page.goto(site + '/', { waitUntil: 'networkidle' })
    await page.waitForTimeout(500)

    await page.evaluate(`(() => {
      window.__sentinel = true
      window.__measureHop = function(sel, expectedPath) {
        return new Promise(function(resolve, reject) {
          const el = document.querySelector(sel)
          if (!el) return reject(new Error('Missing selector: ' + sel))
          const longTasks = []
          let po = null
          try {
            po = new PerformanceObserver(function(list) {
              for (const entry of list.getEntries()) longTasks.push(entry.duration)
            })
            po.observe({ type: 'longtask', buffered: false })
          } catch {}
          const t0 = performance.now()
          let lastT = t0
          let sawPath = false
          let settledAt = 0
          let vtFrames = 0
          let swapMs = 0
          const animDts = []
          let running = true
          function finish() {
            running = false
            if (po) po.disconnect()
            resolve({
              pathname: location.pathname,
              softNav: window.__sentinel === true,
              vtFrames,
              swapMs: Math.round(swapMs),
              animMaxMs: animDts.length ? Math.round(Math.max(...animDts)) : 0,
              animDropped: animDts.filter(function(dt) { return dt > 50 }).length,
              maxLongTaskMs: longTasks.length ? Math.round(Math.max(...longTasks)) : 0,
            })
          }
          function tick(now) {
            if (!running) return
            const dt = now - lastT
            lastT = now
            const cl = document.documentElement.classList
            const inVt = cl.contains('vt-in')
            const activeVt = inVt || cl.contains('vt-nav')
            // Every page ends in '/'. Wait for Home's own data and navigation.
            if (!sawPath && location.pathname === expectedPath) sawPath = true
            if (inVt) {
              vtFrames++
              if (vtFrames === 1) swapMs = dt
              else animDts.push(dt)
            } else if (!activeVt && sawPath && vtFrames === 0 && swapMs === 0) {
              swapMs = dt
            }
            if (sawPath && !activeVt && !document.querySelector('.vine')) {
              if (!settledAt) settledAt = now
              if (now - settledAt >= 150) return finish()
            }
            if (now - t0 > 12000) {
              running = false
              if (po) po.disconnect()
              return reject(new Error('Timeout waiting for ' + expectedPath + ' (at ' + location.pathname + ')'))
            }
            requestAnimationFrame(tick)
          }
          requestAnimationFrame(tick)
          el.click()
        })
      }
    })()`)

    await cdp.send('Emulation.setCPUThrottlingRate', { rate: throttleRate })

    if (!jsonMode) {
      console.log(`\n=== ${name} (${viewport.width}x${viewport.height}, CPU ${throttleRate}x) ===`)
    }

    for (const hop of HOPS) {
      // Allow background deferred hydration (e.g. Learn chapters, Compare rows) to settle
      // between hops so each measurement reflects a realistic click after landing.
      await page.waitForTimeout(550)
      let destination = hop.selector
      if (isMobile && !(await page.locator(destination).isVisible())) {
        await page.locator('.nav-menu summary').tap()
        destination = `.destinations a[href$="${hop.expectedPath}"]`
        await page.locator(destination).waitFor({ state: 'visible' })
      }
      const m0 = Object.fromEntries((await cdp.send('Performance.getMetrics')).metrics.map((m) => [m.name, m.value]))
      const res = await page.evaluate(
        ([sel, expected]) =>
          (
            window as unknown as {
              __measureHop: (s: string, p: string) => Promise<{
                pathname: string
                softNav: boolean
                vtFrames: number
                swapMs: number
                animMaxMs: number
                animDropped: number
                maxLongTaskMs: number
              }>
            }
          ).__measureHop(sel, expected),
        [destination, base + hop.expectedPath]
      )
      const m1 = Object.fromEntries((await cdp.send('Performance.getMetrics')).metrics.map((m) => [m.name, m.value]))
      const layouts = Math.round((m1.LayoutCount ?? 0) - (m0.LayoutCount ?? 0))
      const layoutMs = Math.round(((m1.LayoutDuration ?? 0) - (m0.LayoutDuration ?? 0)) * 1000)
      const styleMs = Math.round(((m1.RecalcStyleDuration ?? 0) - (m0.RecalcStyleDuration ?? 0)) * 1000)
      const scriptMs = Math.round(((m1.ScriptDuration ?? 0) - (m0.ScriptDuration ?? 0)) * 1000)

      const swapLimit = hop.coldHeavy ? BUDGETS.coldHeavySwapMs : BUDGETS.warmSwapMs
      const ltLimit = hop.coldHeavy ? BUDGETS.coldHeavyLongTaskMs : BUDGETS.warmLongTaskMs
      const failures: string[] = []
      if (!res.softNav) failures.push('full reload instead of soft SPA navigation')
      if (res.vtFrames < BUDGETS.minVtFrames) failures.push(`vtFrames=${res.vtFrames} < ${BUDGETS.minVtFrames}`)
      if (res.swapMs > swapLimit) failures.push(`swapMs=${res.swapMs} > ${swapLimit}`)
      if (res.animMaxMs > BUDGETS.maxAnimFrameMs) failures.push(`animMaxMs=${res.animMaxMs} > ${BUDGETS.maxAnimFrameMs}`)
      if (res.animDropped > BUDGETS.maxAnimDroppedFrames) failures.push(`animDropped=${res.animDropped} > ${BUDGETS.maxAnimDroppedFrames}`)
      if (res.maxLongTaskMs > ltLimit) failures.push(`maxLongTaskMs=${res.maxLongTaskMs} > ${ltLimit}`)

      results.push({
        profile: name,
        label: hop.label,
        swapMs: res.swapMs,
        animMaxMs: res.animMaxMs,
        animDropped: res.animDropped,
        vtFrames: res.vtFrames,
        maxLongTaskMs: res.maxLongTaskMs,
        layouts,
        layoutMs,
        styleMs,
        scriptMs,
        softNav: res.softNav,
        failures,
      })

      if (!jsonMode) {
        const status = failures.length === 0 ? 'ok  ' : 'FAIL'
        console.log(
          `${status}  ${hop.label.padEnd(22)} | swap=${String(res.swapMs).padStart(4)}ms | animMax=${String(res.animMaxMs).padStart(3)}ms (drop=${res.animDropped}) | LT=${String(res.maxLongTaskMs).padStart(3)}ms | vtF=${String(res.vtFrames).padStart(2)} | lay=${layouts}(${layoutMs}ms) sty=${styleMs}ms js=${scriptMs}ms${failures.length ? '  [' + failures.join('; ') + ']' : ''}`
        )
      }

      // Functional checks right after arriving on key pages (unthrottled briefly only if needed)
      if (hop.label === 'Home -> Learn') {
        const sections = await page
          .waitForFunction(() => document.querySelectorAll('.article > section').length >= 7, undefined, { timeout: 6000 })
          .then(() => true, () => false)
        recordCheck(`${name}: Learn hydrates all 7 chapters after transition`, sections)
        const cmMounted = await page.evaluate(async () => {
          const blocks = Array.from(document.querySelectorAll<HTMLElement>('.codeblock.editable'))
          const target = blocks.find((b) => b.querySelector('.code-static')) ?? blocks[0]
          if (!target) return false
          const pre = target.querySelector<HTMLElement>('.code-static')
          if (pre) pre.dispatchEvent(new PointerEvent('pointerdown', { bubbles: true }))
          const deadline = performance.now() + 4000
          while (performance.now() < deadline) {
            if (target.querySelector('.cm-editor')) return true
            await new Promise((r) => setTimeout(r, 30))
          }
          return false
        })
        recordCheck(`${name}: Learn runnable Code block activates CodeMirror on interaction`, cmMounted)
      }

      if (hop.label === 'Compare -> Learn (2)') {
        const block = page.locator('.codeblock.editable').first()
        const syntax = block.getByRole('combobox', { name: 'Syntax view' })
        await syntax.scrollIntoViewIfNeeded()
        const source = block.locator('.editor-host .cm-content')
        const original = await source.innerText()
        await syntax.press('p')
        await syntax.press('Enter')
        await block.locator('.svp .cm-line').filter({ hasText: /\S/ }).first().waitFor()
        recordCheck(`${name}: Learn can open a Python view with the keyboard`,
          (await syntax.getAttribute('data-value')) === 'python' &&
          (await block.locator('.pglink').getAttribute('href'))?.includes('syntax=python') === true)
        const disp = page.getByRole('option', { name: 'View: Disp', exact: true })
        if (isMobile) await disp.tap()
        else await disp.click()
        await page.keyboard.press('Escape')
        await page.getByRole('listbox', { name: 'Syntax view' }).waitFor({ state: 'hidden' })
        recordCheck(`${name}: Switching back preserves the original Disp example`,
          (await source.isVisible()) && (await source.innerText()) === original)
      }

      if (hop.label === 'Learn -> Compare') {
        const rowsOk = await page
          .waitForFunction(() => document.querySelectorAll('.matrix tbody tr').length >= 30, undefined, { timeout: 6000 })
          .then(() => true, () => false)
        recordCheck(`${name}: Compare hydrates full language matrix after transition`, rowsOk)
      }

      if (hop.label === 'Play -> Status') {
        const chart = page.getByRole('img', { name: 'Performance vs. Code Size' })
        const box = await chart.boundingBox()
        const fits = await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth)
        recordCheck(`${name}: Status shows the whole chart on arrival`, fits && !!box && box.y >= 0 && box.y + box.height <= viewport.height)

        if (isMobile) {
          const point = page.locator('.pt-g[aria-label="Inspect OCaml"] circle').first()
          await point.tap()
          const picker = page.getByRole('dialog', { name: /Nearby languages/ })
          await picker.getByRole('button', { name: /^Lua \/ LuaJIT / }).tap()
          await picker.waitFor({ state: 'hidden' })
          recordCheck('Mobile: A tap can select a neighboring language',
            (await page.locator('.focus-bar strong').innerText()) === 'Lua / LuaJIT' && new URL(page.url()).searchParams.get('lang') === 'lua')
        }

        const edit = page.getByRole('button', { name: 'Edit axes' })
        await edit.click()
        const add = page.getByRole('combobox', { name: 'Add metric to Horizontal (X)' })
        await add.click()
        await page.getByRole('option', { name: 'Web Tail', exact: true }).click()
        await page.getByRole('button', { name: 'Remove Web Tail from Horizontal (X)' }).waitFor()
        recordCheck(`${name}: Status can add another metric to the same axis`,
          (await add.getAttribute('data-value')) === null && await add.getByText('+ Add metric', { exact: true }).isVisible())
        await edit.click()

        await page.getByRole('button', { name: 'Filters' }).click()
        const family = page.getByLabel('Scripting', { exact: true })
        await family.uncheck()
        const customUrl = page.url()
        const assurance = page.getByRole('combobox', { name: 'Minimum assurance' })
        await assurance.click()
        await page.getByRole('option', { name: '60+' }).click()
        const filteredUrl = page.url()
        const params = new URL(filteredUrl).searchParams
        recordCheck(`${name}: Status link keeps custom axes and filters`,
          params.get('minAssur') === '60' && params.get('hide') === 'scripting' && params.get('x') === 'size,webTail')
        await page.goBack()
        await page.waitForURL(customUrl)
        recordCheck(`${name}: Back restores the previous filters`,
          (await assurance.getAttribute('data-value')) === '0' && !(await family.isChecked()))
        await page.goForward()
        await page.waitForURL(filteredUrl)
        recordCheck(`${name}: Forward restores minimum assurance`, (await assurance.getAttribute('data-value')) === '60')
        await page.getByRole('button', { name: 'Reset', exact: true }).click()
        await page.getByRole('button', { name: 'Filters' }).click()
      }

      if (hop.label === 'Compare -> Playground') {
        const pgCm = await page
          .waitForFunction(() => !!document.querySelector('.editor-host .cm-editor'), undefined, { timeout: 6000 })
          .then(() => true, () => false)
        recordCheck(`${name}: Playground mounts CodeMirror after transition`, pgCm)
        if (isMobile) {
          const fits = await page.evaluate(() => document.documentElement.scrollWidth <= window.innerWidth)
          recordCheck(`${name}: Playground fits mobile viewport without horizontal overflow`, fits)
        }
      }
    }

    // Theme toggle check (static-at-rest palette + live blend transition)
    await cdp.send('Emulation.setCPUThrottlingRate', { rate: 1 })
    const themeChanged = await page.evaluate(async () => {
      const btn = document.querySelector<HTMLButtonElement>('.themetoggle')
      if (!btn) return false
      const before = getComputedStyle(document.body).backgroundColor
      // system -> light -> dark
      btn.click()
      btn.click()
      await new Promise((r) => setTimeout(r, 250))
      const darkBg = getComputedStyle(document.body).backgroundColor
      // back to system
      btn.click()
      await new Promise((r) => setTimeout(r, 150))
      return darkBg !== before
    })
    recordCheck(`${name}: Theme switch updates page background cleanly`, themeChanged)
    recordCheck(
      `${name}: Zero uncaught page or console errors`,
      pageErrors.length === 0 && consoleErrors.length === 0,
      [...pageErrors, ...consoleErrors].join(' | ')
    )
  } finally {
    await context.close()
  }
}

try {
  await runProfile('Desktop', { width: 1280, height: 800 }, false)
  await runProfile('Mobile', { width: 390, height: 844 }, true)
} finally {
  await browser.close()
  server.close()
}

const hopFailures = results.filter((r) => r.failures.length > 0)
const checkFailures = checks.filter((c) => !c.ok)
if (jsonMode) {
  console.log(JSON.stringify({ throttleRate, budgets: BUDGETS, results, checks }, null, 2))
} else {
  console.log('')
  if (hopFailures.length === 0 && checkFailures.length === 0) {
    console.log(`all ${results.length} hops and ${checks.length} checks passed (CPU ${throttleRate}x)`)
  } else {
    console.error(`${hopFailures.length} hop(s) and ${checkFailures.length} check(s) failed`)
  }
}
process.exit(hopFailures.length === 0 && checkFailures.length === 0 ? 0 : 1)
