// Audits /pages/ and every published /repo/<page> listed in build/repo/pages.json
// against the static production build in headless Chromium: zero HTTP >= 400 responses
// and zero uncaught page errors. Run `npm run build` first.
import { chromium, type Locator } from 'playwright-core'
import { createServer } from 'node:http'
import { readFile } from 'node:fs/promises'
import { existsSync, readdirSync, readFileSync } from 'node:fs'
import { execFileSync } from 'node:child_process'
import { extname, join, normalize } from 'node:path'
import type { AddressInfo } from 'node:net'

const root = new URL('../build/', import.meta.url).pathname
const manifestPath = join(root, 'repo', 'pages.json')
if (!existsSync(join(root, 'index.html')) || !existsSync(manifestPath)) {
  console.error('no build or repo/pages.json at ' + root + ': run `npm run build` first')
  process.exit(2)
}

const base = process.env.BASE_PATH ?? ''
const TYPES: Record<string, string> = {
  '.html': 'text/html; charset=utf-8',
  '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8',
  '.css': 'text/css; charset=utf-8',
  '.json': 'application/json; charset=utf-8',
  '.svg': 'image/svg+xml',
  '.png': 'image/png',
  '.jpg': 'image/jpeg',
  '.webp': 'image/webp',
  '.wasm': 'application/wasm',
  '.woff2': 'font/woff2',
  '.woff': 'font/woff',
  '.pdf': 'application/pdf',
  '.txt': 'text/plain; charset=utf-8',
}

function resolveChromium(): string {
  if (process.env.CHROMIUM) return process.env.CHROMIUM
  const shells = `${process.env.HOME}/.cache/ms-playwright`
  if (existsSync(shells)) {
    const dir = readdirSync(shells).filter((d) => d.startsWith('chromium_headless_shell')).sort().pop()
    if (dir) {
      const cand = `${shells}/${dir}/chrome-headless-shell-linux64/chrome-headless-shell`
      if (existsSync(cand)) return cand
    }
  }
  for (const bin of ['chromium', 'chromium-browser', 'google-chrome', 'google-chrome-stable']) {
    try {
      const found = execFileSync('which', [bin], { encoding: 'utf8', stdio: ['ignore', 'pipe', 'ignore'] }).trim()
      if (found) return found
    } catch {
      /* continue */
    }
  }
  throw new Error('Could not find Chromium binary; set CHROMIUM=/path/to/chromium')
}

const server = createServer(async (req, res) => {
  const path = decodeURIComponent(new URL(req.url ?? '/', 'http://x').pathname)
  if (!path.startsWith(base + '/')) return res.writeHead(404).end()
  const rel = normalize(path.slice(base.length))
  let target = path.endsWith('/') ? join(root, rel, 'index.html') : join(root, rel)
  if (!existsSync(target) && existsSync(join(target, 'index.html'))) {
    target = join(target, 'index.html')
  }
  try {
    const body = await readFile(target)
    res.writeHead(200, { 'content-type': TYPES[extname(target)] ?? 'application/octet-stream' }).end(body)
  } catch {
    res.writeHead(404).end()
  }
})
await new Promise<void>((r) => server.listen(0, '127.0.0.1', r))
const site = `http://127.0.0.1:${(server.address() as AddressInfo).port}${base}`

const pages = JSON.parse(readFileSync(manifestPath, 'utf8')) as { path: string; title: string }[]
const urls = ['/pages/', ...pages.map((p) => `/repo/${p.path}`)]

const browser = await chromium.launch({ executablePath: resolveChromium(), args: ['--no-sandbox'] })
let failed = 0

try {
  for (const u of urls) {
    const ctx = await browser.newContext({ viewport: { width: 1280, height: 800 } })
    const page = await ctx.newPage()
    const badHttp: string[] = []
    const pageErrors: string[] = []
    page.on('response', (res) => {
      if (res.status() >= 400) {
        badHttp.push(`${res.status()} ${res.url().replace(site, '')}`)
      }
    })
    page.on('pageerror', (err) => pageErrors.push(err.message))
    await page.goto(`${site}${u}`, { waitUntil: 'networkidle' })
    await page.waitForTimeout(150)
    await ctx.close()

    if (badHttp.length || pageErrors.length) {
      failed++
      console.error(`FAIL  ${u}`)
      for (const h of badHttp) console.error(`      http: ${h}`)
      for (const e of pageErrors) console.error(`      err:  ${e}`)
    } else {
      console.log(`ok    ${u}`)
    }
  }

  // Verify Learn glossary tooltips on real touch (420px), keyboard (Tab/Enter/Space/Escape/blur),
  // and desktop mouse (hover/click/outside), plus the homepage Break explanation flow.
  {
    const glossErrors: string[] = []
    async function waitExpanded(g: Locator, expected: 'true' | 'false') {
      const handle = await g.elementHandle()
      if (!handle) throw new Error('missing gloss handle')
      await g.page().waitForFunction(
        ({ el, exp }) => el.getAttribute('aria-expanded') === exp,
        { el: handle, exp: expected },
        { timeout: 3000 },
      )
    }

    // 1. Mobile touch (420x860): real tap() opens on 1st tap, clamps inside [12, 408] (±0.5),
    // causes no horizontal overflow, closes on 2nd tap, and dismisses on outside tap.
    const touchCtx = await browser.newContext({ viewport: { width: 420, height: 860 }, hasTouch: true })
    const touchPage = await touchCtx.newPage()
    touchPage.on('pageerror', (err) => glossErrors.push(`touch pageerror: ${err.message}`))
    await touchPage.goto(`${site}/learn/#taste`, { waitUntil: 'networkidle' })
    const count = await touchPage.locator('.gloss').count()
    if (count === 0) glossErrors.push('no .gloss tooltips found on /learn/')
    for (let i = 0; i < count; i++) {
      const g = touchPage.locator('.gloss').nth(i)
      await g.evaluate((el) => {
        for (let p = el.parentElement; p; p = p.parentElement) {
          if (p.tagName === 'DETAILS') (p as HTMLDetailsElement).open = true
        }
      })
      await g.scrollIntoViewIfNeeded()
      await g.tap()
      const tip = g.locator('.tipbox')
      try {
        await waitExpanded(g, 'true')
        await tip.waitFor({ state: 'visible', timeout: 3000 })
        const tipHandle = await tip.elementHandle()
        if (!tipHandle) throw new Error('missing tip handle')
        await touchPage.waitForFunction(
          (el) => {
            const r = el.getBoundingClientRect()
            return r.width > 0 && r.left >= 11.5 && r.right <= 408.5
          },
          tipHandle,
          { timeout: 3000 },
        )
      } catch {
        const expanded = await g.getAttribute('aria-expanded')
        const box = await tip.boundingBox()
        glossErrors.push(`touch gloss[${i}] failed 1st-tap open/clamp (expanded=${expanded}, box=${JSON.stringify(box)})`)
      }
      const overflow = await touchPage.evaluate(() => document.documentElement.scrollWidth - window.innerWidth)
      if (overflow > 1) glossErrors.push(`touch gloss[${i}] caused ${overflow}px horizontal overflow`)
      // Second tap closes cleanly
      await g.tap()
      try {
        await waitExpanded(g, 'false')
        await tip.waitFor({ state: 'hidden', timeout: 3000 })
      } catch {
        glossErrors.push(`touch gloss[${i}] did not close on 2nd tap`)
      }
    }
    // Outside tap dismisses an open tooltip
    if (count > 0) {
      const g0 = touchPage.locator('.gloss').first()
      await g0.scrollIntoViewIfNeeded()
      await g0.tap()
      await waitExpanded(g0, 'true')
      await touchPage.locator('#the-bet').tap()
      try {
        await waitExpanded(g0, 'false')
        await g0.locator('.tipbox').waitFor({ state: 'hidden', timeout: 3000 })
      } catch {
        glossErrors.push('touch gloss[0] did not close on outside tap')
      }
    }
    await touchCtx.close()

    // 2. Desktop keyboard (real Tab/Enter/Space/Escape/Tab-blur) + mouse (hover/click/outside)
    const deskCtx = await browser.newContext({ viewport: { width: 1440, height: 900 }, hasTouch: false })
    const deskPage = await deskCtx.newPage()
    deskPage.on('pageerror', (err) => glossErrors.push(`desktop pageerror: ${err.message}`))
    await deskPage.goto(`${site}/learn/#taste`, { waitUntil: 'networkidle' })
    const first = deskPage.locator('.gloss').first()
    await first.scrollIntoViewIfNeeded()
    // Focus the last button/link in Section 1 right before gloss[0], then press real Tab
    await deskPage.locator('section:has(#taste) a, section:has(#taste) button').last().focus()
    let focusedGloss = false
    for (let step = 0; step < 20; step++) {
      await deskPage.keyboard.press('Tab')
      if (await first.evaluate((el) => document.activeElement === el)) {
        focusedGloss = true
        break
      }
    }
    if (!focusedGloss) {
      glossErrors.push('could not reach gloss[0] via keyboard Tab')
    } else {
      const tip0 = first.locator('.tipbox')
      try {
        await waitExpanded(first, 'true')
        await tip0.waitFor({ state: 'visible', timeout: 3000 })
      } catch {
        glossErrors.push('gloss[0] did not open on keyboard Tab focus')
      }
      await deskPage.keyboard.press('Enter')
      try {
        await waitExpanded(first, 'false')
        await tip0.waitFor({ state: 'hidden', timeout: 3000 })
      } catch {
        glossErrors.push('gloss[0] did not close on Enter')
      }
      await deskPage.keyboard.press('Space')
      try {
        await waitExpanded(first, 'true')
        await tip0.waitFor({ state: 'visible', timeout: 3000 })
      } catch {
        glossErrors.push('gloss[0] did not reopen on Space')
      }
      await deskPage.keyboard.press('Escape')
      try {
        await waitExpanded(first, 'false')
        await tip0.waitFor({ state: 'hidden', timeout: 3000 })
      } catch {
        glossErrors.push('gloss[0] did not close on Escape')
      }
      // Tab back in deterministically and then Tab out to verify blur closes it
      await deskPage.locator('section:has(#taste) a, section:has(#taste) button').last().focus()
      let refocused = false
      for (let step = 0; step < 20; step++) {
        await deskPage.keyboard.press('Tab')
        if (await first.evaluate((el) => document.activeElement === el)) {
          refocused = true
          break
        }
      }
      if (!refocused) {
        glossErrors.push('could not refocus gloss[0] via Tab for blur check')
      } else {
        await waitExpanded(first, 'true')
        await deskPage.keyboard.press('Tab')
        try {
          await waitExpanded(first, 'false')
          await tip0.waitFor({ state: 'hidden', timeout: 3000 })
        } catch {
          glossErrors.push('gloss[0] remained open after Tab blur')
        }
      }
    }
    // Mouse hover opens and unhover closes; click pins across unhover; outside click dismisses
    await first.hover()
    try {
      await waitExpanded(first, 'true')
      await first.locator('.tipbox').waitFor({ state: 'visible', timeout: 3000 })
    } catch {
      glossErrors.push('gloss[0] did not open on mouse hover')
    }
    await deskPage.mouse.move(4, 4)
    try {
      await waitExpanded(first, 'false')
      await first.locator('.tipbox').waitFor({ state: 'hidden', timeout: 3000 })
    } catch {
      glossErrors.push('gloss[0] did not close on mouse leave')
    }
    await first.click()
    try {
      await waitExpanded(first, 'true')
      await deskPage.mouse.move(4, 4)
      if ((await first.getAttribute('aria-expanded')) !== 'true') {
        glossErrors.push('gloss[0] did not stay pinned after mouse click + leave')
      }
      await deskPage.locator('#the-bet').click()
      await waitExpanded(first, 'false')
      await first.locator('.tipbox').waitFor({ state: 'hidden', timeout: 3000 })
    } catch {
      glossErrors.push('gloss[0] mouse click pin / outside-click dismiss failed')
    }
    // Verify Learn §1.1 Break it shows a clean rejection without leaking internal `_names` hints
    await deskPage.goto(`${site}/learn/#first-program`, { waitUntil: 'networkidle' })
    const learnBreak = deskPage.locator('.breakbtn').first()
    await learnBreak.waitFor({ state: 'visible', timeout: 5000 })
    await learnBreak.click()
    try {
      await deskPage.waitForFunction(
        () => {
          const el = document.querySelector('.codeblock .res')
          return Boolean(el?.textContent?.includes('rejected as expected'))
        },
        undefined,
        { timeout: 30000 },
      )
      const boxText = (await deskPage.locator('.codeblock').first().textContent()) ?? ''
      if (boxText.includes('Early.ret') || boxText.includes('_names') || boxText.includes('â')) {
        glossErrors.push(`Learn §1.1 Break it leaked internal hint: ${boxText}`)
      }
    } catch {
      glossErrors.push('Learn §1.1 Break it did not reach rejected-as-expected state')
    }
    await deskCtx.close()

    // 3. Homepage Break flow reaches the intended "Test passed · Type check failed" state
    const homeCtx = await browser.newContext({ viewport: { width: 1440, height: 900 } })
    const homePage = await homeCtx.newPage()
    homePage.on('pageerror', (err) => glossErrors.push(`home pageerror: ${err.message}`))
    await homePage.goto(`${site}/`, { waitUntil: 'networkidle' })
    const breakBtn = homePage.getByRole('button', { name: 'Break' })
    await breakBtn.waitFor({ state: 'visible', timeout: 5000 })
    await homePage.waitForFunction(
      () => {
        const btn = Array.from(document.querySelectorAll('button')).find((b) => b.textContent?.trim() === 'Break')
        return Boolean(btn && !btn.disabled)
      },
      undefined,
      { timeout: 5000 },
    )
    await breakBtn.click()
    const checkResult = homePage.locator('.check-result').first()
    try {
      await homePage.waitForFunction(
        () => {
          const el = document.querySelector('.check-result')
          const txt = el?.textContent ?? ''
          return txt.includes('Test passed') && txt.includes('Type check failed')
        },
        undefined,
        { timeout: 30000 },
      )
      const txt = (await checkResult.textContent()) ?? ''
      if (txt.includes('Early.ret') || txt.includes('_names') || txt.includes('â')) {
        glossErrors.push(`homepage Break leaked raw diagnostic: ${txt}`)
      }
    } catch {
      const txt = (await checkResult.textContent().catch(() => '')) ?? ''
      glossErrors.push(`homepage Break did not show expected explanation (got: ${txt.trim()})`)
    }
    await homeCtx.close()

    if (glossErrors.length) {
      failed++
      console.error('FAIL  interactive pedagogy checks (/learn/ tooltips + Break + / Break)')
      for (const e of glossErrors) console.error(`      ${e}`)
    } else {
      console.log(`ok    /learn/ gloss tooltips (${count} tapped inside [12,408], keyboard + mouse synced), /learn/ Break & / Break`)
    }
  }
} finally {
  await browser.close()
  server.close()
}

if (failed > 0) {
  console.error(`\npages-check: ${failed} of ${urls.length} page(s) failed`)
  process.exit(1)
}
console.log(`\npages-check: all ${urls.length} pages loaded with 0 HTTP errors and 0 page errors`)
