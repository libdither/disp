// Audits /pages/ and every published /repo/<page> listed in build/repo/pages.json
// against the static production build in headless Chromium: zero HTTP >= 400 responses
// and zero uncaught page errors. Run `npm run build` first.
import { chromium } from 'playwright-core'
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

  // Verify every Learn glossary tooltip stays inside a 420px phone viewport and
  // keeps keyboard state synchronized with aria-expanded and display.
  {
    const ctx = await browser.newContext({ viewport: { width: 420, height: 860 }, hasTouch: true })
    const page = await ctx.newPage()
    const glossErrors: string[] = []
    page.on('pageerror', (err) => glossErrors.push(`pageerror: ${err.message}`))
    await page.goto(`${site}/learn/#taste`, { waitUntil: 'networkidle' })
    await page.waitForTimeout(250)
    const count = await page.locator('.gloss').count()
    if (count === 0) glossErrors.push('no .gloss tooltips found on /learn/')
    for (let i = 0; i < count; i++) {
      const g = page.locator('.gloss').nth(i)
      await g.evaluate((el) => {
        for (let p = el.parentElement; p; p = p.parentElement) {
          if (p.tagName === 'DETAILS') (p as HTMLDetailsElement).open = true
        }
      })
      await g.scrollIntoViewIfNeeded()
      await g.click()
      await page.waitForTimeout(60)
      const tip = g.locator('.tipbox')
      const expanded = await g.getAttribute('aria-expanded')
      const box = await tip.boundingBox()
      const overflow = await page.evaluate(() => document.documentElement.scrollWidth - window.innerWidth)
      if (expanded !== 'true' || !box) {
        glossErrors.push(`gloss[${i}] failed to open (expanded=${expanded})`)
      } else if (box.x < 0 || box.x + box.width > 420.5) {
        glossErrors.push(`gloss[${i}] clipped on 420px viewport (x=${box.x.toFixed(1)}, right=${(box.x + box.width).toFixed(1)})`)
      }
      if (overflow > 1) glossErrors.push(`gloss[${i}] caused ${overflow}px horizontal overflow`)
      // Close via second click
      await g.click()
      await page.waitForTimeout(40)
      if ((await g.getAttribute('aria-expanded')) !== 'false' || (await tip.isVisible())) {
        glossErrors.push(`gloss[${i}] did not close on second click`)
      }
    }
    // Keyboard cycle on first tooltip: focus opens, Enter closes, Enter reopens, Escape closes, focus+blur closes.
    const first = page.locator('.gloss').first()
    await first.scrollIntoViewIfNeeded()
    await first.focus()
    await page.waitForTimeout(40)
    if ((await first.getAttribute('aria-expanded')) !== 'true' || !(await first.locator('.tipbox').isVisible())) {
      glossErrors.push('gloss[0] did not open on keyboard focus')
    }
    await page.keyboard.press('Enter')
    await page.waitForTimeout(40)
    if ((await first.getAttribute('aria-expanded')) !== 'false' || (await first.locator('.tipbox').isVisible())) {
      glossErrors.push('gloss[0] did not close on Enter while focused')
    }
    await page.keyboard.press('Enter')
    await page.waitForTimeout(40)
    if ((await first.getAttribute('aria-expanded')) !== 'true' || !(await first.locator('.tipbox').isVisible())) {
      glossErrors.push('gloss[0] did not reopen on second Enter')
    }
    await page.keyboard.press('Escape')
    await page.waitForTimeout(40)
    if ((await first.getAttribute('aria-expanded')) !== 'false' || (await first.locator('.tipbox').isVisible())) {
      glossErrors.push('gloss[0] did not close on Escape')
    }
    await first.focus()
    await page.waitForTimeout(40)
    await page.keyboard.press('Tab')
    await page.waitForTimeout(40)
    if ((await first.getAttribute('aria-expanded')) !== 'false' || (await first.locator('.tipbox').isVisible())) {
      glossErrors.push('gloss[0] remained open after Tab/blur')
    }
    await ctx.close()

    if (glossErrors.length) {
      failed++
      console.error('FAIL  /learn/ gloss tooltips (420px + keyboard)')
      for (const e of glossErrors) console.error(`      ${e}`)
    } else {
      console.log(`ok    /learn/ gloss tooltips (${count} tooltips clamped inside 420px + keyboard synced)`)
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
