// Page-to-page motion (src/transitions.css) and the pages with scripts off, checked in headless
// Chromium against a build. Serves build/ itself on a free port; run `npm run build` first.
//   npm run transitions-check [-- --shots <dir>]     --shots also saves pictures of what it checks
// env: BASE_PATH (the one the build was made with), CHROMIUM (headless shell binary)
import { chromium, type Page } from 'playwright-core'
import { createServer } from 'node:http'
import { readFile } from 'node:fs/promises'
import { existsSync, mkdirSync, readdirSync } from 'node:fs'
import { extname, join, normalize } from 'node:path'
import type { AddressInfo } from 'node:net'

const root = new URL('../build/', import.meta.url).pathname
if (!existsSync(join(root, 'index.html'))) {
  console.error('no build at ' + root + ': run `npm run build` first')
  process.exit(2)
}
const base = process.env.BASE_PATH ?? ''
const shotsAt = process.argv.indexOf('--shots')
const shots = shotsAt < 0 ? null : process.argv[shotsAt + 1]
if (shots) mkdirSync(shots, { recursive: true })

const TYPES: Record<string, string> = {
  '.html': 'text/html; charset=utf-8',
  '.js': 'text/javascript',
  '.mjs': 'text/javascript',
  '.css': 'text/css',
  '.json': 'application/json',
  '.svg': 'image/svg+xml',
  '.png': 'image/png',
  '.wasm': 'application/wasm',
  '.woff2': 'font/woff2',
}
const server = createServer(async (req, res) => {
  const path = decodeURIComponent(new URL(req.url ?? '/', 'http://x').pathname)
  if (!path.startsWith(base + '/')) return res.writeHead(404).end()
  const file = join(root, normalize(path.slice(base.length)))
  const target = path.endsWith('/') ? join(file, 'index.html') : file
  try {
    const body = await readFile(target)
    res.writeHead(200, { 'content-type': TYPES[extname(target)] ?? 'application/octet-stream' }).end(body)
  } catch {
    res.writeHead(404).end()
  }
})
await new Promise<void>((r) => server.listen(0, '127.0.0.1', r))
const site = `http://127.0.0.1:${(server.address() as AddressInfo).port}${base}/`

const shells = `${process.env.HOME}/.cache/ms-playwright`
const shell =
  process.env.CHROMIUM ??
  (() => {
    const dir = readdirSync(shells).filter((d) => d.startsWith('chromium_headless_shell')).sort().pop()
    return `${shells}/${dir}/chrome-headless-shell-linux64/chrome-headless-shell`
  })()
const browser = await chromium.launch({ executablePath: shell, args: ['--no-sandbox'] })

let failed = 0
/// one line per rule; the detail says what was seen when it fails
const rule = (name: string, ok: boolean, detail = '') => {
  if (!ok) failed++
  console.log(`${ok ? 'ok  ' : 'FAIL'}  ${name}${!ok && detail ? '  (' + detail + ')' : ''}`)
}
const VIEW = { width: 1280, height: 800 }
/// the stylesheet arrives late, the way it does over a real network
const slowStyles = (page: Page) =>
  page.route('**/*.css', async (route) => {
    await new Promise((r) => setTimeout(r, 200))
    await route.continue()
  })
const activeTab = (page: Page) => page.evaluate(() => document.querySelector('.navlink.active')?.textContent?.trim() ?? null)

// ---- scripts on: a click on a link swaps the page in place, inside a view transition ----
{
  const ctx = await browser.newContext({ viewport: VIEW })
  await ctx.addInitScript(() => {
    const w = window as any
    w.__runs = []
    const start = document.startViewTransition?.bind(document)
    if (start)
      document.startViewTransition = ((update: any) => {
        const t = start(update)
        const run = { t, names: [] as string[], marked: false, seen: null as Promise<void> | null }
        // what moves is read the moment the transition is set up, so nothing can finish first
        run.seen = t.ready.then(
          () => {
            run.marked = document.documentElement.classList.contains('vt-nav')
            for (const a of document.getAnimations()) {
              const m = (a.effect as KeyframeEffect)?.pseudoElement?.match(/^::view-transition-(?:old|new|group)\((.+)\)$/)
              if (m && !run.names.includes(m[1])) run.names.push(m[1])
              if (w.__hold != null) (a.pause(), (a.currentTime = w.__hold))
            }
          },
          () => {},
        )
        w.__runs.push(run)
        return t
      }) as typeof document.startViewTransition
    addEventListener('pagereveal', (e: any) => {
      w.__reveal = e.viewTransition ? e.viewTransition.ready.then(() => 'ran', (err: Error) => 'dropped: ' + err.message) : 'none'
    })
  })
  const page = await ctx.newPage()
  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  await page.goto(site, { waitUntil: 'load' })
  await page.evaluate(() => ((window as any).__same = true))

  const HOPS: { to: string; click: string; tab: string | null; regions: string[] }[] = [
    { to: 'learn/', click: '.navlink:text-is("Learn")', tab: 'Learn', regions: ['root', 'nav-sprout', 'learn-toc'] },
    { to: 'compare/', click: '.navlink:text-is("Compare")', tab: 'Compare', regions: ['root', 'nav-sprout', 'learn-toc', 'compare-radar'] },
    { to: 'playground/', click: '.navlink:text-is("Playground")', tab: 'Playground', regions: ['root', 'nav-sprout', 'compare-radar', 'play-side'] },
    { to: '', click: '.brand', tab: null, regions: ['root', 'nav-sprout', 'play-side'] },
  ]
  for (const hop of HOPS) {
    const film = shots && hop.to === 'compare/'
    const n = await page.evaluate((hold) => (((window as any).__hold = hold), (window as any).__runs.length), film ? 250 : null)
    await page.click(hop.click)
    await page.waitForURL(site + hop.to)
    const during = await page.evaluate(async (n) => {
      const run = (window as any).__runs[n]
      await run?.seen
      return run ? { names: run.names as string[], marked: run.marked as boolean } : null
    }, n)
    if (film && during) {
      // a frame from the middle: the old page gone, the new one and its side panel arriving
      await page.screenshot({ path: join(shots, 'mid-learn-to-compare.png') })
      await page.evaluate(() => document.getAnimations().forEach((a) => a.play()))
    }
    const after = await page.evaluate(async (n) => {
      await (window as any).__runs[n]?.t.finished.catch(() => {})
      return { same: (window as any).__same === true, marked: document.documentElement.classList.contains('vt-nav'), path: location.pathname }
    }, n)
    const missing = hop.regions.filter((r) => !during?.names.includes(r))
    rule(`in-page hop to /${hop.to} animates`, !!during?.marked && missing.length === 0, during ? 'no motion on ' + missing.join(', ') : 'no view transition started')
    rule(`  and stays one document, ends unmarked, on the right tab`, after.same && !after.marked && after.path === `${base}/${hop.to}` && (await activeTab(page)) === hop.tab, JSON.stringify(after))
  }

  // a named element is a stacking context: were the page body named outside a hop, the header would cover this
  await page.goto(site + 'learn/', { waitUntil: 'load' })
  const onTop = await page.evaluate(() => {
    const pop = document.createElement('div')
    pop.id = 'probe-popup'
    pop.style.cssText = 'position: fixed; inset: 0; z-index: 1000;'
    document.querySelector('main.content')!.append(pop)
    const nav = document.querySelector('header.nav')!.getBoundingClientRect()
    const top = document.elementFromPoint(nav.left + nav.width / 2, nav.top + nav.height / 2)
    pop.remove()
    return top?.id === 'probe-popup'
  })
  rule('a pop-up inside the page paints above the sticky header', onTop)

  // a full page load between two of our pages: the opt-in has to be seen before SvelteKit starts
  await slowStyles(page)
  const loads: string[] = []
  for (const to of ['compare/', 'learn/', 'funding/']) {
    await Promise.all([page.waitForEvent('load'), page.evaluate((u) => location.assign(u), site + to)])
    loads.push(await page.evaluate(() => (window as any).__reveal))
  }
  rule('full page loads animate with scripts on and a late stylesheet', loads.every((l) => l === 'ran'), loads.join(' | '))
  rule('no page errors', errors.length === 0, errors.join(' | '))
  await ctx.close()
}

// ---- scripts off, system set to dark ----
{
  const ctx = await browser.newContext({ viewport: VIEW, javaScriptEnabled: false, colorScheme: 'dark' })
  const page = await ctx.newPage()
  const shot = async (name: string) => shots && (await page.screenshot({ path: join(shots, name) }))

  await page.goto(site, { waitUntil: 'load' })
  const home = await page.evaluate(() => {
    // no helper functions in here: tsx names them through a helper the page does not have
    const [menu, dismiss] = ['.appearance', '.warn-dismiss'].map((sel) => [...document.querySelectorAll(sel)].some((e) => getComputedStyle(e).display !== 'none'))
    // the background is a colour mix, in whatever space the browser reports: paint it to read its red, green and blue
    const paint = document.createElement('canvas').getContext('2d')!
    paint.fillStyle = getComputedStyle(document.body).backgroundColor
    paint.fillRect(0, 0, 1, 1)
    const [r, g, b] = paint.getImageData(0, 0, 1, 1).data
    return { luma: (0.2126 * r + 0.7152 * g + 0.0722 * b) / 255, menu, dismiss }
  })
  rule('scripts off: the page follows a dark system', home.luma < 0.2, 'background luma ' + home.luma.toFixed(2))
  rule('scripts off: the theme menu and the warning dismiss are hidden', !home.menu && !home.dismiss)
  await shot('noscript-home.png')

  await page.goto(site + 'playground/', { waitUntil: 'load' })
  const play = await page.evaluate(() => ({
    note: document.querySelector('.nojs-note')?.textContent?.trim() ?? '',
    app: !!document.querySelector('.shell.app'),
    footer: !!document.querySelector('footer'),
  }))
  rule('scripts off: the playground says it needs JavaScript', play.note.includes('needs JavaScript') && play.app && !play.footer, JSON.stringify(play))
  rule('scripts off: the tab of the open page is marked', (await activeTab(page)) === 'Playground')
  await shot('noscript-playground.png')

  // page loads animate: the names of the keyframes that start in each new document
  const cdp = await ctx.newCDPSession(page)
  await cdp.send('Animation.enable')
  const started: string[] = []
  let heard = () => {}
  cdp.on('Animation.animationStarted', (e) => {
    started.push(e.animation.name)
    heard()
  })
  const sawAll = (names: string[]) =>
    new Promise<void>((resolve) => {
      heard = () => names.every((n) => started.includes(n)) && resolve()
      heard()
    })
  await slowStyles(page)
  await page.goto(site + 'learn/', { waitUntil: 'load' })
  const HOPS: [string, string[]][] = [
    ['Compare', ['vt-rise-out', 'vt-rise-in', 'vt-to-left', 'vt-from-right']],
    ['Learn', ['vt-rise-out', 'vt-rise-in', 'vt-to-right', 'vt-from-left']],
    ['Funding', ['vt-rise-out', 'vt-rise-in', 'vt-to-left']],
  ]
  for (const [tab, names] of HOPS) {
    started.length = 0
    const all = sawAll(names)
    await page.click(`.navlink:text-is("${tab}")`)
    const ok = await Promise.race([all.then(() => true), new Promise<boolean>((r) => setTimeout(() => r(false), 10_000))])
    rule(`scripts off: the load of ${tab} animates with a late stylesheet`, ok, ok ? '' : 'started only ' + ([...new Set(started)].join(', ') || 'nothing'))
  }
  await ctx.close()
}

await browser.close()
server.close()
console.log(failed ? `\n${failed} rule(s) failed` : '\nall rules hold')
process.exit(failed ? 1 : 0)
