// Page-to-page motion (src/transitions.css), the vine between tabs (src/lib/vine.ts) and the pages
// with scripts off, checked in headless Chromium against a build. Serves build/ itself on a free port; run `npm run build` first.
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
/// is a seed planted at this tab (the logo is home's)? Read as where its opacity is headed, so the
/// answer is the same whether or not it has finished fading
const seedPlanted = (page: Page, tab: string) =>
  page.evaluate((tab) => {
    const seed = document.querySelector(`[data-tab="${tab}"] .seed`)!
    const fade = seed.getAnimations().find((a) => (a as CSSTransition).transitionProperty === 'opacity')
    return ((fade?.effect as KeyframeEffect | undefined)?.getKeyframes().at(-1)?.opacity ?? getComputedStyle(seed).opacity) === '1'
  }, tab)
/// the bar comes to rest: no vine, seed or mark left over, and the open tab's plant at its full size
const settles = (page: Page) =>
  page
    .waitForFunction(() => {
      const plant = document.querySelector('.navlink.active .sprout, .brand.active .glyph')
      const clear = !document.querySelector('.vine, .seeded, .rooted, .fed, .vt-nav, .vt-in')
      return clear && !!plant && Math.abs(new DOMMatrix(getComputedStyle(plant).transform).a - 1) < 0.01
    })
    .then(() => true, () => false)
/// the middle of a tab on screen, for a click that goes where the pointer is and no further
const middle = async (page: Page, tab: string) => {
  const box = (await page.locator(`[data-tab="${tab}"]`).boundingBox())!
  return [box.x + box.width / 2, box.y + box.height / 2] as const
}
/// the page at this path opens, with this tab marked as the open one
const opens = (page: Page, path: string, tab: string) =>
  page
    .waitForFunction(([path, tab]) => location.pathname.endsWith(path) && document.querySelector<HTMLElement>('.active[data-tab]')?.dataset.tab === tab, [path, tab])
    .then(() => true, () => false)
/// the tab of the open page, by its route (the logo is home's); null on a page off the bar
const activeTab = (page: Page) => page.evaluate(() => document.querySelector<HTMLElement>('.active[data-tab]')?.dataset.tab ?? null)

/// runs in the page before its own scripts: records each view transition and each vine as it starts,
/// and each click with the tab it reached (null when it reached none)
const watch = () => {
  const w = window as any
  w.__runs = []
  w.__vines = []
  w.__clicks = []
  addEventListener('click', (e) => w.__clicks.push({ tab: (e.target as Element).closest<HTMLElement>('[data-tab]')?.dataset.tab ?? null, real: e.isTrusted }), true)
  new MutationObserver((records) => {
    for (const node of records.flatMap((r) => [...r.addedNodes])) {
      if (!(node instanceof SVGSVGElement) || !node.classList.contains('vine')) continue
      const stem = node.querySelector<SVGPathElement>('.stem')!
      const box = node.getBoundingClientRect()
      // where each tab's plant stands: the foot of its sprout, or for the logo the low end of its drawn stem
      const feet = [...document.querySelectorAll<HTMLElement>('[data-tab]')].map((tab) => {
        const sprout = tab.querySelector('.sprout')?.getBoundingClientRect()
        const trunk = tab.querySelector<SVGPathElement>('.logo path')
        const low = trunk && trunk.getPointAtLength(0).matrixTransform(trunk.getScreenCTM()!)
        return { tab: tab.dataset.tab!, x: sprout ? (sprout.left + sprout.right) / 2 : low!.x, y: sprout ? sprout.bottom : low!.y }
      })
      w.__vines.push({
        leaves: node.querySelectorAll('.leaf').length,
        // the tab each end of the stem is nearest, and how far from its foot, in px
        ends: [0, 1].map((i) => {
          const end = stem.getPointAtLength(i * stem.getTotalLength())
          const near = feet.map((f) => ({ tab: f.tab, off: Math.hypot(box.left + end.x - f.x, box.top + end.y - f.y) }))
          return near.sort((a, b) => a.off - b.off)[0]
        }),
      })
    }
  }).observe(document, { childList: true, subtree: true })
  const start = document.startViewTransition?.bind(document)
  if (start)
    document.startViewTransition = ((update: any) => {
      // with __freeze set, the browser is kept waiting for the new page after it is built
      const t = start(async () => {
        await update()
        w.__built?.()
        await w.__freeze
      })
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
}

// ---- scripts on: a click on a link swaps the page in place, inside a view transition ----
{
  const ctx = await browser.newContext({ viewport: VIEW })
  await ctx.addInitScript(watch)
  const page = await ctx.newPage()
  const errors: string[] = []
  page.on('pageerror', (e) => errors.push(e.message))
  await page.goto(site, { waitUntil: 'load' })
  await page.evaluate(() => ((window as any).__same = true))

  // `from` and `tab` are the tabs of the page left and the page reached (the logo is home's, a page
  // off the bar has none): with one at each end, a vine carries the sprout across
  const NAMES: Record<string, string> = { '/': 'the logo', '/learn': 'Learn', '/compare': 'Compare', '/playground': 'Playground' }
  const HOPS: { to: string; click: string; from: string | null; tab: string | null; regions: string[] }[] = [
    { to: 'learn/', click: '.navlink:text-is("Learn")', from: '/', tab: '/learn', regions: ['page-old', 'foot-old', 'page', 'foot', 'learn-toc'] },
    { to: 'compare/', click: '.navlink:text-is("Compare")', from: '/learn', tab: '/compare', regions: ['page-old', 'page', 'learn-toc', 'compare-radar'] },
    { to: 'playground/', click: '.navlink:text-is("Playground")', from: '/compare', tab: '/playground', regions: ['page-old', 'foot-old', 'page', 'compare-radar', 'play-side'] },
    { to: '', click: '.brand', from: '/playground', tab: '/', regions: ['page-old', 'page', 'foot', 'play-side'] },
    { to: 'pages/', click: '.footcol a:text-is("Pages")', from: '/', tab: null, regions: ['page-old', 'page'] },
  ]
  // what a transition captures takes no click until it ends: the bar must stay out, and the root with it
  const LIVE = ['root', 'site-nav']
  for (const hop of HOPS) {
    const film = shots && hop.to === 'compare/'
    const n = await page.evaluate((hold) => (((window as any).__hold = hold), (window as any).__runs.length), film ? 250 : null)
    const vinesBefore = await page.evaluate(() => (window as any).__vines.length)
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
      return { same: (window as any).__same === true, marked: document.documentElement.matches('.vt-nav, .vt-in, [style*="--vt-"]'), path: location.pathname }
    }, n)
    const missing = hop.regions.filter((r) => !during?.names.includes(r))
    const held = LIVE.filter((r) => during?.names.includes(r))
    rule(`in-page hop to /${hop.to} animates`, !!during?.marked && missing.length === 0, during ? 'no motion on ' + missing.join(', ') : 'no view transition started')
    rule(`  and leaves the bar and the page's root out, live`, !!during && held.length === 0, 'captured: ' + held.join(', '))
    rule(`  and stays one document, ends unmarked, on the right tab`, after.same && !after.marked && after.path === `${base}/${hop.to}` && (await activeTab(page)) === hop.tab, JSON.stringify(after))

    const grown = await page.evaluate((n) => (window as any).__vines.slice(n), vinesBefore)
    if (!hop.from || !hop.tab) {
      rule(`  and no vine grows, with a tab at one end only`, grown.length === 0, JSON.stringify(grown))
      continue
    }
    const [v] = grown
    const joins = grown.length === 1 && v.ends[0].tab === hop.from && v.ends[1].tab === hop.tab && v.ends.every((end: { off: number }) => end.off < 1)
    rule(`  and a vine grows from ${NAMES[hop.from]} to the seed at ${NAMES[hop.tab]}`, joins && v.leaves >= 2, JSON.stringify(grown))
    // it draws itself in once it has arrived, and what it reached stands at its full size
    rule(`  and the vine clears, leaving ${NAMES[hop.tab]} grown`, await settles(page))
  }

  // a named element is a stacking context: were the page body named outside a hop, the header would cover this
  await page.goto(site + 'learn/', { waitUntil: 'load' })
  await page.locator('.breakbtn:enabled').first().waitFor()
  rule('Learn enables the example controls when the page is interactive',
    await page.locator('.runbtn:enabled').count() > 0 && await page.locator('.runbtn:disabled, .breakbtn:disabled').count() === 0)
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

  // on Learn: the pointer over another tab plants a seed there, the logo included; the open tab has its sprout and takes none
  const planted: Record<string, boolean> = {}
  for (const tab of ['/compare', '/', '/learn']) {
    await page.hover(`[data-tab="${tab}"]`)
    planted[tab] = await seedPlanted(page, tab)
  }
  rule('the pointer over a tab or the logo plants a seed there, and none under the open tab', planted['/compare'] && planted['/'] && !planted['/learn'], JSON.stringify(planted))

  // Learn to Compare, stopped half way in (the old page gone, the new one arriving): the bar is live.
  // These clicks go to a point on screen, as a hand's do; `page.click` would wait for the tab to be free
  {
    const n = await page.evaluate(() => (((window as any).__hold = 200), (window as any).__runs.length))
    await page.mouse.click(...(await middle(page, '/compare')))
    await page.waitForFunction((n) => (window as any).__runs.length > n, n)
    await page.evaluate((n) => (((window as any).__hold = null), (window as any).__runs[n].seen), n)
    await page.mouse.move(...(await middle(page, '/funding')))
    const seeded = await seedPlanted(page, '/funding')
    await page.mouse.click(...(await middle(page, '/funding')))
    const click = await page.evaluate(() => (window as any).__clicks.at(-1))
    const there = click.real && click.tab === '/funding' && (await opens(page, '/funding/', '/funding'))
    rule('while a page is arriving, the pointer over another tab plants a seed and a click there opens it', seeded && there, JSON.stringify({ seeded, click }))
    rule('  and the bar comes to rest on that tab', await settles(page))
  }
  // Funding to Learn, held at the point where the new page is built and the browser has yet to show
  // it: a click then reaches no element, and has to open its tab all the same
  {
    await page.evaluate(() => {
      const w = window as any
      w.__built = null
      w.__freeze = new Promise((thaw) => (w.__thaw = thaw))
      w.__atBuilt = new Promise((built) => (w.__built = built))
    })
    await page.mouse.click(...(await middle(page, '/learn')))
    await page.evaluate(() => (window as any).__atBuilt)
    await page.mouse.click(...(await middle(page, '/compare')))
    const click = await page.evaluate(() => {
      const w = window as any
      w.__built = w.__freeze = null
      w.__thaw()
      return w.__clicks.at(-1)
    })
    rule('a click on a tab while the browser holds the page between two still opens that tab', await opens(page, '/compare/', '/compare'), 'the click reached ' + (click.tab ?? 'no tab'))
    rule('  and the bar comes to rest on that tab', await settles(page))
  }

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

// ---- scripts on, a phone with direct Learn and Playground links and a menu ----
{
  const ctx = await browser.newContext({ viewport: { width: 390, height: 844 } })
  await ctx.addInitScript(watch)
  const page = await ctx.newPage()
  await page.goto(site + 'learn/', { waitUntil: 'load' })
  const direct = await page.locator('.linkstrip .navlink:visible').allTextContents()
  rule('a phone: the two main destinations fit', direct.map((s) => s.trim()).join(',') === 'Learn,Playground' &&
    await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth), direct.join(' | '))
  await page.locator('.nav-menu summary').click()
  await page.locator('.destinations a:text-is("Compare")').click()
  await page.waitForURL(site + 'compare/')
  const moved = await page.evaluate(async () => {
    const w = window as any
    // a vine would be drawn as the transition starts: by its end there is one or there never will be
    await w.__runs[0]?.t.finished.catch(() => {})
    return { runs: w.__runs.length as number, vines: w.__vines.length as number }
  })
  rule('a phone: the menu closes and the page swaps with a transition and no vine', !(await page.locator('.nav-menu').evaluate((e) => e.hasAttribute('open'))) && moved.runs === 1 && moved.vines === 0, JSON.stringify(moved))
  await ctx.close()
}

// ---- scripts on, reduced motion asked for ----
{
  const ctx = await browser.newContext({ viewport: VIEW, reducedMotion: 'reduce' })
  await ctx.addInitScript(watch)
  const page = await ctx.newPage()
  await page.goto(site)
  await page.locator('.run-actions .run:enabled').waitFor()
  rule('home: the example icons have accessible names',
    await page.getByRole('button', { name: 'Run & check', exact: true }).isVisible() &&
    await page.getByRole('button', { name: 'Break it', exact: true }).isVisible())
  const carousel = page.getByRole('listbox', { name: 'Syntax view carousel' })
  const firstLine = page.locator('.cline-src').first()
  const original = await firstLine.innerText()
  await carousel.press('ArrowRight')
  rule('home: the carousel changes the example syntax', await firstLine.innerText() !== original)
  const syntax = page.getByRole('combobox', { name: 'Syntax view' })
  await syntax.press('p')
  await syntax.press('Enter')
  await firstLine.filter({ hasText: 'import *' }).waitFor()
  await syntax.press('Escape')
  for (const width of [320, VIEW.width]) {
    await page.setViewportSize({ ...VIEW, width })
    const fits = await page.evaluate(async () => {
      await document.fonts.ready
      const line = document.querySelector('.cline-src')!.getBoundingClientRect()
      const picker = document.querySelector('.program-options .schip')!.getBoundingClientRect()
      return line.right < picker.left && line.top >= picker.top && line.bottom <= picker.bottom && picker.right <= innerWidth
    })
    rule(`home: the longest import and example picker share a line at ${width}px`, fits)
  }
  await page.goto(site + 'learn/', { waitUntil: 'load' })
  await page.click('.navlink:text-is("Compare")')
  await page.waitForURL(site + 'compare/')
  await page.waitForFunction(() => document.querySelector('.navlink.active')?.textContent?.trim() === 'Compare')
  const moved = await page.evaluate(() => (window as any).__runs.length + (window as any).__vines.length)
  rule('reduced motion: the page swaps with no transition and no vine', moved === 0)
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
    const menu = [...document.querySelectorAll('.appearance')].some((e) => getComputedStyle(e).display !== 'none')
    // the background is a colour mix, in whatever space the browser reports: paint it to read its red, green and blue
    const paint = document.createElement('canvas').getContext('2d')!
    paint.fillStyle = getComputedStyle(document.body).backgroundColor
    paint.fillRect(0, 0, 1, 1)
    const [r, g, b] = paint.getImageData(0, 0, 1, 1).data
    return { luma: (0.2126 * r + 0.7152 * g + 0.0722 * b) / 255, menu }
  })
  rule('scripts off: the page follows a dark system', home.luma < 0.2, 'background luma ' + home.luma.toFixed(2))
  rule('scripts off: the theme menu is hidden', !home.menu)
  await shot('noscript-home.png')

  await page.goto(site + 'learn/', { waitUntil: 'load' })
  rule('Learn keeps the example controls disabled without their handlers',
    await page.locator('.runbtn').count() > 0 && await page.locator('.breakbtn').count() > 0 &&
      await page.locator('.runbtn:enabled, .breakbtn:enabled').count() === 0)

  await page.goto(site + 'playground/', { waitUntil: 'load' })
  const play = await page.evaluate(() => ({
    note: document.querySelector('.nojs-note')?.textContent?.trim() ?? '',
    app: !!document.querySelector('.shell.app'),
    footer: !!document.querySelector('footer'),
  }))
  rule('scripts off: the playground says it needs JavaScript', play.note.includes('needs JavaScript') && play.app && !play.footer, JSON.stringify(play))
  rule('scripts off: the tab of the open page is marked', (await activeTab(page)) === '/playground')
  await page.hover('.navlink[data-tab="/learn"]')
  rule('scripts off: the pointer over a tab still plants a seed', await seedPlanted(page, '/learn'))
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
