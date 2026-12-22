import assert from 'node:assert/strict'

// Use browser-dispatched contacts so Chromium handles capture, compatibility clicks and momentum scroll.
export async function testTouch(browser, url, geometry) {
  const page = await browser.newPage({
    isMobile: true,
    hasTouch: true,
    deviceScaleFactor: 2,
    viewport: { width: 390, height: 844 },
  })
  page.setDefaultTimeout(6000)
  const errors = []
  page.on('pageerror', (err) => errors.push(err.message))
  page.on('console', (msg) => {
    if (msg.type() === 'error') errors.push(msg.text())
  })
  const cdp = await page.context().newCDPSession(page)
  const el = (s) => page.locator(s)
  const tap = (s) => el(s).tap()
  const point = async (s, dx = 0, dy = 0) => {
    const b = await el(s).boundingBox()
    assert.ok(b, s)
    return { x: b.x + b.width / 2 + dx, y: b.y + b.height / 2 + dy }
  }
  const touch = (type, ...points) =>
    cdp.send('Input.dispatchTouchEvent', {
      type: 'touch' + type,
      touchPoints: points.map(({ x, y }, i) => ({ x, y, id: i + 1, radiusX: 6, radiusY: 6, force: 0.65 })),
    })
  async function drag(a, b, finish = true) {
    await touch('Start', a)
    for (let i = 1; i <= 6; i++)
      await touch('Move', { x: a.x + ((b.x - a.x) * i) / 6, y: a.y + ((b.y - a.y) * i) / 6 })
    if (finish) await touch('End')
  }
  async function pinch({ x, y }, a, b, dx = 0, dy = 0) {
    const finger = (sign, i) => ({
      x: x + sign * (a + ((b - a) * i) / 6) + (dx * i) / 6,
      y: y + (dy * i) / 6,
    })
    await touch('Start', finger(-1, 0), finger(1, 0))
    for (let i = 1; i <= 6; i++) await touch('Move', finger(-1, i), finger(1, i))
    await touch('End')
  }
  const layout = () =>
    page.evaluate(
      () =>
        new Promise((resolve) => {
          const observer = new ResizeObserver(() => {
            observer.disconnect()
            resolve()
          })
          observer.observe(document.querySelector('#canvas'))
        }),
    )
  const tab = (name) => tap('#mobile [data-page="' + name + '"]')
  async function preset(name) {
    await tab('library')
    if (await el('#browse').isHidden()) await tap('[aria-controls="browse"]')
    await el('#search').fill(name)
    await tap('[data-id="' + name + '"]')
    await layout()
  }
  const pose = (s = '#world') => el(s).getAttribute('transform')
  const step = () => el('#timeline').inputValue()
  const check = async () => {
    await layout()
    await el('#packets .transient').first().waitFor({ state: 'detached' })
    assert.deepEqual(await page.evaluate(geometry), [])
    assert.deepEqual(errors, [])
  }
  const scenario = async (name, fn) => {
    const start = performance.now()
    try {
      await fn()
      await check()
    } catch (err) {
      throw Error(name + ' ' + errors.join(' '), { cause: err })
    }
    console.log(name, Math.round(performance.now() - start) + 'ms')
  }
  const node = '#nodes [data-node="1"]'
  await page.goto(url)
  await scenario('S18 · pinch anchor, pan, cancellation and tab return', async () => {
    await layout()
    const center = await point('#canvas')
    const original = await pose(node)
    const scale = () => el('#world').evaluate((g) => g.getScreenCTM().a)
    const zoom = await scale()
    await pinch(center, 38, 85, 10, 5)
    assert.ok(Math.abs((await scale()) / zoom - 85 / 38) < 0.02)
    const after = await point(node + ' .shell')
    assert.ok(Math.abs(after.x - center.x - 10) < 2 && Math.abs(after.y - center.y - 5) < 2)
    assert.equal(await pose(node), original)
    assert.ok(await el('#undo').isDisabled())
    assert.equal(await page.evaluate(() => visualViewport.scale), 1)
    const zoomed = await pose()
    await tab('inspect')
    await tab('canvas')
    await layout()
    assert.equal(await pose(), zoomed)
    const start = await point('#canvas', -120, -162)
    await drag(start, { x: start.x + 55, y: start.y + 22 })
    assert.notEqual(await pose(), zoomed)
    assert.equal(await pose(node), original)
    await tap('#fit')
    // Lose one pointer mid-pinch and put another finger down without ending the gesture.
    const finger = (dx) => ({ x: center.x + dx, y: center.y })
    await touch('Start', finger(-45))
    await el('#canvas').evaluate((svg) => {
      svg.addEventListener(
        'pointerdown',
        (e) => {
          window.secondContact = e.pointerId
        },
        { once: true },
      )
    })
    await touch('Start', finger(-45), finger(45))
    await touch('Move', finger(-55), finger(55))
    await el('#canvas').evaluate((svg) => svg.releasePointerCapture(window.secondContact))
    await touch('Move', finger(-56), finger(56))
    const rejoin = await scale()
    await touch('Start', finger(-56), finger(56), finger(45))
    await touch('Move', finger(-57), finger(56), finger(46))
    await touch('End')
    assert.equal(await el('#crumbs button').count(), 1)
    assert.ok(Math.abs((await scale()) / rejoin - 103 / 101) < 0.01)
    await tap('#fit')
    const end = { x: center.x + 48, y: center.y + 42 }
    await drag(center, end, false)
    assert.notEqual(await pose(node), original)
    await touch('Cancel')
    assert.equal(await pose(node), original)
    await drag(center, end, false)
    await touch('Start', end, { x: end.x + 60, y: end.y })
    await touch('End')
    assert.equal(await pose(node), original)
    assert.ok(await el('#undo').isDisabled())
    await drag(center, end)
    assert.notEqual(await pose(node), original)
    await tap('#undo')
    assert.equal(await pose(node), original)
  })
  await scenario('S19 · select by touch, box, delete, undo and double-tap', async () => {
    await preset('copy_bit')
    await tap('#select')
    await tap(node + ' .shell')
    const box = '#nodes [data-node="2"]'
    await tap(box)
    assert.equal(await el('#nodes .selected').count(), 2)
    await tap('#extract')
    assert.equal(await el('#nodes .node').count(), 1)
    await tap('#remove')
    assert.equal(await el('#nodes .node').count(), 0)
    await tap('#undo')
    await tap('#undo')
    await tap('#select')
    await tap('#next')
    const pos = await point(box + ' [data-child]')
    await page.touchscreen.tap(pos.x, pos.y)
    await page.touchscreen.tap(pos.x + 3, pos.y - 3)
    assert.equal(await el('#crumbs button').count(), 2)
    await tap('#up')
    assert.equal(await step(), '1')
    const anchor = await point(box + ' [data-child]')
    const scale = () => el('[data-path="root"]').evaluate((g) => g.getScreenCTM().a)
    const startZoom = await scale()
    await pinch(anchor, 16, 100)
    assert.equal(await el('#crumbs button').count(), 2)
    assert.ok(Math.abs((await scale()) / startZoom - 100 / 16) < 0.03)
    await pinch(anchor, 100, 16)
    assert.ok(Math.abs((await scale()) / startZoom - 1) < 0.01)
    const returned = await point(box + ' [data-child]')
    assert.ok(Math.hypot(anchor.x - returned.x, anchor.y - returned.y) < 2)
    assert.equal(await el('#crumbs button').count(), 1)
    assert.equal(await step(), '1')
    await tap('#fit')
  })
  await scenario('S20 · touch insertion, wire snapping and tap-to-connect', async () => {
    await tab('library')
    await tap('[aria-controls="browse"]')
    await tap('#new')
    await el('#inputCount').selectOption('1')
    await el('#outputCount').selectOption('2')
    await tap('#newGraph .primary')
    await layout()
    const wire = await el('#wires [data-wire="0"] .hit').evaluate((path) => {
      const { x, y } = path.getPointAtLength(path.getTotalLength() / 2).matrixTransform(path.getScreenCTM())
      return { x, y }
    })
    await page.touchscreen.tap(wire.x, wire.y)
    await tap('#insert')
    assert.ok(await el('#splice').isChecked())
    assert.ok(await el('#nodeChoices button').filter({ hasText: 'Leaf' }).first().isDisabled())
    await el('#findNode').fill('cnot')
    await el('#nodeChoices button').first().tap()
    await layout()
    assert.equal(await el('.pin.bad').count(), 2)
    const pin = (k) => '#ports [data-pin="' + k + '"]'
    await drag(await point(pin('s:1:0'), 9), await point(pin('d:2:1'), -14), false)
    assert.ok(await el(pin('d:2:1') + '.snap').isVisible())
    await touch('End')
    await tap(pin('s:2:1'))
    await tap('#fixWire')
    await tap('[data-fix="Forget"]')
    assert.equal(await el('#nodes .node').count(), 3)
    await tap('#undo')
    await tap(pin('s:2:1'))
    assert.ok(await el('#popover').isHidden())
    await tap(pin('d:0:1'))
    assert.equal(await el('.pin.bad').count(), 0)
    await tap('#ports .pad.input')
    await tap('[data-tree="100"]')
    await tap('#end')
    assert.deepEqual(
      await el('#ports .treeDiagram').evaluateAll((els) => els.map((e) => e.getAttribute('aria-label'))),
      Array(3).fill('Fork(Leaf, Leaf)'),
    )
  })
  await scenario('S21 · scroll the shelf, scrub and adjust playback', async () => {
    await tab('library')
    if (await el('#shelf').isHidden()) await tap('[aria-controls="build"]')
    await el('#boxSearch').fill('')
    const shelf = await point('#shelf')
    await el('#shelf').evaluate((el) => {
      window.shelfScroll = new Promise((resolve) =>
        el.addEventListener('scrollend', () => resolve(el.scrollTop), { once: true }),
      )
    })
    await drag({ x: shelf.x, y: shelf.y + 56 }, { x: shelf.x, y: shelf.y - 56 })
    await page.waitForFunction(() => window.shelfScroll)
    await tab('canvas')
    assert.equal(await el('#nodes .node').count(), 2)
    await preset('tree_size')
    const rail = await point('#timeline')
    await drag({ x: rail.x - 168, y: rail.y }, { x: rail.x + 96, y: rail.y })
    assert.ok(+(await step()) > 5)
    await tap('#options')
    const speed = await point('#speed')
    await drag(speed, { x: speed.x + 50, y: speed.y })
    assert.equal(await el('#options').innerText(), '8×')
    await tap('#options')
    assert.ok(await el('#speed').isHidden())
  })
  await scenario('S22 · small screens and rotation with a live program', async () => {
    await preset('copy_bit')
    for (const selector of [
      '#useGraph',
      '#invertProgram',
      '#end',
      '#reflection figure:last-child [data-program]',
      '#chainProgram',
    ])
      await tap(selector)
    for (const [width, height] of [
      [375, 667],
      [844, 390],
      [320, 568],
      [568, 320],
      [667, 375],
      [768, 1024],
      [1024, 768],
      [390, 844],
    ]) {
      await page.setViewportSize({ width, height })
      await check()
      assert.ok((await el('#canvas').boundingBox()).height >= 90, 'canvas height ' + width)
      assert.ok(await el(node + ' .nodeName').isVisible(), 'active node ' + width)
      assert.equal(await el('#ports .input.partial').count(), 0, 'clipped inputs ' + width)
      assert.equal(await step(), '1')
    }
    await tap('#next')
    assert.equal(await el('.decoded').innerText(), '(1, 1) → 1')
    await check()
    await page.setViewportSize({ width: 844, height: 390 })
    await preset('cnot')
    await page.setViewportSize({ width: 320, height: 568 })
    await layout()
    assert.equal(await el('#ports .pad.partial').count(), 0)
    assert.equal(await el('#ports .padName:visible').count(), 4)
  })
  await scenario('S33 · live input after pinch and adding nodes on a phone', async () => {
    await page.setViewportSize({ width: 390, height: 844 })
    await preset('cnot')
    await tap('#live')
    const before = await pose()
    await pinch(await point('#canvas'), 70, 58, 8)
    const camera = await pose()
    assert.notEqual(camera, before)
    await tap('#ports .pad.input[data-pad="1"]')
    await layout()
    assert.equal(await pose(), camera)
    const outputs = () => el('#ports [data-side=d] .padValue').allTextContents()
    assert.deepEqual(await outputs(), ['1', '1'])
    await tap('#add')
    assert.ok(await el('#spliceOption').isHidden())
    await el('#nodeChoices button').filter({ hasText: /^Leaf/ }).tap()
    assert.equal(await el('#nodes .selected .nodeName').textContent(), 'Leaf')
    assert.equal(await el('#ports .pin.bad').count(), 1)
    assert.deepEqual(await outputs(), ['—', '—'])
    await tap('#remove')
    assert.deepEqual(await outputs(), ['1', '1'])
    for (const [width, height] of [
      [320, 568],
      [568, 320],
      [390, 844],
    ]) {
      await page.setViewportSize({ width, height })
      await layout()
      await tap('#add')
      await check()
      const choices = el('#nodeChoices')
      assert.ok(await choices.evaluate((e) => e.scrollWidth <= e.clientWidth))
      await tap('#closePicker')
    }
  })
  await page.close()
}
