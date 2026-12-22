// Planning trace, run from the development checkout after a fresh boot.
// Only the aggregate trace is portable. The ID file stays in private scratch.
import { parseArgs } from 'node:util'
import { createRequire } from 'node:module'
import { readFileSync, writeFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { performance } from 'node:perf_hooks'

const string = { type: 'string' }
const { values: a } = parseArgs({ options: {
  base: string, pid: string, out: string, type: string, start: string,
  label: string, second: string, 'second-label': string, loops: string,
  between: { type: 'boolean' }, drain: { type: 'boolean' }
} })
const fail = msg => { throw new Error(msg) }
if (!a.base || !/^http:\/\/127\.0\.0\.1:\d+$/.test(a.base) ||
    a.base.endsWith(':8081') || !a.out || !a.pid || !a.type || !a.start) {
  console.error('Need explicit --base http://127.0.0.1:PORT (not 8081),',
    '--type, --start, --out and --pid')
  process.exit(2)
}
const { chromium } = createRequire(resolve('scripts/crowd/package.json'))(
  'playwright-core')
const save = (name, data) => writeFileSync(resolve(a.out, name),
  JSON.stringify(data, null, 2) + '\n', { mode: 0o600 })
const status = () => {
  const s = readFileSync(`/proc/${Number(a.pid)}/status`, 'utf8')
  return { hwmKiB: +s.match(/VmHWM:\s+(\d+)/)[1],
    rssKiB: +s.match(/VmRSS:\s+(\d+)/)[1] }
}
const epoch = () => performance.timeOrigin + performance.now()
const ms = n => Math.round(n * 1000) / 1000
const browser = await chromium.launch({
  channel: 'chrome', headless: true, args: [
    '--disable-background-networking', '--no-proxy-server',
    '--host-resolver-rules=MAP * ~NOTFOUND, EXCLUDE 127.0.0.1'
  ]
})
const context = await browser.newContext({
  viewport: { width: 1600, height: 1000 }, deviceScaleFactor: 1,
  serviceWorkers: 'block', timezoneId: 'UTC', locale: 'en-US'
})
const page = await context.newPage()
page.setDefaultTimeout(180000)
const trace = { base: a.base, pid: +a.pid, chrome: browser.version(),
  start: epoch(), actions: [], http: [], probes: [], initial: status(),
  controlled: !!a.between, collections: [] }
async function collect() {
  const start = epoch()
  const reply = new Promise(resolve => process.stdin.once('data', resolve))
  process.stdin.resume()
  process.stdout.write('collect\n')
  const [us, bytes] = (await reply).toString().trim().split(' ').map(Number)
  process.stdin.pause()
  if (!us || !bytes) fail('failed collection')
  trace.collections.push({ start, end: epoch(), us, bytes })
  console.log('inter-loop GC', us, 'us,', bytes, 'bytes after')
}
const network = await context.newCDPSession(page)
await network.send('Network.enable')
const flight = new Map()
let phase = 'login'
const ids = {}, pins = {}, problems = []
const uri = url => new URL(url)
const endpoint = url => {
  const u = uri(url)
  const kind = /^\/api\/[a-z-]+$/.test(u.pathname) ? u.pathname
    : u.pathname.startsWith('/p/files/') ? '/p/files'
    : u.pathname.startsWith('/assets/') ? '/assets'
    : u.pathname === '/' ? '/' : 'other'
  const params = {}
  for (const k of ['type', 'form', 'limit', 'offset', 'sort']) {
    const v = u.searchParams.get(k)
    if (v && /^[a-z0-9:-]+$/.test(v)) params[k] = v
  }
  return { kind, ...params }
}
network.on('Network.requestWillBeSent', e => {
  if (!e.request.url.startsWith('http')) return
  if (uri(e.request.url).origin !== a.base) problems.push('foreign url')
  const entry = { phase, ...endpoint(e.request.url), start: ms(e.wallTime*1e3),
    method: e.request.method, decoded: 0, cache: false }
  flight.set(e.requestId, { entry, time: e.timestamp })
  trace.http.push(entry)
})
network.on('Network.requestServedFromCache', e => {
  const r = flight.get(e.requestId)
  if (r) r.entry.cache = true
})
network.on('Network.responseReceived', e => {
  const r = flight.get(e.requestId)
  if (!r) return
  const v = e.response
  r.entry.status = v.status
  r.entry.cache ||= !!(v.fromDiskCache || v.fromPrefetchCache ||
    v.fromServiceWorker)
  r.entry.ttfb = ms((e.timestamp - r.time) * 1e3)
})
network.on('Network.dataReceived', e => {
  const r = flight.get(e.requestId)
  if (r) r.entry.decoded += e.dataLength
})
for (const event of ['loadingFinished', 'loadingFailed']) {
  network.on('Network.' + event, e => {
    const r = flight.get(e.requestId)
    if (!r) return
    r.entry.elapsed = ms((e.timestamp - r.time) * 1e3)
    r.entry.bytes = e.encodedDataLength ?? 0
    if (e.errorText) r.entry.failure = e.errorText
    flight.delete(e.requestId)
  })
}
// For single-page navigation Playwright's load state can reflect an
// earlier document. Keep CDP recording through the last secondary requests.
// The click times above and below are independent of this teardown wait.
async function drain() {
  if (!a.drain) return page.waitForLoadState('networkidle')
  await new Promise((done, reject) => {
    const events = ['requestWillBeSent', 'loadingFinished', 'loadingFailed']
    const timeout = setTimeout(() => reject(new Error('drain timeout')),
      180000)
    let quiet
    function update() {
      clearTimeout(quiet)
      if (flight.size) return
      quiet = setTimeout(() => {
        clearTimeout(timeout)
        for (const e of events) network.off('Network.' + e, update)
        done()
      }, 150)
    }
    for (const e of events) network.on('Network.' + e, update)
    update()
  })
}
page.on('pageerror', err => problems.push('pageerror:' + err.name))
await page.addInitScript(() => {
  addEventListener('click', () => { window.stepStart = performance.now() },
    { capture: true })
})
const tab = t => page.locator('.app-header + div')
  .getByRole('button', { name: t, exact: true })
const targets = [a.type, a.second].filter(Boolean)
const labels = { [a.type]: a.label, [a.second]: a['second-label'] }
const rows = t => `tr.row-clickable[aria-label^="Open ${t} record "]`
const landing = async () => {
  await page.waitForFunction(type => {
    const q = new URLSearchParams(location.hash.split('?')[1])
    return q.get('type') === type &&
      document.querySelector('.page-body h2,.page-body .field-value')
  }, a.start)
}
const response = async (kind, type) => {
  const r = await page.waitForResponse(res => {
    const u = uri(res.url())
    return u.pathname === '/api/' + kind &&
      (!type || u.searchParams.get('type') === type)
  })
  const json = await r.json()
  if (r.status() !== 200 || json.status !== 'success' || !json.result)
    fail('Bad ' + kind)
  return json.result
}
const checkList = (t, data) => {
  const list = data.records
  if (data['type-key'] !== t || !list.length ||
      list.length !== Math.min(20, data.total) ||
      list.some(r => r.update || r.delete)) fail('bad guest list')
  const same = JSON.stringify(list.map(r => r.id))
  if (ids[t] && JSON.stringify(ids[t]) !== same) fail('order changed')
  ids[t] = list.map(r => r.id)
  const label = labels[t]
  const row = label ? list.find(r => [r.name, r.label].includes(label))
    : list[0]
  if (!row) fail('target not on page: ' + t)
  if (pins[t] && pins[t].id !== row.id) fail('target changed')
  pins[t] = { id: row.id, label: label ?? row.title, total: data.total }
  if (!pins[t].label) fail('missing row title')
  save('ids.json', { ids, pins })
}
const checkItem = (t, data) => {
  const row = data.record
  if (row?.id !== pins[t].id || row.update || row.delete ||
      ![row.name, row.label, row.title].includes(pins[t].label))
    fail('wrong record')
}
async function act(i, op, t) {
  phase = `${i}-${op}-${t}`
  const row = pins[t]
  const before = status()
  if (op === 'list') {
    const [data] = await Promise.all([response('list', t), tab(t).click()])
    checkList(t, data)
  } else if (op === 'item') {
    const cell = page.locator(`${rows(t)}[aria-label$="${row.id}"]`)
      .locator('td[title]').filter({ hasText: row.label }).first()
    const [data] = await Promise.all([response('item', t), cell.click()])
    checkItem(t, data)
  } else {
    await page.evaluate(() => {
      window.stepStart = performance.now()
      history.back()
    })
  }
  // Do not count stale rows, a spinner, a failed item with fallback list
  // data, or just the first byte. Browser Back can reuse the rendered list.
  const json = { t, op, pin: pins[t], selector: rows(t), ids: ids[t] }
  await page.waitForFunction(({ t, op, pin, selector, ids }) => {
    const q = new URLSearchParams(location.hash.split('?')[1])
    const visible = el => el && el.getClientRects().length > 0
    if (q.get('type') !== t) return false
    const form = document.querySelector('form h3')?.closest('form')
    if (op === 'item') {
      return q.get('id') === pin.id && visible(form) &&
        form.querySelector('h3').textContent.trim() === `View ${t}` &&
        [...form.querySelectorAll('button')].some(b => visible(b) &&
          b.textContent.trim() === 'Close' && !b.disabled) &&
        [...form.querySelectorAll('.field-value')].some(el =>
          visible(el) && el.textContent.trim().includes(pin.label))
    }
    const current = [...document.querySelectorAll(selector)]
    return !q.has('id') && !visible(form) && current.length === ids.length &&
      current.every((r, j) => visible(r) &&
        r.getAttribute('aria-label').endsWith(ids[j])) &&
      current.some(r => [...r.querySelectorAll('td')].some(
        c => visible(c) && c.title === pin.label)) &&
      [...document.querySelectorAll('.list-footer .record-count')].some(
        el => visible(el) && el.textContent.trim() === `${pin.total} records`)
  }, json, { polling: 'raf' })
  const time = await page.evaluate(() => new Promise(done =>
    requestAnimationFrame(() => done({
      start: performance.timeOrigin + window.stepStart,
      ms: performance.now() - window.stepStart
    }))))
  const record = { phase, op, t, loop: i, ms: ms(time.ms),
    start: ms(time.start), total: pins[t].total, size: ids[t].length,
    before, after: status() }
  console.log(phase, record.ms, 'ms')
  trace.actions.push(record)
  save('trace.json', trace)
}
async function probe(token, kind, t, qs) {
  const url = `${a.base}/api/${kind}?type=${t}&${qs}`
  const start = epoch()
  const res = await fetch(url, {
    headers: { authorization: 'Bearer ' + token }, redirect: 'error',
    signal: AbortSignal.timeout(180000)
  })
  const buf = await res.arrayBuffer()
  const elapsed = ms(epoch() - start)
  const body = JSON.parse(new TextDecoder().decode(buf))
  if (!res.ok || body.status !== 'success') fail('failed probe')
  if (kind === 'item') checkItem(t, body.result)
  else if (qs.startsWith('form=update-form')) {
    if (body.result.records?.length !== 1 ||
        body.result.records[0].id !== ids[t][0]) fail('bad limit=1')
  } else checkList(t, body.result)
  trace.probes.push({ ...endpoint(url), start: ms(start), elapsed,
    status: res.status, bytes: buf.byteLength, ...status() })
  console.log('probe', kind, t, elapsed, 'ms')
}
try {
  await page.goto(`${a.base}/#/app?type=${a.start}`)
  const [login] = await Promise.all([response('login'),
    page.getByRole('button', { name: 'Continue as guest', exact: true })
      .click()])
  await page.locator('.view-switcher').filter({ hasText: 'guest' })
    .waitFor({ state: 'visible' })
  await landing()
  await page.waitForLoadState('networkidle')
  if (trace.http.some(e => targets.includes(e.type) &&
      ['/api/item', '/api/list'].includes(e.kind))) fail('prewarm')
  for (let i = 0; i < Number(a.loops ?? 6); i++) {
    if (i && a.between) {
      phase = `${i}-boundary`
      await page.waitForLoadState('networkidle')
      await collect()
    }
    if (i && !a.second) {
      phase = `${i}-reset`
      await tab(a.start).click()
      await landing()
    }
    await act(i, 'list', a.type)
    await act(i, 'item', a.type)
    await act(i, 'back', a.type)
    if (a.second) {
      await act(i, 'list', a.second)
      await act(i, 'item', a.second)
    }
  }
  await drain()
  trace.drained = { at: epoch(), ...status() }
  phase = 'probes'
  await browser.close()
  if (a.between) await collect()
  for (const t of targets) {
    await probe(login['access-token'], 'list', t, 'limit=20&offset=0')
    await probe(login['access-token'], 'item', t,
      `id=${pins[t].id}&form=view-form`)
  }
  if (a.second) await probe(login['access-token'], 'list', a.type,
    'form=update-form&limit=1&offset=0')
  trace.complete = true
} catch (err) {
  console.error('phase', phase, err.name, err.message.split('\n')[0]
    .replace(/https?:\S+/g, '[URL]'))
  process.exitCode = 1
} finally {
  trace.end = epoch()
  trace.final = status()
  trace.problems = problems
  trace.inflight = flight.size
  save('trace.json', trace)
  await browser.close()
}
