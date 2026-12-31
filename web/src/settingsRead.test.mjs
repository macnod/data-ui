// Dependency-free settingsRead.ts tests — same transpile + data-URL
// import pattern as actionOutcome.test.mjs (this host's Node 22 lacks
// native TS stripping). Each case runs on its own reader, over
// promises the test resolves or rejects by hand, so the order the
// replies arrive in is the order under test. Run:
//   npm run test:settings-read
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'settingsRead.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { createSettingsReader } = mod

let passed = 0
async function ok(name, fn) {
  await fn()
  passed++
  console.log(`ok - ${name}`)
}

// A promise the test settles by hand — the network's reply.
function deferred() {
  let resolve, reject
  const promise = new Promise((res, rej) => { resolve = res; reject = rej })
  return { promise, resolve, reject }
}

// A reader over deferred replies, served in the order its reads ask
// for them, recording every result its apply is called with.
function harness() {
  const replies = []
  const applied = []
  const reader = createSettingsReader(
    () => replies.shift().promise,
    result => applied.push(result))
  const reply = () => {
    const d = deferred()
    replies.push(d)
    return d
  }
  return { reader, applied, reply }
}

// What two settings reads carry: the caller's two settings, as
// /api/css-variables answers them.
const saved = { 'dark-mode': false, 'timestamp-format': 'YYYY-MM-DDThh:mm:ss' }
const stale = { 'dark-mode': false, 'timestamp-format': 'YYYY-MM-DD h:mm AM/PM' }

await ok('a lone reply lands: applied, once, with the result object',
  async () => {
    const h = harness()
    const reply = h.reply()
    const outcome = h.reader.read()
    reply.resolve(saved)
    assert.equal(await outcome, 'applied')
    assert.deepEqual(h.applied, [saved])
    assert.equal(h.applied[0], saved, 'the very object, not a copy')
  })

await ok('two reads, replies in reverse order: the second lands with its '
  + 'own value and the first is superseded; apply ran once, never with '
  + 'the first read\'s value', async () => {
  const h = harness()
  const firstReply = h.reply()
  const secondReply = h.reply()
  const first = h.reader.read()
  const second = h.reader.read()
  secondReply.resolve(saved)
  assert.equal(await second, 'applied')
  // The Home reply arrives after the saved setting: it lands nowhere.
  firstReply.resolve(stale)
  assert.equal(await first, 'superseded')
  assert.deepEqual(h.applied, [saved])
})

await ok('two reads, replies in issue order: the first is superseded '
  + 'because the second read has started, and the second lands', async () => {
  const h = harness()
  const firstReply = h.reply()
  const secondReply = h.reply()
  const first = h.reader.read()
  const second = h.reader.read()
  firstReply.resolve(stale)
  assert.equal(await first, 'superseded')
  secondReply.resolve(saved)
  assert.equal(await second, 'applied')
  assert.deepEqual(h.applied, [saved])
})

await ok('a reply after invalidate() is superseded, and apply is never '
  + 'called: the reset a logout made stands', async () => {
  const h = harness()
  const reply = h.reply()
  const outcome = h.reader.read()
  h.reader.invalidate()
  reply.resolve(saved)
  assert.equal(await outcome, 'superseded')
  assert.deepEqual(h.applied, [])
})

await ok('invalidate(), then a fresh read: the fresh read lands and the '
  + 'stale one is superseded — the next sign-in\'s read applies the new '
  + 'user\'s settings', async () => {
  const h = harness()
  const staleReply = h.reply()
  const freshReply = h.reply()
  const staleRead = h.reader.read()
  h.reader.invalidate()
  const freshRead = h.reader.read()
  freshReply.resolve(saved)
  assert.equal(await freshRead, 'applied')
  staleReply.resolve(stale)
  assert.equal(await staleRead, 'superseded')
  assert.deepEqual(h.applied, [saved])
})

await ok('a non-ok reply: fetchResult resolving null is empty, and '
  + 'nothing is applied', async () => {
  const applied = []
  const reader = createSettingsReader(async () => null,
    result => applied.push(result))
  assert.equal(await reader.read(), 'empty')
  assert.deepEqual(applied, [])
})

await ok('a fetch that throws is failed, nothing applied; and a newer '
  + 'read that fails still supersedes the older one, so nothing lands '
  + 'and the settings stay as they were', async () => {
  const olderReply = deferred()
  let calls = 0
  const applied = []
  const reader = createSettingsReader(
    () => (++calls === 1 ? olderReply.promise
      : Promise.reject(new Error('network error'))),
    result => applied.push(result))
  const older = reader.read()
  const newer = reader.read()
  assert.equal(await newer, 'failed')
  olderReply.resolve(stale)
  assert.equal(await older, 'superseded')
  assert.deepEqual(applied, [])
})

await ok('apiFetch\'s Not authenticated — a signed-out read — is failed '
  + 'and nothing is applied', async () => {
  const applied = []
  const reader = createSettingsReader(async () => {
    throw new Error('Not authenticated')
  }, result => applied.push(result))
  assert.equal(await reader.read(), 'failed')
  assert.deepEqual(applied, [])
})

await ok('an empty object lands: a caller with no readable settings row '
  + 'gets {}, and the defaults are applied', async () => {
  const applied = []
  const reader = createSettingsReader(async () => ({}),
    result => applied.push(result))
  assert.equal(await reader.read(), 'applied')
  assert.deepEqual(applied, [{}])
})

await ok('two readers are independent: one reader\'s reads and '
  + 'invalidations never supersede the other\'s', async () => {
  const a = harness()
  const b = harness()
  const aReply = a.reply()
  const bReply = b.reply()
  const aRead = a.reader.read()
  const bRead = b.reader.read()
  b.reader.invalidate()
  aReply.resolve(saved)
  assert.equal(await aRead, 'applied', 'b\'s invalidate left a alone')
  bReply.resolve(stale)
  assert.equal(await bRead, 'superseded')
  assert.deepEqual(a.applied, [saved])
  assert.deepEqual(b.applied, [])
})

console.log(`\n${passed} tests passed`)
