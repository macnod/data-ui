// Dependency-free lightbox.ts tests — same transpile + data-URL
// import pattern as fileKind.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:lightbox
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'lightbox.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { lightboxKey } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- lightboxKey (item "Video playback in the image lightbox") ----

// Spelled out, not read from the module: the gallery binds three
// keys and no others, and a change to them is a change to this
// test.
ok('Escape, ArrowLeft and ArrowRight are the gallery\'s three ' +
  'keys', () => {
  assert.equal(lightboxKey('Escape'), 'close')
  assert.equal(lightboxKey('ArrowLeft'), 'previous')
  assert.equal(lightboxKey('ArrowRight'), 'next')
})

// Pins the item's decision (Donnie's call, 2026-12-30): Left /
// Right are the gallery's wherever the focus is, a focused player
// included, and no other key is — the player's own keys, the
// YouTube letters among them, stay the player's. The keys are
// spelled out here, not read from the module.
ok('a player\'s keys are not the gallery\'s: Space, Enter, Up, ' +
  'Down, Home, End, PageUp, PageDown, Tab, Backspace, Delete and ' +
  'the letters k j l f m c with > and <', () => {
  for (const key of [
    ' ', 'Enter', 'ArrowUp', 'ArrowDown', 'Home', 'End',
    'PageUp', 'PageDown', 'Tab', 'Backspace', 'Delete',
    'k', 'j', 'l', 'f', 'm', 'c', '>', '<'
  ]) {
    assert.equal(lightboxKey(key), null, JSON.stringify(key))
  }
})

ok('other spellings are not the gallery\'s: Esc, escape, ' +
  'Arrowleft, Left, Right and the empty string', () => {
  for (const key of [
    'Esc', 'escape', 'Arrowleft', 'Left', 'Right', ''
  ]) {
    assert.equal(lightboxKey(key), null, JSON.stringify(key))
  }
})

ok('a non-string is null', () => {
  assert.equal(lightboxKey(null), null)
  assert.equal(lightboxKey(42), null)
  assert.equal(lightboxKey(undefined), null)
})

console.log(`${passed} passed`)
