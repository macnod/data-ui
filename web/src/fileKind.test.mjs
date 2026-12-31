// Dependency-free fileKind.ts tests — same transpile + data-URL
// import pattern as imageCaptions.test.mjs (this host's Node 22
// lacks native TS stripping). Run: npm run test:file-kind
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'fileKind.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { fileExtension, isBrowserImage, isBrowserVideo, fileBadge,
  firstImageIndex, lightboxFace } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- fileExtension ----

ok('a path yields its lowercased extension', () => {
  assert.equal(fileExtension('/a/shot.png'), 'png')
  assert.equal(fileExtension('SHOT.PNG'), 'png')
  assert.equal(fileExtension('README.Md'), 'md')
  assert.equal(fileExtension('/a/report.pdf'), 'pdf')
  assert.equal(fileExtension('archive.tar.gz'), 'gz')
  assert.equal(fileExtension('c.png'), 'png')
})

ok('no dot, a trailing dot, a dotfile, a bare slash, ' +
  'and empty → ""', () => {
  assert.equal(fileExtension('report'), '')
  assert.equal(fileExtension('report.'), '')
  assert.equal(fileExtension('.bashrc'), '')
  assert.equal(fileExtension('/'), '')
  assert.equal(fileExtension(''), '')
})

ok('dots in directories do not count', () => {
  assert.equal(fileExtension('/v1.2/shot.png'), 'png')
  assert.equal(fileExtension('/a.b/c'), '')
})

ok('a non-string → ""', () => {
  assert.equal(fileExtension(null), '')
  assert.equal(fileExtension(42), '')
  assert.equal(fileExtension([]), '')
})

// ---- isBrowserImage ----

// Spelled out, not read from the module: a change to the set is a
// change to this test.
ok('each of the nine extensions, and each in upper case', () => {
  for (const ext of [
    'png', 'jpg', 'jpeg', 'gif', 'webp', 'avif', 'svg', 'bmp', 'ico'
  ]) {
    assert.equal(isBrowserImage(`/a/shot.${ext}`), true)
    assert.equal(
      isBrowserImage(`/a/SHOT.${ext.toUpperCase()}`), true)
  }
})

ok('a non-image, a bare name, a dotfile and empty → false', () => {
  assert.equal(isBrowserImage('/a/report.pdf'), false)
  assert.equal(isBrowserImage('notes.md'), false)
  assert.equal(isBrowserImage('plain.txt'), false)
  assert.equal(isBrowserImage('bundle.zip'), false)
  assert.equal(isBrowserImage('letter.docx'), false)
  assert.equal(isBrowserImage('page.html'), false)
  assert.equal(isBrowserImage('no-extension'), false)
  assert.equal(isBrowserImage('.bashrc'), false)
  assert.equal(isBrowserImage(''), false)
})

// ---- isBrowserVideo (item "Markdown fenced video") ----

ok('an mp4 plays, each letter case aside; nothing else does', () => {
  assert.equal(isBrowserVideo('/demos/intro.mp4'), true)
  assert.equal(isBrowserVideo('INTRO.MP4'), true)
  // other containers, a picture, and a document
  for (const path of [
    '/demos/intro.mov', '/demos/intro.webm', '/demos/shot.png',
    '/demos/report', '.mp4', '/demos/.mp4', 'intro.mp4x', ''
  ]) {
    assert.equal(isBrowserVideo(path), false, path)
  }
})

ok('a non-string → false', () => {
  assert.equal(isBrowserVideo(null), false)
  assert.equal(isBrowserVideo(42), false)
})

// ---- fileBadge ----

ok('the badge is the uppercased extension, else FILE', () => {
  assert.equal(fileBadge('/a/report.pdf'), 'PDF')
  assert.equal(fileBadge('readme.Md'), 'MD')
  assert.equal(fileBadge('archive.tar.gz'), 'GZ')
  assert.equal(fileBadge('no-extension'), 'FILE')
  assert.equal(fileBadge('.bashrc'), 'FILE')
})

// ---- firstImageIndex ----

ok('the first image in the order given, not alphabetical', () => {
  assert.equal(firstImageIndex(
    ['/a/readme.pdf', '/a/b.png', '/a/a.jpg']), 1)
})

ok('an image first, only files, and an empty list → 0', () => {
  assert.equal(firstImageIndex(['/a/a.jpg', '/a/readme.pdf']), 0)
  assert.equal(firstImageIndex(['/a/readme.pdf', '/a/notes.md']), 0)
  assert.equal(firstImageIndex([]), 0)
})

// ---- lightboxFace (item "Video playback in the image lightbox") ----

// Spelled out, not read from the module: a change to the set is a
// change to this test.
ok('a picture is the picture face, each of the nine extensions ' +
  'and each in upper case', () => {
  for (const ext of [
    'png', 'jpg', 'jpeg', 'gif', 'webp', 'avif', 'svg', 'bmp', 'ico'
  ]) {
    assert.equal(lightboxFace(`/a/shot.${ext}`, false), 'picture')
    assert.equal(
      lightboxFace(`/a/SHOT.${ext.toUpperCase()}`, false), 'picture')
  }
})

ok('an mp4 is the player face; other containers, documents, a ' +
  'bare name, a dotfile and empty are the card', () => {
  assert.equal(lightboxFace('/demos/intro.mp4', false), 'player')
  assert.equal(lightboxFace('INTRO.MP4', false), 'player')
  for (const path of [
    '/demos/intro.mov', '/demos/intro.webm', '/demos/report.pdf',
    'notes.md', 'no-extension', '.bashrc', ''
  ]) {
    assert.equal(lightboxFace(path, false), 'card', path)
  }
})

ok('a load given up on is the card — a picture, a film and a ' +
  'document alike', () => {
  assert.equal(lightboxFace('/a/shot.png', true), 'card')
  assert.equal(lightboxFace('/demos/intro.mp4', true), 'card')
  assert.equal(lightboxFace('/a/report.pdf', true), 'card')
})

ok('a non-string is the card', () => {
  assert.equal(lightboxFace(null, false), 'card')
  assert.equal(lightboxFace(42, false), 'card')
  assert.equal(lightboxFace([], false), 'card')
})

console.log(`${passed} passed`)
