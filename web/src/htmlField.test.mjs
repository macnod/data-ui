// Dependency-free htmlField.ts tests: transpile the TS source with
// the installed typescript package, import through a data URL, and run
// assertions with node:assert/strict. Nothing here builds a node or
// requests a media file — that is the point of the module. Leaves no
// generated file. Run:
//   npm run test:html-field
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const mod = await import('data:text/javascript;base64,'
  + Buffer.from(ts.transpileModule(
    fs.readFileSync(path.join(here, 'htmlField.ts'), 'utf8'), {
      compilerOptions: {
        module: ts.ModuleKind.ESNext, target: ts.ScriptTarget.ES2020
      }
    }).outputText).toString('base64'))
const { decodeEntitiesOnce, htmlFieldLines, htmlFieldText,
        htmlFieldFirstLine, htmlFieldBlock } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- entities ----
ok('decodeEntitiesOnce: the canonical five, decoded once', () => {
  assert.equal(decodeEntitiesOnce('a &amp; b &lt; c &gt; d &quot;e&quot;'),
    'a & b < c > d "e"')
  assert.equal(decodeEntitiesOnce('&amp;amp;'), '&amp;')
  assert.equal(decodeEntitiesOnce('&lt;script&gt;'), '<script>')
})
ok('decodeEntitiesOnce: numeric references, never a lone surrogate', () => {
  assert.equal(decodeEntitiesOnce('&#65;&#x42;'), 'AB')
  assert.equal(decodeEntitiesOnce('&#xD800;'), '\ufffd')
  assert.equal(decodeEntitiesOnce('&#0;'), '\ufffd')
  assert.equal(decodeEntitiesOnce('&#x1F600;'), '\u{1F600}')
})
ok('decodeEntitiesOnce: an unknown name and a bare ampersand stay', () => {
  assert.equal(decodeEntitiesOnce('&bogus; & 100%'), '&bogus; & 100%')
  assert.equal(decodeEntitiesOnce('&nbsp;'), '\u00a0')
})

// ---- lines ----
ok('htmlFieldLines: a block per line, inline tags dropped', () => {
  assert.deepEqual(
    htmlFieldLines('<h1>Head</h1><p>Some <b>bold</b> and <i>italic</i>.</p>'
      + '<ul><li>one<li>two</ul>'),
    ['Head', 'Some bold and italic.', 'one', 'two'])
})
ok('htmlFieldLines: runs of whitespace collapse and blank lines drop', () => {
  assert.deepEqual(
    htmlFieldLines('<p>  a\n\t b  </p>\n\n   <p>  </p>  <p>c</p>'),
    ['a b', 'c'])
})
ok('htmlFieldLines: <br> is a line break, <hr> an edge', () => {
  assert.deepEqual(htmlFieldLines('<p>a<br>b</p><hr><p>c</p>'),
    ['a', 'b', 'c'])
})
ok('htmlFieldLines: an image leaves its alt on its own line', () => {
  assert.deepEqual(
    htmlFieldLines('<figure><img alt="A &amp; B" src="/p/files/i/a.png">'
      + '<figcaption>Cap</figcaption></figure>'),
    ['A & B', 'Cap'])
  assert.deepEqual(htmlFieldLines('<p><img alt="  "></p>'), [])
  assert.deepEqual(htmlFieldLines('<img src="/p/files/i/a.png">'), [])
})
ok('htmlFieldLines: a table reads row by row', () => {
  assert.deepEqual(
    htmlFieldLines('<table><tr><th>H1</th><th>H2</th></tr>'
      + '<tr><td>a</td><td>b</td></tr></table>'),
    ['H1', 'H2', 'a', 'b'])
})
ok('htmlFieldLines: text-only content, and nothing at all', () => {
  assert.deepEqual(htmlFieldLines('just words'), ['just words'])
  assert.deepEqual(htmlFieldLines(''), [])
  assert.deepEqual(htmlFieldLines('   \n '), [])
  assert.deepEqual(htmlFieldLines(null), [])
  assert.deepEqual(htmlFieldLines(undefined), [])
  assert.deepEqual(htmlFieldLines(42), [])
  assert.deepEqual(htmlFieldLines([]), [])
})
ok('htmlFieldLines: an attribute value never leaks into the text', () => {
  assert.deepEqual(
    htmlFieldLines('<a href="/p/x?a=1&amp;b=<tag>" title="Not text">Link</a>'),
    ['Link'])
  assert.deepEqual(
    htmlFieldLines('<img alt="alt" src="/p/files/i/a.png?q=<b>x</b>">'),
    ['alt'])
})
ok('htmlFieldLines: a hand-edited draft with uppercase tags reads the same',
  () => {
    assert.deepEqual(
      htmlFieldLines('<P CLASS="lp-x">A <STRONG>draft</STRONG>.</P>'),
      ['A draft.'])
  })
ok('htmlFieldLines: an unterminated tag is text, not markup', () => {
  assert.deepEqual(htmlFieldLines('<p>a <b'), ['a <b'])
})
ok('htmlFieldLines: an empty value spelled by the wire', () => {
  assert.deepEqual(htmlFieldLines(null), [])
})

// ---- projections ----
ok('htmlFieldText: the one-line cell, blocks joined with a middle dot',
  () => {
    assert.equal(htmlFieldText('<h1>Head</h1><p>Body <em>text</em>.</p>'),
      'Head \u00b7 Body text.')
    assert.equal(htmlFieldText('<p>Only one</p>'), 'Only one')
    assert.equal(htmlFieldText(null), '')
    assert.equal(htmlFieldText('   '), '')
  })
ok('htmlFieldFirstLine: the first non-blank line, or null', () => {
  assert.equal(htmlFieldFirstLine('<p>  </p><h1>Title &amp; all</h1><p>x</p>'),
    'Title & all')
  assert.equal(htmlFieldFirstLine('<hr>'), null)
  assert.equal(htmlFieldFirstLine(null), null)
})
ok('htmlFieldBlock: lines joined with newlines for a pre-wrap block', () => {
  assert.equal(htmlFieldBlock('<p>a</p><p>b<br>c</p>'), 'a\nb\nc')
  assert.equal(htmlFieldBlock(null), '')
})

// ---- the invariant: a projection is a string, never a live fragment ----
ok('a projection of active-looking source is inert text', () => {
  const draft = '<img src="/p/files/i/a.png" onerror="x()"><script>x</script>'
  const out = htmlFieldText(draft)
  assert.equal(out, 'x')
  assert.equal(out.includes('<'), false)
})

console.log(`\n${passed} tests passed`)
