// Dependency-free stylingHtml.ts tests — and the callback the
// styling slots compose from markdownImageBlock.ts: transpile the
// TS source with the installed typescript package, import the ES
// module through a data URL, and run assertions with
// node:assert/strict. Leaves no generated file. Run:
//   npm run test:styling-html
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))

// One module of src/, transpiled and imported through a data
// URL — so it has to be import-free: a relative import cannot
// resolve from there.
async function load(file) {
  const src = fs.readFileSync(path.join(here, file), 'utf8')
  const out = ts.transpileModule(src, {
    compilerOptions: {
      module: ts.ModuleKind.ESNext,
      target: ts.ScriptTarget.ES2020
    }
  }).outputText
  return import(
    'data:text/javascript;base64,'
    + Buffer.from(out).toString('base64'))
}

const mod = await load('stylingHtml.ts')
const { slotFromInfo, headingStyleFromInfo } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const HTML = '<strong>Site</strong>'

// ---- banner key ----
ok('slotFromInfo: a string with content is the value', () => {
  assert.equal(
    slotFromInfo({ banner: HTML }, 'banner'), HTML)
})
ok('slotFromInfo: empty string is null', () => {
  assert.equal(slotFromInfo({ banner: '' }, 'banner'), null)
})
ok('slotFromInfo: whitespace-only string is null', () => {
  assert.equal(slotFromInfo({ banner: '  \t ' }, 'banner'), null)
})
ok('slotFromInfo: missing key is null', () => {
  assert.equal(slotFromInfo({ title: 'x' }, 'banner'), null)
})
ok('slotFromInfo: null result is null', () => {
  assert.equal(slotFromInfo(null, 'banner'), null)
})
ok('slotFromInfo: undefined result is null', () => {
  assert.equal(slotFromInfo(undefined, 'banner'), null)
})
ok('slotFromInfo: number value is null', () => {
  assert.equal(slotFromInfo({ banner: 42 }, 'banner'), null)
})
ok('slotFromInfo: [] (the plist-to-json nil shape) is null', () => {
  assert.equal(slotFromInfo({ banner: [] }, 'banner'), null)
})
ok('slotFromInfo: object value is null', () => {
  assert.equal(slotFromInfo({ banner: { html: 'x' } }, 'banner'), null)
})

// ---- footer key ----
ok('slotFromInfo: the footer key reads its own value', () => {
  assert.equal(
    slotFromInfo({ footer: HTML, banner: 'other' }, 'footer'), HTML)
})
ok('slotFromInfo: footer missing while banner set is null', () => {
  assert.equal(
    slotFromInfo({ banner: HTML }, 'footer'), null)
})

// ---- headingStyleFromInfo ----
// The canonical heading-slot value, exactly as probed through
// sanitize-styling-html: quoted font stack, negative
// letter-spacing, four declarations.
const CANON =
  '<span style="font-family: Georgia, \'Times New Roman\', serif;' +
  ' font-size: 36px; font-weight: 700; letter-spacing: -0.3px">' +
  '</span>'
const CANON_STYLE = {
  fontFamily: "Georgia, 'Times New Roman', serif",
  fontSize: '36px',
  fontWeight: '700',
  letterSpacing: '-0.3px'
}

ok('headingStyleFromInfo: the canonical probed span lifts all four declarations', () => {
  assert.deepEqual(headingStyleFromInfo(CANON), CANON_STYLE)
})
ok('headingStyleFromInfo: the self-closing spelling lifts the same style (the backend normalizes; the parser is shape-agnostic)', () => {
  assert.deepEqual(
    headingStyleFromInfo(CANON.replace('></span>', '/>')),
    CANON_STYLE)
})
ok('headingStyleFromInfo: no style attribute is null', () => {
  assert.equal(headingStyleFromInfo('<span>t</span>'), null)
})
ok('headingStyleFromInfo: an empty style attribute is null', () => {
  assert.equal(headingStyleFromInfo('<span style=""></span>'), null)
})
ok('headingStyleFromInfo: null input is null', () => {
  assert.equal(headingStyleFromInfo(null), null)
})
ok('headingStyleFromInfo: a non-string input is null', () => {
  assert.equal(headingStyleFromInfo(42), null)
})
ok('headingStyleFromInfo: a malformed declaration is skipped', () => {
  assert.deepEqual(
    headingStyleFromInfo('<span style="font-size: 30px; nonsense"></span>'),
    { fontSize: '30px' })
})
ok('headingStyleFromInfo: all-declarations-malformed is null (a broken row must not take the page down)', () => {
  assert.equal(
    headingStyleFromInfo('<span style="nonsense; also bad"></span>'),
    null)
})
ok('headingStyleFromInfo: two styled spans — the first style wins (the non-canonical pin)', () => {
  assert.deepEqual(
    headingStyleFromInfo(
      '<span style="font-size: 30px"></span>' +
      '<span style="color: red"></span>'),
    { fontSize: '30px' })
})

// ---- slotHtmlWithSources ----
// The HTML literals from here on are the styling sanitizer's own
// outputs (sanitize-styling-html ends in plump:serialize), probed
// in a Data UI image: every attribute value double-quoted, with
// " & < > inside one written as &quot; &amp; &lt; &gt;, text
// escaped the same way, comments dropped, an img tag name
// lowercased, attribute names left in their case.
const { slotHtmlWithSources } = mod

ok('slotHtmlWithSources: no callback (null or undefined) is the string itself', () => {
  const html = '<img src="/p/files/images/banner.png" alt="Banner">'
  assert.equal(slotHtmlWithSources(html, null), html)
  assert.equal(slotHtmlWithSources(html, undefined), html)
})
ok('slotHtmlWithSources: HTML without an <img> is the string itself and never calls the callback', () => {
  let calls = 0
  const html = '<a href="/p/files/images/a.png">A</a>'
    + ' <span style="font-size: 30px">'
    + 'src=&quot;/p/files/images/b.png&quot;</span>'
  assert.equal(
    slotHtmlWithSources(html, () => { calls++; return '/rewritten' }),
    html)
  assert.equal(calls, 0)
})
ok('slotHtmlWithSources: a located source is replaced by the answer, every other byte unchanged', () => {
  assert.equal(
    slotHtmlWithSources(
      '<img src="/p/files/images/banner.png" alt="Banner">',
      () => '/api/file?type=images&path=/banner.png&token=T'),
    '<img src="/api/file?type=images&amp;path=/banner.png&amp;token=T"'
    + ' alt="Banner">')
})
ok('slotHtmlWithSources: the callback receives the value entity-decoded (a&amp;b.png arrives as a&b.png)', () => {
  const seen = []
  slotHtmlWithSources('<img src="/p/files/images/a&amp;b.png" alt="A">',
    source => { seen.push(source); return null })
  assert.deepEqual(seen, ['/p/files/images/a&b.png'])
})
ok('slotHtmlWithSources: a null answer leaves the source untouched', () => {
  const html = '<img src="/p/files/images/banner.png" alt="Banner">'
  assert.equal(slotHtmlWithSources(html, () => null), html)
})
ok('slotHtmlWithSources: an empty answer leaves the source untouched', () => {
  const html = '<img src="/p/files/images/banner.png" alt="Banner">'
  assert.equal(slotHtmlWithSources(html, () => ''), html)
})
ok('slotHtmlWithSources: a src=&quot;… spelled in alt, title or text is never handed over and never changes', () => {
  const seen = []
  const html = '<img alt="src=&quot;/p/files/images/alt.png&quot;"'
    + ' title="src=&quot;/p/files/images/title.png&quot;"'
    + ' src="/p/files/images/real.png">'
    + ' src=&quot;/p/files/images/text.png&quot;'
  assert.equal(
    slotHtmlWithSources(html, source => {
      seen.push(source); return '/rewritten' }),
    '<img alt="src=&quot;/p/files/images/alt.png&quot;"'
    + ' title="src=&quot;/p/files/images/title.png&quot;"'
    + ' src="/rewritten">'
    + ' src=&quot;/p/files/images/text.png&quot;')
  assert.deepEqual(seen, ['/p/files/images/real.png'])
})
ok('slotHtmlWithSources: an anchor\'s /p/files/ href is never handed over and never changes', () => {
  const seen = []
  assert.equal(
    slotHtmlWithSources(
      '<a href="/p/files/images/a.png">'
      + '<img src="/p/files/images/b.png" alt="B"></a>',
      source => { seen.push(source); return '/rewritten' }),
    '<a href="/p/files/images/a.png">'
    + '<img src="/rewritten" alt="B"></a>')
  assert.deepEqual(seen, ['/p/files/images/b.png'])
})
ok('slotHtmlWithSources: rewritten in place, tag and attribute case kept', () => {
  assert.equal(
    slotHtmlWithSources(
      '<A HREF="/p/"><img SRC="/p/files/IMAGES/A.PNG" ALT="A"></A>',
      () => '/rewritten'),
    '<A HREF="/p/"><img SRC="/rewritten" ALT="A"></A>')
})
ok('slotHtmlWithSources: src is found wherever it sits among the attributes', () => {
  const html = '<img alt="A" title="T" style="width: 10px" class="c"'
    + ' src="/p/files/images/a.png" width="10" height="10">'
  assert.equal(
    slotHtmlWithSources(html, () => '/rewritten'),
    '<img alt="A" title="T" style="width: 10px" class="c"'
    + ' src="/rewritten" width="10" height="10">')
})
ok('slotHtmlWithSources: two images each get their own call, and a refused one stays', () => {
  const seen = []
  assert.equal(
    slotHtmlWithSources(
      '<p><img src="/p/files/images/a.png" alt="A">'
      + '<img src="/p/files/images/" alt="B">'
      + '<img src="/p/files/images/c.png" alt="C"></p>',
      source => {
        seen.push(source)
        return source === '/p/files/images/' ? null : '/rewritten'
      }),
    '<p><img src="/rewritten" alt="A">'
    + '<img src="/p/files/images/" alt="B">'
    + '<img src="/rewritten" alt="C"></p>')
  assert.deepEqual(seen,
    ['/p/files/images/a.png', '/p/files/images/', '/p/files/images/c.png'])
})
ok('slotHtmlWithSources: an answer holding & " < > is written back escaped', () => {
  assert.equal(
    slotHtmlWithSources('<img src="/p/files/images/a.png" alt="A">',
      () => 'a&b"c<d>e'),
    '<img src="a&amp;b&quot;c&lt;d&gt;e" alt="A">')
})
ok('slotHtmlWithSources: the empty string is the empty string', () => {
  assert.equal(slotHtmlWithSources('', () => '/rewritten'), '')
})

// ---- the callback the slots compose: apiFileUrl ----
// ImageWidgets.tsx's apiFileUrl — its two lines — with the real
// parseImageBlockLine and a stand-in fileUrl carrying a fixed
// token: the real one reads getAccessToken(), so its module
// cannot load here. rewritten(SOURCE) is a one-image slot after
// a rewrite on a site with guest login off.
const { parseImageBlockLine } = await load('markdownImageBlock.ts')
const TOKEN = 'tok-en'
const fileUrl = (type, path) =>
  `/api/file?type=${encodeURIComponent(type)}`
  + `&path=${encodeURIComponent(path)}`
  + `&token=${encodeURIComponent(TOKEN)}`
const apiFileUrl = source => {
  const located = parseImageBlockLine(source)
  return 'picture' in located
    ? fileUrl(located.picture.type, located.picture.path)
    : null
}
const rewritten = source =>
  slotHtmlWithSources(`<img src="${source}" alt="A">`, apiFileUrl)

ok('apiFileUrl: a plain source becomes the /api/file URL, its & escaped in the attribute', () => {
  assert.equal(rewritten('/p/files/images/banner.png'),
    '<img src="/api/file?type=images&amp;path=%2Fbanner.png'
    + '&amp;token=tok-en" alt="A">')
})
ok('apiFileUrl: a percent-encoded source is located by its decoded path and sent encoded once', () => {
  assert.equal(rewritten('/p/files/images/photos/caf%C3%A9%20a.b.png'),
    '<img src="/api/file?type=images&amp;path=%2Fphotos%2Fcaf%C3%A9%20a.b.png'
    + '&amp;token=tok-en" alt="A">')
})
ok('apiFileUrl: everything from a ? or # is cut, as the public file route drops both', () => {
  const expected =
    '<img src="/api/file?type=images&amp;path=%2Fa.png&amp;token=tok-en"'
    + ' alt="A">'
  assert.equal(rewritten('/p/files/images/a.png?v=2#top'), expected)
  assert.equal(rewritten('/p/files/images/a.png?x=1&amp;y=2'), expected)
})
ok('apiFileUrl: the type is lowercased and the path keeps its case', () => {
  assert.equal(rewritten('/p/files/Im-Ages9/x.PNG'),
    '<img src="/api/file?type=im-ages9&amp;path=%2Fx.PNG&amp;token=tok-en"'
    + ' alt="A">')
})
ok('apiFileUrl: + and an apostrophe stay what they are', () => {
  assert.equal(rewritten('/p/files/images/a+b.png'),
    '<img src="/api/file?type=images&amp;path=%2Fa%2Bb.png'
    + '&amp;token=tok-en" alt="A">')
  assert.equal(rewritten("/p/files/images/it's.png"),
    '<img src="/api/file?type=images&amp;path=%2Fit\'s.png'
    + '&amp;token=tok-en" alt="A">')
})
ok('apiFileUrl: an &amp; in the source locates a&b.png and is sent as %26', () => {
  assert.equal(rewritten('/p/files/images/a&amp;b.png'),
    '<img src="/api/file?type=images&amp;path=%2Fa%26b.png'
    + '&amp;token=tok-en" alt="A">')
})
ok('apiFileUrl: a source the public file route\'s decoder refuses stays as it was', () => {
  const refused = [
    '/p/files/images/', '/p/files/images/../a.png',
    '/p/files/images/./a.png', '/p/files/images/%2e%2e/a.png',
    '/p/files/images/a%2Fb.png', '/p/files/images/a%5Cb.png',
    '/p/files/images/a%.png', '/p/files/images/a%2.png',
    '/p/files/images/%FF.png', '/p/files/images/%C3.png',
    '/p/files/images/%00.png', '/p/files/images/a%0Ab.png',
    '/p/files/images/café.png', '/p/files/images//a.png',
    '/p/files/images/a.png/'
  ]
  for (const source of refused) {
    assert.equal(rewritten(source), `<img src="${source}" alt="A">`)
  }
})
ok('apiFileUrl: the rewrite is a fixed point (an /api/file source is not one to locate)', () => {
  const once = rewritten('/p/files/images/a.png')
  assert.equal(slotHtmlWithSources(once, apiFileUrl), once)
  assert.equal(apiFileUrl(
    '/api/file?type=images&path=%2Fa.png&token=tok-en'), null)
})
ok('apiFileUrl: a token lands in a src and never in an href', () => {
  const out = slotHtmlWithSources(
    '<a href="/p/files/images/a.png">'
    + '<img src="/p/files/images/a.png" alt="A"></a>',
    apiFileUrl)
  assert.equal(out,
    '<a href="/p/files/images/a.png">'
    + '<img src="/api/file?type=images&amp;path=%2Fa.png'
    + '&amp;token=tok-en" alt="A"></a>')
  assert.equal(/href="[^"]*tok-en/.test(out), false)
})

// ---- video sources (an HTML field's fragment carries MP4s) ----
ok('slotHtmlWithSources: a <video> src goes through the mapper too', () => {
  const out = slotHtmlWithSources(
    '<video controls="" playsinline="" preload="metadata" src="/p/files/images/clip.mp4"></video>',
    apiFileUrl)
  assert.equal(out,
    '<video controls="" playsinline="" preload="metadata" src="/api/file?type=images&amp;path=%2Fclip.mp4&amp;token=tok-en"></video>')
})
ok('slotHtmlWithSources: img and video in one fragment, each mapped, the rest unchanged', () => {
  const out = slotHtmlWithSources(
    '<p><img alt="A" src="/p/files/images/a.png"></p>'
    + '<video src="/p/files/images/clip.mp4"></video>'
    + '<a href="/p/files/images/a.png">file</a>',
    apiFileUrl)
  assert.equal(out,
    '<p><img alt="A" src="/api/file?type=images&amp;path=%2Fa.png&amp;token=tok-en"></p>'
    + '<video src="/api/file?type=images&amp;path=%2Fclip.mp4&amp;token=tok-en"></video>'
    + '<a href="/p/files/images/a.png">file</a>')
})
ok('slotHtmlWithSources: a video named in text or an attribute is never handed over', () => {
  const src = '<p title="<video src=&quot;/p/files/images/x.mp4&quot;>">t</p>'
  assert.equal(slotHtmlWithSources(src, apiFileUrl), src)
})
ok('slotHtmlWithSources: a source outside /p/files/ is left to the mapper and untouched on null', () => {
  const src = '<video src="https://evil.example/x.mp4"></video>'
  assert.equal(slotHtmlWithSources(src, () => null), src)
})

console.log(`\n${passed} tests passed`)
