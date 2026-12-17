// markdownImageBlock.ts tests. The module is transpiled with the
// installed typescript package and imported through a data URL
// (the house pattern); the fence cases then run through the
// installed parser — remark-parse, remark-gfm and remark-rehype
// from node_modules — so the offsets are the real ones. Run:
//   npm run test:markdown-image-block
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'
import { unified } from 'unified'
import remarkParse from 'remark-parse'
import remarkGfm from 'remark-gfm'
import remarkRehype from 'remark-rehype'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'markdownImageBlock.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const {
  IMAGE_BLOCK_DEFAULT_WIDTH, topLevelBacktickFence,
  parseImageBlockInfo, parseImageBlockLine, imageBlockOfCode,
  imageBlockOfElement
} = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const processor = unified().use(remarkParse).use(remarkGfm)

// The top-level code nodes of SOURCE, as micromark reports them.
function codeNodes(source) {
  const tree = processor.parse(source)
  return tree.children.filter(node => node.type === 'code')
}

// True when the app draws a picture for SOURCE: some top-level
// code node is an image block.
function appDraws(source) {
  return codeNodes(source).some(node =>
    imageBlockOfCode(node, source) !== null)
}

// The block of SOURCE's one code node, or null.
function blockOf(source) {
  const nodes = codeNodes(source)
  assert.equal(nodes.length, 1, `one code node in ${JSON.stringify(source)}`)
  return imageBlockOfCode(nodes[0], source)
}

const PIC = '/p/files/images/a.png "Cap" https://x.example'
// A fenced block: three backticks, INFO, the LINES, closed.
const fence = (info, lines) =>
  '```' + info + '\n' + lines.join('\n') + '\n```\n'
const PIC_FENCE = fence('image 320', [PIC])
// The CRLF spelling of a body.
const crlf = text => text.replace(/\n/g, '\r\n')

// ---- the recognition matrix ----
//
// The same cases, by name, as markdown-blocks-parse in
// tests/markdown-blocks-tests.lisp. "Both" is a picture in the app
// and a figure on /p/; "neither" is a code block on both; "/p/
// only" is a figure on /p/ (3bmd parses a fence glued to a heading,
// a table, or a closing fence) and a code block here, since the
// gate insists on the blank line.
const MATRIX = [
  ['Both: the first line of a body', PIC_FENCE],
  ['Both: after a blank line that follows a paragraph',
    'Para.\n\n' + PIC_FENCE],
  ['Both: after a blank line that follows a heading',
    '# H\n\n' + PIC_FENCE],
  ['Both: after a blank line that follows a list',
    '- a\n- b\n\n' + PIC_FENCE],
  ['Both: after a blank line that follows a blockquote',
    '> q\n\n' + PIC_FENCE],
  ['Both: after a blank line that follows a table',
    '| a |\n|---|\n| 1 |\n\n' + PIC_FENCE],
  ['Both: after a blank line that follows another fence',
    '```\nx\n```\n\n' + PIC_FENCE],
  ['Both: after a blank line that follows a thematic break',
    '---\n\n' + PIC_FENCE],
  ['Both: a one-line block in a body with CRLF line endings',
    crlf('Para.\n\n' + PIC_FENCE)],
  ['Both: a block of two or more lines in a body with CRLF line endings',
    crlf('Para.\n\n' + fence('image-list 160', [PIC, PIC]))],
  ['Both: a block in a body that mixes LF and CRLF line endings',
    'Para.\r\n\r\n' + PIC_FENCE.replace('image 320\n', 'image 320\r\n')],
  ['Neither: a tilde fence',
    '~~~image 320\n' + PIC + '\n~~~\n'],
  ['Neither: one space before the fence',
    ' ```image 320\n' + PIC + '\n ```\n'],
  ['Neither: two spaces before the fence',
    '  ```image 320\n' + PIC + '\n  ```\n'],
  ['Neither: three spaces before the fence',
    '   ```image 320\n' + PIC + '\n   ```\n'],
  ['Neither: four backticks',
    '````image 320\n' + PIC + '\n````\n'],
  ['Neither: inside a list item',
    '- item\n\n  ```image 320\n  ' + PIC + '\n  ```\n'],
  ['Neither: inside a blockquote',
    '> ```image 320\n> ' + PIC + '\n> ```\n'],
  ['Neither: unclosed',
    '```image 320\n' + PIC + '\n'],
  ['Neither: a closing line with trailing spaces',
    '```image 320\n' + PIC + '\n```   \n'],
  ['Neither: a closing line with indentation',
    '```image 320\n' + PIC + '\n ```\n'],
  ['Neither: a closing line with four backticks',
    '```image 320\n' + PIC + '\n````\n'],
  ['Neither: an empty body', ''],
  ['Neither: the info line px', fence('image px', [PIC])],
  ['Neither: the info line 0', fence('image 0', [PIC])],
  ['Neither: the info line 0320', fence('image 0320', [PIC])],
  ['Neither: the info line +320', fence('image +320', [PIC])],
  ['Neither: the info line 320 400', fence('image 320 400', [PIC])],
  ['Neither: the info line with a |params tail',
    fence('image |params', [PIC])],
  ['Neither: the info line Image', fence('Image', [PIC])],
  ['Neither: the info line image_list', fence('image_list', [PIC])],
  ['Neither: a malformed line',
    fence('image 320', ['/api/file?type=images&path=/a.png'])],
  ['Neither: a body whose lines end with a carriage return alone',
    '```image 320\r' + PIC + '\r```\r'],
  ['Neither: a carriage return inside a caption',
    fence('image 320', ['/p/files/images/a.png "a\rb"'])],
  ['Neither: two carriage returns before the newline at the end of a line',
    '```image 320\n' + PIC + '\r\r\n```\n'],
  ['/p/ only: a fence glued to the preceding heading with no blank line',
    '# H\n' + PIC_FENCE],
  ['/p/ only: a fence glued to the preceding table with no blank line',
    '| a |\n|---|\n| 1 |\n' + PIC_FENCE],
  ['/p/ only: a fence glued to the preceding closing fence with no blank line',
    '```\nx\n```\n' + PIC_FENCE]
]

for (const [name, source] of MATRIX) {
  ok(`matrix: ${name}`, () => {
    assert.equal(appDraws(source), name.startsWith('Both:'), name)
  })
}

// ---- the gate ----

ok('gate: the fence slice is opening fence to closing fence', () => {
  const source = 'Para.\n\n' + PIC_FENCE
  const node = codeNodes(source)[0]
  assert.equal(source.slice(node.position.start.offset,
    node.position.end.offset), '```image 320\n' + PIC + '\n```')
  assert.equal(topLevelBacktickFence(source,
    node.position.start.offset, node.position.end.offset), true)
})

ok('gate: a fence after a blank line of spaces and tabs', () => {
  assert.equal(appDraws('Para.\n \t\n' + PIC_FENCE), true)
})

ok('gate: a blank CRLF line before the fence', () => {
  assert.equal(appDraws('Para.\r\n  \r\n' + crlf(PIC_FENCE)), true)
})

ok('gate: the closing fence ends the body with no final newline', () => {
  assert.equal(appDraws('```image 320\n' + PIC + '\n```'), true)
})

ok('gate: a fence glued to a paragraph is refused, as 3bmd takes it ' +
  'into the paragraph', () => {
  assert.equal(appDraws('Para.\n' + PIC_FENCE), false)
})

// ---- the info line ----

ok('info: image and image-list, with no width', () => {
  assert.deepEqual(parseImageBlockInfo('image', undefined),
    { kind: 'image', width: null })
  assert.deepEqual(parseImageBlockInfo('image-list', undefined),
    { kind: 'image-list', width: null })
  assert.deepEqual(parseImageBlockInfo('image', null),
    { kind: 'image', width: null })
  assert.deepEqual(parseImageBlockInfo('image', ''),
    { kind: 'image', width: null })
  assert.deepEqual(parseImageBlockInfo('image', '   '),
    { kind: 'image', width: null })
})

ok('info: a width', () => {
  assert.deepEqual(parseImageBlockInfo('image', '320'),
    { kind: 'image', width: 320 })
  assert.deepEqual(parseImageBlockInfo('image-list', '160'),
    { kind: 'image-list', width: 160 })
})

ok('info: null for every other language and tail', () => {
  for (const [lang, meta] of [
    ['px', undefined], ['0', undefined], ['0320', undefined],
    ['+320', undefined], ['320 400', undefined], ['|params', undefined],
    ['Image', undefined], ['image_list', undefined], ['lisp', undefined],
    [undefined, undefined], ['', undefined], [null, undefined],
    ['image', 'px'], ['image', '0'], ['image', '0320'],
    ['image', '+320'], ['image', '320 400'], ['image', '|params'],
    ['image', '3.2'], ['image', '320px'], ['image-list', '-80']
  ]) {
    assert.equal(parseImageBlockInfo(lang, meta), null,
      `${lang} ${meta}`)
  }
})

ok('info: the parser hands the first word and the tail, ' +
  'trailing spaces kept', () => {
  assert.deepEqual(blockOf(fence('image 320', [PIC])),
    { kind: 'image', width: 320,
      pictures: [blockOf(PIC_FENCE).pictures[0]] })
  assert.deepEqual(blockOf(fence('image-list 160', [PIC, PIC])),
    { kind: 'image-list', width: 160,
      pictures: [blockOf(PIC_FENCE).pictures[0],
        blockOf(PIC_FENCE).pictures[0]] })
  assert.deepEqual(blockOf(fence('image', [PIC])).width, null)
  assert.deepEqual(blockOf(fence('image-list', [PIC])).width, null)
})

ok('info: tabs and trailing spaces between the keyword and the width', () => {
  assert.deepEqual(blockOf(fence('image\t320', [PIC])).width, 320)
  assert.deepEqual(blockOf(fence('image 320   ', [PIC])).width, 320)
  assert.deepEqual(blockOf(fence('image-list \t 160 \t', [PIC])).width, 160)
  // micromark trims the info string's leading whitespace, as 3bmd's
  // lang trim does
  assert.deepEqual(blockOf(fence(' image 320', [PIC])),
    blockOf(PIC_FENCE))
  assert.deepEqual(blockOf(fence('\timage\t320 ', [PIC])).width, 320)
})

ok('info: the defaults', () => {
  assert.deepEqual(IMAGE_BLOCK_DEFAULT_WIDTH,
    { image: 60, 'image-list': 80 })
})

// ---- the picture line ----

const BASE = {
  url: '/p/files/images/home-demo.png', type: 'images',
  path: '/home-demo.png', name: 'home-demo.png'
}
const picture = extra => ({ picture: { ...BASE, caption: null, link: null, ...extra } })

ok('line: a path alone', () => {
  assert.deepEqual(parseImageBlockLine('/p/files/images/home-demo.png'),
    picture({}))
})

ok('line: spaces, tabs, and a CRLF carriage return trim from both ends',
  () => {
    for (const line of [
      '  /p/files/images/home-demo.png',
      '\t/p/files/images/home-demo.png\t ',
      '/p/files/images/home-demo.png\r',
      ' \t/p/files/images/home-demo.png \t\r'
    ]) {
      assert.deepEqual(parseImageBlockLine(line), picture({}),
        JSON.stringify(line))
    }
  })

ok('line: a blank line — spaces, tabs, a carriage return, nothing', () => {
  for (const line of ['', ' ', '\t', ' \t ', '\r', ' \t\r\t ']) {
    assert.deepEqual(parseImageBlockLine(line), { blank: true },
      JSON.stringify(line))
  }
})

ok('line: a caption', () => {
  const caption = 'The home page as a visitor first sees it'
  assert.deepEqual(
    parseImageBlockLine(
      `/p/files/images/home-demo.png "${caption}"`),
    picture({ caption, link: null }))
  assert.deepEqual(
    parseImageBlockLine(
      `/p/files/images/home-demo.png\t  "${caption}"`),
    picture({ caption, link: null }))
})

ok('line: a link', () => {
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png https://demo.example'),
    picture({ caption: null, link: 'https://demo.example' }))
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png   /p/demo/'),
    picture({ caption: null, link: '/p/demo/' }))
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png #top'),
    picture({ caption: null, link: '#top' }))
})

ok('line: a caption and a link', () => {
  assert.deepEqual(parseImageBlockLine(PIC),
    { picture: { url: '/p/files/images/a.png', type: 'images',
      path: '/a.png', name: 'a.png',
      caption: 'Cap', link: 'https://x.example' } })
})

ok('line: an empty caption is no caption', () => {
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png ""'),
    picture({}))
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png " \t " https://x'),
    picture({ link: 'https://x' }))
})

ok('line: a caption may hold double quotes and anything else', () => {
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/a.png "Says "hi", <b> & more"'),
    picture({ url: '/p/files/images/a.png', type: 'images',
      path: '/a.png', name: 'a.png',
      caption: 'Says "hi", <b> & more', link: null }))
})

ok('line: an unclosed quote is malformed', () => {
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png "Cap'),
    { malformed: true })
})

ok('line: runs of spaces and tabs in a caption collapse to one space, ' +
  'the ends trimmed', () => {
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/a.png "  A\t\t shot   " '),
    picture({ url: '/p/files/images/a.png', path: '/a.png',
      name: 'a.png', caption: 'A shot', link: null }))
})

ok('line: a link with a space, a tab, or a quote is malformed', () => {
  for (const line of [
    '/p/files/images/a.png https://x.example more',
    '/p/files/images/a.png https://x.example\tmore',
    '/p/files/images/a.png https://x.example"more'
  ]) {
    assert.deepEqual(parseImageBlockLine(line), { malformed: true },
      line)
  }
  // the same after a caption
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/a.png "Cap" https://x more'),
    { malformed: true })
})

ok('line: a non-printable character in the path is malformed', () => {
  for (const line of [
    '/p/files/images/a\u00e9.png',
    '/p/files/images/a\u0001b.png',
    '/p/files/images/a\u007fb.png'
  ]) {
    assert.deepEqual(parseImageBlockLine(line), { malformed: true },
      JSON.stringify(line))
  }
})

ok('line: not a /p/files/ path', () => {
  for (const line of [
    'home-demo.png',
    '/home-demo.png',
    '/p/file/images/home-demo.png',
    '/api/file?type=images&path=/home-demo.png',
    'https://example.com/p/files/images/home-demo.png',
    'p/files/images/home-demo.png'
  ]) {
    assert.deepEqual(parseImageBlockLine(line), { malformed: true },
      line)
  }
})

ok('line: the type segment is [A-Za-z0-9-]+ and the path not empty',
  () => {
    for (const line of [
      '/p/files/images/',
      '/p/files//home-demo.png',
      '/p/files/im_ages/home-demo.png',
      '/p/files/im.ages/home-demo.png',
      '/p/files/images'
    ]) {
      assert.deepEqual(parseImageBlockLine(line), { malformed: true },
        line)
    }
    assert.deepEqual(
      parseImageBlockLine('/p/files/Im-Ages9/x.png'),
      picture({ url: '/p/files/Im-Ages9/x.png', type: 'im-ages9',
        path: '/x.png', name: 'x.png' }))
  })

ok('line: .., ., an empty segment, a bad escape, an encoded slash, ' +
  'an encoded backslash and an encoded control', () => {
  for (const line of [
    '/p/files/images/../a.png',
    '/p/files/images/a/../b.png',
    '/p/files/images/./a.png',
    '/p/files/images/a.png/.',
    '/p/files/images/a//b.png',
    '/p/files/images/a.png/',
    '/p/files/images/%ZZ.png',
    '/p/files/images/a%.png',
    '/p/files/images/a%2.png',
    '/p/files/images/a%2Fb.png',
    '/p/files/images/a%2fb.png',
    '/p/files/images/a%5Cb.png',
    '/p/files/images/a%00b.png',
    '/p/files/images/a%0Ab.png',
    '/p/files/images/a%7Fb.png',
    '/p/files/images/%FF.png',
    '/p/files/images/%C3.png',
    '/p/files/images/%ED%A0%80.png',
    '/p/files/images/%2e%2e'
  ]) {
    assert.deepEqual(parseImageBlockLine(line), { malformed: true },
      line)
  }
})

ok('line: everything from the first ? or # is cut', () => {
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png?v=2#top'),
    picture({}))
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png#top'),
    picture({}))
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/home-demo.png?# "Cap"'),
    picture({ caption: 'Cap', link: null }))
  // the cut leaves no path
  assert.deepEqual(
    parseImageBlockLine('/p/files/images/?v=2'),
    { malformed: true })
})

ok('line: an encoded path decodes to the stored path and the file name',
  () => {
    assert.deepEqual(
      parseImageBlockLine(
        '/p/files/images/photos/caf%C3%A9%20a.b.png "Cap"'),
      picture({ url: '/p/files/images/photos/caf%C3%A9%20a.b.png',
        path: '/photos/café a.b.png', name: 'café a.b.png',
        caption: 'Cap' }))
    // a lowercase escape is the same path; + is never a space
    assert.deepEqual(
      parseImageBlockLine('/p/files/images/a+b%2b%c3%a9.png'),
      picture({ url: '/p/files/images/a+b%2b%c3%a9.png',
        path: '/a+b+é.png', name: 'a+b+é.png' }))
    // the unreserved characters stay as written
    assert.deepEqual(
      parseImageBlockLine('/p/files/images/a-zA-Z0-9._~!$&\'()*+,;=:@.png'),
      picture({ url: '/p/files/images/a-zA-Z0-9._~!$&\'()*+,;=:@.png',
        path: '/a-zA-Z0-9._~!$&\'()*+,;=:@.png',
        name: 'a-zA-Z0-9._~!$&\'()*+,;=:@.png' }))
  })

ok('line: the picture type is lowercased', () => {
  assert.deepEqual(parseImageBlockLine('/p/files/IMAGES/Home.PNG'),
    picture({ url: '/p/files/IMAGES/Home.PNG', type: 'images',
      path: '/Home.PNG', name: 'Home.PNG' }))
})

// ---- the block rules ----

// A block whose content is VALUE, read through imageBlockOfCode on
// the source it is cut from: one fence at the first line, so the
// gate's conditions hold for the offsets given.
function blockOfValue(value, { lang = 'image-list', meta = null } = {}) {
  const info = lang + (meta === null ? '' : ' ' + meta)
  const source = '```' + info + '\n' + value + '\n```'
  return imageBlockOfCode({ lang, meta, value,
    position: { start: { offset: 0 }, end: { offset: source.length } } },
    source)
}

ok('block: blank lines between pictures are ignored, order kept', () => {
  const block = blockOfValue(
    '\n/p/files/images/b.png\n\n  \n/p/files/images/a.png\r\n\t\n')
  assert.equal(block.pictures.length, 2)
  assert.deepEqual(block.pictures.map(p => p.name), ['b.png', 'a.png'])
})

ok('block: no picture line', () => {
  assert.equal(blockOfValue(''), null)
  assert.equal(blockOfValue('\n\n'), null)
  assert.equal(blockOfValue('  \n\t\n'), null)
})

ok('block: one malformed line', () => {
  assert.equal(blockOfValue('/p/files/images/a.png\nnot a path'), null)
  assert.equal(
    blockOfValue('/p/files/images/a.png"\n/p/files/images/b.png'), null)
})

ok('block: image names exactly one picture', () => {
  const one = '/p/files/images/a.png'
  assert.equal(blockOfValue(one, { lang: 'image' }).pictures.length, 1)
  assert.equal(blockOfValue(one + '\n\n' + one, { lang: 'image' }), null)
  assert.equal(
    blockOfValue(one + '\n/p/files/images/b.png', { lang: 'image' }), null)
  // image-list takes one or more
  assert.equal(blockOfValue(one).pictures.length, 1)
})

ok('block: one type per block, case aside', () => {
  assert.equal(
    blockOfValue('/p/files/images/a.png\n/p/files/photos/b.png'), null)
  assert.equal(
    blockOfValue('/p/files/images/a.png\n/p/files/IMAGES/b.png')
      .pictures.length, 2)
})

ok('block: the gate on the source — offsets outside a fence are ' +
  'no block', () => {
  const source = 'Para.\n' + PIC_FENCE
  const [node] = codeNodes(source)
  assert.equal(imageBlockOfCode(node, source), null)
  // with no position, no decision
  assert.equal(imageBlockOfCode(
    { lang: 'image', meta: null, value: '/p/files/images/a.png' },
    PIC_FENCE), null)
})

ok('block: a carriage return not followed by a newline in the content',
  () => {
    assert.equal(blockOfValue('/p/files/images/a.png\r\r'), null)
    assert.equal(blockOfValue('/p/files/images/a.png "a\rb"'), null)
    // the same facts with no gate to refuse them: the test stands
    // on its own, as it does on /p/
    const source = fence('image-list', [PIC, PIC])
    const facts = { lang: 'image-list', meta: null,
      value: '/p/files/images/a.png\r\r',
      position: { start: { offset: 0 }, end: { offset: source.length } } }
    assert.equal(imageBlockOfCode(facts, source), null)
    assert.equal(imageBlockOfCode({ ...facts,
      lang: 'image\r-list' }, source), null)
    // a CRLF body's carriage returns are line endings: drawn
    assert.equal(blockOfValue('/p/files/images/a.png\r\n' +
      '/p/files/images/b.png\r\n').pictures.length, 2)
})

// ---- the hast element ----

// The elements of one tag name in a hast tree, in document order.
function elements(tree, tag) {
  const found = []
  const walk = node => {
    if (node.type === 'element' && node.tagName === tag)
      found.push(node)
    for (const child of node.children || []) walk(child)
  }
  walk(tree)
  return found
}

// The hast tree of SOURCE, as Markdown.tsx's plugins build it.
function hastOf(source) {
  return unified().use(remarkParse).use(remarkGfm)
    .use(remarkRehype).runSync(processor.parse(source))
}

ok('element: the code element the overrides receive', () => {
  const source = 'Para.\n\n' + fence('image-list 160',
    ['/p/files/images/a.png "One"',
      '/p/files/images/photos/b%20c.png "Two" https://demo.example'])
  const code = elements(hastOf(source), 'code')
  assert.equal(code.length, 1)
  assert.deepEqual(code[0].properties,
    { className: ['language-image-list'] })
  assert.deepEqual(code[0].data, { meta: '160' })
  assert.deepEqual(code[0].children,
    [{ type: 'text',
      value: '/p/files/images/a.png "One"\n' +
        '/p/files/images/photos/b%20c.png "Two" https://demo.example\n' }])
  const block = imageBlockOfElement(code[0], source)
  assert.deepEqual(block, { kind: 'image-list', width: 160, pictures: [
    { url: '/p/files/images/a.png', type: 'images', path: '/a.png',
      name: 'a.png', caption: 'One', link: null },
    { url: '/p/files/images/photos/b%20c.png', type: 'images',
      path: '/photos/b c.png', name: 'b c.png', caption: 'Two',
      link: 'https://demo.example' }
  ] })
  // the mdast facts and the element agree
  assert.deepEqual(block, blockOf(source))
})

ok('element: no tail on the info line is no data at all', () => {
  const source = fence('image', ['/p/files/images/a.png "One"'])
  const [code] = elements(hastOf(source), 'code')
  assert.deepEqual(code.properties, { className: ['language-image'] })
  assert.equal(code.data, undefined)
  assert.deepEqual(imageBlockOfElement(code, source),
    { kind: 'image', width: null, pictures: [
      { url: '/p/files/images/a.png', type: 'images', path: '/a.png',
        name: 'a.png', caption: 'One', link: null }
    ] })
})

ok('element: an inline code span is no block', () => {
  const source = 'A `image 320` in prose and a `image`.'
  const spans = elements(hastOf(source), 'code')
  assert.equal(spans.length, 2)
  for (const span of spans) {
    assert.equal(imageBlockOfElement(span, source), null)
  }
})

ok('element: no class is no language', () => {
  const position = { start: { offset: 0 }, end: { offset: 20 } }
  const element = (properties, extra = {}) => ({
    type: 'element', tagName: 'code', properties,
    children: [{ type: 'text', value: '/p/files/images/a.png\n' }],
    position, ...extra
  })
  assert.equal(imageBlockOfElement(element({ className: [] },
    { data: { meta: null } }), PIC_FENCE), null)
  assert.equal(imageBlockOfElement(element({}), PIC_FENCE), null)
  assert.equal(imageBlockOfElement(
    element({ className: ['image'] },
      { data: { meta: '320' } }), PIC_FENCE), null)
  assert.equal(imageBlockOfElement(
    element({ className: ['language-lisp'] },
      { data: { meta: null } }), PIC_FENCE), null)
  assert.equal(imageBlockOfElement(
    element({ className: ['language-language-image'] }),
    PIC_FENCE), null)
  assert.equal(imageBlockOfElement(undefined, PIC_FENCE), null)
  assert.equal(imageBlockOfElement(null, PIC_FENCE), null)
  assert.equal(imageBlockOfElement('code', PIC_FENCE), null)
})

console.log(`${passed} passed`)
