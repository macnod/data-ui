// markdownInlineIcon.ts tests. The module is transpiled with the
// installed typescript package and imported through a data URL
// (the house pattern); the matrix then runs through the installed
// parser — remark-parse, remark-gfm and remark-rehype from
// node_modules, with the plugin attached as Markdown.tsx attaches
// it — so the trees are the real ones. Run:
//   npm run test:markdown-inline-icon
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
  path.join(here, 'markdownInlineIcon.ts'), 'utf8')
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
  INLINE_ICON_CLASS, singleImage, markInlineIcons, rehypeInlineIcons
} = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// As Markdown.tsx renders. react-markdown 10.1.0 gives remark-rehype
// {allowDangerousHtml: true} (its emptyRemarkRehypeOptions), so a
// raw HTML node is a `raw` node in the tree a rehype plugin walks —
// react-markdown itself turns each into escaped text afterwards —
// and its rehypePlugins run after remark-rehype and before that
// pass (lib/index.js, createProcessor and post).
const before = unified().use(remarkParse).use(remarkGfm)
  .use(remarkRehype, { allowDangerousHtml: true })
const processor = unified().use(remarkParse).use(remarkGfm)
  .use(remarkRehype, { allowDangerousHtml: true })
  .use(rehypeInlineIcons)

// The tree of SOURCE before the plugin, and after it.
const parseTree = source => before.runSync(before.parse(source))
const treeOf = source => processor.runSync(processor.parse(source))

// The img elements of TREE, in document order.
function images(tree) {
  const found = []
  const walk = node => {
    if (node.type === 'element' && node.tagName === 'img') found.push(node)
    for (const child of node.children || []) walk(child)
  }
  walk(tree)
  return found
}

// The class list of an element: [] when it carries none.
const classes = element => element.properties?.className ?? []

// The verdict of the walk on every img of TREE, in document order:
// true for an icon.
const verdicts = tree => {
  markInlineIcons(tree)
  return images(tree).map(img => classes(img).includes(INLINE_ICON_CLASS))
}

// The class list of every img of TREE after the walk.
const classLists = tree => {
  markInlineIcons(tree)
  return images(tree).map(classes)
}

const A = '![alt](/p/files/images/a.png)'
const CTA = "[![Email icon](/p/files/images/email-icon-2.png) Let's talk about your application.](mailto:hi@example.com)"

// ---- the matrix ----
//
// The same cases, by name, as markdown-icons-parse in
// tests/markdown-icons-tests.lisp. Each row is [name, source,
// images]: how many <img> the source has in the app. In a
// "Picture:" row and in a "Differs:" row no img carries the class;
// in an "Icon:" row every img does. The two Differs rows are where
// the surfaces part: on /p/ the picture is an icon — a line ending
// with a carriage return alone makes one paragraph of the body, and
// a thematic break directly followed by the picture's line makes
// those two lines one paragraph for 3bmd — and here it is alone in
// its paragraph, a picture.
const MATRIX = [
  // 30 picture rows
  ['Picture: alone in a paragraph', A, 1],
  ['Picture: alone in a paragraph, in a link',
    '[![alt](/p/files/images/a.png)](mailto:hi@example.com)', 1],
  ['Picture: alone in a paragraph, in emphasis',
    '*![alt](/p/files/images/a.png)*', 1],
  ['Picture: alone in a paragraph, in strong inside a link',
    '[**![alt](/p/files/images/a.png)**](/p/about/)', 1],
  ['Picture: alone in a paragraph, in emphasis inside strong inside a link',
    '[***![alt](/p/files/images/a.png)***](/p/about/)', 1],
  ['Picture: alone, spaces around it',
    '   ![alt](/p/files/images/a.png)   ', 1],
  ['Picture: with spaces inside its link',
    '[ ![alt](/p/files/images/a.png) ](/p/about/)', 1],
  ['Picture: a paragraph of its own between two paragraphs',
    'Before.\n\n![alt](/p/files/images/a.png)\n\nAfter.', 1],
  ['Picture: blank lines of spaces and tabs around it',
    'Before.\n \t\n![alt](/p/files/images/a.png)\n\t \nAfter.', 1],
  ['Picture: a CRLF body',
    'Before.\r\n\r\n![alt](/p/files/images/a.png)\r\n\r\nAfter.', 1],
  ['Picture: alone, with a title',
    '![alt](/p/files/images/a.png "Email us")', 1],
  ['Picture: alone in a heading', '# ![alt](/p/files/images/a.png)', 1],
  ['Picture: alone in a heading in a block quote',
    '> # ![alt](/p/files/images/a.png)', 1],
  ['Picture: alone in a tight list item',
    '- ![alt](/p/files/images/a.png)\n- b', 1],
  ['Picture: alone in an ordered list item',
    '1. ![alt](/p/files/images/a.png)', 1],
  ['Picture: alone in a loose list item',
    '- ![alt](/p/files/images/a.png)\n\n- b', 1],
  ['Picture: alone in a block quote',
    '> ![alt](/p/files/images/a.png)', 1],
  ['Picture: alone in a table cell',
    '| a | b |\n|---|---|\n| ![alt](/p/files/images/a.png) | x |', 1],
  ['Picture: alone in a table head cell',
    '| ![alt](/p/files/images/a.png) |\n|---|\n| x |', 1],
  ['Picture: two pictures, each alone in its paragraph',
    '![a](/p/files/images/a.png)\n\n![b](/p/files/images/b.png)', 2],
  ['Picture: the first paragraph of a loose list item',
    '- ![alt](/p/files/images/a.png)\n\n  text\n\n- b', 1],
  ['Picture: a link label with a line end after the picture',
    '[![alt](/p/files/images/a.png)\n](/p/about/)', 1],
  ['Picture: a reference-style picture, alone',
    '![alt][r]\n\n[r]: /p/files/images/a.png', 1],
  ['Picture: a reference-style link, alone',
    '[![alt](/p/files/images/a.png)][r]\n\n[r]: /p/about/', 1],
  ['Picture: a space character reference after it',
    '![alt](/p/files/images/a.png)&#32;', 1],
  ['Picture: a tab character reference in hex after it',
    '![alt](/p/files/images/a.png)&#x9;', 1],
  ['Picture: a named Tab reference after it',
    '![alt](/p/files/images/a.png)&Tab;', 1],
  ['Picture: after a setext heading',
    'Text\n---\n![alt](/p/files/images/a.png)', 1],
  ['Picture: after a thematic break',
    'Text\n\n---\n\n![alt](/p/files/images/a.png)', 1],
  ['Picture: a form feed after it', '![alt](/p/files/images/a.png)\f', 1],
  // 36 icon rows
  ["Icon: the blog's call to action", CTA, 1],
  ['Icon: the call to action across a soft line break',
    "[![Email icon](/p/files/images/email-icon-2.png)\nLet's talk about your application.](mailto:hi@example.com)",
    1],
  ['Icon: the call to action, text around the link',
    "Hi [![Email icon](/p/files/images/email-icon-2.png) Let's talk](mailto:hi@example.com) bye",
    1],
  ['Icon: between words', 'Before ![alt](/p/files/images/a.png) after', 1],
  ['Icon: at the start of a paragraph',
    '![alt](/p/files/images/a.png) Text', 1],
  ['Icon: at the end of a paragraph',
    'Text ![alt](/p/files/images/a.png)', 1],
  ['Icon: a line of its own in a paragraph with text',
    'Line one\n![alt](/p/files/images/a.png)\nLine three', 1],
  ['Icon: in a CRLF paragraph with text',
    'Line one\r\n![alt](/p/files/images/a.png)\r\nLine three', 1],
  ['Icon: after a hard line break',
    'Line  \n![alt](/p/files/images/a.png)', 1],
  ['Icon: before a hard line break and text',
    '![alt](/p/files/images/a.png)  \nText', 1],
  ['Icon: in a heading with text',
    '# ![alt](/p/files/images/a.png) Heading', 1],
  ['Icon: in a tight list item with text',
    '- Text ![alt](/p/files/images/a.png)', 1],
  ['Icon: an image line then a text line in a tight list item',
    '- ![alt](/p/files/images/a.png)\n  text', 1],
  ['Icon: in a task list item', '- [ ] ![alt](/p/files/images/a.png)', 1],
  ['Icon: in a table cell with text',
    '| a | b |\n|---|---|\n| y ![alt](/p/files/images/a.png) | x |', 1],
  ['Icon: in a block quote with text',
    '> Text ![alt](/p/files/images/a.png)', 1],
  ['Icon: two pictures in one paragraph',
    '![a](/p/files/images/a.png) ![b](/p/files/images/b.png)', 2],
  ['Icon: two pictures in one link',
    '[![a](/p/files/images/a.png) ![b](/p/files/images/b.png)](/p/about/)',
    2],
  ['Icon: two pictures with a hard line break between them',
    '![a](/p/files/images/a.png)  \n![b](/p/files/images/b.png)', 2],
  ['Icon: in emphasis with text', '*Text ![alt](/p/files/images/a.png)*', 1],
  ['Icon: in a link, text around the picture inside it',
    '[x ![alt](/p/files/images/a.png) y](/p/about/)', 1],
  ['Icon: a link label with a hard line break after the picture',
    '[![alt](/p/files/images/a.png)  \ntext](/p/about/)', 1],
  ['Icon: beside a link',
    '![alt](/p/files/images/a.png) [site](/p/about/)', 1],
  ['Icon: beside inline code', '![alt](/p/files/images/a.png) `x`', 1],
  ['Icon: beside an email autolink',
    '![alt](/p/files/images/a.png) <hi@example.com>', 1],
  ['Icon: beside a bare address',
    '![alt](/p/files/images/a.png) hi@example.com', 1],
  ['Icon: under strikethrough, alone',
    '~~![alt](/p/files/images/a.png)~~', 1],
  ['Icon: a non-breaking space after it',
    '![alt](/p/files/images/a.png)\u00a0', 1],
  ['Icon: a non-breaking-space reference after it',
    '![alt](/p/files/images/a.png)&nbsp;', 1],
  ['Icon: an entity after it', '![alt](/p/files/images/a.png)&amp;', 1],
  ['Icon: raw HTML after it', '![alt](/p/files/images/a.png) <b>x</b>', 1],
  ["Icon: an unresolved reference link's label",
    '[x ![alt](/p/files/images/a.png)][nope]', 1],
  ['Icon: an unresolved reference link around an alone picture',
    '[![alt](/p/files/images/a.png)][nope]', 1],
  ['Icon: a reference-style picture, with text',
    'Text ![alt][r]\n\n[r]: /p/files/images/a.png', 1],
  ['Icon: beside a picture the route drops',
    '![a](https://example.com/x.png) ![b](/p/files/images/b.png)', 2],
  ['Icon: a vertical tab after it', '![alt](/p/files/images/a.png)\u000b', 1],
  // the two rows the surfaces differ on
  ['Differs: a body whose lines end with a carriage return alone',
    'Before.\r\r![alt](/p/files/images/a.png)\r\rAfter.', 1],
  ["Differs: a thematic break directly followed by the picture's line",
    'Text\n\n---\n![alt](/p/files/images/a.png)', 1]
]

ok('matrix: 68 rows — 30 picture, 36 icon, 2 differ', () => {
  const count = prefix => MATRIX.filter(([name]) =>
    name.startsWith(prefix)).length
  assert.equal(MATRIX.length, 68)
  assert.equal(count('Picture: '), 30)
  assert.equal(count('Icon: '), 36)
  assert.equal(count('Differs: '), 2)
  // no name twice
  assert.equal(new Set(MATRIX.map(([name]) => name)).size, 68)
})

for (const [name, source, expected] of MATRIX) {
  ok(`matrix: ${name}`, () => {
    const tree = treeOf(source)
    const imgs = images(tree)
    assert.equal(imgs.length, expected, `${name}: ${imgs.length} img`)
    const marked = imgs.map(img => classes(img).includes(INLINE_ICON_CLASS))
    assert.deepEqual(marked, imgs.map(() => name.startsWith('Icon:')), name)
    // and no element but an img carries the class
    const carriers = []
    const walk = node => {
      if (classes(node).includes(INLINE_ICON_CLASS)) carriers.push(node)
      for (const child of node.children || []) walk(child)
    }
    walk(tree)
    assert.deepEqual(carriers, imgs.filter((_, i) => marked[i]), name)
  })
}

ok('matrix: in each Differs row the picture is alone in its paragraph',
  () => {
    // why the app reads them as pictures: micromark ends a line at a
    // carriage return, so the body is three paragraphs, and ends a
    // thematic break at its own line, so the picture's line is a
    // paragraph of its own
    const parentOf = (tree, target) => {
      let found
      const walk = (node, parent) => {
        if (node === target) found = parent
        for (const child of node.children || []) walk(child, node)
      }
      walk(tree, null)
      return found
    }
    const differs = MATRIX.filter(([name]) => name.startsWith('Differs:'))
    assert.equal(differs.length, 2)
    for (const [name, source] of differs) {
      const tree = treeOf(source)
      const [image] = images(tree)
      const parent = parentOf(tree, image)
      assert.equal(parent.tagName, 'p', name)
      assert.deepEqual(parent.children, [image], name)
      assert.deepEqual(classes(image), [], name)
    }
  })

ok('matrix: where /p/ drops an image or prints its alt, the app draws it',
  () => {
    // the app has no image URL policy: the picture the route drops
    // on /p/ is a second img here — both icons
    const dropped = images(treeOf(
      '![a](https://example.com/x.png) ![b](/p/files/images/b.png)'))
    assert.equal(dropped.length, 2)
    assert.deepEqual(dropped.map(classes), [['md-icon'], ['md-icon']])
    // a reference-style picture, which the walker on /p/ prints as
    // its alt, is a real img here
    const reference = images(treeOf('![alt][r]\n\n[r]: /p/files/images/a.png'))
    assert.equal(reference.length, 1)
    assert.deepEqual(reference.map(classes), [[]])
    // and with text it is an icon
    const withText = images(treeOf('Text ![alt][r]\n\n[r]: /p/files/images/a.png'))
    assert.equal(withText.length, 1)
    assert.deepEqual(withText.map(classes), [['md-icon']])
  })

// ---- singleImage ----

const text = value => ({ type: 'text', value })
const img = (properties = {}) => ({ type: 'element', tagName: 'img',
  properties, children: [] })
const el = (tagName, children = [], properties = {}) =>
  ({ type: 'element', tagName, properties, children })

ok('singleImage: the picture shapes', () => {
  for (const children of [
    [img()],
    // whitespace around one: each of the five characters, and runs
    [text(' '), img()],
    [img(), text(' ')],
    [text('\t'), img(), text('\t')],
    [text('\n'), img(), text('\n')],
    [text('\r\n'), img(), text('\r')],
    [text('\f'), img(), text('\f')],
    [text(' \t\n\r\f'), img(), text('\f\r\n\t ')],
    [text(''), img(), text('')],
    // a link, emphasis, and strong, and the three nested
    [el('a', [img()])],
    [el('em', [img()])],
    [el('strong', [img()])],
    [el('a', [text(' '), img(), text(' ')])],
    [el('a', [el('em', [el('strong', [img()])])])],
    [el('em', [el('strong', [el('a', [text(' '), img()])])])],
    [el('strong', [el('a', [text('\t'), el('em', [img(), text(' ')])])])],
    // the image's own properties are not company
    [img({ src: '/p/files/images/a.png', alt: 'alt', title: 'Email us' })],
    [el('a', [img({ className: ['x'] })])]
  ]) {
    assert.equal(singleImage(children), true, JSON.stringify(children))
  }
})

ok('singleImage: the company shapes', () => {
  for (const children of [
    // a second image, beside the first or nested in a link
    [img(), img()],
    [img(), text(' '), img()],
    [el('a', [img(), img()])],
    [img(), el('a', [img()])],
    // text with any other character
    [img(), text('x')],
    [text('x'), img()],
    [el('a', [img(), text(' site')])],
    [img(), text(' \u00a0 ')],
    [img(), text('\u00a0')],
    [el('a', [img(), text('\u00a0')])],
    [img(), text('\u000b')],
    [img(), text('\u200b')],
    // elements that are not looked through
    [img(), el('br')],
    [img(), el('code', [text('x')])],
    [el('del', [img()])],
    [img(), el('del', [text('x')])],
    [el('span', [img()])],
    [el('p', [img()])],
    [el('li', [img(), el('input', [], { type: 'checkbox' })])],
    // raw, a comment, anything that is not a node
    [img(), { type: 'raw', value: '<b>x</b>' }],
    [img(), { type: 'comment', value: 'x' }],
    [img(), undefined],
    [img(), null],
    [img(), 'x'],
    // no image at all
    [],
    [text(' ')],
    [el('a', [text('site')])],
    [el('a', [])]
  ]) {
    assert.equal(singleImage(children), false, JSON.stringify(children))
  }
  // not a list of children at all
  for (const children of [undefined, null, 'x', img()]) {
    assert.equal(singleImage(children), false)
  }
})

// ---- the walk ----

ok('walk: each container decides for itself', () => {
  for (const tag of ['p', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6',
    'li', 'td', 'th']) {
    assert.deepEqual(verdicts(el(tag, [img()])), [false], tag)
    assert.deepEqual(verdicts(el(tag, [text(' '), img()])), [false], tag)
    assert.deepEqual(verdicts(el(tag, [el('a', [el('strong', [img()])])])),
      [false], tag)
    assert.deepEqual(verdicts(el(tag, [img(), text('x')])), [true], tag)
    assert.deepEqual(verdicts(el(tag, [img(), img()])), [true, true], tag)
    // the flag from above is not the decision: inside a paragraph
    // that decided "icon" (markdown never nests so, but the walk
    // does not care), the container decides for itself
    assert.deepEqual(
      verdicts(el('p', [img(), text('x'), el(tag, [img()])])),
      [true, false], tag)
  }
})

ok('walk: a paragraph inside a loose list item or a blockquote decides again',
  () => {
    // the li of a loose list holds paragraphs: it sees company (the
    // p elements) and passes true down, and each paragraph decides
    assert.deepEqual(
      verdicts(el('li', [el('p', [img()]), el('p', [text('text')])])),
      [false])
    assert.deepEqual(
      verdicts(el('li', [el('p', [img(), text(' text')])])), [true])
    assert.deepEqual(
      verdicts(el('li', [el('p', [text('a '), img()]), el('p', [img()])])),
      [true, false])
    // a blockquote passes its flag down untouched
    assert.deepEqual(verdicts(el('blockquote', [el('p', [img()])])), [false])
    assert.deepEqual(
      verdicts(el('blockquote', [el('p', [text('q '), img()])])), [true])
    assert.deepEqual(
      verdicts(el('blockquote', [el('blockquote', [el('p', [img()])])])),
      [false])
    // a tight list item is the container itself
    assert.deepEqual(
      verdicts(el('li', [el('a', [el('strong', [img()])])])), [false])
    assert.deepEqual(
      verdicts(el('li', [el('input', [], { type: 'checkbox' }),
        text(' '), img()])),
      [true])
  })

ok('walk: a wrapper passes the flag down', () => {
  // the root, and a table's thead and tr: the th and the td decide
  assert.deepEqual(
    verdicts({ type: 'root', children: [el('p', [img()])] }), [false])
  assert.deepEqual(verdicts(el('table', [
    el('thead', [el('tr', [el('th', [el('a', [img()])])])]),
    el('tbody', [el('tr', [el('td', [img(), text(' x')]),
      el('td', [text('y ')])])])
  ])), [false, true])
  // a link, emphasis, and strong under a decided paragraph
  assert.deepEqual(
    verdicts(el('p', [el('a', [el('em', [el('strong', [img()])])])])),
    [false])
  assert.deepEqual(
    verdicts(el('p', [el('a', [el('em', [el('strong', [img()])])]),
      text(' x')])),
    [true])
  // strikethrough around an alone picture: the del is the
  // paragraph's company
  assert.deepEqual(verdicts(el('p', [el('del', [img()])])), [true])
  // a second image one level down makes both icons
  assert.deepEqual(verdicts(el('p', [img(), el('a', [img()])])),
    [true, true])
  assert.deepEqual(verdicts(el('p', [img(), text('x'), el('span', [img()])])),
    [true, true])
  assert.deepEqual(verdicts(el('p', [el('span', [img()])])), [true])
})

ok('walk: the class merges onto the className that is there', () => {
  const withText = properties => el('p', [img(properties), text(' x')])
  // an existing class
  assert.deepEqual(classLists(withText({ className: ['a'] })),
    [['a', 'md-icon']])
  // an existing string, and an empty one
  assert.deepEqual(classLists(withText({ className: 'a b' })),
    [['a b', 'md-icon']])
  assert.deepEqual(classLists(withText({ className: '' })), [['md-icon']])
  // no class
  assert.deepEqual(classLists(withText({ title: 'T' })), [['md-icon']])
  // no properties at all
  assert.deepEqual(
    classLists(el('p', [{ type: 'element', tagName: 'img', children: [] },
      text('x')])),
    [['md-icon']])
  // a picture's properties are not touched
  const alone = el('p', [img({ className: ['a'], title: 'T' })])
  assert.deepEqual(classLists(alone), [['a']])
  assert.deepEqual(alone.children[0].properties,
    { className: ['a'], title: 'T' })
})

ok('walk: a tree with no img comes back deep-equal to itself', () => {
  for (const source of [
    'No picture here, only [a link](/p/about/) and `code`.',
    '- one\n- two\n\n> three\n\n| a |\n|---|\n| 1 |',
    '```\n![a](/p/files/images/a.png)\n```',
    '```image 320\n/p/files/images/a.png "Cap"\n```'
  ]) {
    const tree = parseTree(source)
    assert.equal(images(tree).length, 0, source)
    const copy = structuredClone(tree)
    markInlineIcons(tree)
    assert.deepEqual(tree, copy, source)
  }
  for (const tree of [{ type: 'root', children: [] }, { type: 'root' },
    el('p', [text('x')]), el('p')]) {
    const copy = structuredClone(tree)
    markInlineIcons(tree)
    assert.deepEqual(tree, copy)
  }
  // nothing that is not a tree is an error
  for (const notTree of [undefined, null, 'x', 3, [], {}]) {
    markInlineIcons(notTree)
  }
})

ok('the plugin: an attacher whose transformer walks the tree in place',
  () => {
    const source = '![alt](/p/files/images/a.png) Text'
    const transformer = rehypeInlineIcons()
    assert.equal(typeof transformer, 'function')
    const fresh = parseTree(source)
    assert.deepEqual(classes(images(fresh)[0]), [])
    assert.equal(transformer(fresh), undefined)
    assert.deepEqual(classes(images(fresh)[0]), ['md-icon'])
    // the same tree the processor gives with the plugin attached
    assert.deepEqual(fresh, treeOf(source))
  })

ok('the class is md-icon', () => {
  assert.equal(INLINE_ICON_CLASS, 'md-icon')
})

console.log(`${passed} passed`)
