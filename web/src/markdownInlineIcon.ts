// Markdown inline icons (item "Fix inline icons"). Pure and
// import-free: the node tests transpile this module and import it
// from a data: URL.
//
// An inline image written with company in its container — text, a
// second image, a link beside it — is an icon: the walk puts the
// class md-icon on it, and index.css (web/src/index.css,
// .markdown-body img.md-icon) sizes it to a square of 1.5em on the
// middle of its line. An image alone in its paragraph, heading,
// list item, or table cell is a picture: it carries no class and
// renders as before, at its natural size. There is no new spelling
// and nothing is read from the image's title — the size is one
// fixed size (Donnie's Note "Another approach: fixed size").
//
// The decision is made here because nowhere else can see it: CSS
// has no selector for text, and the img element a react-markdown
// override receives has no parent and no siblings. So one depth-
// first walk (markInlineIcons) decides once per container, where
// the neighbours are, and hands the answer down to the image.
//
// The public pages (/p/) decide the same way in the 3bmd tree
// (lisp/public-pages.lisp: md-picture-content and friends). Two
// independent parsers must agree, CommonMark (micromark) here and
// 3bmd there, so the rule is stated once and each side mirrors it:
// singleImage here is md-picture-content there. The two parsers run
// the same algorithm on a container's inline content:
//
// 1. Take the container's inline nodes.
// 2. For each node: whitespace counts as nothing; an image counts as
//    one picture; a link, emphasis, and strong are looked through at
//    their own content; anything else is company.
// 3. One picture and no company: that image is a picture. Otherwise
//    every image in the container is an icon. No image at all:
//    nothing to mark.
//
// Whitespace is exactly five characters — space, tab, newline,
// carriage return, form feed — because 3bmd keeps a paragraph's
// padding as string nodes and micromark trims it. A non-breaking
// space and every other character is company on both surfaces. The
// rule is documented in docs/model-reference.md, "Markdown inline
// icons", and one matrix of cases, by name, runs through both
// parsers (markdownInlineIcon.test.mjs and
// tests/markdown-icons-tests.lisp).

// The class the walk puts on an icon.
export const INLINE_ICON_CLASS = 'md-icon'

// Whitespace to the rule, and nothing else.
const WHITESPACE_ONLY = /^[ \t\n\r\f]*$/

// The elements the rule looks through: a link, emphasis, and strong.
const LOOKED_THROUGH = ['a', 'em', 'strong']

// The phrasing containers: the elements that decide for their own
// children — a paragraph, the six headings, a list item, a table
// cell. Every other element hands down what it was given, so a
// paragraph inside a loose list item's li or a blockquote decides
// again, and an image under strikethrough or an unresolved link is
// an icon by its container's decision.
const CONTAINERS = ['p', 'h1', 'h2', 'h3', 'h4', 'h5', 'h6', 'li', 'td', 'th']

// The shape of the hast nodes the walk reads — local and structural,
// as markdownImageBlock.ts declares its own ImageBlockCodeFacts.
interface HastNode {
  type?: string
  tagName?: string
  value?: string
  properties?: { className?: unknown }
  children?: unknown
}

// True when NODE is an element whose tag is one of TAGS.
function elementOf(node: unknown, ...tags: string[]): node is HastNode {
  if (typeof node !== 'object' || node === null) return false
  const element = node as HastNode
  return element.type === 'element'
    && element.tagName !== undefined && tags.includes(element.tagName)
}

// The value of a text node; undefined for anything else, a text node
// with no string value included.
function textValue(node: unknown): string | undefined {
  if (typeof node !== 'object' || node === null) return undefined
  const element = node as HastNode
  return element.type === 'text' && typeof element.value === 'string'
    ? element.value
    : undefined
}

// True when the phrasing content CHILDREN is exactly one img and
// nothing else that shows. A text node counts as nothing when it is
// whitespace only; an img counts as the one picture; a link,
// emphasis, and strong are looked through at their own children.
// Anything else is company and the answer is false: a second img, a
// text node with any other character, br, code, del, a task item's
// input, raw, any other element. An empty list, or one with no img,
// is false.
export function singleImage(children: unknown): boolean {
  if (!Array.isArray(children)) return false
  let images = 0
  let company = false
  const visit = (nodes: unknown[]): void => {
    for (const child of nodes) {
      if (company || images > 1) return
      if (elementOf(child, 'img')) {
        images++
      } else if (elementOf(child, ...LOOKED_THROUGH)) {
        visit(Array.isArray(child.children) ? child.children : [])
      } else {
        // A text node counts as nothing when it is whitespace only.
        // Anything else — a text node with any other character, raw,
        // a comment — is company.
        const value = textValue(child)
        if (value === undefined || !WHITESPACE_ONLY.test(value)) {
          company = true
        }
      }
    }
  }
  visit(children)
  return images === 1 && !company
}

// The class on an element's className: appended to the array, an
// existing string made an array, the array created when absent.
function addClass(element: HastNode): void {
  const properties = element.properties ?? (element.properties = {})
  const classes = properties.className
  if (Array.isArray(classes)) classes.push(INLINE_ICON_CLASS)
  else if (typeof classes === 'string' && classes !== '')
    properties.className = [classes, INLINE_ICON_CLASS]
  else properties.className = [INLINE_ICON_CLASS]
}

// One depth-first walk of the hast TREE, in place. At an element
// whose tag is a phrasing container the flag becomes
// !singleImage(children); every other element passes its flag down
// unchanged (the root starts at false). An img reached with the flag
// true gets INLINE_ICON_CLASS on its className. A tree with no img
// comes back deep-equal to itself.
export function markInlineIcons(tree: unknown): void {
  const walk = (node: unknown, icon: boolean): void => {
    if (typeof node !== 'object' || node === null) return
    const element = node as HastNode
    const children = Array.isArray(element.children) ? element.children : []
    if (elementOf(element, 'img')) {
      if (icon) addClass(element)
      return
    }
    const flag = elementOf(element, ...CONTAINERS)
      ? !singleImage(children) : icon
    for (const child of children) walk(child, flag)
  }
  walk(tree, false)
}

// The rehype plugin Markdown.tsx passes to react-markdown:
// react-markdown applies its rehype plugins after remark-rehype and
// before its own pass to JSX, then hands each element's className to
// React, so the class reaches the DOM and the components object
// needs no img override.
export function rehypeInlineIcons() {
  return (tree: unknown) => {
    markInlineIcons(tree)
  }
}
