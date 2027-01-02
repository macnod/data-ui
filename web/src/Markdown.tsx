import { createContext, useContext } from 'react'
import type { ComponentPropsWithoutRef } from 'react'
import ReactMarkdown, { defaultUrlTransform } from 'react-markdown'
import type { Components, ExtraProps } from 'react-markdown'
import remarkGfm from 'remark-gfm'
import { imageBlockOfElement, telLinkUrl } from './markdownImageBlock'
import { MarkdownImageBlock, MarkdownVideoBlock } from './ImageWidgets'
import { rehypeInlineIcons } from './markdownInlineIcon'
import { DUI_CLASS } from './dui'

// Shared markdown renderer: the :markdown widget now, :page-description
// and :help later. No rehype-raw; the one urlTransform is
// markdownUrlTransform below — react-markdown's own, with the public
// pages' tel: arm before it. react-markdown's defaults escape raw HTML
// and strip dangerous href schemes. The wrapper div carries styling
// (v9+ dropped className on the component).
//
// Markdown image blocks (item "Image widgets in markdown") and video
// blocks (item "Markdown fenced video") ride on the `code` and `pre`
// overrides: a top-level fenced block whose info line is `image`,
// `image-list` or `video` renders as pictures (MarkdownImageBlock) or
// a player (MarkdownVideoBlock) instead of a code block, on every
// surface that renders markdown through this component — no surface
// opts out, as none opts out of tables or links. The decision is
// imageBlockOfElement's, on the code element the overrides receive
// and on the source text at its position; the parser is more
// permissive than the public pages' (a tilde fence, an indented
// fence, a fence glued to the paragraph before it), so the source
// spelling decides. Every other fence, and inline code, keeps
// react-markdown's own rendering. A picture block's own link goes
// through defaultUrlTransform in MarkdownImageBlock with telLinkUrl
// before it, as every markdown link's href here does
// (markdownUrlTransform); a video block's caption link goes through
// the public pages' policy instead (publicLinkPolicy in
// markdownImageBlock.ts), so one rule decides it on both surfaces.
//
// The overrides are module-level components, and the components object
// is one module-level constant. react-markdown makes each element's
// type the components entry for its tag, and React reuses an element
// only while its type is the same function: a components object built
// in the render body — an override that closed over the source text, a
// new function on every render — unmounted and remounted each fence's
// subtree on every re-render of Markdown, the lightbox state under an
// image block and a player with its held src included, on the very
// re-render a token rotation causes (App bumps a state on each silent
// rotation). So the overrides read the source text from a context
// Markdown provides (MarkdownSourceContext) instead of closing over
// it, and a re-render with unchanged source keeps every element below
// it. A video block is keyed by its file, so one whose fence changed
// remounts.
//
// Markdown inline icons (item "Fix inline icons") ride on one small
// rehype plugin, rehypeInlineIcons (markdownInlineIcon.ts): an image
// with company in its paragraph — text, a second image, a link — is
// an icon, and the plugin puts the class md-icon on it; index.css
// sizes it. An image alone in its paragraph carries no class and
// renders as before. A plugin this time, not overrides: the img
// element an override receives has no parent and no siblings, so it
// cannot see the company that decides, while the plugin walks the
// whole tree before rendering. The components object gains nothing —
// the class an element carries reaches the DOM as React's className.

// The source text of the Markdown being rendered: what the `code` and
// `pre` overrides parse a block out of.
const MarkdownSourceContext = createContext('')

// The props hast-util-to-jsx-runtime hands a `code` element's
// component: the element's own, and the element itself under `node`.
type MarkdownCodeProps = ComponentPropsWithoutRef<'code'> & ExtraProps
type MarkdownPreProps = ComponentPropsWithoutRef<'pre'> & ExtraProps

// A fenced block the gate lifts (imageBlockOfElement) draws as its
// figures — a video block by its file — and every other code element,
// inline code included, as code.
function MarkdownCode({ node, ...props }: MarkdownCodeProps) {
  const text = useContext(MarkdownSourceContext)
  const block = imageBlockOfElement(node, text)
  if (block === null) return <code {...props} />
  if (block.kind === 'video') {
    const picture = block.pictures[0]
    return (
      <MarkdownVideoBlock key={picture.type + '/' + picture.path}
        block={block} />
    )
  }
  return <MarkdownImageBlock block={block} />
}

function MarkdownPre({ node, children }: MarkdownPreProps) {
  // A pre's first child is its code element, and the block the
  // code override returned for it is among these children: a
  // fragment unwraps the pre and keeps the block.
  const text = useContext(MarkdownSourceContext)
  const block = imageBlockOfElement(node?.children?.[0], text)
  return block ? <>{children}</> : <pre>{children}</pre>
}

// One constant, so every override keeps its identity across renders
// (the header comment says why).
const markdownComponents: Components = {
  a: ({ node, ...props }) => (
    <a {...props}
      target="_blank"
      rel="noopener noreferrer" />
  ),
  code: MarkdownCode,
  pre: MarkdownPre
}

// The URL transform for every markdown link's href: a tel: number
// through the public pages' tel arm (telLinkUrl in
// markdownImageBlock.ts) — react-markdown's defaultUrlTransform
// answers '' for the scheme — and every other URL through that
// default, as before. A module-level constant, like the components.
const markdownUrlTransform = (url: string) =>
  telLinkUrl(url) ?? defaultUrlTransform(url)

export function Markdown({ text }: { text: string }) {
  return (
    <div className={`markdown-body ${DUI_CLASS.markdown}`}
      style={{ lineHeight: 1.5 }}>
      <MarkdownSourceContext.Provider value={text}>
        <ReactMarkdown remarkPlugins={[remarkGfm]}
          rehypePlugins={[rehypeInlineIcons]}
          urlTransform={markdownUrlTransform}
          components={markdownComponents}>
          {text}
        </ReactMarkdown>
      </MarkdownSourceContext.Provider>
    </div>
  )
}
