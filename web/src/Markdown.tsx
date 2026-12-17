import ReactMarkdown from 'react-markdown'
import type { Components } from 'react-markdown'
import remarkGfm from 'remark-gfm'
import { imageBlockOfElement } from './markdownImageBlock'
import { MarkdownImageBlock } from './ImageWidgets'

// Shared markdown renderer: the :markdown widget now, :page-description
// and :help later. No rehype-raw and no custom urlTransform —
// react-markdown's defaults escape raw HTML and strip dangerous href
// schemes. The wrapper div carries styling (v9+ dropped className on
// the component).
//
// Markdown image blocks (item "Image widgets in markdown") ride on
// the `code` and `pre` overrides: a top-level fenced block whose info
// line is `image` or `image-list` renders as pictures
// (MarkdownImageBlock) instead of a code block, on every surface
// that renders markdown through this component — no surface opts
// out, as none opts out of tables or links. The decision is
// imageBlockOfElement's, on the code element the overrides receive
// and on the source text at its position; the parser is more
// permissive than the public pages' (a tilde fence, an indented
// fence, a fence glued to the paragraph before it), so the source
// spelling decides. Every other fence, and inline code, keeps
// react-markdown's own rendering. The components object is built
// per render because the overrides need the source text. A block
// picture's own link goes through react-markdown's
// defaultUrlTransform in MarkdownImageBlock, the policy every
// markdown link's href goes through here.
export function Markdown({ text }: { text: string }) {
  const components: Components = {
    a: ({ node, ...props }) => (
      <a {...props}
        target="_blank"
        rel="noopener noreferrer" />
    ),
    code: ({ node, ...props }) => {
      const block = imageBlockOfElement(node, text)
      return block
        ? <MarkdownImageBlock block={block} />
        : <code {...props} />
    },
    pre: ({ node, children }) => {
      // A pre's first child is its code element, and the block the
      // code override returned for it is among these children: a
      // fragment unwraps the pre and keeps the block.
      const block = imageBlockOfElement(node?.children?.[0], text)
      return block ? <>{children}</> : <pre>{children}</pre>
    }
  }
  return (
    <div className="markdown-body" style={{ lineHeight: 1.5 }}>
      <ReactMarkdown remarkPlugins={[remarkGfm]} components={components}>
        {text}
      </ReactMarkdown>
    </div>
  )
}
