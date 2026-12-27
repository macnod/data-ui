// The image widgets and their helpers, moved out of App.tsx by
// item "Image widgets in markdown": the shared Markdown renderer
// (Markdown.tsx) needs FileThumb and ImageModal for a Markdown
// image block, App.tsx imports Markdown.tsx, and importing back
// would be a cycle. Nothing in the moved code changed: the
// thumbnail (FileThumb), the file tile (FileTile), the lightbox
// (ImageModal), the two view-form widgets (ImagePreview,
// ThumbnailGrid), the live upload preview (LocalFileThumb), and
// their helpers, all as they were. Two additions: FileThumb's
// `fit` prop and MarkdownImageBlock, both for the Markdown image
// blocks — and, by item "Markdown fenced video", a third:
// MarkdownVideoBlock, the player a `video` block draws.
import { useEffect, useRef, useState } from 'react'
import { defaultUrlTransform } from 'react-markdown'
import { getAccessToken } from './api'
import { captionFor } from './imageCaptions'
import type { ImageCaption } from './imageCaptions'
import {
  isBrowserImage, isBrowserVideo, fileBadge, firstImageIndex
} from './fileKind'
import {
  IMAGE_BLOCK_DEFAULT_WIDTH, parseImageBlockLine, telLinkUrl,
  videoCaptionRow
} from './markdownImageBlock'
import type {
  ImageBlockPicture, PictureBlock, VideoBlock
} from './markdownImageBlock'

export function ImagePreview({
  type, path, captions, showLabel = true
}: {
  type: string
  path: string
  // The record's "<field>-captions" sibling, handed to the lightbox.
  captions?: ImageCaption[]
  showLabel?: boolean
}) {
  const [open, setOpen] = useState(false)
  const name = basename(path)

  return (
    <>
      <div
        onClick={() => setOpen(true)}
        style={{
          cursor: 'pointer', display: 'inline-flex',
          alignItems: 'center', flexWrap: 'wrap',
          gap: '0.5rem', maxWidth: '100%', flexShrink: 0
        }}
      >
        <FileThumb type={type} path={path} size={60} alt={name}
          label={showLabel} />
      </div>
      {open && (
        // The inline arrows' identity churn is load-bearing: it
        // is what keeps a future React.memo on the lightbox
        // path from skipping the render that rebuilds image
        // URLs after a token rotation. Do not stabilize them.
        <ImageModal
          type={type}
          paths={[path]}
          captions={captions}
          index={0}
          onClose={() => setOpen(false)}
          onNavigate={() => {}}
        />
      )}
    </>
  )
}
// --- Image helpers ---

// Stored image values are full paths; the basename is the
// display/download name (thumbnail alt, download suggestion). The
// full path is the lightbox caption's fallback: an authored caption
// (the record's "<field>-captions" sibling) wins over it.
export function basename(path: string): string {
  return path.split('/').pop() || path
}

export function fileUrl(type: string, path: string): string {
  const token = getAccessToken()
  const base = `/api/file?type=${encodeURIComponent(type)}`
    + `&path=${encodeURIComponent(path)}`
  return token ? `${base}&token=${encodeURIComponent(token)}` : base
}

// The /api/file URL for a public file path — /p/files/<type>/
// <path>, what a file row's Copy file URL control hands the
// author — or null when SOURCE is not one the public file
// route could decode. The styling slots use it on a site with
// guest login off, where /p/files/ answers nothing.
export function apiFileUrl(source: string): string | null {
  const located = parseImageBlockLine(source)
  return 'picture' in located
    ? fileUrl(located.picture.type, located.picture.path)
    : null
}

// The non-image face of a stored file: a bordered box with the
// extension for a badge. With `alt` it is role="img" under that
// label — the analog of the alt it replaces. Without it, it is
// decorative: wherever the file name follows as text — the
// lightbox card, a form's single-image tile. Theme variables
// only, so it reads in both themes.
export function FileTile({ path, size, alt }: {
  path: string, size: number, alt?: string
}) {
  return (
    <div
      role={alt ? 'img' : undefined}
      aria-label={alt}
      aria-hidden={alt ? undefined : true}
      style={{
        width: `${size}px`, height: `${size}px`,
        boxSizing: 'border-box',
        display: 'flex', alignItems: 'center',
        justifyContent: 'center',
        border: '1px solid var(--border)',
        borderRadius: '4px',
        background: 'var(--tab-inactive-bg)',
        color: 'var(--fg)',
        fontWeight: 600,
        fontSize: `${Math.max(10, Math.round(size / 5))}px`
      }}
    >
      <span style={{
        maxWidth: '100%', padding: '0 2px',
        whiteSpace: 'nowrap', overflow: 'hidden',
        textOverflow: 'ellipsis'
      }}>
        {fileBadge(path)}
      </span>
    </div>
  )
}

// One stored file at thumbnail size: the image when the browser
// draws it, else the tile. The tile is also the onError fallback —
// a corrupt file, a deleted one, a PDF named .png — so the
// browser's broken-image icon never shows. The failed URL is local
// state, compared against the URL built this render: a token
// rotation rebuilds the URL and the file is retried. With `label`
// the tile is followed by the file's name, as text — the
// single-image widget, which has no label of its own. The caller
// lays the two out.
//
// With `fit` — a Markdown image block's picture — the image is
// never cropped or distorted: SIZE is its width, its height
// follows its own proportions, and it never exceeds the column.
// The tile then stays a square, at the smaller of SIZE and 80px.
export function FileThumb({ type, path, size, alt, label, fit }: {
  type: string, path: string, size: number, alt: string,
  label?: boolean, fit?: boolean
}) {
  const src = fileUrl(type, path)
  const [failedSrc, setFailedSrc] = useState<string | null>(null)
  return isBrowserImage(path) && failedSrc !== src ? (
    <img
      src={src}
      alt={alt}
      onError={() => setFailedSrc(src)}
      style={fit
        ? {
            width: `${size}px`, maxWidth: '100%',
            height: 'auto', display: 'block'
          }
        : {
            width: `${size}px`, height: `${size}px`,
            objectFit: 'cover', display: 'block'
          }}
    />
  ) : (
    <>
      {/* The name follows as text, so the tile is decorative. */}
      <FileTile path={path} size={fit ? Math.min(size, 80) : size}
        alt={label ? undefined : alt} />
      {label && (
        <span style={{ overflowWrap: 'anywhere' }}>
          {basename(path)}
        </span>
      )}
    </>
  )
}

// Live preview for a newly picked File on an upload form: draws an
// object URL when the browser can render the file as an image, else
// falls back to FileTile. Revokes the object URL on change/unmount.
export function LocalFileThumb({
  file, size = 60
}: {
  file: File
  size?: number
}) {
  const [objectUrl, setObjectUrl] = useState<string | null>(null)
  const [failed, setFailed] = useState(false)

  useEffect(() => {
    setFailed(false)
    if (!isBrowserImage(file.name)) {
      setObjectUrl(null)
      return
    }
    const url = URL.createObjectURL(file)
    setObjectUrl(url)
    return () => URL.revokeObjectURL(url)
  }, [file])

  if (objectUrl && !failed) {
    return (
      <img
        src={objectUrl}
        alt={file.name}
        onError={() => setFailed(true)}
        style={{
          width: `${size}px`, height: `${size}px`,
          objectFit: 'cover', display: 'block', flexShrink: 0
        }}
      />
    )
  }
  return <FileTile path={file.name} size={size} alt={file.name} />
}

export function ImageModal({
  type, paths, index, onClose, onNavigate, captions
}: {
  type: string
  paths: string[]
  index: number
  onClose: () => void
  onNavigate: (index: number) => void
  // The record's "<field>-captions" sibling: {name, caption}
  // pairs. An authored caption for the current path replaces the
  // path in the strip; absent → the path (the shipped slice).
  captions?: ImageCaption[]
}) {
  // Live values through refs (the fetchListRef pattern): the
  // keyboard handler must not close over `paths` or `index` —
  // a same-length array swap would not re-subscribe, and the
  // handler would navigate the array from when the lightbox
  // opened. Reading both at event time closes that class.
  const pathsRef = useRef(paths)
  const indexRef = useRef(index)
  pathsRef.current = paths
  indexRef.current = index
  // URLs whose <img> failed to load in this lightbox. Keyed by the
  // built URL, so a token rotation rebuilds it and the file is
  // retried. Gone when the lightbox unmounts. Paging away and back
  // does not retry: the URL is already in here.
  const [failed, setFailed] = useState<string[]>([])

  // Shrink guard: modalIndex outlives a refetch, so `paths`
  // can shrink under an open modal (delete, filter, the
  // post-action fetchList). Clamp instead of letting
  // paths[index] go undefined and throw in the render below.
  if (!paths || paths.length === 0) return null
  const i = Math.min(index, paths.length - 1)
  // Render-time fileUrl: an open lightbox must rebuild its URL
  // (and Download / Open-in-new-tab hrefs) when the access
  // token rotates mid-session — a pre-baked src would hold the
  // dead token for the life of this open.
  const currentPath = paths[i]
  // An authored caption wins; the full stored path is the
  // fallback. filename stays the basename for download.
  const authored = captionFor(captions, currentPath)
  const current = {
    src: fileUrl(type, currentPath),
    filename: basename(currentPath),
    caption: authored || currentPath,
    alt: authored || basename(currentPath)
  }
  // A file the browser cannot draw — by its extension, or because
  // the load failed — renders as a file card.
  const asFile =
    !isBrowserImage(currentPath) || failed.includes(current.src)

  useEffect(() => {
    const handler = (e: KeyboardEvent) => {
      if (e.key === 'Escape') {
        onClose()
        return
      }
      const n = pathsRef.current.length
      if (n === 0) return
      const cur = Math.min(indexRef.current, n - 1)
      if (e.key === 'ArrowLeft')
        onNavigate((cur - 1 + n) % n)
      else if (e.key === 'ArrowRight')
        onNavigate((cur + 1) % n)
    }
    window.addEventListener('keydown', handler)
    return () => window.removeEventListener(
      'keydown', handler
    )
  }, [onNavigate, onClose])

  return (
    <div
      onClick={onClose}
      style={{
        position: 'fixed',
        inset: 0,
        background: 'var(--overlay-bg)',
        display: 'flex',
        flexDirection: 'column',
        alignItems: 'center',
        justifyContent: 'center',
        zIndex: 1000,
        cursor: 'pointer'
      }}
    >
      {/* Pinned near the top of the overlay so its position is
          independent of the image height. */}
      <div style={{
        position: 'absolute',
        top: '1rem',
        left: '50%',
        transform: 'translateX(-50%)',
        display: 'flex',
        gap: '1rem',
        alignItems: 'center',
        cursor: 'default'
      }}>
        {paths.length > 1 && (
          <button
            type="button"
            onClick={e => {
              e.stopPropagation()
              onNavigate(
                (i - 1 + paths.length) % paths.length
              )
            }}
          >
            ‹ Prev
          </button>
        )}
        <span style={{ color: 'var(--muted)', fontSize: '0.85rem' }}>
          {i + 1} / {paths.length}
        </span>
        {paths.length > 1 && (
          <>
            <button
              type="button"
              onClick={e => {
                e.stopPropagation()
                onNavigate((i + 1) % paths.length)
              }}
            >
              Next ›
            </button>
            <span style={{ width: '1rem' }} />
          </>
        )}
        <a
          href={current.src}
          download={current.filename}
          onClick={e => e.stopPropagation()}
          style={modalLinkStyle}
        >
          Download
        </a>
        <a
          href={current.src}
          target="_blank"
          rel="noopener noreferrer"
          onClick={e => e.stopPropagation()}
          style={modalLinkStyle}
        >
          Open in new tab
        </a>
        <button type="button" onClick={onClose}>Close</button>
      </div>
      {/* Caption strip: the authored caption when the record has
          one for this path, else the image's full stored path (the
          disambiguator for same-named files). `filename` stays the
          basename for download; `alt` follows the caption. */}
      {current.caption && (
        <div
          onClick={e => e.stopPropagation()}
          style={{
            marginTop: '0.5rem',
            color: 'var(--muted)',
            fontSize: '0.9rem',
            cursor: 'default',
            textAlign: 'center',
            maxWidth: '90vw',
            overflowWrap: 'anywhere'
          }}
        >
          {current.caption}
        </div>
      )}
      {asFile ? (
        <div
          onClick={e => e.stopPropagation()}
          style={{
            display: 'flex', flexDirection: 'column',
            alignItems: 'center', gap: '0.75rem',
            maxWidth: '90vw', cursor: 'default'
          }}
        >
          <FileTile path={currentPath} size={120} />
          <div style={{
            textAlign: 'center', overflowWrap: 'anywhere'
          }}>
            {current.filename}
          </div>
          <a href={current.src} download={current.filename}
            style={cardButtonStyle}>
            Download
          </a>
        </div>
      ) : (
        <img
          src={current.src}
          alt={current.alt}
          onClick={e => e.stopPropagation()}
          onError={() => setFailed(f =>
            f.includes(current.src) ? f : [...f, current.src])}
          style={{
            maxWidth: '90vw',
            maxHeight: '80vh',
            objectFit: 'contain',
            cursor: 'default'
          }}
        />
      )}
    </div>
  )
}

export const modalLinkStyle: React.CSSProperties = {
  color: 'var(--link)',
  textDecoration: 'underline',
  cursor: 'pointer'
}

export const cardButtonStyle: React.CSSProperties = {
  color: 'var(--fg)',
  background: 'var(--button-bg)',
  border: '1px solid var(--border)',
  borderRadius: '4px',
  padding: '0.35rem 0.9rem',
  textDecoration: 'none'
}

export function ThumbnailGrid({
  type, paths, size, max, cover, captions
}: {
  type: string
  paths: string[]
  size?: number
  // The record's "<field>-captions" sibling, handed to the lightbox.
  // Thumbnail labels and thumbnail alt stay the basename.
  captions?: ImageCaption[]
  // Render at most `max` thumbnails; the lightbox still pages
  // through the full `paths` list. Without `cover` the shown
  // thumbnails are a prefix slice, so a thumbnail's map index is
  // its lightbox index; with `cover` the lightbox opens at
  // `start + i` (see `shown` below).
  max?: number
  // With `cover`, the one shown path is the first image of the
  // list (firstImageIndex), or the first path when the list holds
  // no image. The skip is by extension: a path whose extension
  // says image and that then fails to load still takes the cover.
  cover?: boolean
}) {
  const [modalIndex, setModalIndex] = useState<number | null>(
    null
  )
  const thumbSize = size || 80

  if (!paths || paths.length === 0)
    return <span style={{ color: 'var(--muted-2)' }}>—</span>

  // The lightbox pages through the full `paths` list, and each
  // thumbnail opens on its own index. It builds its own URLs at
  // render time — no pre-baked array here. What is shown: with
  // `cover`, one path — the first image, so a README beside the
  // screenshots never takes the cover shot's place; the first path
  // when the list holds no image. Else a prefix of `paths`, at most
  // `max`.
  const start = cover ? firstImageIndex(paths) : 0
  const count = cover ? 1 : max != null ? max : paths.length
  const shown = paths.slice(start, start + count)

  return (
    <>
      <div style={{
        display: 'flex',
        flexWrap: 'wrap',
        gap: '0.5rem'
      }}>
        {shown.map((p, i) => {
          const name = basename(p)
          const at = start + i
          return (
            <div
              key={p}
              data-no-row-click=""
              onClick={() => setModalIndex(at)}
              style={{
                cursor: 'pointer',
                textAlign: 'center',
                width: `${thumbSize}px`
              }}
            >
              <FileThumb type={type} path={p} size={thumbSize}
                alt={name} />
              <div style={{
                fontSize: '0.7rem',
                overflow: 'hidden',
                textOverflow: 'ellipsis',
                whiteSpace: 'nowrap'
              }}>
                {name}
              </div>
            </div>
          )
        })}
      </div>
      {modalIndex !== null && (
        // Inline arrows again: identity churn is load-bearing
        // against memoization (see ImagePreview's call site).
        <ImageModal
          type={type}
          paths={paths}
          index={modalIndex}
          captions={captions}
          onClose={() => setModalIndex(null)}
          onNavigate={setModalIndex}
        />
      )}
    </>
  )
}
// One image block of a Markdown body (item "Image widgets in
// markdown"): the pictures a recognised `image` / `image-list`
// fence names (markdownImageBlock.ts), each at the block's width
// — the width on the opening line, else the widget's size
// (IMAGE_BLOCK_DEFAULT_WIDTH) — as one <figure className=
// "md-picture">. The caption is written in the block: it sits
// under the picture and is the alt, and without one the alt is
// the file name and nothing sits under it. The image row's stored
// caption is never looked up.
//
// An unlinked picture is a <button type="button"> that opens the
// existing lightbox on itself; an image-list's lightbox pages
// through the block's pictures with the arrows and the keys. A
// button, not the widgets' clickable div, so the keyboard reaches
// it and a region row's click handler stands down for it
// (INTERACTIVE_SELECTOR in App.tsx names a and button). A
// picture with a link is an anchor that opens in a new tab — the
// app's rule for every Markdown link — and not a lightbox
// trigger; a link the URL policy drops leaves the picture
// unlinked — react-markdown's defaultUrlTransform, with the public
// pages' tel: arm before it (telLinkUrl), as for every Markdown
// link. The lightbox takes the captions in its wire shape,
// {name, caption} pairs matched by exact stored path, so its strip
// shows the block's caption and, without one, the path.
//
// The bytes come through /api/file (fileUrl): the block behaves
// like the widgets, not like an inline image, so a signed-in
// reader sees any image they may read, a private one included.
// The keys are indices: a list may repeat a path.
export function MarkdownImageBlock({ block }: { block: PictureBlock }) {
  const width = block.width ?? IMAGE_BLOCK_DEFAULT_WIDTH[block.kind]
  const pictures = block.pictures
  const type = pictures[0].type
  const paths = pictures.map(picture => picture.path)
  const captions: ImageCaption[] = pictures
    .filter((picture): picture is ImageBlockPicture & {
      caption: string } => picture.caption !== null)
    .map(picture => ({ name: picture.path, caption: picture.caption }))
  const [open, setOpen] = useState<number | null>(null)

  const figures = pictures.map((picture, index) => {
    const href = picture.link === null
      ? '' : telLinkUrl(picture.link) ?? defaultUrlTransform(picture.link)
    const thumb = (
      <FileThumb type={type} path={picture.path} size={width} fit
        alt={picture.caption ?? picture.name} />
    )
    return (
      <figure key={index} className="md-picture" style={{ width }}>
        {href
          ? (
            <a href={href} target="_blank"
              rel="noopener noreferrer">
              {thumb}
            </a>
          ) : (
            <button type="button" className="md-picture-open"
              onClick={() => setOpen(index)}>
              {thumb}
            </button>
          )}
        {picture.caption !== null && (
          <figcaption>{picture.caption}</figcaption>
        )}
      </figure>
    )
  })

  return (
    <>
      {block.kind === 'image-list' ? (
        <div className="md-image-list">{figures}</div>
      ) : figures}
      {open !== null && (
        // Inline arrows again: identity churn is load-bearing
        // against memoization (see ImagePreview's call site).
        <ImageModal
          type={type}
          paths={paths}
          index={open}
          captions={captions}
          onClose={() => setOpen(null)}
          onNavigate={setOpen}
        />
      )}
    </>
  )
}

// One video block of a Markdown body (item "Markdown fenced video"):
// the one entry a recognised `video` fence names (markdownImageBlock.ts)
// as <figure className="md-video"> holding a native <video controls> —
// the caption under it, and a link in the caption row, never around
// the player: an anchor around <video controls> would make every
// click on a playback control a navigation. So there is no lightbox
// and no button wrapper either — a <button> may not hold interactive
// content such as <video controls>. A width from the fence is the
// figure's and the player's width, an upper bound (max-width 100%,
// height auto: the player keeps the film's proportions and shrinks to
// the column); with none the player takes its own width up to the
// column — the picture blocks' defaults are thumbnail sizes and do not
// apply. The aria-label is the caption, else the file name.
//
// The caption row is videoCaptionRow's: the caption as plain text, or
// — with a link the public pages' URL policy keeps — an anchor that
// opens in a new tab, the app's rule for every Markdown link wherever
// the href points. One rule decides the link on both surfaces; the
// app's other Markdown links keep react-markdown's, a tel: number
// aside (telLinkUrl).
//
// The bytes come through /api/file (fileUrl), as every block's do, so
// they serve by the signed-in reader's permission. The URL embeds the
// access token and fileUrl rebuilds it on every render, as the
// widgets' do; but a <video> whose src attribute changes runs the
// HTML media load algorithm, which stops playback and returns to the
// start. So the player's src is held in state from its first render:
// a token rotation leaves a playing player alone. The retry the
// widgets get on a rotation is kept for a player that has nothing to
// lose — onError swaps the render-time URL in when it differs from
// the held one, and otherwise gives up (the tile); a later re-render
// that finds it given up and the URL rebuilt swaps that in and tries
// again.
//
// The fallback — a file whose extension a browser does not play, a
// picture named by a `video` fence included, or a player that failed
// — is the tile itself with the file's name, the two elements of
// FileThumb's tile branch, at the size FileThumb's `fit` gives a
// tile. Not FileThumb: it draws an <img> for a file the browser
// draws by its extension, so a .png would be a small picture here
// where the public pages draw the file card.
export function MarkdownVideoBlock({ block }: { block: VideoBlock }) {
  const picture = block.pictures[0]
  const width = block.width
  const built = fileUrl(picture.type, picture.path)
  const [src, setSrc] = useState(built)
  const [failed, setFailed] = useState(false)
  // Given up, and the token has rotated since: retry with the URL
  // built this render.
  if (failed && src !== built) {
    setSrc(built)
    setFailed(false)
  }
  const { text: label, href } = videoCaptionRow(picture)
  const captionRow = href
    ? (
      <figcaption>
        <a href={href} target="_blank" rel="noopener noreferrer">
          {label}
        </a>
      </figcaption>
    )
    : picture.caption !== null
      ? <figcaption>{picture.caption}</figcaption>
      : null
  const figureStyle = width != null ? { width } : undefined

  if (!isBrowserVideo(picture.path) || failed) {
    return (
      <figure className="md-video" style={figureStyle}>
        {/* The name follows as text, so the tile is decorative. */}
        <FileTile path={picture.path} size={Math.min(width ?? 80, 80)} />
        <span style={{ overflowWrap: 'anywhere' }}>
          {picture.name}
        </span>
        {captionRow}
      </figure>
    )
  }
  return (
    <figure className="md-video" style={figureStyle}>
      <video
        src={src}
        controls
        preload="metadata"
        playsInline
        width={width ?? undefined}
        aria-label={label}
        onError={() => {
          if (built !== src) setSrc(built)
          else setFailed(true)
        }}
        style={{
          width: width != null ? `${width}px` : undefined,
          maxWidth: '100%',
          height: 'auto',
          display: 'block'
        }}
      />
      {captionRow}
    </figure>
  )
}
