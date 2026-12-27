// Inlined and hash-pinned by public-pages.lisp, imported by CodeListing.tsx.
// Source stays text throughout, even for HTML inside a string or comment.
// An unfinished string can run to the end of a draft. Only a complete
// quoted string can be a JSON key (a colon inside a string is not a key).
const quoted = /"(?:[^"\\]|\\[\s\S])*/.source
const stringToken = `(?<string>${quoted}"?)`
const lisp = new RegExp([
  /(?<comment>;[^\r\n]*)/.source,
  stringToken,
  /(?<keyword>:[\w-]+|\b(?:defun|defvar|defparameter|let|lambda|if)\b)/.source,
  /(?<literal>\b(?:t|nil)\b|-?\b\d+(?:\.\d+)?\b)/.source
].join('|'), 'gi')
const json = new RegExp([
  `(?<keyword>${quoted}")(?=\\s*:)`,
  stringToken,
  /(?<literal>true|false|null|-?\d+(?:\.\d+)?(?:[eE][+-]?\d+)?)/.source
].join('|'), 'g')

function highlight(code, source) {
  // Recognize Lisp (including quoted Data UI models) and JSON. Keep other
  // text and listings larger than the model size limit plain and copyable.
  if (source.length > 262144) return
  const text = source.trimStart()
  let tokens
  if (/^(?:;|'?\s*\()/.test(text)) tokens = lisp
  else if (text.startsWith('{') || text.startsWith('[')) tokens = json
  else return

  const result = document.createDocumentFragment()
  let start = 0
  for (const match of source.matchAll(tokens)) {
    if (start < match.index) result.append(source.slice(start, match.index))
    const span = document.createElement('span')
    span.className = Object.keys(match.groups).find(k => match.groups[k])
    span.textContent = match[0]
    result.append(span)
    start = match.index + match[0].length
  }
  result.append(source.slice(start))
  code.replaceChildren(result)
}

/**
 * Snapshot the original text before decorating it. React can reuse both
 * elements for a different record while a clipboard write is pending.
 * @param {Element} heading
 * @param {HTMLElement} code
 */
export function attachCodeListing(heading, code) {
  const source = code.textContent
  const button = heading.querySelector('button')
  const status = heading.querySelector('[role=status]')
  let reset
  let attempt = 0
  async function copy() {
    const mine = ++attempt
    clearTimeout(reset)
    try {
      await navigator.clipboard.writeText(source)
      if (mine !== attempt) return
      status.textContent = 'Copied'
    } catch {
      // Clipboard permission denied, or a plain HTTP development site.
      if (mine !== attempt) return
      const selection = window.getSelection()
      selection?.selectAllChildren(code)
      status.textContent = selection && !selection.isCollapsed
        ? 'Code selected. Use Copy.' : 'Select the code to copy it.'
    }
    reset = setTimeout(() => { status.textContent = '' }, 3000)
  }
  button.addEventListener('click', copy)
  button.hidden = false
  highlight(code, source)
  return () => {
    attempt++
    clearTimeout(reset)
    button.removeEventListener('click', copy)
    status.textContent = ''
  }
}

// Only /p/ has server-rendered listings at module load.
if (typeof document !== 'undefined') {
  for (const field of document.querySelectorAll('dl.fields > dd.listing')) {
    attachCodeListing(field.previousElementSibling,
      field.querySelector('pre > code'))
  }
}
