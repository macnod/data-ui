// Inlined and hash-pinned by public-pages.lisp. Source stays text throughout,
// even when a string or comment in the listing contains HTML.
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

function enableCopy(heading, code, source) {
  const button = heading.querySelector('button')
  const status = heading.querySelector('[role=status]')
  let reset
  button.addEventListener('click', async () => {
    clearTimeout(reset)
    try {
      await navigator.clipboard.writeText(source)
      status.textContent = 'Copied'
    } catch {
      // Clipboard permission denied, or a plain HTTP development site.
      const selection = window.getSelection()
      selection?.selectAllChildren(code)
      status.textContent = selection && !selection.isCollapsed
        ? 'Code selected. Use Copy.' : 'Select the code to copy it.'
    }
    reset = setTimeout(() => { status.textContent = '' }, 3000)
  })
  button.hidden = false
}

for (const field of document.querySelectorAll('dl.fields > dd.listing')) {
  const code = field.querySelector('pre > code')
  const source = code.textContent
  enableCopy(field.previousElementSibling, code, source)
  highlight(code, source)
}
