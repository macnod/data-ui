import { useLayoutEffect, useRef } from 'react'
import { attachCodeListing } from '../../lisp/public-code.js'

// React owns the shell. The shared module owns the children of <code>
// and the status span, so a render with unchanged source leaves the
// highlighting, selection and copy feedback alone.
export function CodeListing({ source }: { source: string }) {
  const heading = useRef<HTMLDivElement>(null)
  const code = useRef<HTMLElement>(null)

  useLayoutEffect(() => {
    if (!heading.current || !code.current) return
    code.current.textContent = source
    return attachCodeListing(heading.current, code.current)
  }, [source])

  return (
    <div className="code-listing">
      <div className="code-actions" ref={heading}>
        <span role="status" />
        <button type="button">Copy Code</button>
      </div>
      <pre><code ref={code} /></pre>
    </div>
  )
}
