import { slotHtmlWithSources } from './stylingHtml'
import { apiFileUrl } from './ImageWidgets'
import { DUI_CLASS } from './dui'

// The one sink a sanitized HTML field mounts through — the `:html`
// widget on the View form and the page body. The server has already
// reduced the value to the fragment grammar (lisp/html-field.lisp:
// no script, style, form control, id, event handler or off-site
// media; lp- classes only) and sends that canonical copy on every
// read, so what arrives here is not a draft. The only change made
// here is the styling slots' own: on a site with guest login off
// /p/files/ answers nothing, so each <img> and <video> source goes
// through apiFileUrl — the private file mapper — at render time;
// the token lives in the URL for this render and is never stored.
//
// The third of the app's three dangerouslySetInnerHTML sinks, beside
// AppTitle's banner and AppFooter's footer slot: do not route any
// other string through this component.
export function HtmlFragment({ html, privateSite }: {
  html: string
  privateSite: boolean
}) {
  const source = slotHtmlWithSources(html, privateSite ? apiFileUrl : null)
  return (
    <div className={`${DUI_CLASS.html} html-fragment`}
      dangerouslySetInnerHTML={{ __html: source }} />
  )
}
