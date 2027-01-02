import { useEffect, useLayoutEffect, useRef, useState, Fragment }
  from 'react'
import { apiFetch, setTokens, clearTokens,
         onAuthFailure, onTokenRefreshed, restoreSession }
  from './api'
import StarRating from './StarRating'
import CheckboxList from './CheckboxList'
import ChipPicker from './ChipPicker'
import ColumnsPicker from './ColumnsPicker'
import { chipClickAction, refNavTarget, lookupKey,
         m2mViewNav, parseValueIdResult,
         suppressChipClick } from './chipNav'
import type { ChipClick } from './chipNav'
import { columnsStorageKey, deleteColumnStorageKey,
         defaultHiddenColumns, effectiveHiddenColumns,
         visibleListFields, supportsColumnVisibility } from './columns'
import { rowLabel } from './rowLabel'
import FilePath from './FilePath'
import SearchSelect from './SearchSelect'
import DateTimePicker from './DateTimePicker'
import DateRangePicker from './DateRangePicker'
import {
  dateFilterStatesEqual, dateRangeChipText, dateRangeFilterRows
} from './dateTime'
import type { DateFilterState } from './dateTime'
import {
  formatTimestamp, getTimestampFormat, setTimestampFormat,
  onTimestampFormatChange
} from './dateTime'
import { createSettingsReader } from './settingsRead'
import LinkIcon from './LinkIcon'
import { CopyUrlButton, LinkWidget } from './LinkWidget'
import { parseHash, parseQueryString, canonicalize,
         buildUrlState, urlStatesEqual, writeUrl,
         serializeUrlState, hashFor, viewQueryOf, parseScope,
         scopeToParam, SCOPE_NONE } from './urlState'
import type { RecordMode, ScopeState, UrlState } from './urlState'
import { SavedViewsRow, SaveViewControl } from './SavedViewsBar'
import { viewFromRecord, viewsForType, planSave } from './savedViews'
import type { SavedView } from './savedViews'
import { hashPermalink, bestLinkUrl, hasPublicUrl,
         linkLabel } from './publicLink'
import { slotFromInfo, headingStyleFromInfo, slotHtmlWithSources }
  from './stylingHtml'
import { faviconFromPublicInfo, applyFavicon } from './favicon'
import { CodeListing } from './CodeListing'
import { Markdown } from './Markdown'
import { MarkdownWithToc } from './MarkdownWithToc'
import { fieldCaptions } from './imageCaptions'
import type { ImageCaption } from './imageCaptions'
import { ImagePreview, LocalFileThumb, ThumbnailGrid, apiFileUrl }
  from './ImageWidgets'
import { publicFileUrl } from './filePublicUrl'
import { PageDescription } from './PageDescription'
import { PagePublicLink } from './PagePublicLink'
import { FieldHelp } from './FieldHelp'
import { firstTextFieldControl } from './formFocus'
import { actionOutcome } from './actionOutcome'
import { submitOutcome } from './submitOutcome'
import { seedRoles } from './formRoles'
import { labelHidden } from './hideLabel'
import { isHomeTab, landingType, type TabType } from './typeTabs'
import type { FieldForm } from './hideLabel'
import { composeReply, normalizeRoles, lastOffset,
         regionFilePayload, insertOutcome, separateQuotes,
         regionHopViewMode, regionHopsAllowed }
  from './region'
import type { InsertOutcome } from './region'
import { DUI_ATTR, DUI_CLASS, DUI_CONTROL, DUI_FORM, DUI_SORT }
  from './dui'
import { appContext, applyAppContext, clearAppContext } from './appContext'
import type { AttrMap } from './appContext'
import { applySiteStylesheet, readNostyle, removeSiteStylesheet }
  from './siteStylesheet'
import { htmlFieldBlock, htmlFieldText } from './htmlField'
import { HtmlFragment } from './HtmlFragment'

// Apply CSS-relevant settings values to the document.
// Currently only dark-mode (boolean → toggle .dark class on body).
// Future fields just add one line each here.
function applyCssVariables(vars: Record<string, unknown>) {
  const body = document.body
  if (vars['dark-mode']) {
    body.classList.add('dark')
    body.setAttribute(DUI_ATTR.theme, 'dark')
  } else {
    body.classList.remove('dark')
    body.setAttribute(DUI_ATTR.theme, 'light')
  }
}

// Fetch the caller's settings and apply them. settingsRead owns the
// ordering — the latest read lands, and logout / auth failure
// invalidate the reader — so a late reply can neither overwrite a
// newer saved setting nor undo their reset. The apply callback is the
// one place the settings land: the dark-mode class, and the user's
// Timestamp Format (dateTime.ts module state). {}, a caller with no
// readable settings row, applies the defaults.
const settingsReader = createSettingsReader(
  async () => {
    const res = await apiFetch('/api/css-variables')
    if (!res.ok) return null
    const json = await res.json()
    return json?.result ?? null
  },
  result => {
    applyCssVariables(result)
    setTimestampFormat(result['timestamp-format'])
  })

function fetchAndApplyCssVariables() {
  // Non-fatal — the default light theme and the default Timestamp
  // Format stay: a failed read applies nothing.
  settingsReader.read()
}

// Extract the backend's error message from a failed response, falling back
// to a generic message if the body can't be parsed.
async function errorMessage(res: Response, fallback: string): Promise<string> {
  try {
    const body = await res.json()
    if (body?.error) return body.error
  } catch {
    /* keep fallback */
  }
  return fallback
}

interface Field {
  label: string
  'widget': string
  'open-label'?: string
  path?: boolean
  table?: string
  precision?: number
  'read-only'?: boolean
  // :hide-label wire value (fe-fields passes :ui through verbatim;
  // only t and nil are JSON-boolean keys). true is the legacy
  // hide-everywhere spelling; 'add' / 'update' / 'view' hide the
  // label on that form alone; 'everywhere' hides on every form. An
  // explicit nil is false and an omitted key is absent — both shown.
  // labelHidden (hideLabel.ts) is the one reader and tolerates any
  // stale value; this union is the declared contract.
  'hide-label'?: boolean | 'add' | 'update' | 'view' | 'everywhere'
  // :help wire value (fe-fields passes :ui through verbatim):
  // markdown string; absent / empty / non-string render nothing.
  help?: string
  // :hidden-by-default wire value (fe-fields passes :ui through
  // verbatim): a list-column default; the Add / Edit / View forms
  // ignore it.
  'hidden-by-default'?: boolean
  sortable?: boolean
  searchable?: boolean
  // :not-null wire value (fe-fields): JSON boolean via the
  // registered boolean key (true only when the field declares
  // :not-null t). search-select gates its clear ✕ on this, and
  // the date-time panel its Clear button.
  'not-null'?: boolean
  // :identity wire value (fe-fields): JSON boolean via the
  // registered boolean key (true only when the field declares
  // :identity t — the model's own human-meaningful identifier
  // marker). rowLabel's first rung names rows with it; emitted
  // on every form field entry of every form, never absent,
  // never [] (registered boolean).
  identity?: boolean
  // :timestamp wire value (fe-fields): a JSON boolean on every form
  // field entry of every form — an explicit :true / :false, never
  // absent and never [] — true where the field's value is a timestamp
  // cell, typed by timestamp-field-p: an own :type :timestamp column,
  // an injected timestamp a form names, a :target field or
  // :join-table list displaying a timestamp column, or a rollup's
  // :timestamp measure. The frontend's cue to render the value in the
  // user's Timestamp Format where it is only read — cellText, the
  // read-only branches and the chip labels format on === true alone.
  // Inputs, form state, filters and lookups keep the wire shape.
  timestamp?: boolean
  // :directory-type wire value (:widget :file-path, or :widget :image
  // on a :path t leaf field): the type whose rows fill the folder
  // select. Keyword → downcased string (plist-to-json), e.g.
  // "directories".
  'directory-type'?: string
  // :filter-with wire value: "boolean", "reference" or "date" (bare
  // sugar) or the kind/default plist form {"kind":"boolean","default":true}
  // (the reference and date kinds have no default). The reference picker emits
  // one target-keyed :in row per field — [target-type, target
  // identity column, "in", values] — union within the field.
  'filter-with'?: string | { kind?: string, 'default'?: boolean }
  // :column wire value (fe-fields, :target fields only): the target
  // type's identity display column, the second element of the
  // reference chip picker's :in row. Never a bare nil (plist-to-json
  // would emit []).
  column?: string
  // :record-lookup wire value (fe-fields, :join-table fields
  // only): the /api/value-id call resolving one chip value
  // to its target row — type = the joined target type,
  // field = the target-side column the chip displays.
  // Absent on every other field (never a bare nil —
  // plist-to-json emits []).
  'record-lookup'?: { type?: string, field?: string }
  // :enabled-when wire value (button-only, dual-consumed): AND-
  // composed [field, op, literal] rows. Keywords serialize as
  // downcased strings (plist-to-json), so ops arrive as "ne" etc.
  // Absent key means enabled.
  'enabled-when'?: [string, string, any][]
  // :target wire value (fe-fields, singular-target fields only):
  // the field's actual :target type key, downcased string. The
  // View-form FK link gate — emitted on suppressed shapes too
  // (the sibling id's absence withholds the link, not this key).
  target?: string
  // :caption wire value (:widget :image / :image-list only): the
  // field key whose text column captions the image. Keyword →
  // downcased string (plist-to-json), e.g. "cover-caption". Gates
  // reading the record's "<field>-captions" sibling — the
  // {name, caption} pairs the lightbox looks its path up in.
  caption?: string
}

// What a region field's render needs beyond the field itself:
// the add-form (the file-path / editable image-path branch's sibling
// :widget :file lookup), the field's allowed-values palette, the
// panel values (the sibling file's File object), the panel's value
// setter, and the password-confirm state (Region-owned, parallel to
// the values).
interface RegionFieldCtx {
  form: Record<string, Field>
  allowed: string[]
  values: Record<string, any>
  onChange: (key: string, v: any) => void
  pwConfirm: Record<string, string>
  onConfirmChange: (key: string, v: string) => void
}

// Locate the sibling :widget :file field's File object (if picked)
// and its basename for a :file-path or leaf :path t :image field.
// At most one file field exists today (submitForm's find makes the
// same assumption).
function findSiblingFile(
  form: Record<string, Field>,
  values: Record<string, any>
): { file: File | null, suggested: string } {
  const fileFieldKey = formFieldKeys(form)
    .find(k => form[k]?.['widget'] === 'file')
  const raw = fileFieldKey ? values[fileFieldKey] : null
  const file = raw instanceof File ? raw : null
  // File.name is a basename per spec; strip any path anyway
  // (defenses for browsers that include one).
  const suggested = file
    ? file.name.split('/').pop() || file.name
    : ''
  return { file, suggested }
}

// The Add/Reply panel's field renderer — the region's single
// dispatch, in widget parity with the main Add form (plan 03's v1
// alphabet widened by "Child region widget parity"). Every
// widget fe-fields can emit on an add-form has a branch here:
// hidden (nothing), read-only, markdown/textarea, select,
// search-select, checkbox, checkbox-list, code, file, file-path
// (and editable :path t :image), password-new (with its confirm
// companion), and password-read; stars, date-time (a string on both
// sides, like textbox), heading (a textbox — the widget is a
// headline on the view surfaces alone) and textbox/default fall
// back to renderFormField. The branches live here and not in
// renderFormField because the panel's onChange carries JSON values —
// null from a search-select clear, a checkbox boolean, a
// checkbox-list array, a File object — while renderFormField's is
// (v: string) => void, the string-only boundary the main form's
// inline map also works around. Each branch mirrors its main-form
// twin's markup and semantics. Non-path image and every image-list
// arrive :read-only t (compiler-injected) and take the read-only
// branch (plain text there — no isViewForm, so a heading field on a
// read-only panel row is no headline), and buttons never ride an
// add-form — so anything else reaching the fallback is vocabulary
// drift: *widgets* is untouched and the fallback logs and says so.
function renderRegionField(
  fieldKey: string, field: Field, ctx: RegionFieldCtx
): React.ReactNode {
  const { form, allowed, values, pwConfirm, onConfirmChange } = ctx
  const value = values[fieldKey]
  // The panel's value setter, bound to this field.
  const onChange = (v: any) => ctx.onChange(fieldKey, v)
  const widget = field['widget'] || ''
  if (widget === 'hidden') return null
  if (field['read-only'] === true) {
    return renderReadOnlyField(field, value)
  }
  if (widget === 'markdown' || widget === 'textarea') {
    return (
      <textarea
        value={value || ''}
        onChange={e => onChange(e.target.value)}
        rows={8}
        style={{ width: '100%', resize: 'vertical' }}
      />
    )
  }
  if (widget === 'code') {
    return (
      <textarea
        value={value || ''}
        onChange={e => onChange(e.target.value)}
        rows={12}
        style={{
          width: '100%',
          resize: 'vertical',
          fontFamily: 'monospace',
          fontSize: '0.95em'
        }}
      />
    )
  }
  if (widget === 'select') {
    // Relation and static options both arrive on the allowed
    // palette (be-list's allowed-values carries :options too).
    return (
      <select
        value={typeof value === 'string' || typeof value === 'number'
          ? String(value) : ''}
        onChange={e => onChange(e.target.value)}
      >
        <option value="" disabled>Select...</option>
        {allowed.map((val: string) => (
          <option key={val} value={val}>{val}</option>
        ))}
      </select>
    )
  }
  if (widget === 'search-select') {
    // ✕ (clear to null) only on a nullable field — the wire
    // :not-null flag; absent means clearable. null rides the
    // panel's onChange (never the string-only fallback).
    return (
      <SearchSelect
        options={allowed}
        value={value ?? null}
        clearable={field['not-null'] !== true}
        onChange={onChange}
      />
    )
  }
  if (widget === 'checkbox') {
    // Strict: a NULL boolean (null, or [] from an older backend)
    // is unchecked, matching the main form, the list cell, and
    // View mode.
    const checked = value === true || value === 'true'
    return (
      <input
        type="checkbox"
        checked={checked}
        onChange={e => onChange(e.target.checked)}
      />
    )
  }
  if (widget === 'checkbox-list') {
    const selected: string[] = Array.isArray(value) ? value : []
    return (
      <CheckboxList
        options={allowed}
        selected={selected}
        onToggle={(val, checked) => {
          const next = checked
            ? [...selected, val]
            : selected.filter(v => v !== val)
          onChange(next)
        }}
      />
    )
  }
  if (widget === 'file') {
    // Stores the File object in the panel values; submitPanel's
    // two-phase branch lifts it out (regionFilePayload) and
    // sends it through /api/upload.
    return (
      <input
        type="file"
        onChange={e => onChange(e.target.files?.[0] || null)}
      />
    )
  }
  if (widget === 'file-path'
      || (widget === 'image' && field.path === true)) {
    // The suggested filename (and live preview file for :image)
    // comes from the sibling :widget :file field's File object —
    // the same helper the main form uses.
    const { file: siblingFile, suggested } =
      findSiblingFile(form, values)
    const picker = (
      <FilePath
        directoryType={field['directory-type'] || ''}
        value={typeof value === 'string' ? value : ''}
        onChange={onChange}
        suggestedName={suggested}
      />
    )
    if (widget === 'image') {
      return (
        <div style={{
          display: 'inline-flex', alignItems: 'center',
          gap: '0.75rem', flexWrap: 'wrap', maxWidth: '100%'
        }}>
          {picker}
          {siblingFile && (
            <LocalFileThumb file={siblingFile} size={60} />
          )}
        </div>
      )
    }
    return picker
  }
  if (widget === 'password-new') {
    // The value lives in the panel values; the confirmation box
    // in the Region's pwConfirm state. Non-strings read as blank
    // (the [] a JSON nil arrives as is truthy and !== '').
    const pw = typeof value === 'string' ? value : ''
    const confirm = pwConfirm[fieldKey] || ''
    const touched = pw !== '' || confirm !== ''
    const mismatched = touched && pw !== confirm
    const matchHint = !touched ? '' : mismatched
      ? ' — entries do not match' : ' — entries match'
    return (
      <>
        <input
          type="password"
          autoComplete="new-password"
          value={pw}
          onChange={e => onChange(e.target.value)}
        /><br />
        <input
          type="password"
          autoComplete="new-password"
          placeholder="Confirm password"
          style={{
            marginTop: '0.25rem',
            ...(touched
              ? { borderColor: mismatched
                  ? 'var(--error, red)'
                  : 'var(--success, green)' }
              : {})
          }}
          value={confirm}
          onChange={e => onConfirmChange(fieldKey, e.target.value)}
        />
        <span style={{
          marginLeft: '0.5rem',
          fontSize: '0.85em',
          color: mismatched
            ? 'var(--error, red)'
            : 'var(--muted, gray)'
        }}>
          {matchHint}
        </span>
      </>
    )
  }
  if (widget === 'password-read') {
    // An existing secret (e.g. a settings Current Password): one
    // masked box, no confirm, autoComplete="current-password" so
    // browsers offer saved credentials, not generation.
    return (
      <input
        type="password"
        autoComplete="current-password"
        value={typeof value === 'string' ? value : ''}
        onChange={e => onChange(e.target.value)}
      />
    )
  }
  return renderFormField(field, value, onChange)
}

function ReloadButton({ label, onReload }: {
  label: string
  onReload: () => Promise<unknown>
}) {
  const [busy, setBusy] = useState(false)
  const reload = async () => {
    setBusy(true)
    // Start both together so fast responses can paint immediately.
    const minimum = new Promise<void>(resolve => setTimeout(resolve, 1000))
    try {
      await onReload()
    } finally {
      await minimum
      setBusy(false)
    }
  }

  return (
    <button type="button" className="reload-button"
      title={label} aria-label={label} aria-busy={busy}
      disabled={busy} onClick={reload}>
      <svg aria-hidden="true" width="1lh" height="1lh" viewBox="0 0 24 24"
        fill="none" stroke="currentColor" strokeWidth="2.25"
        strokeLinecap="round" strokeLinejoin="round">
        <path d="M21 4v6h-6M21 10a9 9 0 1 0-2 8" />
      </svg>
    </button>
  )
}

// The region: a slim, region-local reading surface under the
// parent's view form (plan 03 — "Region renderer"). One
// component owns its fetch (/api/list on the child type,
// form=view-form, the fixed fk-eq filter, the region's :sort),
// its pager, accordion expansion, and the Add/Reply panel.
// Collapsed-row columns come from the child's list-form — the
// tab shape, so a region never widens past the type's own list
// declaration (a journal description is reading surface, not a
// column); the expanded row renders the full view-form, where
// a field dropped from the columns still appears. It
// never touches App state: no setData, no formValues, no query
// setters, no router — the child payload (rows, forms, create
// flag) lives in region-local state. Requests are fenced by a
// region sequence + mounted flag (a superseded or unmounted
// response assigns nothing); the offset state is the sole
// effect-driven display-fetch trigger (pager handlers and
// insert/shrink handoffs synchronously invalidate old work and
// set the target offset; the effect allocates the next request).
function Region({ spec, parentId, onShowAll, hopsAllowed }: {
  spec: ChildSpec
  parentId: string
  // The escape hatch (plan 04): the Region owns the footer
  // link and its current total; App owns the callback and all
  // navigation / state writes (the Region never touches the
  // query setters or the router). Optional — an absent
  // callback renders no link.
  onShowAll?: (spec: ChildSpec, parentId: string) => void
  // regionHopsAllowed's answer for the viewer: whether the child
  // type is in the viewer's /api/types list. The gate of both
  // hops out of the region — the footer link below and each
  // expanded row's "Open »" permalink. A viewer without the
  // child's tab (a :visible-only-to type the viewer fails, or a
  // type whose resource the viewer cannot read) keeps the rows
  // and loses both links.
  hopsAllowed: boolean
}) {
  // Child payload + status flags — never an inference from
  // missing rows.
  const [region, setRegion] = useState<ListResponse | null>(
    null)
  const [inFlight, setInFlight] = useState(true)
  const [failed, setFailed] = useState(false)
  const [reloadTick, setReloadTick] = useState(0)
  // Offset state: the sole effect-driven display-fetch trigger.
  const [offset, setOffset] = useState(0)
  // Expansion / Reply.
  const [expandedId, setExpandedId] = useState<string | null>(
    null)
  const [panelOpen, setPanelOpen] = useState(false)
  const [panelValues, setPanelValues] =
    useState<Record<string, any>>({})
  // The confirmation-box state for the panel's :widget
  // :password-new fields — the main form's passwordConfirm,
  // region-owned (the stateful owner is the Region; App-level
  // state is never touched). Keyed by field key, beside the
  // values each entry confirms, and cleared with them — every
  // clear of panelValues walks clearPanelValues, and openPanel
  // clears it beside its presets — so a confirm entry can never
  // outlive the value it confirms.
  const [panelPwConfirm, setPanelPwConfirm] =
    useState<Record<string, string>>({})
  const [panelError, setPanelError] = useState('')
  const [pending, setPending] = useState(false)
  // Clear the panel's input state: values and confirm entries
  // together, from one place. Every panel close (pager, collapse,
  // cancel, a Reload that vanishes the expanded row) and every
  // submit success walks through here.
  const clearPanelValues = () => {
    setPanelValues({})
    setPanelPwConfirm({})
  }
  // Request fencing: one counter advancing on invalidation and
  // request allocation; a response commits only when its
  // captured sequence is still the latest AND the component is
  // still mounted. Cleanup increments the sequence and clears
  // the mounted flag, so an old instance's response (a parent
  // swap remounts the component) can never assign.
  const seqRef = useRef(0)
  const mountedRef = useRef(true)
  // The Add/Reply panel anchor: the panel renders once at the
  // region's bottom (after the table and the pager), so on a
  // long list a freshly opened panel can sit below the fold
  // and its button (Reply, Add) looks dead.
  const panelRef = useRef<HTMLDivElement>(null)
  useEffect(() => {
    mountedRef.current = true
    return () => {
      mountedRef.current = false
      ++seqRef.current
    }
  }, [])
  const isCurrentList = (seq: number) =>
    mountedRef.current && seqRef.current === seq

  // Request layer: allocates a sequence, builds and sends the
  // region's own /api/list request (the child type, the
  // view-form hydration, the fixed fk-eq row, the region's
  // :sort, PAGE_SIZE, the given offset), and returns
  // { seq, json } on success or throws with the sequence
  // attached. Never assigns region state — every commit goes
  // through loadRegion's fence or an explicit isCurrentList
  // check at the commit site.
  const requestRegionList = async (reqOffset: number) => {
    const seq = ++seqRef.current
    const rows = [[spec.type, spec.via, 'fk-eq', parentId]]
    const url = `/api/list?type=${
      encodeURIComponent(spec.type)}&form=view-form`
      + `&limit=${PAGE_SIZE}&offset=${reqOffset}`
      + `&sort=${spec.sort[0]}:${spec.sort[1]}`
      + `&filters=${encodeURIComponent(JSON.stringify(rows))}`
    try {
      const res = await apiFetch(url)
      if (!res.ok) {
        throw new Error(`Request failed (${res.status})`)
      }
      const json: ListResponse = await res.json()
      return { seq, json }
    } catch (err: any) {
      ;(err as any).__seq = seq
      throw err
    }
  }

  // Success-commit path shared by loadRegion and the manual
  // Reload: shrink-aware (an out-of-range page returning zero
  // rows with total > 0 is a shrink — invalidate that response
  // without committing it, set the computed last offset, and
  // let the offset effect own the single clamped-page fetch;
  // total === 0 is handled before the arithmetic). total === 0
  // with create false renders nothing at all (the caller's
  // empty-state rules), so the commit itself only carries the
  // envelope.
  const commitRegion = (seq: number, json: ListResponse) => {
    if (!isCurrentList(seq)) return
    const total = json?.result?.total ?? 0
    const records = json?.result?.records || []
    if (total > 0 && records.length === 0) {
      // Shrink: do not commit the out-of-range page. A
      // zero-row response with total > 0 necessarily has an
      // offending offset greater than the computed last offset,
      // so the state change below cannot be a same-offset no-op.
      const target = lastOffset(total, PAGE_SIZE)
      ++seqRef.current
      setOffset(target)
      return
    }
    setRegion(json)
    setFailed(false)
    setInFlight(false)
  }

  // Display-fetch loader: sets in-flight, owns success / error
  // commits through the fence.
  const loadRegion = async (reqOffset: number) => {
    setInFlight(true)
    try {
      const { seq, json } = await requestRegionList(reqOffset)
      commitRegion(seq, json)
    } catch (err: any) {
      if (!isCurrentList((err as any).__seq ?? -1)) return
      console.error('region: failed to load',
        spec.type, err)
      setRegion(null)
      setFailed(true)
      setInFlight(false)
    }
  }

  // The one offset effect: the sole effect-driven
  // display-fetch trigger. Mount, pager, shrink, and post-insert
  // handoffs all change offset (or the reload tick); nothing
  // else reloads.
  useEffect(() => {
    loadRegion(offset)
  }, [offset, reloadTick])

  // Scroll a freshly opened Add/Reply panel into view. An
  // effect (not openPanel) owns the scroll so every open path
  // is covered once; 'nearest' makes it a no-op when the panel
  // is already on screen. Closing scrolls nothing — the panel
  // unmounts with it.
  useEffect(() => {
    if (!panelOpen) return
    panelRef.current?.scrollIntoView(
      { behavior: 'smooth', block: 'nearest' })
    // Reply preset: focus the body textarea with the caret at
    // the end — below the quote and its trailing blank line —
    // so the first typed character starts a fresh top-level
    // paragraph. Without this the user must know where typing
    // is safe: a caret placed on (or a click into) the quote's
    // last line lazy-joins the quote (CommonMark continuation).
    // Guarded on the body preset, so the plain Add panel is
    // untouched; generic add-forms with several textareas take
    // the first (the preset path is the comment body).
    // openPanel batches values+open, so the preset is already
    // in panelValues when this runs.
    if (panelValues.body !== undefined) {
      const ta =
        panelRef.current?.querySelector('textarea')
      if (ta) {
        ta.focus()
        const end = ta.value.length
        ta.setSelectionRange(end, end)
      }
    }
  }, [panelOpen])

  // Manual Reload: reads the latest current offset at invocation
  // (never a stale closure), issues a fenced probe, and commits
  // it through the ordinary success/clamp path; it does not
  // change offset merely to force a reload.
  const handleReload = async () => {
    const cur = offset
    setInFlight(true)
    try {
      const { seq, json } = await requestRegionList(cur)
      commitRegion(seq, json)
      // Expansion retention: a same-offset Reload keeps the
      // expanded row open only when its id is still on the
      // refreshed page; otherwise close it and its Reply.
      const records = json?.result?.records || []
      if (expandedId != null
          && !records.some((r: any) => r.id === expandedId)) {
        setExpandedId(null)
        setPanelOpen(false)
        clearPanelValues()
      }
    } catch (err: any) {
      if (!isCurrentList((err as any).__seq ?? -1)) return
      console.error('region: reload failed', spec.type, err)
      setRegion(null)
      setFailed(true)
      setInFlight(false)
    }
  }

  // Pager handlers: synchronously invalidate older list work,
  // close expansion / Reply, and set the target offset — the
  // offset effect allocates the next request sequence.
  const pagePrev = () => {
    ++seqRef.current
    setExpandedId(null)
    setPanelOpen(false)
    clearPanelValues()
    setOffset(Math.max(0, offset - PAGE_SIZE))
  }
  const pageNext = () => {
    ++seqRef.current
    setExpandedId(null)
    setPanelOpen(false)
    clearPanelValues()
    setOffset(offset + PAGE_SIZE)
  }

  // The Add/Reply payload roles: the child's type-roles without
  // public (seedRoles drops the one role the forms never
  // pre-tick, because it publishes the row to every user and to
  // the anonymous guest), normalized (each string to itself, each
  // array to element zero) — never verbatim from type-roles (a
  // nested entry would make the backend's role lookup treat
  // permission names as role names). Omitted roles means private,
  // so the region sends the seed only when it is nonempty.
  const create = region?.result?.create === true
  const viewForm = region?.result?.['view-form']
  const addForm = region?.result?.['add-form']
  // The child's list-form — the collapsed-row column set (the
  // tab shape). Rides the same response (fe-fields emits every
  // declared form), so honoring it costs no second fetch.
  const listForm = region?.result?.['list-form']
  // The child's allowed-values palette — the options source for
  // the panel's select / search-select / checkbox-list fields.
  // It rides the region's own /api/list envelope (be-list emits
  // it; rest-list never asks it to skip), so honoring it costs
  // no second fetch. At most one pagination beat stale: the
  // region refetches on offset / reload changes — the same
  // envelope discipline the main form accepts.
  const allowedValues = region?.result?.['allowed-values']
  const records = region?.result?.records || []
  const total = region?.result?.total ?? 0
  const roles = seedRoles(normalizeRoles(
    region?.result?.['type-roles'] || []))

  const openPanel = (presetBody?: string) => {
    // Sparse init: only actual presets — the hidden FK (the
    // parent's uuid, never the title; resolve-reference-id
    // short-circuits on uuid-p so it binds directly) and
    // Reply's body. An untouched user stays undefined so the
    // fixture's :autofill :user can supply the current
    // username. The preset must actually be sent in the JSON
    // body: full-data fills any missing field with its model
    // default, so an omitted via becomes the default, not the
    // parent.
    const values: Record<string, any> = { [spec.via]: parentId }
    if (presetBody !== undefined) values.body = presetBody
    setPanelValues(values)
    // A freshly opened panel starts with no confirmation text
    // (the values are replaced wholesale above; the confirm
    // state has no presets, so it clears).
    setPanelPwConfirm({})
    setPanelError('')
    setPanelOpen(true)
  }

  // The insert: POST /api/insert from region-local state. Never
  // submitForm: it submits the parent form's own values, and on
  // success closes the open parent form and resets its form
  // state — the region's insert must leave the parent's view
  // form and the region's own place intact. On a confirmed new
  // insertion: close the panel, clear
  // expansion/Reply, probe the fresh total without committing
  // its rows, and hand off to the last-page offset (the effect
  // makes the only display fetch; exactly one response owns the
  // final rows commit). inserted:false is the idempotent no-op:
  // close, clear pending, same-page Reload. A failed insert
  // keeps the panel, the body, and the page.
  //
  // A picked File rides the two-phase path first (the main
  // Add form's submitForm orchestration, ported inline for the
  // same never-submitForm reason): POST 1 /api/upload hands
  // back a file-token, POST 2 /api/insert carries it beside
  // type. No transactions (the standing MVP caveat): a POST 2
  // failure leaves the uploaded bytes on disk with no row —
  // the main form already accepts this; the panel inherits it,
  // and its failure path preserves the panel and body exactly
  // as the JSON path's does.
  const submitPanel = async () => {
    if (pending) return
    if (!addForm) return
    // Password confirmation gate (submitForm's loop): every
    // :widget :password-new field must match its confirmation
    // box before anything is sent. A non-string reads as blank
    // (the [] a JSON nil arrives as is truthy and !== '');
    // blank-both means nothing to confirm. A mismatch lands on
    // the panel's error line — the panel has its own error
    // surface, not alert — and nothing is sent.
    for (const f of formFieldKeys(addForm)) {
      if (addForm[f]['widget'] !== 'password-new') continue
      const pw = typeof panelValues[f] === 'string'
        ? panelValues[f] : ''
      const confirm = panelPwConfirm[f] || ''
      if (pw === '' && confirm === '') continue
      if (pw !== confirm) {
        setPanelError(
          `Password entries for "${addForm[f].label}" do not match`)
        return
      }
    }
    setPending(true)
    setPanelError('')
    // The insert body's `data`: membership is the add-form keys
    // ∪ the preset FK, minus roles (regionPayloadData's rule).
    // A File picked at the add-form's file-widget key is lifted
    // out before assembly (regionFilePayload) — it rides the
    // multipart upload, never the JSON.
    const file = regionFilePayload(addForm, spec.via,
      panelValues.body !== undefined
        ? { ...panelValues,
            body: separateQuotes(String(panelValues.body)) }
        : panelValues)
    try {
      // POST 1 (file children with a picked File only):
      // multipart /api/upload carrying what rest-upload reads —
      // `type`; the File under the file field's name; the path
      // string under the :path field's name (appended
      // explicitly by name: no path, no upload — the main form
      // gets its path only because it appends every form
      // field); and `roles` when the child has type-roles
      // beyond `public`. The browser sets the multipart
      // boundary (apiFetch skips Content-Type for a FormData
      // body).
      let fileToken: string | null = null
      if (file.fileField && file.fileValue) {
        const formData = new FormData()
        formData.append('type', spec.type)
        formData.append(file.fileField, file.fileValue)
        if (file.pathField) {
          const path = file.data[file.pathField]
          formData.append(file.pathField,
            typeof path === 'string' ? path : '')
        }
        // One string part per role. rest-upload collects every
        // roles part, and valid-file-meta checks that list against
        // the parent directory and the uploader. An absent part
        // names no roles: it arrives as (NIL), neither check runs
        // for it and nothing is inherited from the folder, and the
        // insert that follows is expected to name no roles too, so
        // the file is private to its uploader and admin. The list
        // sent is the seed, seedRoles(normalizeRoles(type-roles))
        // — the child's roles without public — sent when nonempty
        // and omitted when empty. The same list rides the insert
        // that follows.
        if (roles.length > 0) {
          roles.forEach(r => formData.append('roles', r))
        }
        const uploadRes = await apiFetch('/api/upload', {
          method: 'POST',
          body: formData
        })
        if (!uploadRes.ok) {
          // submitForm's live error parse, on the panel's error
          // surface instead of alert: the backend's spelled
          // variants in precedence order, else the raw text,
          // else the status line. (errorMessage() reads
          // body.error alone and would drop the other
          // spellings.)
          let detail =
            `${uploadRes.status} ${uploadRes.statusText}`.trim()
          const errText =
            await uploadRes.text().catch(() => '')
          if (errText) {
            try {
              const errJson = JSON.parse(errText)
              detail = errJson?.result?.message
                || errJson?.message || errJson?.error || detail
            } catch {
              // Body wasn't JSON; use the raw text.
              detail = errText
            }
          }
          setPanelError(`File upload failed: ${detail}`)
          setPending(false)
          return
        }
        // The token rides result["file-token"] — render-output
        // wraps it there; no top-level spelling exists.
        let uploadJson: any = null
        try { uploadJson = await uploadRes.json() }
        catch { /* invalid */ }
        const token = uploadJson?.result?.['file-token']
        if (typeof token !== 'string' || token === '') {
          setPanelError('File upload did not return a file-token')
          setPending(false)
          return
        }
        fileToken = token
      }
      // POST 2 (every submit): the JSON insert — byte-identical
      // to the pre-file body whenever no token was issued.
      const payload: any = { type: spec.type, data: file.data }
      if (fileToken !== null) payload['file-token'] = fileToken
      if (roles.length > 0) payload.roles = roles
      const res = await apiFetch('/api/insert', {
        method: 'POST',
        body: JSON.stringify(payload)
      })
      let body: any = null
      try { body = await res.json() } catch { /* invalid */ }
      const outcome: InsertOutcome =
        insertOutcome(res.ok, body)
      if (outcome === 'invalid') {
        // Server message when present, neutral otherwise; the
        // edited body and the open panel survive.
        setPanelError(body?.error || 'Failed to post')
        setPending(false)
        return
      }
      // Close the panel and clear expansion/Reply on every
      // successful outcome (new insertion and no-op alike).
      setPanelOpen(false)
      clearPanelValues()
      setExpandedId(null)
      setPending(false)
      if (outcome === 'noop') {
        // Same-page Reload — no last-page jump, no new-row
        // claim.
        setReloadTick(t => t + 1)
        return
      }
      // Confirmed new insertion: probe the fresh total (same
      // offset), then either set the last-page offset (the
      // effect makes the only display fetch) or commit the
      // probe as the display response under its own fence.
      try {
        const { seq, json } =
          await requestRegionList(offset)
        const freshTotal = json?.result?.total ?? 0
        const target = lastOffset(freshTotal, PAGE_SIZE)
        if (target !== offset) {
          // Synchronously invalidate the probe (its rows are
          // never committed) and set the target offset.
          ++seqRef.current
          setOffset(target)
        } else {
          commitRegion(seq, json)
        }
      } catch (err: any) {
        // A failed probe after a confirmed insertion is a load
        // failure, not an insert failure: show the region load
        // error with its Reload control; never retry the POST
        // or restore the submitted body. The server already
        // inserted the row.
        if (!isCurrentList((err as any).__seq ?? -1)) return
        console.error('region: post-insert probe failed',
          spec.type, err)
        setRegion(null)
        setFailed(true)
        setInFlight(false)
      }
    } catch (err: any) {
      // Network exception: local error line, panel and body
      // preserved. (Expired auth goes through apiFetch's global
      // auth-failure callback instead — the existing logout
      // path, not a local promise.)
      setPanelError(err?.message || 'Failed to post')
      setPending(false)
    }
  }

  // Early render: nothing but the container while the first
  // fetch is in flight (neither the empty conclusion nor the
  // error).
  if (inFlight && region == null && !failed) {
    return <div style={{ marginTop: '1rem',
                         marginLeft: '1.5rem' }} />
  }
  // Keep the same button mounted through a failed reload and retry.
  const header = (
    <div style={{
      marginBottom: '0.25rem',
      display: 'flex',
      alignItems: 'center',
      gap: '0.5rem'
    }}>
      {failed ? (
        <p style={{ color: 'var(--error)', margin: '0.5rem 0' }}>
          Failed to load {spec.type}.
        </p>
      ) : (
        <h4 style={{ margin: 0 }}>
          {spec.type} ({total})
        </h4>
      )}
      <ReloadButton label={`Reload ${spec.type}`} onReload={handleReload} />
      {!failed && create && addForm && (
        <button type="button" onClick={() => openPanel()}>
          Add
        </button>
      )}
    </div>
  )
  if (failed) {
    return (
      <div style={{ marginTop: '1rem', marginLeft: '1.5rem' }}>
        {header}
      </div>
    )
  }
  // Loaded-empty, no create permission: render nothing (no
  // header, no prose).
  if (region == null || total === 0) {
    if (!create) return null
    // Loaded-empty with create: the Add control is the empty
    // state (region-side defensive gating still requires the
    // add-form before rendering the write surface).
    if (!addForm) return null
    return (
      <div style={{ marginTop: '1rem', marginLeft: '1.5rem' }}>
        <button type="button" onClick={() => openPanel()}>
          Add {spec.type}
        </button>
        {panelOpen && (
          <div ref={panelRef}>
            <RegionPanel
              addForm={addForm}
              spec={spec}
              values={panelValues}
              error={panelError}
              pending={pending}
              allowedValues={allowedValues}
              pwConfirm={panelPwConfirm}
              onChange={(k, v) => setPanelValues(
                { ...panelValues, [k]: v })}
              onConfirmChange={(k, v) => setPanelPwConfirm(
                { ...panelPwConfirm, [k]: v })}
              onSubmit={submitPanel}
              onCancel={() => {
                setPanelOpen(false)
                clearPanelValues()
                setPanelError('')
              }}
            />
          </div>
        )}
      </div>
    )
  }
  if (!viewForm) return null

  const viewFieldKeys = formFieldKeys(viewForm)
  // Columns come from the child's list-form; the view-form
  // fallback only guards a degenerate envelope (the :children
  // compile checks, valid-children-region-surface, guarantee
  // the child declares a list-form) — it keeps a response that
  // somehow lacks one from rendering a zero-column table.
  const columnForm = formFieldKeys(listForm).length > 0
    ? listForm! : viewForm
  // A child region has no Columns control, so a default-hidden column
  // is dropped here; expanding a row still renders the child's view
  // form, where the value stays readable.
  const columnFieldKeys = visibleListFields(
    formFieldKeys(columnForm), defaultHiddenColumns(columnForm))
  const totalPages = Math.max(1,
    Math.ceil(total / PAGE_SIZE))
  const page = Math.floor(offset / PAGE_SIZE) + 1

  return (
    <div style={{ marginTop: '1rem', marginLeft: '1.5rem' }}>
      {header}
      <table className="region-table">
        <thead>
          <tr>
            {columnFieldKeys.map(f => (
              <th key={f}>{columnForm[f].label}</th>
            ))}
          </tr>
        </thead>
        <tbody>
          {records.map((rec: any) => (
            <Fragment key={rec.id}>
              <tr
                className="row-clickable"
                tabIndex={0}
                role="button"
                aria-label={expandedId === rec.id
                  ? `Collapse ${spec.type} record ${rec.id}`
                  : `Expand ${spec.type} record ${rec.id}`}
                onClick={e => {
                  if (window.getSelection()?.toString())
                    return
                  const t = e.target as HTMLElement | null
                  if (t?.closest(INTERACTIVE_SELECTOR))
                    return
                  if (expandedId === rec.id) {
                    // Collapsing a row also closes its Reply.
                    setExpandedId(null)
                    setPanelOpen(false)
                    clearPanelValues()
                  } else {
                    setExpandedId(rec.id)
                  }
                }}
                onKeyDown={e => {
                  if (e.key !== 'Enter') return
                  const t = e.target as HTMLElement | null
                  if (t?.closest(INTERACTIVE_SELECTOR))
                    return
                  if (expandedId === rec.id) {
                    setExpandedId(null)
                    setPanelOpen(false)
                    clearPanelValues()
                  } else {
                    setExpandedId(rec.id)
                  }
                }}
              >
                {columnFieldKeys.map(f => {
                  const field = columnForm[f]
                  const text = cellText(rec[f], field)
                  // The same copy control as the main list's path
                  // cells: columnForm is the child type's own
                  // list-form plists, so :path / :table ride along.
                  const url = field.path === true
                    ? publicFileUrl(field.table, rec[f]) : null
                  const clampStyle: React.CSSProperties = {
                    maxWidth: '22rem',
                    overflow: 'hidden',
                    textOverflow: 'ellipsis',
                    whiteSpace: 'nowrap'
                  }
                  return (
                    <td
                      key={f}
                      style={url !== null || field.widget === 'link'
                        ? { overflow: 'visible' } : clampStyle}
                      title={text || undefined}
                    >
                      {url !== null
                        ? (
                          <PathCellContent url={url}>
                            {renderCellValue(
                              rec[f], field,
                              fieldCaptions(rec, field, f))}
                          </PathCellContent>
                        )
                        : renderCellValue(
                            rec[f], field,
                            fieldCaptions(rec, field, f))}
                    </td>
                  )
                })}
              </tr>
              {expandedId === rec.id && (
                <tr>
                  <td
                    colSpan={columnFieldKeys.length}
                    style={{ padding: '0.5rem 0.25rem' }}
                  >
                    {viewFieldKeys.map(f => (
                      <FieldRow key={f} fieldKey={f} field={viewForm[f]} form="view-form">
                        {renderReadOnlyField(
                          viewForm[f], rec[f],
                          { fieldKey: f, record: rec,
                            viewTypeList: [], isViewForm: false,
                            open: null })}
                      </FieldRow>
                    ))}
                    <div style={{
                      marginTop: '0.5rem',
                      display: 'flex',
                      gap: '0.75rem',
                      alignItems: 'center'
                    }}>
                      {create && addForm && (
                        <button
                          type="button"
                          onClick={() =>
                            openPanel(composeReply(
                              rec.user,
                              String(rec.body ?? '')))}
                        >
                          Reply
                        </button>
                      )}
                      {/* Review fix 2026-11-03: the record
                          permalink hop. A plain hash anchor —
                          the href is byte-identical to the
                          hash permalink the child's own view
                          form's copy-link button (Public Link /
                          Link; formerly Best Link) copies when
                          the record has no public page (with
                          one, the button copies that page's
                          URL instead), so the click rides
                          the existing history listener (the
                          same path as a pasted permalink):
                          atomic tab/type switch, strict view-
                          form open, Back returns to the post.
                          Native <a> behaviors come free
                          (middle-click new tab, copy link
                          address); 'a' is in
                          INTERACTIVE_SELECTOR, so the click
                          never toggles the row expansion. No
                          scope: the list under the opened form
                          is the child type's full list (the
                          footer "All N »" link is the scoped
                          hop). Rendered only when hopsAllowed
                          is true: the hop lands on the child
                          type's own surface, which a viewer
                          without the child's tab cannot reach
                          (a :visible-only-to type the viewer
                          fails, or a type whose resource the
                          viewer cannot read) — for them the
                          click is a dead link. */}
                      {hopsAllowed && (
                        <a
                          href={`#/app?type=${
                            encodeURIComponent(spec.type)}&id=${
                            encodeURIComponent(rec.id)}`}
                          style={{
                            color: 'var(--link)',
                            textDecoration: 'underline'
                          }}
                        >
                          Open »
                        </a>
                      )}
                    </div>
                  </td>
                </tr>
              )}
            </Fragment>
          ))}
        </tbody>
      </table>
      <div className="list-footer">
        {totalPages > 1 && (
          <div className="pagination">
            <button type="button" onClick={pagePrev}
              disabled={page <= 1}>
              ‹ Prev
            </button>
            <span>Page {page} of {totalPages}</span>
            <button type="button" onClick={pageNext}
              disabled={page >= totalPages}>
              Next ›
            </button>
          </div>
        )}
        <span className="record-count">
          {total} records
        </span>
        {/* Footer link (plan 04): the hop to the scoped tab.
            N is the current successful response's total —
            hidden while a replacement fetch is in flight and
            after a failed fetch (never a stale total), and
            absent in the render-nothing empty/no-create state
            by construction (that path returns early above). A
            button styled as a link: neither the Region nor
            the callback writes the hash. Gated by
            hopsAllowed as well: the hop lands on the
            child type's own tab, which a viewer
            without that tab cannot reach. */}
        {hopsAllowed && onShowAll != null && !inFlight && !failed && (
          <button
            type="button"
            onClick={() => onShowAll(spec, parentId)}
            style={{
              background: 'transparent',
              border: 'none',
              padding: 0,
              color: 'var(--link)',
              textDecoration: 'underline',
              cursor: 'pointer',
              font: 'inherit'
            }}
          >
            All {total} {spec.type} »
          </button>
        )}
      </div>
      {panelOpen && (
        <div ref={panelRef}>
          <RegionPanel
            addForm={addForm!}
            spec={spec}
            values={panelValues}
            error={panelError}
            pending={pending}
            allowedValues={allowedValues}
            pwConfirm={panelPwConfirm}
            onChange={(k, v) =>
              setPanelValues({ ...panelValues, [k]: v })}
            onConfirmChange={(k, v) =>
              setPanelPwConfirm({ ...panelPwConfirm, [k]: v })}
            onSubmit={submitPanel}
            onCancel={() => {
              setPanelOpen(false)
              clearPanelValues()
              setPanelError('')
            }}
          />
        </div>
      )}
    </div>
  )
}

// The Add/Reply panel: a plain <div> with type="button"
// controls and an explicit Submit handler — never a nested
// <form> (Enter in a text input must not trigger the parent
// view form's implicit submission). Skips the preset via field
// (the FK) and the synthetic :roles field in the visible map;
// the preset itself rides the payload unconditionally
// (regionPayloadData, through regionFilePayload).
function RegionPanel({
  addForm, spec, values, error, pending, allowedValues,
  pwConfirm, onChange, onConfirmChange, onSubmit, onCancel
}: {
  addForm: Record<string, Field>
  spec: ChildSpec
  values: Record<string, any>
  error: string
  pending: boolean
  // The child's allowed-values palette (the region's /api/list
  // envelope): the options source for select / search-select /
  // checkbox-list fields.
  allowedValues?: Record<string, string[]>
  // Confirmation-box state for :widget :password-new fields —
  // Region-owned, parallel to `values`.
  pwConfirm: Record<string, string>
  onChange: (key: string, value: any) => void
  onConfirmChange: (key: string, value: string) => void
  onSubmit: () => void
  onCancel: () => void
}) {
  return (
    <div style={{
      marginTop: '0.75rem',
      marginBottom: '0.75rem',
      padding: '0.75rem',
      border: '1px solid var(--border)',
      borderRadius: '4px',
      background: 'var(--tab-inactive-bg)'
    }}>
      <div style={{
        marginBottom: '0.5rem',
        display: 'flex',
        gap: '0.5rem'
      }}>
        <button
          type="button" onClick={onSubmit}
          disabled={pending || !addForm}
        >
          {pending ? 'Posting…' : 'Submit'}
        </button>
        <button type="button" onClick={onCancel}>
          Cancel
        </button>
      </div>
      {error && (
        <p style={{
          color: 'var(--error)', margin: '0.5rem 0'
        }}>
          {error}
        </p>
      )}
      {formFieldKeys(addForm)
        // The synthetic :roles checkbox-list (fe-fields'
        // show-roles-p injects it into every non-base
        // add-form) is payload-owned, not panel-rendered: the
        // region sends roles top-level — the child's type-roles
        // without public, through normalizeRoles and seedRoles —
        // and regionPayloadData keeps them out of data. The
        // filter is name-keyed to match that payload
        // exclusion — a field spelled "roles" never rides
        // region data either way.
        .filter(f => f !== spec.via && f !== 'roles')
        .map(f => {
          const fieldMeta = addForm[f]
          return (
            <FieldRow key={f} fieldKey={f} field={fieldMeta} form="add-form">
              {renderRegionField(f, fieldMeta, {
                form: addForm,
                allowed: allowedValues?.[f] || [],
                values,
                onChange,
                pwConfirm,
                onConfirmChange
              })}
            </FieldRow>
          )
        })}
    </div>
  )
}

// Evaluate one :enabled-when row against a record (Lisp
// eval-condition-row's mirror; rules pinned in the shared
// fixture tests/fixtures/enabled-when-cases.json). Fail closed:
// absent/undefined field or null value fails the row — except
// an empty-literal eq/ne, where the empty class (null / "")
// answers directly (the :eq "" mirror of the :ne "" rule).
// An empty array is Lisp nil on the wire (an empty list, or a
// NULL scalar from an older backend), so it reads as null here,
// exactly as the Lisp evaluator sees nil.
// Type mismatch fails ordering rows and :not-in. Never throws.
const evalEnabledRow = (
  row: [string, string, any],
  record: Record<string, any>
): boolean => {
  const [field, op, literal] = row
  const raw = record?.[field]
  const value = Array.isArray(raw) && raw.length === 0 ? null : raw
  const empty = (v: any) =>
    v === null || v === undefined || v === ''
  if ((op === 'eq' || op === 'ne') && empty(literal)) {
    return op === 'eq' ? empty(value) : !empty(value)
  }
  if (value === null || value === undefined) return false
  switch (op) {
    case 'eq': return isEquality(value, literal)
    case 'ne': return !isEquality(value, literal)
    case 'gt': return typeof value === typeof literal && value > literal
    case 'lt': return typeof value === typeof literal && value < literal
    case 'gte': return typeof value === typeof literal && value >= literal
    case 'lte': return typeof value === typeof literal && value <= literal
    case 'in': return Array.isArray(literal)
      && literal.some(x => isEquality(value, x))
    case 'not-in': return Array.isArray(literal)
      && literal.some(x => typeof x === typeof value)
      && !literal.some(x => isEquality(value, x))
    default: return false
  }
}

// Equality under the Lisp evaluator's equal: strict for
// primitives (the wire never mixes 3 and "3").
const isEquality = (a: any, b: any): boolean =>
  typeof a === typeof b && a === b

// Evaluate an :enabled-when gate: every row must hold (AND).
// No gate (undefined) means enabled — fail-closed governs rows
// inside a present gate, never the gate's absence. THE shared
// evaluator for every site (edit form today; the list cell and
// role-gating OR at the call site when those land).
const evalEnabledWhen = (
  rows: Field['enabled-when'],
  record: Record<string, any> | null | undefined
): boolean => {
  if (!rows || rows.length === 0) return true
  if (!record) return false
  return rows.every(r => evalEnabledRow(r, record))
}

// Normalize the :filter-with wire value to its kind, or null when
// the field does not carry one. Boolean, reference and date by design;
// unknown kinds collapse to null (no toolbar). A future kind must
// extend this helper, not rely on the null fallthrough.
const filterWithKind = (
  f: Field['filter-with']
): 'boolean' | 'reference' | 'date' | null =>
  f === 'boolean' || f === 'reference' || f === 'date'
    ? f
    : typeof f === 'object' && f !== null
      && (f.kind === 'boolean' || f.kind === 'reference'
          || f.kind === 'date')
      ? f.kind
      : null

// Authored initial state for a boolean filter select: 'yes' /
// 'no' from the plist default, null when absent (Any) or the
// bare sugar form. Kind-guarded so a future kind whose plist
// carried a default never seeds a boolean select.
const filterWithDefault = (
  f: Field['filter-with']
): 'yes' | 'no' | null =>
  filterWithKind(f) !== 'boolean'
    ? null
    : typeof f === 'object' && f !== null
      ? f['default'] === true ? 'yes'
        : f['default'] === false ? 'no'
        : null
      : null

// Chip-eligible field metadata for both picker families: M2M
// (checkbox-list whose source table differs from the listed type)
// and reference (:filter-with :reference on a field whose table is
// the :target and carries the wire :column). One membership rule,
// three call sites — the render-site memo, fetchList's in-fetch
// rebuild, and the chip-nav lookup effect — so the pickers shown,
// the rows emitted, and the lookups issued can never diverge. The
// meta also carries each family's navigation facts (lookup for
// M2M, target for reference), which membership does not depend
// on. Discovery walks the whole form key set, the boolean
// precedent (listFields is the rendered column set and can diverge
// from the form the query covers).
const buildChipFieldMeta = (
  form: Record<string, Field>, type: string
): Record<string, { table: string,
                    column?: string,
                    lookup?: { type: string, field: string },
                    label: string, m2m: boolean,
                    target?: string }> => {
  const meta: Record<string, { table: string,
                               column?: string,
                               lookup?:
                                 { type: string, field: string },
                               label: string, m2m: boolean,
                               target?: string }> = {}
  for (const f of formFieldKeys(form)) {
    const fld = form[f]
    if (fld['widget'] === 'checkbox-list'
        && fld.table && fld.table !== type) {
      // Navigation facts (M2M): the /api/value-id lookup rides
      // the wire record-lookup only when both halves are
      // non-empty strings; membership never depends on it.
      const lk = fld['record-lookup']
      meta[f] = { table: fld.table, label: fld.label, m2m: true,
        ...(lk && typeof lk.type === 'string'
            && lk.type !== ''
            && typeof lk.field === 'string'
            && lk.field !== ''
          ? { lookup: { type: lk.type, field: lk.field } }
          : {}) }
    } else if (filterWithKind(fld['filter-with']) === 'reference'
               && fld.table && fld.table !== type
               && fld.column) {
      // Navigation facts (reference): the wire target names the
      // true :target type — never fld.table (a :ui :table hint
      // may override the display source).
      meta[f] = { table: fld.table, column: fld.column,
                  label: fld.label, m2m: false,
                  target: fld.target }
    }
  }
  return meta
}

// Authored initial state for every boolean filter field on a
// list form (fieldKey -> 'yes' | 'no'; fields with no default
// omitted). Shared by the seeding effect and the Clear filters
// handler — module-level so the effect can live with the other
// effects, before the render body computes its own copy.
const boolDefaultsOf = (
  form: Record<string, Field> | undefined
): Record<string, 'yes' | 'no'> =>
  Object.fromEntries(
    Object.entries(form || {})
      .map(([fieldKey, f]) =>
        [fieldKey, filterWithDefault(f['filter-with'])])
      .filter(([, d]) => d !== null)
  ) as Record<string, 'yes' | 'no'>

// Wire form objects carry one non-field key: 'hide-list' (a
// form-level declaration the backend appends beside the field
// entries). Field walks must not see it. The parameter is
// Record<string, any> — the ListResponse forms are declared
// Record<string, Field>, and reading the flag off a Field-typed
// value does not compile (no overlap between Field and boolean);
// structural typing makes the wire value assignable here. Do not
// add 'hide-list' to Field (it is not a field).
// Value equality for the update diff (submitForm): primitives
// strictly, arrays element-wise (checkbox-list / image-list). An
// empty array, null, and undefined are one value — the backend
// spells an empty scalar null and an empty list [], and either
// may sit opposite an absent key.
const sameWireValue = (a: any, b: any): boolean => {
  const isEmpty = (v: any) =>
    v === null || v === undefined
    || (Array.isArray(v) && v.length === 0)
  if (isEmpty(a) || isEmpty(b)) return isEmpty(a) && isEmpty(b)
  if (Array.isArray(a) && Array.isArray(b)) {
    return a.length === b.length
      && a.every((x, i) => sameWireValue(x, b[i]))
  }
  return a === b
}

const formFieldKeys = (
  form: Record<string, any> | undefined
): string[] =>
  Object.keys(form || {}).filter(k => k !== 'hide-list')

// localStorage wrappers for the Columns control (column
// visibility): each in try/catch, silent fail — a blocked or
// corrupted localStorage must never blank the app (the token
// restore's posture). Storage is per-origin per model+type;
// the key builders and parse live in columns.ts.
const readStored = (key: string): string | null => {
  try {
    return localStorage.getItem(key)
  } catch {
    return null
  }
}
const writeStored = (key: string, value: string) => {
  try {
    localStorage.setItem(key, value)
  } catch {
    // silent by contract
  }
}
const clearStored = (key: string) => {
  try {
    localStorage.removeItem(key)
  } catch {
    // silent by contract
  }
}

interface ListResponse {
  status: string
  result: {
    'type-key': string
    // Rollups emit only list-form (the compiler forbids add/update
    // view forms on :rollup types), so all three are optional on
    // the wire. view-form presence is the declaration bit: absent
    // means the type has no view surface (no fallback). A page
    // type genuinely lacks list-form too (the compiler forbids it
    // there) — the dead-shell return renders the page body from
    // view-form.
    'list-form'?: Record<string, Field>
    'add-form'?: Record<string, Field>
    'update-form'?: Record<string, Field>
    'view-form'?: Record<string, Field>
    records: any[]
    total?: number
    // Plan 09: echoed user-facing effective sort. Null when the
    // request sent none and the type has no ranking default (base
    // types). Never the id tiebreaker.
    sort?: { field: string, dir: 'asc' | 'desc' } | null
    'allowed-values'?: Record<string, string[]>
    // Plan 02 widened this for the region's normalizeRoles: a
    // nested :type-roles entry (role-name (perm...)) — legal
    // model syntax that rides the wire verbatim — serializes as
    // [string, ...unknown[]]. The wire list is the type's whole
    // role list, public included; both seeds (the parent Add
    // path's and the region's) drop public through seedRoles. The
    // Add path copies the rest verbatim — all of it on users,
    // where the list is memberships, not row roles; the region
    // normalizes element zero.
    'type-roles'?: Array<string | [string, ...unknown[]]>
    create?: boolean
    delete?: boolean
    update?: boolean
  }
}

// Per-record capability flags on every /api/list record and the
// /api/item record (row-level — the same gate the write
// endpoints enforce). Strict === true everywhere: plist-to-json
// emits [] for a bare nil, which must not count as permitted.
interface RecordCaps {
  update?: boolean
  delete?: boolean
}

interface TypeInfo extends TabType {
  // True only on :user-setting types (e.g. settings) — one record
  // per user by nature. Multi-record settings types (secrets)
  // leave it unset.
  userSetting?: boolean
  // :page t — a read-only projection of one content row rendered
  // as a full page (no list chrome). The /api/types flag is the
  // render-path signal, never "view-form present and list-form
  // absent": the tab row is built from /api/types before any list
  // fetch, and the dead shell cannot otherwise tell a page from a
  // broken type. Absent means not a page.
  pageType?: boolean
  // :page-description — markdown intro block on the list page.
  // pageDescriptionOpen is presence-preserving: undefined means
  // the author declared nothing (collapsed default); false means
  // an explicit :page-description-open nil.
  pageDescription?: string
  pageDescriptionOpen?: boolean
}

type ViewMode = 'app' | 'admin' | 'settings'

// The /api/item envelope: { type, fields, record,
// allowed-values } (the type key arrives as "type", never
// "type-key" — rest.lisp's be-rec handler spells it that way).
// Plan 03: result.children carries the emitted region spec
// (beside fields, not inside record) on :view-form fetches of
// :children-declaring types.
interface ItemResponse {
  result?: {
    type?: string
    fields?: Record<string, Record<string, Field>>
    record?: Record<string, any> | any[] | null
    'allowed-values'?: Record<string, string[]>
    children?: ChildSpec[]
  }
}

// One normalized region spec from the wire: the compiler's
// exactly-one rule means the frontend reads element zero and
// never selects among siblings.
interface ChildSpec {
  type: string
  via: string
  sort: [string, string]
}

// Desired record target: {generation, type, id, mode} — the
// URL-facing request. id/mode null when no record is requested
// (the sentinel spelling; the target object itself is never
// bare null).
interface NavTarget {
  generation: number
  type: string | null
  id: string | null
  mode: RecordMode | null
}

// An attempted record open: what has actually been sent toward
// /api/item. attemptId is a monotonic counter (outranks
// generation); generation/type/id/mode identify the open.
interface Attempt {
  attemptId: number
  generation: number
  type: string
  id: string
  mode: RecordMode
}

// listError's owner object: only current when
// err.type === type && err.sequence === currentListSeq.
interface ListErrorOwner {
  type: string
  sequence: number
  message: string
}

// A record-open failure: cause decides the Retry protocol
// ('item' re-fetches the item directly; 'metadata' re-issues
// the list fetch and lets the arrival effect fetch the item).
type RecordErrorKind = 'item' | 'metadata'
interface RecordError {
  kind: RecordErrorKind
  message: string
}

// Lowercase + trim a record id for target comparisons — the
// one shared normalization rule outside canonical state.
const normId = (id: string | null): string | null =>
  id == null ? null : id.trim().toLowerCase()

// Page size for list pagination. Matches the frozen list contract:
// be-list and /api/list both default limit to 20. The FE always
// sends limit=, so the server default is unused, but the numbers
// stay aligned.
const PAGE_SIZE = 20

// Chip-per-cell limit (its todo): an M2M cell renders at most
// this many chips plus a "+K more" tail — a cross-list can carry
// dozens (SceneBook: a character's 76 scene chips) and stretch
// its row unreadably. The full set stays reachable through the
// view form and the chip picker. Hardcoded for now; "Make row
// cell chip limit into a setting" carries the eventual setting.
const CELL_CHIP_LIMIT = 5

// Interactive descendants disarm the row click (and the row's
// Enter handler): native controls by tag, div-based ones (the
// lightbox thumbnails' data-no-row-click marker) by attribute.
const INTERACTIVE_SELECTOR =
  'a, button, input, select, textarea, ' +
  'label, [data-no-row-click]'

// Format a number according to the field's :precision UI hint.
// Returns the original value untouched if it's not a number or
// no precision is specified.
function formatNumber(
  val: any, field: Field
): string {
  if (typeof val !== 'number' || field.precision == null)
    return val != null ? String(val) : ''
  return val.toFixed(field.precision)
}

// --- Widget dispatch ---
//
// Each function handles one rendering context (list cell vs form).
// Dispatch is on `widget` only.

// Markdown source → plain text for the one-line cell preview:
// images keep their alt, links keep their text, emphasis
// markers and heading / quote / list sigils drop. Flattening
// follows markdown semantics: a blank line (paragraph break)
// becomes a middle dot so a title and its body don't run
// together; a single newline is a soft break and renders as a
// space, exactly as rendered markdown would. Not a renderer —
// View mode (the reading surface) still gets the full
// <Markdown>. Feeds the cell and its tooltip via cellText.
function stripMarkdown(src: string): string {
  return src
    .replace(/!\[([^\]]*)\]\([^)]*\)/g, '$1')   // images → alt
    .replace(/\[([^\]]+)\]\([^)]*\)/g, '$1')    // links → text
    .replace(/(\*\*|__)(.+?)\1/g, '$2')         // bold
    .replace(/~~(.+?)~~/g, '$1')                // strikethrough
    .replace(/\*(.+?)\*/g, '$1')                // italic
    .replace(/`+([^`]*)`+/g, '$1')              // inline code
    .replace(/^\s{0,3}#{1,6}\s+/gm, '')         // headings
    // The quote strip takes a whole marker run (nested quotes
    // write "> > >"); [ \t]? not \s? so it never eats the line
    // terminator — a bare ">" line becomes an empty line and
    // joins as "·", matching the paragraph break it renders as.
    .replace(/^\s{0,3}(?:>[ \t]?)+/gm, '')      // blockquotes
    .replace(/^\s*(?:[-*+]|\d+\.)\s+/gm, '')    // list markers
    .replace(/\s*\n\s*\n\s*/g, ' · ')           // paragraphs → dot
    .replace(/\s*\n\s*/g, ' ')                  // soft breaks → space
    .trim()
}

// The text of a read-only text branch: a timestamp cell in the
// user's Timestamp Format, else what the branch printed before (the
// array join or the formatNumber projection).
function readOnlyText(value: any, field: Field): string {
  if (field.timestamp === true)
    return formatTimestamp(value, getTimestampFormat())
  return Array.isArray(value) ? value.join(', ')
    : formatNumber(value, field)
}

// Plain-text projection of a cell value: arrays join with ", ",
// numbers get :precision formatting, markdown cells strip their
// markup so the preview and tooltip read as text, and a timestamp
// cell reads in the user's Timestamp Format — each element of a
// list cell by itself. Feeds the default cell rendering, the code
// widget, and the one-line clamp tooltip.
function cellText(val: any, field: Field): string {
  const one = (v: any) => field.timestamp === true
    ? formatTimestamp(v, getTimestampFormat())
    : formatNumber(v, field)
  const text = Array.isArray(val) ? val.map(one).join(', ') : one(val)
  if (field['widget'] === 'markdown') return stripMarkdown(String(text))
  // an HTML cell is its text — tags dropped, entities decoded once
  // — never a live fragment and never a media request
  if (field['widget'] === 'html') return htmlFieldText(String(text))
  return text
}

function renderCellValue(
  val: any, field: Field, captions?: ImageCaption[]
): React.ReactNode {
  const widget = field['widget'] || ''
  const text = cellText(val, field)

  if (widget === 'link') {
    return <LinkWidget value={val} openLabel={field['open-label']} empty="" />
  }

  if (widget === 'code') {
    return (
      <pre style={{
        margin: 0,
        maxHeight: '4.5em',
        overflow: 'hidden',
        whiteSpace: 'pre-wrap',
        fontSize: '0.85em',
        fontFamily: 'monospace'
      }}>
        {text}
      </pre>
    )
  }

  // markdown needs no branch here: cellText strips its markup,
  // so the default text path renders the standard one-line
  // clamp (<td> ellipsis + raw-text tooltip). View mode is the
  // reading surface.

  if (widget === 'image-list') {
    const paths: string[] = Array.isArray(val) ? val : []
    if (paths.length === 0) return text || ''
    // List cells show one thumbnail: the first image alphabetically
    // (the cover shot), so a README beside screenshots does not take
    // its place. A list of only files shows its first file. The
    // lightbox still pages through all of them.
    const sorted =
      [...paths].sort((a, b) => a.localeCompare(b))
    return (
      <ThumbnailGrid
        type={field.table || ''} paths={sorted} size={40}
        cover captions={captions}
      />
    )
  }

  if (widget === 'image') {
    const path = typeof val === 'string' ? val : ''
    if (!path) return text || ''
    return (
      <ThumbnailGrid
        type={field.table || ''} paths={[path]} size={40}
        captions={captions}
      />
    )
  }

  if (widget === 'stars') {
    // Same projection as the View-mode branch: [] (nil) / null /
    // '' are no rating — a blank cell, not five hollow stars and
    // a "0".
    const num = typeof val === 'number' ? val
      : Array.isArray(val)
        ? val.length > 0 ? Number(val[0]) : null
        : typeof val === 'string' && val.trim() !== ''
          ? Number(val) : null
    if (num == null || isNaN(num)) return ''
    return <StarRating value={num} />
  }

  if (widget === 'checkbox') {
    const isTrue = val === true || val === 'true'
    return isTrue
      ? <span style={{ fontSize: '1.1em' }}>&#10003;</span>
      : <span />
  }

  return text
}

// Shared cell-chip renderer (chip-to-record navigation): one
// <button> for both chip families and both states, so the markup
// is identical and only the nav computation differs at the call
// sites. Stays a button even when navigable (swapping to an <a>
// would unmount the focused button — keyboard focus drops to
// body), which also keeps it inside INTERACTIVE_SELECTOR, so the
// row click and the row's Enter handler stay disarmed. The state-
// dependent click: unhighlighted filters; highlighted + nav in
// hand navigates (arrow glyph shown, "Open <value>"); highlighted
// without nav unfilters, exactly as before. A multi-click acts as
// one click — clickGuard (fed event.detail and the ms since this
// chip's filter click) drops the 2nd+ click of a double-click and
// any navigate/unfilter within CHIP_DBLCLICK_MS of the filter
// click, so filtering stays filtering even when the arrow appears
// in the same render (the reference sibling is row data) or the
// button remounts on the re-fetch.
//
// label: the chip's text when it differs from VALUE — a timestamp
// cell's, in the user's Timestamp Format (Settings). Only the text,
// the title and the aria-label take it: VALUE stays the key and the
// operand — the filter and the navigation are sent the wire string.
function CellChip({ value, active, nav, onFilter, onOpen,
                    clickGuard, label }: {
  value: string, active: boolean,
  nav: { type: string, id: string } | null,
  onFilter: () => void,
  onOpen: (t: string, id: string) => void,
  clickGuard: (detail: number,
    action: ChipClick) => boolean,
  label?: string
}) {
  const action = chipClickAction(active, nav)
  const text = label ?? value
  const title =
    action === 'navigate' ? `Open ${text}`
    : active ? `Remove filter: ${text}`
    : `Filter by ${text}`
  return (
    <button
      type="button"
      className={active ? 'chip chip-active' : 'chip'}
      title={title} aria-label={title}
      onClick={e => {
        if (clickGuard(e.detail, action)) return
        action === 'navigate'
          ? onOpen(nav!.type, nav!.id)
          : onFilter()
      }}>
      {text}
      {action === 'navigate' && (
        <span
          className="chip-arrow"
          aria-hidden="true">↗</span>
      )}
    </button>
  )
}

// The file-path cell's content: the clamped text and the copy
// button side by side in a flex wrapper. The wrapper carries the
// maxWidth because the tables use the default table-layout: auto
// (index.css declares none): under it a max-width on an
// overflow: visible <td> does not constrain a white-space: nowrap
// descendant, so the 22rem cap has to sit on the element that
// sizes the row's content, or a long path stretches the column
// instead of eliding. The text keeps the cell's one-line clamp;
// the hover tooltip rides on the <td>.
function PathCellContent({ url, children }: {
  url: string, children: React.ReactNode
}) {
  return (
    <span style={{
      display: 'flex',
      alignItems: 'center',
      gap: '0.35em',
      maxWidth: '22rem'
    }}>
      <span style={{
        minWidth: 0,
        overflow: 'hidden',
        textOverflow: 'ellipsis',
        whiteSpace: 'nowrap'
      }}>
        {children}
      </span>
      <CopyUrlButton url={url} markdown />
    </span>
  )
}

// Mirrors *widgets* in lisp/model.lisp. The compiler rejects
// unknown widgets and injects :widget :textbox when :widget is
// missing, so a widget string outside this set means
// frontend/backend vocabulary drift — fail loudly here instead
// of silently rendering a text input. '' stays a text input
// (the compiler's own default rule for a missing :widget).
const WIDGET_VOCABULARY = new Set([
  'textbox', 'textarea', 'code', 'markdown', 'html', 'link', 'stars',
  'checkbox', 'checkbox-list', 'select', 'search-select', 'file',
  'file-path', 'password-new', 'password-read', 'button', 'hidden',
  'image', 'image-list', 'heading', 'date-time'
])

// Two-column property-sheet row for every field in the Add / Edit /
// View overlay form, the child region's expanded row and panel, and
// the page body: label right-aligned in a fixed left column
// (.field-label), value in the remainder (.field-value). Markdown
// bodies made label-on-top bury the next field's name mid-page;
// the gutter keeps the label->value pairing scannable. :hide-label
// is read through labelHidden on FORM — the form actually rendered —
// so absent, false, a legacy [], and any unknown wire value all mean
// shown, while a scoped value hides its label on its own form alone.
// The cell itself always exists (only its text and help icon go), so
// the gutter and value alignment hold. FORM is a required prop so tsc
// catches a call site that forgets it. Row spacing lives in
// .field-row.
function FieldRow({
  fieldKey, field, form, children
}: { fieldKey: string; field: Field; form: FieldForm;
     children: React.ReactNode }) {
  // :help renders its "?" toggle beside the label, so only where the
  // label is shown: help plus a hide-everywhere value is a compile
  // error (the icon anchors to the label), and a scoped value
  // suppresses the icon on exactly the forms where it hides the
  // label. labelHidden doubles as the defensive ignore for a stale
  // wire. Absent / empty / non-string help renders nothing.
  const help = typeof field.help === 'string' && field.help.length > 0
    ? field.help : null
  return (
    <div className={`field-row ${DUI_CLASS.field}`}
      data-dui-field={fieldKey} data-dui-widget={field['widget'] || ''}
      data-dui-form={form}>
      <div className={`field-label ${DUI_CLASS.fieldLabel}`}>
        {labelHidden(field, form)
          ? null
          : <>
              <label>{field.label}</label>
              {help && field.label
                ? <FieldHelp text={help} label={field.label} /> : null}
            </>}
      </div>
      <div className={`field-value ${DUI_CLASS.fieldValue}`}>{children}</div>
    </div>
  )
}

// RecordErrorBox (step 18): the failed-record surface — one
// component for both shells (the main return and the no-data /
// error early return) so they cannot drift. A contained alert
// box, not inline form chrome: Retry / Dismiss only. Dismiss IS
// the close — a third Close button here is what commingled with
// form controls — and its destination is dismissRecordError's
// stranding rule (single-row view form or landing). role=alert
// for screen readers; centered max-width box reads as a dialog
// without an overlay (the list below is legitimate context on
// non-hide-list types).
function RecordErrorBox({ message, onRetry, onDismiss }: {
  message: string
  onRetry: () => void
  onDismiss: () => void
}) {
  return (
    <div
      role="alert"
      style={{
        maxWidth: '30rem',
        margin: '1.5rem auto',
        padding: '1rem 1.25rem',
        textAlign: 'center',
        border: '1px solid var(--error-bright)',
        borderRadius: '0.375rem',
        background: 'var(--error-bg, transparent)'
      }}
    >
      <p style={{
        margin: '0 0 0.75rem',
        fontWeight: 500,
        color: 'var(--error-bright)'
      }}>
        {message}
      </p>
      <div>
        <button type="button" onClick={onRetry}>
          Retry
        </button>
        <button type="button" onClick={onDismiss}
          style={{ marginLeft: '0.5rem' }}>
          Dismiss
        </button>
      </div>
    </div>
  )
}

function renderFormField(
  field: Field, value: any,
  onChange: (v: string) => void
): React.ReactNode {
  const widget = field['widget'] || ''

  if (widget === 'stars') {
    const num = value ? Number(value) : null
    return (
      <StarRating
        value={num}
        interactive={true}
        onChange={onChange}
      />
    )
  }

  if (widget === 'date-time') {
    // :type :timestamp picker (the compiler enforces the pairing):
    // a trigger over a panel of our own — a Date box, a month
    // grid, time boxes and an OK / Cancel footer, all in the
    // page. DateTimePicker owns the draft and the two shapes
    // (dateTime.ts) — zone-naive, no browser-local conversion;
    // its wire value is a wall clock in the caller's configured
    // zone, which the API stores as UTC — and reports a
    // wire-shaped string like textbox, so form state and every
    // submit path stay as they are. Clear (to null) only on a
    // nullable field: the wire :not-null flag, absent means
    // clearable, as for search-select.
    return (
      <DateTimePicker
        value={value}
        onChange={onChange}
        label={field.label}
        clearable={field['not-null'] !== true}
      />
    )
  }

  // :html edits as source: a 16-row monospace textarea, the :code
  // editor's shape and taller — a page body is long. The value is
  // the source the server stores (sanitized on save; the reopened
  // form shows the sanitized result), and View mode is the reading
  // surface (renderReadOnlyField's html branch, through
  // HtmlFragment). The aria-label keeps the label pairing when the
  // label is hidden on this form.
  if (widget === 'html') {
    return (
      <textarea
        value={value || ''}
        onChange={e => onChange(e.target.value)}
        rows={16}
        aria-label={field.label}
        style={{
          width: '100%',
          resize: 'vertical',
          fontFamily: 'monospace',
          fontSize: '0.95em'
        }}
      />
    )
  }

  // :heading edits as a textbox on Add, Edit and the child
  // region's panel — the widget is presentation (the record's
  // headline on the view surfaces), the value a single text
  // column's — so the same field is edited exactly as it was as a
  // :textbox. The type and aria-label ternaries keep
  // special-casing link alone.
  if (widget === 'textbox' || widget === 'link' || widget === 'heading'
    || widget === '') {
    return (
      <input
        type={widget === 'link' ? 'url' : 'text'}
        aria-label={widget === 'link' ? field.label : undefined}
        value={value || ''}
        onChange={e => onChange(e.target.value)}
        style={{ width: '80ch', maxWidth: '100%' }}
      />
    )
  }

  // Widget present but no branch above caught it. Known =
  // routing bug (branch added to the form, not here); unknown =
  // backend vocabulary grew without the frontend.
  const known = WIDGET_VOCABULARY.has(widget)
  console.error(
    known
      ? `renderFormField: no branch for known widget "${widget}"`
      : `renderFormField: unknown widget "${widget}" ` +
        `(not in the compiled vocabulary)`)
  return (
    <span style={{ color: 'var(--error-bright)' }}>
      {known ? 'Unhandled' : 'Unknown'} widget: {widget}
    </span>
  )
}

// --- Read-only field rendering ---

// Context for the View-form FK link (step 25): what the link
// branch needs beyond (field, value) — the field key (to read
// the "<field>-id" sibling), the full record, the visible-type
// list (lowercased names), the is-View-form flag (Edit/Add
// read-only fields stay plain), and the permalink open callback.
interface ReadOnlyCtx {
  fieldKey: string
  record: Record<string, any>
  viewTypeList: string[]
  isViewForm: boolean
  open: ((t: string, id: string) => void) | null
  // M2M chip navigation (View-form chip navigation): the
  // current type's buildChipFieldMeta map — per-field lookup
  // facts for cross-list values. Only the view-form call
  // site sets it; every other surface (public page bodies,
  // Region rows, edit-mode read-only fields) leaves it
  // absent, and their chips stay inert spans.
  chipMeta?: Record<string, { m2m: boolean,
    lookup?: { type: string, field: string } }> | null
  // The heading slot's lifted style (the publisher override for
  // :widget :heading); null / absent = the widget's built-in
  // default. Set by the two call sites that render the headline:
  // the page body and the record form's View mode.
  headingStyle?: React.CSSProperties | null
  // Whether this site serves /p/files/ (false) or the signed-in
  // reader's private file route (true): the html branch's one
  // media decision (the styling slots' own). Set by the View-form
  // and page-body call sites.
  privateSite?: boolean
}

// Read-only chip list (Tag chips in view-form): array values —
// M2M cross-lists, :list fields — render as chip spans, the
// list cell's treatment, display-only (no filter, no
// navigation). Uncapped by design (Donnie, 2026-11-13): the
// view form is the detail surface where the full set lives,
// so every value renders — CELL_CHIP_LIMIT stays a list-cell
// concern. Empty renders the em dash, the house empty
// pattern.
//
// View-form chip navigation: with onOpen present (the
// view-form call site, M2M fields whose target resolves),
// chips become buttons that open the value's record — the
// FK-link affordance on this surface (title "Open <value>",
// pointer cursor; no arrow glyph: every chip is navigable,
// so the cell's differential marker would be constant
// noise). Every other surface keeps the inert span.
//
// labelOf: each chip's text from its value — a timestamp cell's, in
// the user's Timestamp Format (Settings). Only the text, the title
// and the aria-label take it: the key and the value onOpen receives
// stay the wire value.
function ReadOnlyChipList({ values, onOpen, labelOf }: {
  values: any[], onOpen?: (value: string) => void,
  labelOf?: (v: any) => string
}) {
  if (values.length === 0) {
    return <div style={{ color: 'var(--muted-2)' }}>—</div>
  }
  return (
    <span className="chip-list">
      {values.map(v => {
        const text = labelOf ? labelOf(v) : String(v)
        return onOpen ? (
          <button
            key={String(v)}
            type="button"
            className="chip"
            title={`Open ${text}`}
            aria-label={`Open ${text}`}
            onClick={() => onOpen(String(v))}
          >{text}</button>
        ) : (
          <span key={String(v)} className="chip">{text}</span>
        )
      })}
    </span>
  )
}

function renderReadOnlyField(
  field: Field,
  value: any,
  ctx?: ReadOnlyCtx
): React.ReactNode {
  const widget = field['widget'] || ''

  if (widget === 'link') {
    return <LinkWidget value={value} openLabel={field['open-label']} />
  }

  if (widget === 'image-list') {
    const paths: string[] = Array.isArray(value) ? value : []
    return (
      <ThumbnailGrid
        type={field.table || ''} paths={paths}
        captions={fieldCaptions(ctx?.record, field,
          ctx?.fieldKey)}
      />
    )
  }

  if (widget === 'image') {
    const path = typeof value === 'string' ? value : ''
    if (!path) {
      return <div style={{ color: 'var(--muted-2)' }}>—</div>
    }
    if (field.path === true) {
      return (
        <div style={{
          display: 'inline-flex', alignItems: 'center',
          gap: '0.75rem', flexWrap: 'wrap', maxWidth: '100%'
        }}>
          <ImagePreview
            type={field.table || ''} path={path}
            captions={fieldCaptions(ctx?.record, field,
              ctx?.fieldKey)}
            showLabel={false}
          />
          <span style={{ overflowWrap: 'anywhere' }}>{path}</span>
        </div>
      )
    }
    return (
      <ImagePreview
        type={field.table || ''} path={path}
        captions={fieldCaptions(ctx?.record, field,
          ctx?.fieldKey)}
      />
    )
  }

  if (widget === 'stars') {
    // Array-valued stars (write-through rating on Model Bank comes
    // back as [] for a raterless viewer) collapse to the single
    // value; empty renders the em dash, not a zero-star row.
    const num = typeof value === 'number' ? value
      : Array.isArray(value)
        ? value.length > 0 ? Number(value[0]) : null
        : value ? Number(value) : null
    if (num == null || isNaN(num))
      return <div style={{ color: 'var(--muted-2)' }}>—</div>
    return <StarRating value={num} />
  }

  if (widget === 'checkbox') {
    const isTrue = value === true || value === 'true'
    return (
      <div style={{ padding: '0.3rem 0' }}>
        {isTrue ? '\u2713' : ''}
      </div>
    )
  }

  // markdown read-only: rendered, full length (View mode is the
  // reading surface; the list cell is the clamped preview). Empty
  // renders the em dash, mirroring the code / textarea branch.
  // On the view-form / page-body surfaces (ctx.isViewForm true —
  // exactly those two call sites), the Markdown rides inside
  // MarkdownWithToc: extracted h2/h3/h4 headings render as a TOC
  // column beside the capped prose (companion to the markdown
  // width item). Every other surface (region rows, region
  // read-only fields, Edit/Add read-only fields, the offline
  // renderer) keeps plain Markdown — short content, cramped
  // quarters, and the shared component never learns about the
  // TOC.
  if (widget === 'markdown') {
    const text = readOnlyText(value, field)
    if (!text) {
      return <div style={{ color: 'var(--muted-2)' }}>—</div>
    }
    return (
      <div style={{ padding: '0.3rem 0', minHeight: '1.2em' }}>
        {ctx?.isViewForm === true
          ? <MarkdownWithToc text={String(text)} />
          : <Markdown text={String(text)} />}
      </div>
    )
  }

  // html read-only. On the view-form / page-body surfaces (ctx.
  // isViewForm true — the markdown TOC branch's rule) the value —
  // the server's sanitized copy, sent on every read — mounts
  // through the one HtmlFragment sink, its own heading included
  // and none added. Every other surface (a region row or panel,
  // an Edit / Add read-only field) reads it as text only:
  // htmlFieldBlock, never a live fragment. Empty renders the em
  // dash, the markdown branch's rule.
  if (widget === 'html') {
    const source = typeof value === 'string' && value.trim() !== ''
      ? value : null
    if (!source) {
      return <div style={{ color: 'var(--muted-2)' }}>—</div>
    }
    if (ctx?.isViewForm === true) {
      return <HtmlFragment html={source} privateSite={ctx.privateSite === true} />
    }
    const block = htmlFieldBlock(source)
    return block === ''
      ? <div style={{ color: 'var(--muted-2)' }}>—</div>
      : (
        <div style={{
          padding: '0.3rem 0',
          color: 'var(--label)',
          minHeight: '1.2em',
          whiteSpace: 'pre-wrap'
        }}>
          {block}
        </div>
      )
  }

  // heading read-only: the value is the record's headline — an <h2>
  // at page-title size under the shell's h1.banner document outline,
  // rendered outside any property-sheet row (both call sites invoke
  // this branch bare, no FieldRow). View-form surfaces only (the
  // page body and the record form's View mode — ctx.isViewForm true,
  // the markdown-TOC and FK-link branches' precedent): the child
  // region's expanded row, the region panel and Edit / Add read-only
  // fields pass no ctx or isViewForm false and fall through to the
  // default plain text — never an <h2> inside a label gutter. The
  // slot style spreads LAST so the publisher override wins
  // per-property — font-size alone can be set while the default
  // margins survive; do not reorder the spread. Empty renders the
  // em dash, the markdown branch precedent. Edit / Add render the
  // widget through renderFormField's textbox branch.
  if (widget === 'heading' && ctx?.isViewForm === true) {
    const text = typeof value === 'string' && value.trim() !== ''
      ? value : null
    if (!text) {
      return <div style={{ color: 'var(--muted-2)' }}>—</div>
    }
    // Bare, so it carries the row's contract marks itself
    // (data-dui-field / data-dui-widget / data-dui-form).
    return (
      <h2 className={DUI_CLASS.heading}
        data-dui-field={ctx.fieldKey} data-dui-widget="heading"
        data-dui-form="view-form"
        style={{
          margin: '0 0 0.6rem 0',
          fontSize: '1.9rem',
          lineHeight: 1.15,
          ...(ctx?.headingStyle ?? {})
        }}>{text}</h2>
    )
  }

  if (widget === 'code') {
    const source = cellText(value, field)
    return source.trim()
      ? <CodeListing source={source} />
      : <div style={{ color: 'var(--muted-2)' }}>—</div>
  }

  if (widget === 'textarea') {
    const text = readOnlyText(value, field)
    return (
      <div style={{
        padding: '0.3rem 0',
        color: 'var(--label)',
        minHeight: '1.2em',
        whiteSpace: 'pre-wrap'
      }}>
        {text || '—'}
      </div>
    )
  }

  // FK link (View form only): every gate leg must hold — the
  // field carries a target, the target names a visible type,
  // the record carries a string "<field>-id" sibling, and the
  // display value is a nonempty string (empty renders exactly
  // today's output, the em dash; whitespace-only text also
  // stays unlinked but renders as whitespace, exactly as
  // today; no fallback label is invented). Suppressed shapes
  // have target but no sibling (backend), invisible targets
  // fail the type list, and Edit/Add read-only fields never
  // enter (isViewForm false).
  if (ctx?.isViewForm && field.target != null) {
    const targetVisible =
      ctx.viewTypeList.includes(field.target)
    const sibling = ctx.record[`${ctx.fieldKey}-id`]
    const idOk = typeof sibling === 'string'
      && sibling.trim() !== ''
    const valOk = typeof value === 'string'
      && value.trim().length > 0
    if (targetVisible && idOk && valOk && ctx.open != null) {
      const target = field.target
      const href = `#/app?type=${
        encodeURIComponent(target)}&id=${
        encodeURIComponent(sibling)}`
      // A real <a>: modifier-click, middle-click, and open-in-
      // new-tab keep native behavior; only an unmodified left
      // click is intercepted into the app's open path (the
      // same path as a permalink arrival — writeUrl stays the
      // only hash writer). A link to the record already open
      // is a no-op (openEditForm's target check).
      const handleClick = (e: React.MouseEvent) => {
        if (e.metaKey || e.ctrlKey || e.shiftKey || e.altKey
            || e.button !== 0) return
        e.preventDefault()
        ctx.open!(target, sibling)
      }
      // A reference displaying a timestamp column reads in the user's
      // Timestamp Format; the link itself is untouched.
      const shown = field.timestamp === true
        ? formatTimestamp(value, getTimestampFormat()) : value
      return (
        <div style={{ padding: '0.3rem 0', minHeight: '1.2em' }}>
          <a
            className="chip"
            href={href}
            title={`Open ${shown}`}
            style={{ textDecoration: 'none' }}
            onClick={handleClick}
          >
            {shown}
          </a>
        </div>
      )
    }
  }

  // List-field chips (Tag chips in view-form): array values —
  // M2M cross-lists and :list fields — render as chip spans,
  // the list cell's treatment, display-only. Uncapped: the
  // view form is the detail surface, so the full set renders.
  // Empty arrays keep the em dash.
  //
  // View-form chip navigation (chip-to-record's third
  // surface): an M2M field with lookup facts, an open
  // handler, and a visible target gets clickable chips — one
  // lazy /api/value-id per click, then open. A miss /
  // ambiguity / unreadable row resolves null and the click
  // no-ops (the M2M id must resolve before there is anything
  // to open). Bare :list fields and surfaces without chipMeta
  // stay inert.
  if (Array.isArray(value)) {
    const open = ctx?.open
    const lookup = m2mViewNav(
      ctx?.chipMeta?.[ctx.fieldKey], open,
      ctx?.viewTypeList ?? [])
    return (
      <ReadOnlyChipList
        values={value}
        labelOf={field.timestamp === true
          ? v => formatTimestamp(v, getTimestampFormat())
          : undefined}
        onOpen={lookup && open
          ? async v => {
              let id: string | null = null
              try {
                const res = await apiFetch(
                  `/api/value-id?type=${
                    encodeURIComponent(lookup.type)}` +
                  `&field=${encodeURIComponent(lookup.field)}` +
                  `&value=${encodeURIComponent(v)}`)
                if (res.ok)
                  id = parseValueIdResult(await res.json())
              } catch { id = null }
              if (id != null) open(lookup.type, id)
            }
          : undefined}
      />
    )
  }

  // Default read-only: plain text display
  const text = readOnlyText(value, field)
  return (
    <div style={{
      padding: '0.3rem 0',
      color: 'var(--label)',
      minHeight: '1.2em'
    }}>
      {text || '—'}
    </div>
  )
}

// The scope control (plan 04): the one clearing surface shared
// by both shells (the filter-bar chip and the no-data
// fallback), so the two cannot drift on clearing semantics. A
// valid scope renders "Post: <title> ×" when the title has
// resolved and "Post ×" while unresolved or after a failed
// lookup — never the uuid. The whole chip clears (chip-to-
// record: every filter-region chip removes on a body click);
// the × is a glyph. The clear is clearScope, never
// toggleChipFilter (the scope is not a listFilters entry).
function ScopeChip({ title, onClear }: {
  title: string | null
  onClear: () => void
}) {
  return (
    <button
      type="button"
      className="chip chip-active"
      title="Clear post scope"
      onClick={onClear}
    >
      {title != null ? `Post: ${title}` : 'Post'}
      <span
        className="chip-x"
        aria-hidden="true">×</span>
    </button>
  )
}

// The invalid-scope surface (plan 04): a neutral error line
// with its Clear scope action — never a Post chip pretending
// the field is known. Structurally malformed input only; a
// structurally valid but server-invalid value takes the
// ordinary list error path instead.
function InvalidScopeNotice({ onClear }: {
  onClear: () => void
}) {
  return (
    <p style={{ color: 'var(--error)', margin: '0.5rem 0' }}>
      Invalid post scope
      <button
        type="button"
        onClick={onClear}
        style={{ marginLeft: '0.5rem' }}
      >
        Clear scope
      </button>
    </p>
  )
}

// A styling slot's HTML as the chrome sinks take it. On a
// site with guest login off /p/files/ answers nothing, so the
// slot's <img> sources load through /api/file as the
// signed-in reader. apiFileUrl reads the access token when it
// runs — here, in the render body, so a token rotation
// rebuilds the URLs. Anywhere else, the sanitized string as
// /api/info sent it.
function slotHtml(html: string, privateSite: boolean): string {
  return slotHtmlWithSources(html, privateSite ? apiFileUrl : null)
}

// The app header's h1: the styling banner (when set) or the title
// as a home link. Props only, no state (the PageDescription
// precedent); both logged-in render paths consume it so the branch
// lives once.
function AppTitle({ title, banner, privateSite, onHome }: {
  title: string
  banner: string | null
  privateSite: boolean
  onHome: () => void
}) {
  if (banner) {
    // The banner may carry its own anchors; nesting them inside
    // a header link is invalid HTML. Home is the way home.
    // Sanitized server-side on write (and again on read); this
    // and AppFooter's are, with HtmlFragment's, the app's only
    // three dangerouslySetInnerHTML sinks — do not route any other
    // string through them. slotHtml changes img and video src
    // values only; HtmlFragment takes the server-sanitized :html
    // copy and nothing else.
    return <h1 className={`banner ${DUI_CLASS.banner}`}
      dangerouslySetInnerHTML={{ __html: slotHtml(banner, privateSite) }} />
  }
  return (
    <h1 className={DUI_CLASS.banner}>
      <a href="#" onClick={e => { e.preventDefault(); onHome() }}
        style={{ textDecoration: 'none', color: 'inherit' }}>
        {title}
      </a>
    </h1>
  )
}

// Safe mode's notice: the site stylesheet is off in this page
// load. The first element of the shell, above the header. Its
// presentation is inline so the built-in look survives a stylesheet
// that restyles .dui-notice; the grammar's !important can still
// override it, which is the trusted-author line the plan draws —
// `/?nostyle=0` typed by hand is the recovery that needs no
// element at all (docs/styling.md → Recovery).
function StylesheetOffNotice() {
  return (
    <div className={DUI_CLASS.notice} role="status"
      style={{
        padding: '0.5rem 1rem', fontSize: '0.9rem',
        background: '#fff8dc', color: '#1a1a1a',
        borderBottom: '1px solid #d9c48a',
      }}>
      Safe mode: the site stylesheet is off in this tab.{' '}
      <a href="?nostyle=0">Turn the stylesheet back on</a>
    </div>
  )
}

// The signed-in shell's header — the app title and the view
// switcher (Home / Admin / the user's Settings / Logout), one
// component for both render paths so the two cannot drift. The
// dui- classes and data-dui-control marks are the designer's
// selector contract (docs/styling.md); the private app-header and
// view-switcher classes keep their own layout rules. The buttons'
// presentation lives in index.css (.dui-view-button).
function AppHeader({ title, banner, privateSite, viewMode, loggedInUser,
  systemTypes, settingsTypes, onHome, onSwitch, onLogout }: {
  title: string
  banner: string | null
  privateSite: boolean
  viewMode: ViewMode
  loggedInUser: string
  systemTypes: unknown[]
  settingsTypes: unknown[]
  onHome: () => void
  onSwitch: (mode: ViewMode) => void
  onLogout: () => void
}) {
  const switchButton = (mode: 'app' | 'admin' | 'settings', label: string,
    control: string) => (
    <button
      type="button"
      className={DUI_CLASS.viewButton}
      data-dui-control={control}
      onClick={() => { if (mode === 'app') onHome(); else onSwitch(mode) }}
      aria-current={viewMode === mode ? 'true' : undefined}
    >
      {label}
    </button>
  )
  return (
    <div className={`app-header ${DUI_CLASS.header}`}>
      <AppTitle title={title} banner={banner} privateSite={privateSite}
        onHome={onHome} />
      <div className={`view-switcher ${DUI_CLASS.viewSwitcher}`}>
        {/* View switcher: Home/Admin/user (Settings) select
            viewMode (Home via returnToLanding); the username
            button doubles as Settings. Not the type tab row. */}
        {switchButton('app', '🏠 Home', DUI_CONTROL.home)}
        {systemTypes.length > 0
          && switchButton('admin', '🔧 Admin', DUI_CONTROL.admin)}
        {settingsTypes.length > 0
          ? switchButton('settings', `👤 ${loggedInUser}`,
              DUI_CONTROL.settings)
          : <span style={{ fontSize: '1.1rem' }}>{loggedInUser}</span>}
        <button
          type="button"
          className={DUI_CLASS.viewButton}
          data-dui-control={DUI_CONTROL.logout}
          onClick={onLogout}
        >
          ⏏ Logout
        </button>
      </div>
    </div>
  )
}

// The type tab row — its own horizontal scroller, so the row never
// extends the document sideways (an unclipped row widens the
// document and the content pane stays at x=0, the blank-screen
// cause). The buttons do not shrink, so the bar overflows instead
// of squashing, and their focus ring is drawn inside the button
// because a scroll container would clip an outset one. The click
// scroll keeps the active tab visible and centered in the bar.
// Presentation lives in index.css (.dui-tabs / .dui-tab);
// data-dui-tab names the type and aria-current marks the active
// option — the one place the contract and the accessibility tree
// agree.
function AppTabs({ types, type, onChange }: {
  types: { name: string }[]
  type: string
  onChange: (name: string) => void
}) {
  if (types.length === 0) return null
  return (
    <div className={DUI_CLASS.tabs}>
      {types.map(t => (
        <button
          key={t.name}
          type="button"
          className={DUI_CLASS.tab}
          data-dui-tab={t.name}
          data-dui-control={DUI_CONTROL.tab}
          aria-current={t.name === type ? 'true' : undefined}
          onClick={e => {
            const node = e.currentTarget
            onChange(t.name)
            node.scrollIntoView({ behavior: 'smooth', inline: 'center',
                                  block: 'nearest' })
          }}
        >
          {t.name}
        </button>
      ))}
    </div>
  )
}

// The styling footer slot (when set), rendered at the shell level
// so it survives every view switch and form-open state. Same
// server-contract invariant as AppTitle's banner.
function AppFooter({ footer, privateSite }: {
  footer: string | null
  privateSite: boolean
}) {
  if (!footer) return null
  return <footer className={`app-footer ${DUI_CLASS.footer}`}
    dangerouslySetInnerHTML={{ __html: slotHtml(footer, privateSite) }} />
}

function App() {
  const [data, setData] = useState<ListResponse | null>(null)
  const [types, setTypes] = useState<TypeInfo[]>([])
  const [viewMode, setViewMode] = useState<ViewMode>('app')
  const [type, setType] = useState('__init__')
  // :page-description open/closed state, App-level and per-type:
  // the block mounts inside the list page, which refetches on
  // every sort / search / page / chip change — component-local
  // state would snap back to the model default on each refetch.
  // The map records only explicit toggles; an absent entry falls
  // to the model default (pageDescriptionOpen === true). React
  // state only: resets on reload, cleared on logout.
  const [pageDescOpen, setPageDescOpen] = useState<
    Record<string, boolean>>({})
  const [showAddForm, setShowAddForm] = useState(false)
  const [formValues, setFormValues] = useState<Record<string, any>>({})
  // Confirmation box for :widget :password-new fields. Keyed by
  // field name so multi-password forms stay independent; cleared
  // with the rest of the form state. (:password-read never
  // confirms — it collects an existing secret, it does not set
  // one.)
  const [passwordConfirm, setPasswordConfirm] =
    useState<Record<string, string>>({})
  const [selectedIds, setSelectedIds] = useState<string[]>([])
  // Multi-delete in-flight progress: null = idle, otherwise
  // {done, total} counts settled requests (successes and
  // failures both count — it is a progress bar, not a result).
  // Drives the Delete Selected button's disabled state and its
  // "Deleting n/m" label, and (via the beforeunload guard in
  // deleteSelected) warns before a reload truncates the batch.
  const [deleting, setDeleting] =
    useState<{ done: number; total: number } | null>(null)
  // Rows deleted by the in-flight (or just-finished) multi-delete
  // run, removed from the table as each request settles — the
  // visible list shrinking IS the progress feedback. Cleared when
  // fresh list data lands (the envelope is the truth; local
  // bookkeeping only bridges the gap until the post-run refetch).
  const [goneIds, setGoneIds] = useState<Set<string>>(new Set())
  // Post-run completion notice ("Deleted n of m rows"), shown
  // briefly so the run ends with an explicit all-clear instead of
  // silence. Cleared by timer or when the next run starts.
  const [deleteSummary, setDeleteSummary] =
    useState<{ ok: number; failed: number; total: number } | null>(null)
  const deleteSummaryTimer = useRef<ReturnType<
    typeof setTimeout> | null>(null)
  const [editRecord, setEditRecord] = useState<any>(null)
  // Plan 03 (region renderer): the normalized single region
  // spec retained from the open path's /api/item envelope
  // (result.children[0] ?? null — 02 attaches it beside
  // fields, and openEditForm's local itemJson is where it is
  // visible). Cleared everywhere editRecord is; the region
  // reads it, never data.result.
  const [childSpec, setChildSpec] =
    useState<ChildSpec | null>(null)
  // Read-only record view: the open editRecord renders through
  // the read-only field branches instead of inputs. Set by
  // openEditForm(record, true); cleared everywhere editRecord is.
  const [formViewing, setFormViewing] = useState(false)
  // Desired record target (URL-facing): recordId / recordMode
  // hold the requested record state. Kept distinct from the
  // loaded form (editRecord / formViewing) so the writer never
  // erases id during a fetch, and a failed open keeps its
  // permalink while showing a retryable error.
  const [recordId, setRecordId] = useState<string | null>(null)
  const [recordMode, setRecordMode] =
    useState<RecordMode>('view')
  // Record-open failure surface, separate from listError.
  // kind: 'item' (fetch failed / bad shape / edit-not-permitted
  // — Retry re-fetches the item directly) or 'metadata' (list
  // metadata failed / the requested form is not declared —
  // Retry re-issues the list fetch).
  const [recordError, setRecordError] =
    useState<RecordError | null>(null)
  // Navigation refs (record permalinks):
  //   navGen — persistent clock; advances on every
  //     invalidation (close, opens, type/view switches, logout,
  //     no-target rewrites, terminal metadata decisions) so two
  //     no-target states still differ.
  //   navRef — the *requested* target {generation, type, id,
  //     mode} (id/mode null when none; never bare null).
  //   attemptRef — the *attempted* open (sent toward
  //     /api/item): {attemptId, generation, type, id, mode}.
  //     attemptId outranks generation: a direct cross-type open
  //     can fetch before the target type's list metadata
  //     resolves, and a metadata Retry can issue a second fetch
  //     under the still-current generation; only the attempt
  //     identity fences both.
  //   attemptSeq — monotonic counter allocating attemptIds.
  const navGen = useRef(0)
  const navRef = useRef<NavTarget>(
    { generation: 0, type: null, id: null, mode: null })
  const attemptRef = useRef<Attempt | null>(null)
  const attemptSeq = useRef(0)
  // Writer cause ref (the echo rule): 'push' pending → the next
  // writer fire pushes (default); 'replace' pending and no push
  // → replaceState. Consumed and cleared on every writer fire.
  const pendingUrlCause = useRef<'push' | 'replace' | null>(null)
  // Parked-history latch: the latest history arrival
  // deliberately left app state untouched (a non-app hash or an
  // unknown/invisible type). While set, the writer suppresses
  // an automatic replace entirely; an intentional push is
  // allowed and clears the latch after writing.
  const parkedHistoryRef = useRef(false)
  // Settings auto-open suppression latch: the settings type
  // whose auto-open is suppressed (a record permalink wins over
  // the one-row convenience, and survives Close/Dismiss so it
  // cannot reopen-rewrite id in a loop).
  const settingsAutoOpenSuppressedRef = useRef<string | null>(
    null)
  // List-request freshness: one counter advancing on both
  // invalidation and request allocation; a response commits only
  // when its captured sequence is still the latest.
  const listSeq = useRef(0)
  // Saved-views request freshness (the listSeq shape): the fetch
  // effect advances it first, and a response commits only while
  // its captured sequence is still the latest — a slow response
  // from before a write or a logout cannot land over a newer list.
  const savedViewsSeq = useRef(0)
  // Clipboard-operation token for the copy-link button
  // (Public Link / Link; formerly Best Link): fences a pending
  // writeText so record A's in-flight copy cannot paint
  // confirmation on record B's button.
  const clipboardToken = useRef(0)
  // Copy-link button (Public Link / Link; formerly Best Link)
  // confirmation state: null | 'copied' | 'failed', with its
  // clear timer.
  const [copyState, setCopyState] =
    useState<'copied' | 'failed' | null>(null)
  const copyTimer = useRef<ReturnType<
    typeof setTimeout> | null>(null)
  const [listError, setListError] =
    useState<ListErrorOwner | null>(null)
  const [title, setTitle] = useState('Data UI')
  // Model identity from /api/info's :name — the deployment
  // identity ("scenebook"), not :title (display prose). Keys
  // the Columns control's localStorage sets (per model+type).
  // Empty string until /api/info lands: reads return the
  // all-visible default and writes no-op — no data-ui-prefixed
  // garbage keys can be written pre-login. Not cleared on
  // logout: one origin serves exactly one model, and the next
  // login's /api/info re-lands the same value.
  const [modelName, setModelName] = useState('')
  // Styling slots (banner / footer) from /api/info; null = absent
  // (slotFromInfo normalizes blank / non-string to null so a
  // removed slot clears on the next fetch).
  const [banner, setBanner] = useState<string | null>(null)
  const [footer, setFooter] = useState<string | null>(null)
  // The heading slot as a lifted React style object (the publisher
  // override for :widget :heading); null = absent / unparseable →
  // the widget's built-in default style.
  const [headingStyle, setHeadingStyle] =
    useState<React.CSSProperties | null>(null)
  // The runtime stylesheet (the :styling "stylesheet" slot) from
  // /api/info — CSS the server validated — or null: absent, blank
  // or omitted by the server (an invalid stored value is never
  // sent). Installed by useSiteStylesheet below.
  const [stylesheet, setStylesheet] = useState<string | null>(null)
  // The signed-in user's landing type, as the login and Home rules
  // resolved it (landingType, typeTabs.ts) — data-dui-landing's
  // reference — or null until one has resolved.
  const [landingTarget, setLandingTarget] = useState<string | null>(null)
  // The session generation the slots re-read (refreshSlots) is
  // fenced by: bumped when the session ends, so a read a logout or
  // an auth failure overtakes lands nowhere. A Styling save does
  // not bump it — the read must land.
  const slotsGen = useRef(0)
  const [pendingActions, setPendingActions] = useState<Set<string>>(new Set())
  const [elapsed, setElapsed] = useState<number | null>(null)
  const runningStartRef = useRef<number | null>(null)
  const [sortField, setSortField] = useState<string | null>(null)
  const [sortDir, setSortDir] = useState<'asc' | 'desc'>('asc')
  // Plan 09: the type's default ranking column (backend-echoed), or
  // null. Set only from responses to requests that sent no sort;
  // cleared on type change alongside the sort state.
  const defaultSortRef = useRef<string | null>(null)
  const [searchTerm, setSearchTerm] = useState('')
  const [debouncedSearch, setDebouncedSearch] = useState('')
  const [currentPage, setCurrentPage] = useState(1)
  const searchTimer = useRef<ReturnType<typeof setTimeout> | null>(null)
  // Chip filters (clickable list-value chips): fieldKey -> selected
  // values. Within a field, values union (has-any, sent as one :in
  // row); across fields, rows AND. Empty arrays are omitted from
  // the request (in () is invalid SQL / a 400).
  const [listFilters, setListFilters] = useState<
    Record<string, string[]>
  >({})
  // Phase 1 (hide exclusive roles): checked = append one
  // not-like row to /api/list filters when the listed type is
  // roles. Default on — the curated default view excludes the
  // per-user noise roles (machine-written :exclusive suffix).
  const [hideExclusive, setHideExclusive] = useState(true)
  // Phase 2 (negative search): the "Not…" term, complement of the
  // search box over the :searchable fields. Debounced exactly like
  // searchTerm; blank sends no rows (requests stay byte-identical).
  const [notTerm, setNotTerm] = useState('')
  const [debouncedNotTerm, setDebouncedNotTerm] = useState('')
  const notTimer = useRef<ReturnType<typeof setTimeout> | null>(null)
  // :filter-with :boolean selects: fieldKey -> 'yes' | 'no'. An
  // absent key means Any (the no-row state; absence is what makes
  // "active" a key count). Kept separate from listFilters (chip
  // shape Record<string, string[]>) — do not overload it.
  const [boolFilters, setBoolFilters] = useState<
    Record<string, 'yes' | 'no'>
  >({})
  // Seeding latch for those selects: the type we last seeded the
  // authored defaults for, or null (re-seed on next entry). Lives
  // with the other refs so the hook order is unconditional — a
  // hooks-order crash here blanks the page on login.
  const boolSeededForRef = useRef<string | null>(null)
  // :filter-with :date ranges: fieldKey -> a preset or an inclusive
  // typed civil-date pair. This is URL/saved-view state, not the chip
  // row array; fetchList resolves it to the existing gte/lt rows.
  const [dateFilters, setDateFilters] = useState<
    Record<string, DateFilterState>
  >({})
  const [datePickerOpen, setDatePickerOpen] = useState<string | null>(null)
  // Post scope (plan 04): the comments-tab FK scope — its own
  // state slot and its own URL dimension, never a listFilters
  // row (display-column chip semantics) and never a reuse of
  // id (which names the open record; a scoped list may carry
  // both). none / valid {via, id} / invalid {raw, kept for the
  // writer / history round trip}. SCOPE_NONE is the shared
  // constant so the effect deps treat "no scope" as one stable
  // value.
  const [scope, setScope] = useState<ScopeState>(SCOPE_NONE)
  // Resolved scope title: the visible chip text for the
  // current scope, or null (the generic "Post" chip). Keyed by
  // the current title key (titleKeyRef, assigned during
  // render) — an unkeyed string can flash post A's title on
  // post B.
  const [scopeTitle, setScopeTitle] = useState<string | null>(
    null)
  // Title-resolution session machinery (plan 04): a monotonic
  // epoch advanced by resetSessionState (logout / auth
  // failure), a per-session cache and in-flight registry keyed
  // epoch|targetType|id (the epoch in the key is what makes a
  // cached guest failure unable to suppress a later session's
  // lookup), and a request sequence + current-key ref fencing
  // visible commits. A cache write requires the same epoch; a
  // visible commit additionally requires the latest sequence
  // and the same current key.
  const sessionEpochRef = useRef(0)
  const titleCacheRef = useRef<
    Map<string, string | null>>(new Map())
  const titleInFlightRef = useRef<
    Map<string, Promise<string | null>>>(new Map())
  const titleSeqRef = useRef(0)
  const titleKeyRef = useRef<string | null>(null)
  // Chip-to-record lookups (M2M chips): epoch-keyed id
  // cache (state, so a landing lookup re-renders the
  // arrow), an in-flight set, and a generation fencing
  // commits across clears (resetSessionState /
  // resetListQuery).
  const [chipNavIds, setChipNavIds] =
    useState<Record<string, string | null>>({})
  const chipNavInFlight = useRef<Set<string>>(new Set())
  const chipNavGen = useRef(0)
  const clearChipNav = () => {
    ++chipNavGen.current
    chipNavInFlight.current.clear()
    setChipNavIds({})
  }
  // Cell-chip double-click guard (chip-to-record): the last
  // filter click (performance.now()) per field+value. A
  // multi-click must act as one click — click 1 filters and
  // click 2 must not navigate (reference arrows appear in the
  // same render: the "<field>-id" sibling is row data) or
  // unfilter (an M2M lookup is still in flight). The
  // browser's own count (event.detail) is not enough — the
  // filter's re-fetch can remount the button and reset it —
  // so navigate/unfilter clicks are also dropped within
  // CHIP_DBLCLICK_MS of the chip's filter click. Only filter
  // clicks arm the guard; keyboard Enter (detail 0) filters,
  // and a second Enter after the window navigates.
  const chipFilterClickRef = useRef<
    Map<string, number>>(new Map())
  const chipClickGuard = (f: string, v: string) =>
    (detail: number, action: ChipClick): boolean => {
      const key = `${f}\u0000${v}`
      if (action === 'filter') {
        if (detail > 1) return true
        chipFilterClickRef.current.set(
          key, performance.now())
        return false
      }
      const at = chipFilterClickRef.current.get(key)
      return suppressChipClick(detail,
        at === undefined ? null
          : performance.now() - at)
    }
  // Chip picker (searchable chip filtering): which chip field's
  // picker is open, or null. Lifted here, not owned per-picker,
  // so opening one closes any other. Not cleared by
  // resetListQuery: the filter bar unmounts on every type /
  // view change, which unmounts the open panel with it — an
  // effect adding setChipPickerOpen(null) to those paths would
  // be dead code in practice.
  const [chipPickerOpen, setChipPickerOpen] = useState<
    string | null
  >(null)
  // Columns popover (column visibility): joins the
  // one-popover-at-a-time contract — opening it closes any
  // chip picker, and a chip picker opening closes it.
  const [columnsPickerOpen, setColumnsPickerOpen] =
    useState(false)
  // Saved list views: the user's rows of the hidden built-in
  // saved-views type, fetched once per session and again after
  // every write (savedViewsRev is the write-only re-render
  // counter that re-fires the fetch effect). Each view carries
  // its parsed state and its hash link, computed once when the
  // fetch lands and never per render (parseQueryString's guards
  // warn on a malformed param). The Save view popover joins the
  // one-popover-at-a-time contract with the chip pickers and the
  // Columns control.
  const [savedViews, setSavedViews] = useState<
    (SavedView & { state: UrlState, href: string })[]>([])
  const [savedViewsRev, bumpSavedViews] = useState(0)
  const [saveViewOpen, setSaveViewOpen] = useState(false)
  // Write-only re-render invalidator for the hidden-column
  // sets (the setTokenVersion shape): the store IS the state
  // — localStorage is read at render, beside listFields — so
  // a toggle / Show all / ✕-toggle writes storage and bumps
  // this counter to force the re-render that re-reads it. No
  // React mirror of the stored set exists (no stale-closure
  // or cross-tab-sync bug class, and zero flash on type /
  // model switches). Every bump uses the functional-updater
  // form — the setter type declares one required argument.
  const [, bumpHiddenColumns] = useState(0)
  // App state in the URL (Step 2.5): names the type whose first
  // fetch went out without its form-dependent rows (not-ilike /
  // bool :eq) because data did not yet belong to it — a URL
  // re-seed assigns those fields in the same commit as setType,
  // so the first request runs against the previous type's form
  // (or none). The arrival effect below consumes it: one refetch
  // when the type's form arrives. Cleared by resetListQuery
  // alongside boolSeededForRef, and by the arrival effect itself
  // (one-shot by construction). Never armed on the click paths —
  // changeType / switchViewMode / returnToLanding run
  // resetListQuery first, so wantsFormRows is false there.
  const pendingFormRefetchRef = useRef<string | null>(null)
  // Restore signal: set once by the restore effect before the
  // /api/public-info effect's async callback runs (mount effects
  // fire in declaration order). The public-info effect reads it
  // inside its .then to suppress :guest-auto for a restored
  // session. A ref, not state: both effects fire in the same
  // commit and the flag must be readable without racing
  // setLoggedIn. Must stay an unconditional hook up here with
  // the other refs — a hooks-order crash blanks the page.
  const restoredRef = useRef(false)

  // The open record form element — the one <form> of the main
  // return (it renders Add, Edit and View). The cursor-in-first-field
  // effect below reads it after the commit that mounts the Edit
  // form. A ref, not state: nothing renders from it.
  const editFormRef = useRef<HTMLFormElement>(null)

  // Auth state
  const [username, setUsername] = useState('')
  const [password, setPassword] = useState('')
  const [loginError, setLoginError] = useState('')
  const [loggedIn, setLoggedIn] = useState(false)
  const [loggedInUser, setLoggedInUser] = useState('')
  const [guestAllowed, setGuestAllowed] = useState(false)
  // True once /api/public-info has answered that guest login is
  // off — a private site, where /p/files/ answers nothing and the
  // styling slots' images load through /api/file. False until that
  // answer and after a failed request: the slots then keep their
  // /p/files/ sources, as they always have. Not !guestAllowed: that
  // flag starts false on every site and is set only when the answer
  // allows guests, so it would read as "private" on a public site
  // until /api/public-info lands.
  const [privateSite, setPrivateSite] = useState(false)

  // When token refresh fails, force return to login screen
  useEffect(() => {
    onAuthFailure(() => {
      setLoggedIn(false)
      setLoggedInUser('')
      resetSessionState()
      slotsGen.current++
      setBanner(null)
      setFooter(null)
      setHeadingStyle(null)
      // the session's stylesheet goes with it (useSiteStylesheet
      // takes the element out on the next commit)
      setStylesheet(null)
      setLandingTarget(null)
      // The signed-out user's settings go, and a settings read still in
      // flight lands nowhere.
      applyCssVariables({})
      settingsReader.invalidate()
      setTimestampFormat(null)
    })
  }, [])

  // Restore a persisted session ("stay logged in"): seed the
  // api module vars and flip loggedIn so the [loggedIn] data
  // effects run exactly as after a fresh login. No preflight:
  // a stale access token is recovered by apiFetch's 401 →
  // refresh → retry, and a dead refresh token lands on the
  // login screen via onAuthFailure. No cleanup: StrictMode
  // double-invokes mount effects in dev and restoreSession is
  // idempotent — a cleanup nulling the module vars would log
  // the user out in dev only.
  useEffect(() => {
    const session = restoreSession()
    if (session) {
      restoredRef.current = true
      setLoggedIn(true)
      setLoggedInUser(session.username)
      fetchAndApplyCssVariables()
    }
  }, [])

  // Re-render image URLs after a silent token rotation: <img>
  // srcs bypass apiFetch (no 401 retry), and fileUrl reads
  // getAccessToken() at render time — the bump is what makes
  // that render happen. The :styling slots' images on a site
  // with guest login off are among those URLs: slotHtml (above
  // AppTitle) rebuilds them in the render bodies of AppTitle and
  // AppFooter, which may not be memoized without the version
  // threaded as a prop. Registered from a mount effect, never
  // the render body (a render-body assignment stacks stale
  // callbacks). Single-slot: this registration replaces any
  // earlier one, and the cleanup restores whatever was there
  // before us. Only the setter is taken today: nothing reads
  // the count while nothing is memoized — the re-render itself
  // rebuilds the URLs. If React.memo ever lands on the image
  // path, take the value too and thread it as a prop.
  const [, setTokenVersion] = useState(0)
  useEffect(() => {
    const displaced = onTokenRefreshed(
      () => setTokenVersion(v => v + 1))
    return () => { onTokenRefreshed(displaced) }
  }, [])

  // The user's Timestamp Format (Settings) is module state in
  // dateTime.ts, read at render by every read surface — the access
  // token's shape. This bump is what re-renders the cells when a
  // fetch changes it. Registered from a mount effect, never the
  // render body, and the cleanup restores whatever was there before
  // us, as the token registration above does.
  const [, setFormatVersion] = useState(0)
  useEffect(() => {
    const displaced = onTimestampFormatChange(
      () => setFormatVersion(v => v + 1))
    return () => { onTimestampFormatChange(displaced) }
  }, [])

  // Shared post-login path: the Login button, "Continue as guest",
  // and auto-guest all land here.
  const completeLogin = (user: string, access: string, refresh: string) => {
    setTokens(access, refresh, user)
    setLoggedIn(true)
    setLoggedInUser(user)
    setUsername('')
    setPassword('')
    fetchAndApplyCssVariables()
  }

  const loginAsGuest = async (): Promise<boolean> => {
    try {
      const res = await fetch('/api/login', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ username: 'guest', password: '' })
      })
      const json = await res.json()
      if (json.status === 'success' && json.result) {
        const access = json.result['access-token']
        const refresh = json.result['refresh-token']
        if (access && refresh) {
          completeLogin('guest', access, refresh)
          return true
        }
      }
    } catch {
      /* fall through — leave the login form up */
    }
    return false
  }

  // Fetch the app title + guest flag on mount (pre-login, no auth
  // required). When the model allows guest login, transparently sign
  // in as guest unless this tab opted out via the skip flag (set on
  // guest logout, so the login form stays reachable for an admin).
  useEffect(() => {
    let cancelled = false
    fetch('/api/public-info')
      .then(r => r.ok ? r.json() : null)
      .then(async json => {
        if (cancelled || !json?.result) return
        if (json.result['title']) {
          setTitle(String(json.result['title']))
        }
        const fav = faviconFromPublicInfo(json.result)
        if (fav) applyFavicon(document, fav)
        setPrivateSite(json.result['guest-allowed'] !== true)
        // Strict true: plist-to-json emits [] for a bare nil, which
        // must not count as allowed.
        if (json.result['guest-allowed'] === true) {
          setGuestAllowed(true)
          // FR-6: auto-guest only when guest-allowed === true AND
          // guest-auto !== false (strict, same [] pitfall).
          // "Continue as guest" stays gated on guest-allowed alone.
          // A restored session suppresses auto-guest (the ref is
          // set by the restore effect before this callback runs)
          // — restore must win, or guest login would clobber the
          // stored session and replace the server-side refresh
          // token.
          const guestAuto = json.result['guest-auto']
          if (guestAuto !== false
              && !restoredRef.current
              && !sessionStorage.getItem('data-ui-skip-auto-guest')) {
            await loginAsGuest()
          }
        }
      })
      .catch(() => {})
    return () => { cancelled = true }
  }, [])

  // Keep the browser title bar in sync with the app title (the
  // model's name), not the static "Data UI" from index.html.
  useEffect(() => {
    document.title = title
  }, [title])

  const handleContinueAsGuest = async () => {
    sessionStorage.removeItem('data-ui-skip-auto-guest')
    await loginAsGuest()
  }

  const isEditMode = !!editRecord
  // View mode: an open record rendered read-only (no Update /
  // Delete / action buttons) — for users who can read a type
  // but not update it, and for editors who just want to look.
  const isViewMode = !!editRecord && formViewing
  // The form an open record form reads from. Absent view-form
  // means no view surface (no fallback), so view mode exists
  // only when the payload declares it. hasViewForm gates the
  // three entry points into view mode (the row click, the
  // settings auto-open, and submitForm's post-update reopen).
  const hasViewForm = !!data?.result?.['view-form']
  const viewFormName = 'view-form'
  const openFormName = isViewMode ? viewFormName : 'update-form'
  // The form the main <form> renders field metadata for, and whose
  // label rule its rows and gutter read: the open record's view /
  // update form, or the Add form while no record is open. It is not
  // openFormName, which reads update-form during Add as well — that
  // one names the record form alone (the fetch URL and the :hide-list
  // read below). One key for the gutter, every row's fieldMeta and
  // the file / image activeFormDef, so the Add and Edit paths can
  // never disagree about which form is on screen. Precedence as
  // elsewhere: isEditMode before showAddForm (isViewMode implies
  // isEditMode; both derive from editRecord).
  const openFieldForm: FieldForm = isEditMode ? openFormName : 'add-form'

  // The open form's :hide-list t: the author suppressed the list
  // (table, pagination, record count) while this form is open.
  // Resolve the open form once with the renderer's own precedence
  // — isEditMode before showAddForm, the <form> block's condition
  // (isViewMode implies isEditMode; both derive from editRecord) —
  // then read the flag through Record<string, any> (a Field-typed
  // index does not compile against boolean; the flag is not a
  // field). Absent, false, and a legacy [] all mean show — strict
  // === true, as every registered boolean key reads (a Field's
  // :hide-label is no longer a plain boolean and reads through
  // labelHidden instead). No form open → undefined → false → the
  // list shows: that is the whole product rule.
  const activeForm = isEditMode
    ? data?.result?.[openFormName]
    : showAddForm ? data?.result?.['add-form'] : undefined
  // The requested form's metadata for a pending or failed
  // record target (editRecord null → activeForm undefined).
  // Gated on the envelope being the target type's — a
  // cross-type transition's stale envelope must not leak its
  // forms into the decision.
  const requestedForm: Record<string, any> | undefined =
    recordId != null && data?.result?.['type-key'] === type
      ? (data.result as Record<string, any>)[
          recordMode === 'edit'
            ? 'update-form' : 'view-form']
      : undefined
  const hideList =
    (activeForm as Record<string, any> | undefined)
      ?.['hide-list'] === true
    // A pending or failed record target also hides the list
    // when the *requested* form says so: the one-row table
    // would otherwise render under an in-flight open or the
    // error box on a :hide-list t type (settings).
    || (!isEditMode && !showAddForm
        && requestedForm?.['hide-list'] === true)

  // Total comes from the last successful fetch envelope; do not
  // derive it from records.length (wrong on any page past 1).
  const totalRecords = data?.result?.total ?? 0
  const totalPages = Math.max(1, Math.ceil(totalRecords / PAGE_SIZE))

  const homeTabs = types.filter(isHomeTab)
  const systemTypes = types.filter(t => t.category === 'system')
  const settingsTypes = types.filter(t => t.category === 'settings')

  const activeTypes = viewMode === 'admin' ? systemTypes
    : viewMode === 'settings' ? settingsTypes
    : homeTabs

  const fetchList = async (): Promise<ListResponse | null> => {
    // Sequence guard: capture the sequence this request runs
    // under (allocation advances the same counter invalidation
    // uses); every commit below re-checks it, so an older
    // response can never replace newer metadata or regress
    // newer sort/page/error state.
    const seq = ++listSeq.current
    // ListErrorOwner now, not a bare string: setListError(null)
    // stays a plain clear.
    setListError(null)
    // An invalid structural scope stands down before any
    // request (plan 04): the sequence is allocated (older work
    // invalidated), the error and the old envelope clear, and
    // nothing is fetched — never an unscoped bootstrap, never
    // stale rows. A structurally valid but server-invalid
    // field or non-UUID value takes the ordinary error path
    // below instead (fail-closed through listError).
    if (scope.kind === 'invalid') {
      setData(null)
      return null
    }
    // Page type: a bare-URL branch that skips the whole request
    // build, not just the query string. The backend 400s filters
    // (including the bare-UUID shorthand) and sort on a page, and
    // search 400s earlier in phase-a-search-clause — so skipping
    // the builder is load-bearing, not an optimization: URL-seeded
    // query state reaches fetchList without passing through
    // resetListQuery (the login seed and the history listener
    // assign fk / q / sort / filters / bool directly from the
    // entry), so a pasted URL carrying an fk or filter would
    // otherwise emit a filter row the page rejects. limit /
    // offset are unconditional in the base URL today, so the
    // branch replaces the base-URL construction itself; the
    // backend ignores them anyway (a page is not a page of a
    // list).
    const pageType =
      types.find(t => t.name === type)?.pageType === true
    let url: string
    if (pageType) {
      url = `/api/list?type=${type}`
    } else {
    const offset = (currentPage - 1) * PAGE_SIZE
    url = `/api/list?type=${type}&limit=${PAGE_SIZE}&offset=${offset}`
    if (sortField) {
      url += `&sort=${sortField}:${sortDir}`
    }
    if (debouncedSearch) {
      url += `&search=${encodeURIComponent(debouncedSearch)}`
    }
    // Chip filters, two families sharing the listFilters values
    // slot: M2M chips emit one [type, fieldKey, "has-all", values]
    // row per chip-eligible field — intersection within the field
    // (additive chip clicks narrow), field-scoped shape, first
    // element the listed type. Reference chips emit one
    // target-keyed [table, column, "in", values] row — first
    // element the field's :target type key, second the target's
    // identity display column (the wire :column), union within the
    // field (a single-value FK has no intersection reading); two
    // reference fields sharing one target emit two rows, ANDed
    // through the one shared join column (distinct selections
    // typically match nothing — v1 limitation; the joined-column
    // aliasing relaxation owns per-field rows).
    // Across fields the rows AND-compose. Both families' rows are
    // form-dependent (meta comes from the arrived form), hence the
    // chipMeta guard: an empty map when formReady is false — no
    // rows against a departed type's form; the armed one-shot
    // refetch rebuilds them.
    {
      const rows: (string | string[])[][] = []
      // The scope row (plan 04): emitted independently of
      // formReady — the via is already in the scope, so there
      // is no reason to wait for list-form metadata — and
      // before the final nonempty check. A cold scoped request
      // therefore carries fk-eq on the FIRST request; the
      // form-dependent rows (chips / notq / bool) still ride
      // the one-shot refetch. Never an unscoped metadata
      // bootstrap.
      if (scope.kind === 'valid') {
        rows.push([type, scope.via, 'fk-eq', scope.id])
      }
      // Raw non-emptiness — NOT a picker-arm narrowing: the arming
      // path runs only when formReady is false, and chipMeta is {}
      // exactly then (a narrowing is empty precisely where it is
      // consulted — dead code that silently drops the filter).
      // listFilters keys always belong to the requested type at
      // fetch time (resetListQuery clears on type change; both URL
      // seeds assign together with setType); keys naming no picker
      // are skipped by the (!meta) continue below and cost one
      // harmless refetch.
      const formReady = data?.result?.['type-key'] === type
      const chipMeta = formReady
        ? buildChipFieldMeta(
            data?.result?.['list-form'] || {}, type)
        : {}
      for (const [fieldKey, values] of Object.entries(listFilters)) {
        if (values.length === 0) continue
        const meta = chipMeta[fieldKey]
        if (!meta) continue
        if (meta.m2m) {
          // M2M: unchanged emission, intersection within the
          // field (the todo-list chip-narrowing behavior).
          rows.push([type, fieldKey, 'has-all', values])
        } else {
          // Reference: target-keyed, the backend's existing
          // join-filter pushdown row — first element the field's
          // :target type key, second the target's identity display
          // column (the wire :column).
          rows.push([meta.table, meta.column!, 'in', values])
        }
      }
      // Phase 1: hide the per-user exclusive roles (name suffix
      // :exclusive, trigger-enforced — same signal the backend's
      // exclusive-role-p reads). Case-sensitive not-like is exact
      // here: the suffix is machine-written lowercase.
      if (type === 'roles' && hideExclusive) {
        rows.push(['roles', 'name', 'not-like', '%:exclusive'])
      }
      // Phase 2: one not-ilike row per searchable field — the
      // complement of search's OR-ILIKE group (rows AND
      // together). Form-dependent rows (this loop and the bool
      // :eq loop below) read the *last fetched* type's form, not
      // the requested type's — data is not a fetch-effect dep.
      // On the click paths resetListQuery has emptied these
      // fields, so the stale form contributes nothing; a URL
      // re-seed (login / history listener) assigns notq / bool
      // in the same commit as setType, so the first request
      // would read the wrong form ({} at login, the departed
      // type on cross-type Back — silent unfiltered list or a
      // parse-field 404, with nothing healing it). Guard: build
      // these rows only when data belongs to the requested type;
      // otherwise arm the one-shot refetch (Step 2.5's arrival
      // effect) that refires once the form arrives.
      const wantsFormRows =
        !!debouncedNotTerm || Object.keys(boolFilters).length > 0
        || Object.keys(dateFilters).length > 0
        || Object.values(listFilters)
             .some(v => v.length > 0)
      if (!formReady && wantsFormRows) {
        pendingFormRefetchRef.current = type
      }
      const form = formReady
        ? data?.result?.['list-form'] || {} : {}
      if (debouncedNotTerm) {
        for (const [fieldKey, f] of Object.entries(form)) {
          if (f.searchable === true) {
            rows.push([type, fieldKey, 'not-ilike',
                       `%${debouncedNotTerm}%`])
          }
        }
      }
      // Boolean selects (:filter-with :boolean): one :eq row per
      // field with a Yes/No choice. The value is the string
      // ":true" / ":false" — parse-filters coerces those to the
      // keywords on :type :boolean fields, the only encoding
      // value-type-p accepts. Any sends no row. Same
      // form-dependent guard as the not-ilike loop above.
      {
        for (const [fieldKey, f] of Object.entries(form)) {
          if (filterWithKind(f['filter-with']) !== 'boolean') continue
          const choice = boolFilters[fieldKey]
          if (choice === 'yes' || choice === 'no') {
            rows.push([type, fieldKey, 'eq',
                       choice === 'yes' ? ':true' : ':false'])
          }
        }
      }
      // Civil-date ranges use the existing half-open timestamp filter
      // rows. A URL-seeded range for a field not declared :date in the
      // arrived form is retained in state but emits no rows; a later
      // form that declares it activates it without a parser change.
      for (const [fieldKey, state] of Object.entries(dateFilters)) {
        const field = form[fieldKey]
        if (!field || filterWithKind(field['filter-with']) !== 'date') {
          continue
        }
        rows.push(...dateRangeFilterRows(type, fieldKey, state))
      }
      if (rows.length > 0) {
        url += `&filters=${encodeURIComponent(JSON.stringify(rows))}`
      }
    }
    } // end non-page request build
    try {
      const res = await apiFetch(url)
      if (!res.ok) {
        throw new Error(`Request failed (${res.status})`)
      }
      const json: ListResponse = await res.json()
      // Stale-response fence: every commit in this resolution
      // (setData, the sort echo, the defaultSortRef cache, the
      // page clamp) happens only when this response's captured
      // sequence is still the latest issued.
      if (seq !== listSeq.current) return json
      setData(json)
      // Plan 09: paint sortField/sortDir from the echoed effective
      // sort on every successful fetch (including null — base types
      // with no sort echo unsorted). The backend owns the ranking
      // default (first sortable measure DESC on rollups), so the
      // header indicator always matches the actual order.
      const echoed = json?.result?.sort ?? null
      if (echoed && typeof echoed.field === 'string') {
        if (sortField !== echoed.field
            || sortDir !== (echoed.dir === 'desc'
              ? 'desc' : 'asc')) {
          // Echo commit — mark replace (an automatic
          // reconciliation write earns no Back entry), but
          // never while a user push is pending (push precedence
          // for the entire pending writer run).
          if (pendingUrlCause.current !== 'push') {
            pendingUrlCause.current = 'replace'
          }
        }
        setSortField(echoed.field)
        setSortDir(echoed.dir === 'desc' ? 'desc' : 'asc')
      } else {
        if (sortField !== null) {
          if (pendingUrlCause.current !== 'push') {
            pendingUrlCause.current = 'replace'
          }
        }
        setSortField(null)
        setSortDir('asc')
      }
      // Cache the type's default ranking column, but only when this
      // request sent no sort: an echo from a sorted request is the
      // echoed request, not the default, and caching it would attach
      // the toggle-only exception to the wrong column.
      if (!sortField) {
        defaultSortRef.current = echoed && typeof echoed.field === 'string'
          ? echoed.field : null
      }
      // Clamp the page if the result set shrank under us (e.g.
      // deletions). total lives at json.result.total (the REST
      // layer wraps every payload in a result envelope); using
      // records.length would report the page size as the total.
      const total = json?.result?.total ?? 0
      const maxPage = Math.max(1, Math.ceil(total / PAGE_SIZE))
      if (currentPage > maxPage) {
        // Echo commit (page clamp) — replace, same precedence.
        if (pendingUrlCause.current !== 'push') {
          pendingUrlCause.current = 'replace'
        }
        setCurrentPage(maxPage)
      }
      return json
    } catch (err: any) {
      // Error commits are sequence-guarded too, and the error
      // carries its owner (type + sequence + message): readers
      // treat it as current only under
      // err.type === type && err.sequence === listSeq.current.
      if (seq !== listSeq.current) return null
      setData(null)
      setListError({
        type, sequence: seq,
        message: err.message || 'Failed to load data'
      })
      return null
    }
  }

  // fetchList closes over page/sort/search; keep a stable reference
  // for the running-status poll interval so it always calls the
  // current fetchList without restarting the timer.
  const fetchListRef = useRef(fetchList)
  fetchListRef.current = fetchList

  // Reset all list-query state (sort, search, page, selection) when
  // the list identity changes. Reused by changeType, switchViewMode,
  // and returnToLanding so the new type's first fetch lands on page 1
  // with clean params (no stale sort/search carried over).
  // Every commit inside is a list-query change: the sequence
  // bumps synchronously here (a committed change does not issue
  // its replacement request until the fetch effect runs after
  // the render, so an older response resolving in that gap still
  // holds the latest issued sequence).
  const resetListQuery = () => {
    ++listSeq.current
    setSortField(null)
    setSortDir('asc')
    defaultSortRef.current = null
    setSearchTerm('')
    setDebouncedSearch('')
    setNotTerm('')
    setDebouncedNotTerm('')
    setListFilters({})
    setBoolFilters({})
    setDateFilters({})
    // Chip-nav lookups (M2M ids) die with the list identity:
    // re-entry re-resolves through the lookup effect, so a
    // renamed or deleted target cannot stay cached.
    clearChipNav()
    // The scope clears with the list identity (plan 04): a
    // scope omitted here would survive a type change and emit
    // against the wrong type. clearScope is the explicit
    // user-facing clearer; this is the identity reset.
    setScope(SCOPE_NONE)
    // Forget the per-type seeding so the next type (or re-entry
    // into this one) re-seeds its authored defaults. This ref is
    // the only thing standing between every list refetch and
    // re-clobbering the user's filters — it must be cleared by
    // every future {} clearer too, or the next fetch re-seeds
    // and silently undoes the user's Any.
    boolSeededForRef.current = null
    // Settings auto-open suppression (step 16): a fresh list
    // identity is an explicit entry (type tab, view switch,
    // Home, logout, a cross-type open) — the convenience
    // auto-open resumes there. History arrivals never pass
    // through here, so a Back into the id-less settings entry
    // keeps the latch (no reopen-rewrite loop).
    settingsAutoOpenSuppressedRef.current = null
    // App state in the URL (Step 2.5): a type click between the
    // arming fetch and the arrival must not fire a refetch for a
    // type the user left. Cheap, and keeps the two per-type refs
    // under one clearer (logout is covered too —
    // resetSessionState calls this).
    pendingFormRefetchRef.current = null
    if (searchTimer.current) clearTimeout(searchTimer.current)
    if (notTimer.current) clearTimeout(notTimer.current)
    setCurrentPage(1)
    setSelectedIds([])
  }

  // Reset all session-scoped UI state so the next login starts
  // clean. Without this, the next session inherits the previous
  // one's view mode (admin tabs under a regular user), type,
  // page, and half-open forms.
  const resetSessionState = () => {
    setViewMode('app')
    setType('__init__')
    setTypes([])
    setData(null)
    setShowAddForm(false)
    clearRecordTarget({ invalidateList: false })
    setListError(null)
    setPageDescOpen({})
    // Session end invalidates all navigation and list state.
    ++navGen.current
    navRef.current =
      { generation: navGen.current,
        type: null, id: null, mode: null }
    attemptRef.current = null
    ++listSeq.current
    resetListQuery()
    // Title-resolution session invalidation (plan 04): advance
    // the epoch, clear the cache / in-flight registry / visible
    // result, and fence outstanding title work — an old promise
    // can never repopulate the new session (cache writes
    // require the captured epoch), and the epoch in every
    // cache key means a cached guest failure cannot suppress a
    // later session's lookup.
    ++sessionEpochRef.current
    titleCacheRef.current.clear()
    titleInFlightRef.current.clear()
    clearChipNav()
    ++titleSeqRef.current
    titleKeyRef.current = null
    setScopeTitle(null)
  }

  const changeType = (newType: string) => {
    clearRecordTarget({ invalidateList: false })
    setType(newType)
    setShowAddForm(false)
    setFormValues({})
    setPasswordConfirm({})
    resetListQuery()
  }

  // The Region's escape hatch (plan 04): one React-batched
  // state navigation to the child tab scoped to this parent.
  // changeType's internal resetListQuery clears the old query
  // and scope, and its clearRecordTarget closes the parent
  // form (and child 3's childSpec); the scope installs after
  // that reset, the old list envelope clears synchronously
  // (no stale unscoped rows under the pending scoped request),
  // and the writer effect — not this callback — creates the
  // hash entry. No separate resetListQuery, no hash write, no
  // hashchange wait; pushState emits no popstate and the
  // own-write hashchange is rejected by the equality gate, so
  // the parent form closes through changeType alone. The hop is
  // a cross-type entry too, and the first that can cross a
  // strip (a :category :system parent — the blog's :pages — has
  // a Home-strip child), so the view mode lands on the child's
  // own category, in the same batch as the type change.
  const onShowAll = (spec: ChildSpec, parentId: string) => {
    pendingUrlCause.current = 'push'
    changeType(spec.type)
    // The child can sit on another strip than its parent (a
    // :category :system parent hosts a region since "Blog page
    // notes"): land on the child's own strip, or the scoped list
    // renders under the parent's tab row with no tab highlighted.
    setViewMode(regionHopViewMode(
      types.find(t => t.name.toLowerCase()
        === spec.type.toLowerCase())?.category))
    setData(null)
    setScope({ kind: 'valid', via: spec.via, id: parentId })
  }

  // The scope × and the invalid-scope Clear control (plan 04):
  // one restart. Synchronously invalidates old list work,
  // clears the old envelope, marks the user push, sets scope
  // to none, and resets page and selection. Never
  // toggleChipFilter, never a fetchList through a closure
  // holding the old scope — the fetch effect's scope
  // dependency owns exactly one replacement fetch. Preserves
  // positive/negative search, ordinary chips, and boolean
  // choices.
  const clearScope = () => {
    ++listSeq.current
    setData(null)
    pendingUrlCause.current = 'push'
    setScope(SCOPE_NONE)
    setCurrentPage(1)
    setSelectedIds([])
  }

  const handleListSearch = (query: string) => {
    setSearchTerm(query)
    if (searchTimer.current) clearTimeout(searchTimer.current)
    searchTimer.current = setTimeout(() => {
      setDebouncedSearch(query.trim())
      setCurrentPage(1)
      setSelectedIds([])
    }, 300)
  }

  // Phase 2: "Not…" input handler — a copy of handleListSearch on
  // the not-term state. Same 300ms debounce, trim, page 1, clear
  // selection contract (the result set changes).
  const handleListNot = (query: string) => {
    setNotTerm(query)
    if (notTimer.current) clearTimeout(notTimer.current)
    notTimer.current = setTimeout(() => {
      setDebouncedNotTerm(query.trim())
      setCurrentPage(1)
      setSelectedIds([])
    }, 300)
  }

  // Toggle one chip value in the field's selection (union within
  // the field; refetch flows through the useEffect dep on
  // listFilters). Any toggle restarts the result set: page 1,
  // selection cleared — same contract as search and sort changes.
  const toggleChipFilter = (fieldKey: string, value: string) => {
    setListFilters(prev => {
      const cur = prev[fieldKey] || []
      const next = cur.includes(value)
        ? cur.filter(v => v !== value)
        : [...cur, value]
      return { ...prev, [fieldKey]: next }
    })
    setCurrentPage(1)
    setSelectedIds([])
  }

  // Apply a date range only when its state actually changed. In
  // particular, Enter or a dismiss on an already-active equal pair is
  // a no-op: no refetch, page reset, or selection clear.
  const applyDateFilter = (
    fieldKey: string, next: DateFilterState
  ) => {
    if (dateFilterStatesEqual(dateFilters[fieldKey], next)) return
    setDateFilters(prev => ({ ...prev, [fieldKey]: next }))
    setCurrentPage(1)
    setSelectedIds([])
  }

  const clearDateFilter = (fieldKey: string) => {
    if (!dateFilters[fieldKey]) return
    setDateFilters(prev => {
      const next = { ...prev }
      delete next[fieldKey]
      return next
    })
    setCurrentPage(1)
    setSelectedIds([])
  }

  const switchViewMode = (mode: ViewMode) => {
    const first = mode === 'app' ? homeTabs[0]
      : mode === 'admin' ? systemTypes[0] : settingsTypes[0]
    if (!first) return
    clearRecordTarget({ invalidateList: false })
    setViewMode(mode)
    setShowAddForm(false)
    setFormValues({})
    setPasswordConfirm({})
    resetListQuery()
    setType(first.name)
  }

  // clearLoadedForm: the loaded-form-only half of the record
  // clearing (no navRef / attemptRef / desired-target writes —
  // the login seed and history listener install the incoming
  // target AFTER invalidating older work; calling the full
  // clearer there would fight their assignment).
  const clearLoadedForm = () => {
    setEditRecord(null)
    setFormViewing(false)
    setFormValues({})
    setPasswordConfirm({})
    setRecordError(null)
    setPendingActions(new Set())
    // Add-form state rides the loaded-form clears: a terminal
    // record decision (arrival-effect paths) must not leave an
    // Add form mounted under the recordError it sets.
    setShowAddForm(false)
    // The retained region spec clears with the loaded form
    // (plan 03): no open record, no region.
    setChildSpec(null)
  }

  // clearRecordTarget: the single record-target clearing helper
  // (steps 5/10). Clears desired id/mode, the loaded form state,
  // and recordError; rewrites navRef with a new generation
  // (fencing stale item responses); clears attemptRef. Takes an
  // explicit list-invalidation option: ordinary record-only
  // Close/Dismiss, same-type Close → reopen, and Add pass false
  // (they change no list query and must not strand the only
  // pending metadata/list response); type/view switches and
  // logout/login rely on resetListQuery / the session reset for
  // their own sequence invalidation.
  const clearRecordTarget = (
    opts: { invalidateList: boolean }
  ) => {
    setRecordId(null)
    setRecordMode('view')
    setEditRecord(null)
    setFormViewing(false)
    setFormValues({})
    setPasswordConfirm({})
    setRecordError(null)
    setPendingActions(new Set())
    setChildSpec(null)
    ++navGen.current
    navRef.current =
      { generation: navGen.current,
        type: null, id: null, mode: null }
    attemptRef.current = null
    if (opts.invalidateList) ++listSeq.current
  }

  // Options for openEditForm — the one open protocol.
  interface OpenOpts {
    // The type the record belongs to (defaults to the global
    // type; an FK link passes its own target type).
    type?: string
    // Strict mode: permalink / FK-link opens fail closed to
    // recordError instead of falling back to the supplied row.
    strict?: boolean
    // An already-registered attempt identity (the arrival
    // effect's registration; direct opens let this function
    // allocate its own).
    attempt?: Attempt
    // URL-facing: assign recordId/recordMode (same-type) or
    // install the atomic cross-type transition. Non-URL opens
    // (settings auto-open, post-action reopen, post-update
    // reopen) register in navRef but never write the id into the
    // URL state.
    url?: boolean
    // Preserve terminal button statuses on this open (the
    // post-action reopen's attempt-owned intent).
    preserveStatus?: boolean
  }

  // openEditForm: the single open choke point. Every open — row
  // click, View → Edit, FK link, history/login arrivals, the
  // settings auto-open, post-action reopens, the post-update
  // reopen — goes through here.
  // Registers the requested target in navRef and the attempt in
  // attemptRef synchronously (before its fetch) unless an
  // already-registered attempt is passed in; clears the previous
  // loaded form before the fetch; guards every commit against
  // the captured attemptId / generation / target.
  const openEditForm = async (
    record: any, viewing = false, opts: OpenOpts = {}
  ) => {
    const openType = opts.type ?? type
    const recId = typeof record?.id === 'string'
      ? record.id : null
    if (recId == null) return
    const mode: RecordMode = viewing ? 'view' : 'edit'
    // Attempt + navigation registration. Direct opens allocate
    // the generation and attempt identity themselves; the
    // arrival effect passes its already-registered attempt in
    // (adopted without allocating a newer generation).
    const attempt: Attempt = opts.attempt ?? {
      attemptId: ++attemptSeq.current,
      generation: ((): number => {
        ++navGen.current
        navRef.current = {
          generation: navGen.current,
          type: openType, id: normId(recId), mode
        }
        return navGen.current
      })()
      , type: openType, id: normId(recId)!, mode
    }
    if (!opts.attempt) attemptRef.current = attempt
    // Every new open synchronously clears the previously loaded
    // record/form state — no old form or Update control survives
    // into the new request (a throttled A → B open must not
    // leave A's Update control active under B's URL).
    setEditRecord(null)
    setChildSpec(null)
    setFormValues({})
    setFormViewing(false)
    setPasswordConfirm({})
    setRecordError(null)
    setPendingActions(new Set())
    // Add-form state too (plan step: every new open clears the
    // previously loaded record/form state): without this, an
    // Add form open when a strict open fails leaves the Add
    // form mounted beside / instead of the error box.
    setShowAddForm(false)
    if (opts.url) {
      // URL-facing open: same-type assigns the record target;
      // cross-type is one atomic transition (type, derived
      // viewMode, record target, list-query reset, selection,
      // timers, synchronous sequence invalidation — one batch).
      if (openType !== type) {
        const target = types.find(
          t => t.name.toLowerCase() === openType.toLowerCase())
        setViewMode(
          target?.category === 'system' ? 'admin'
          : target?.category === 'settings' ? 'settings'
          : 'app')
        setType(openType)
        resetListQuery()
        setSelectedIds([])
      }
      setRecordId(normId(recId))
      setRecordMode(mode)
    } else if (recordId != null) {
      // A non-URL open (settings auto-open, post-action reopen)
      // while a URL permalink target stands: the permalink wins.
      // Keep the URL state; the open still renders (its loaded
      // target is the recorded non-URL open below).
    }
    const formName = viewing ? viewFormName : 'update-form'
    let itemJson: ItemResponse | null = null
    let fetchFailed = false
    try {
      const res = await apiFetch(
        `/api/item?type=${encodeURIComponent(openType)}` +
        `&id=${encodeURIComponent(recId)}` +
        `&form=${formName}`)
      if (res.ok) {
        itemJson = await res.json()
      } else {
        fetchFailed = true
      }
    } catch {
      fetchFailed = true
    }
    // The once-guard: attemptId first (outranks generation),
    // then generation + navRef target. After it passes, the
    // continuation's synchronous commits run unchecked.
    const current = navRef.current
    const currentAttempt = attemptRef.current
    const stillCurrent =
      currentAttempt != null
      && currentAttempt.attemptId === attempt.attemptId
      && current.generation === attempt.generation
      && current.type === openType
      && normId(current.id) === normId(recId)
      && current.mode === mode
    if (!stillCurrent) return
    const envelopeRecord = itemJson?.result?.record
    const envelopeTypeOk =
      itemJson?.result?.type == null
      || itemJson.result.type === openType
      || itemJson.result.type.toLowerCase()
        === openType.toLowerCase()
    // The non-strict fallback (the /api/item fetch failed): the
    // supplied list row becomes the record. Drop its public-url —
    // a list row can be minutes old, and a role revoked since would
    // otherwise resurrect a dead public URL; only a fresh item fetch
    // supplies the key.
    let fullRecord: any = opts.strict ? null
      : (({ 'public-url': _drop, ...rest }) => rest)(record)
    if (itemJson && !fetchFailed
        && envelopeRecord != null
        && !Array.isArray(envelopeRecord)
        && typeof envelopeRecord === 'object'
        && typeof envelopeRecord.id === 'string'
        && envelopeRecord.id.toLowerCase()
          === normId(recId)
        && envelopeTypeOk) {
      fullRecord = envelopeRecord
    } else if (opts.strict) {
      // Strict mode fails closed: non-OK, empty result, absent /
      // array record, wrong id, wrong type, network exception —
      // generic not-found/not-accessible, editRecord stays null.
      // mode=edit with a successful fetch but update !== true:
      // "Edit not permitted" (the fetched row's own update flag
      // is the gate, not the mounted page's row).
      if (mode === 'edit' && envelopeRecord != null
          && !Array.isArray(envelopeRecord)
          && typeof envelopeRecord === 'object'
          && envelopeRecord.update !== true) {
        setRecordError({
          kind: 'item',
          message: 'Edit not permitted'
        })
      } else {
        setRecordError({
          kind: 'item',
          message:
            'Record not found or not accessible'
        })
      }
      return
    }
    // A terminal status written by an earlier action is stale on
    // every fresh open (row Edit/View, the settings auto-open) —
    // clear it so the form never greets the user with an old
    // "complete". Kept when this open is the post-action re-open
    // (the attempt-owned preserveStatus option) or when a worker
    // is still running. Display-only: the blank lives in
    // editRecord / formValues and never reaches the server
    // (submit drops empty-string fields).
    // Exception: a field named in some button's :enabled-when
    // rows. evalEnabledWhen (the button render block) evaluates
    // the gate against editRecord, so blanking a gated status
    // would flip a gated-off button back to enabled on open —
    // the terminal value this loop hides is exactly the state
    // the gate keys on; for a gated button it is durable state,
    // not stale run telemetry. Collected from the gate rows, not
    // from button names, so a gate on another button's status
    // companion is covered too; plain-field gates (Deploy's
    // :model) need nothing — only *-status keys are blanked.
    // Form metadata comes from the fetched item envelope (its
    // own fields), not the singleton list data — a cross-type
    // open must not read the source type's forms.
    const keepStatus = opts.preserveStatus === true
    if (!keepStatus) {
      const cleared: Record<string, any> = { ...fullRecord }
      const openFormMeta =
        itemJson?.result?.fields?.[formName]
        || (data?.result?.['type-key'] === openType
          ? data?.result?.[formName] : undefined)
        || {}
      const gatedFields = new Set<string>()
      for (const f of formFieldKeys(openFormMeta)) {
        const rows = openFormMeta[f]?.['enabled-when']
        if (!rows) continue
        for (const row of rows) gatedFields.add(row[0])
      }
      for (const k of Object.keys(cleared)) {
        if (k.endsWith('-status')
            && typeof cleared[k] === 'string'
            && !cleared[k].startsWith('running')
            && !gatedFields.has(k)) {
          cleared[k] = ''
        }
      }
      fullRecord = cleared
    }
    setEditRecord(fullRecord)
    setFormViewing(viewing)
    // Plan 03: capture the normalized single region spec — only
    // when viewing (the region is a reading surface), only
    // after the once-guard passed and the envelope was accepted
    // (a strict failure or a non-strict fallback leaves it
    // null; the fallback row never carried children). Absent or
    // empty array means null — the parent type has no region.
    setChildSpec(viewing
      ? (itemJson?.result?.children?.[0] ?? null)
      : null)
    // Filter out the current user's own exclusive role from the
    // roles — it's injected automatically by the backend and should
    // never appear as a manual checkbox or be sent back. Harmless
    // in view mode (roles render as read-only chips).
    const myExclusive = `${loggedInUser}:exclusive`
    const cleanRoles = (fullRecord.roles || []).filter(
      (r: string) => r !== myExclusive
    )
    setFormValues({ ...fullRecord, roles: cleanRoles })
    // Fresh form session: a confirm value typed into an earlier,
    // abandoned form must not leak into this form's password gate.
    setPasswordConfirm({})
    setShowAddForm(false)
    // The form renders at the top of the page, above the table.
    // Without this, clicking Edit/View on a row near the bottom
    // leaves the viewport scrolled down — the form is open but
    // off-screen. openEditForm is async (the /api/item fetch
    // above), so React has already re-rendered and mounted the
    // form by the time we get here.
    window.scrollTo(0, 0)
  }

  const closeForm = () => {
    // Record-only clearing (step 10): no list-sequence bump —
    // Close changes no fetch-effect dependency and schedules no
    // replacement request; an unconditional bump would discard
    // the only in-flight metadata/list response. An intentional
    // user close that removes a URL id marks push.
    if (recordId != null) pendingUrlCause.current = 'push'
    // A :hide-list t form closes in place like every other form
    // (no landing detour): the list query — chips, search, sort,
    // page — is the user's working screen and must survive
    // Close. It never leaves React state or the URL, so clearing
    // the record target brings the list back exactly as left;
    // returnToLanding would run resetListQuery and wipe it, and
    // belongs to explicit exits only (Home, settings Cancel /
    // Submit). Nothing is stranded by the bare close: the tab
    // with no form open shows the list, and a list-less type
    // falls to the standard no-records shell.
    clearRecordTarget({ invalidateList: false })
    setShowAddForm(false)
  }

  // Row click opens the read-only View form (guarded on
  // hasViewForm — no view form, no surface). A text-selection
  // drag fires click on mouseup — bail so selecting text never
  // opens (checked first; a collapsed selection stringifies to
  // ''). Interactive descendants disarm themselves through
  // INTERACTIVE_SELECTOR.
  const handleRowClick = (
    e: React.MouseEvent<HTMLTableRowElement>, rec: any
  ) => {
    if (window.getSelection()?.toString()) return
    const t = e.target as HTMLElement | null
    if (t?.closest(INTERACTIVE_SELECTOR)) return
    // Row opens are URL-facing user opens: they register their
    // own attempt (openEditForm), assign the record target, and
    // mark push (an intentional navigation).
    pendingUrlCause.current = 'push'
    openEditForm(rec, true, { url: true })
  }

  // Enter activates the focused row (Space keeps scrolling the
  // page). Same disarm guard as the click path: keydown bubbles
  // like click, so a focused child (checkbox, markdown link)
  // handling its own Enter must not also open the row behind
  // its own action. e.target is the focused element; the <tr>
  // itself is not in the selector, so Enter on the row is
  // unaffected. No selection guard here: Enter is never the
  // tail of a drag.
  const handleRowKeyDown = (
    e: React.KeyboardEvent<HTMLTableRowElement>, rec: any
  ) => {
    if (e.key !== 'Enter') return
    const t = e.target as HTMLElement | null
    if (t?.closest(INTERACTIVE_SELECTOR)) return
    pendingUrlCause.current = 'push'
    openEditForm(rec, true, { url: true })
  }

  // Re-read the Styling slots after a Styling row is saved or
  // deleted — the stylesheet included, so a saved CSS change shows
  // at once: one /api/info, applied only if no newer session change
  // happened while it was in flight (the session generation,
  // slotsGen), keeping the last good slots on a transport failure.
  // A navigation does not fence it: the read must land wherever the
  // user has gone.
  const refreshSlots = () => {
    const gen = slotsGen.current
    apiFetch('/api/info')
      .then(r => r.ok ? r.json() : Promise.reject(new Error('info')))
      .then(info => {
        if (slotsGen.current !== gen) return
        const result = info?.result
        setBanner(slotFromInfo(result, 'banner'))
        setFooter(slotFromInfo(result, 'footer'))
        setHeadingStyle(
          headingStyleFromInfo(slotFromInfo(result, 'heading')))
        setStylesheet(slotFromInfo(result, 'stylesheet'))
      })
      .catch(() => { /* keep the last good slots */ })
  }

  // Return to the landing page (used by settings Submit/Cancel).
  const returnToLanding = () => {
    // Record-only synchronous close (step 10): no list-sequence
    // invalidation here — the /api/info continuation may hang or
    // return no landing page, and an immediate bump would strand
    // the only pending list response with no guaranteed
    // replacement. resetListQuery inside the delayed arms owns
    // that invalidation (it bumps synchronously wherever it
    // runs). The synchronous close writes a source-type list
    // entry without the record; the delayed landing assignment
    // writes a second entry when canonically distinct (two
    // Back-reachable states, each naming the screen it showed).
    if (recordId != null) pendingUrlCause.current = 'push'
    clearRecordTarget({ invalidateList: false })
    // Settings-exit latch: the synchronous close above leaves
    // exactly the state the settings auto-open hunts (settings
    // view still current, the type's one-row envelope still
    // mounted, isEditMode freshly false, suppression latch
    // null). Without arming here the auto-open refires in the
    // gap before the /api/info continuation lands, its open
    // advances navGen, and the continuation's generation guard
    // then rejects the landing — Home / Cancel / Submit strand
    // the user in the reopened settings form (only a
    // synchronous view switch, Admin, escapes). The
    // continuation's resetListQuery clears the latch after
    // viewMode flips in the same batch, so a later Settings
    // entry auto-opens as before; a sync view/type change during
    // the gap clears it too (an explicit entry resumes the
    // convenience). A hung /api/info leaves it set — the
    // auto-open then waits for the next explicit entry, and the
    // row stays clickable in the list.
    if (viewMode === 'settings') {
      settingsAutoOpenSuppressedRef.current = type
    }
    fetchAndApplyCssVariables()
    // Generation captured AFTER the synchronous close/generation
    // advance: the continuation compares against the generation
    // returnToLanding itself installed, so its own assignments
    // pass while a newer navigation's do not.
    const gen = navGen.current
    const selectLanding = (landing?: unknown) => {
        const target = landingType(types, landing, 'home')
        if (!target) return
        setLandingTarget(target.name)
        setViewMode(target.category === 'system' ? 'admin'
          : target.category === 'settings' ? 'settings' : 'app')
        resetListQuery()
        setType(target.name)
      }
    apiFetch('/api/info')
      .then(r => r.json())
      .then(info => {
        if (navRef.current.generation !== gen) return
        const t = info.result?.['title']
        if (t) setTitle(String(t))
        const mn = info.result?.['name']
        if (typeof mn === 'string' && mn !== '') {
          setModelName(mn)
        }
        setBanner(slotFromInfo(info.result, 'banner'))
        setFooter(slotFromInfo(info.result, 'footer'))
        setHeadingStyle(
          headingStyleFromInfo(slotFromInfo(info.result, 'heading')))
        setStylesheet(slotFromInfo(info.result, 'stylesheet'))
        selectLanding(info.result?.['landing-page'])
      })
      .catch(() => {
        if (navRef.current.generation !== gen) return
        selectLanding()
      })
  }

  // Cancel button handler: returns to landing in settings mode,
  // otherwise just closes the form.
  const handleCancel = () => {
    if (viewMode === 'settings') {
      returnToLanding()
    } else {
      closeForm()
    }
  }

  const handleLogin = async () => {
    setLoginError('')
    try {
      const res = await fetch('/api/login', {
        method: 'POST',
        headers: { 'Content-Type': 'application/json' },
        body: JSON.stringify({ username, password })
      })
      const json = await res.json()
      if (json.status === 'success' && json.result) {
        const access = json.result['access-token']
        const refresh = json.result['refresh-token']
        if (access && refresh) {
          completeLogin(username, access, refresh)
        } else {
          setLoginError('Invalid response from server')
        }
      } else {
        setLoginError(json.error || 'Login failed')
      }
    } catch (e) {
      setLoginError('Network error')
    }
  }

  // Hover-blur for the login screen's buttons: Firefox's
  // saved-login dropdown is browser chrome that drops below the
  // focused input — right over the Login button — and the first
  // click while it is open is consumed dismissing it. Blurring
  // the focused input on button hover closes the popup before
  // mousedown, so the click lands.
  const handleLoginButtonHover = () => {
    const el = document.activeElement
    if (el instanceof HTMLInputElement) el.blur()
  }

  const handleLogout = () => {
    // Leaving guest mode in this tab: opt out of auto-guest until the
    // tab closes, so the login form stays up for a real sign-in.
    if (loggedInUser === 'guest') {
      sessionStorage.setItem('data-ui-skip-auto-guest', '1')
    }
    clearTokens()
    setLoggedIn(false)
    setLoggedInUser('')
    resetSessionState()
    slotsGen.current++
    // Chrome is user-visible and a different app could be behind
    // the next login (title is not cleared today; belt, not
    // load-bearing).
    setBanner(null)
    setFooter(null)
    setHeadingStyle(null)
    setStylesheet(null)
    setLandingTarget(null)
    // The signed-out user's settings go, and a settings read still in
    // flight lands nowhere.
    applyCssVariables({})
      settingsReader.invalidate()
    setTimestampFormat(null)
  }

  const handleAction = async (fieldKey: string) => {
    if (!editRecord) return
    const id = editRecord.id
    // The open attempt identity owns this action's
    // continuations: a newer open or terminal decision clears
    // attemptRef, fencing the reopen.
    const openAttempt = attemptRef.current
    // Edit-form field metadata for the open form (update-form when
    // editing; add-form never renders buttons, but the lookup is
    // guarded anyway).
    const formDef = isEditMode
      ? data!.result['update-form'] || {}
      : data!.result['add-form'] || {}
    // Password confirmation gate: the same loop submitForm runs.
    // Without it the confirm boxes are decorative on the one path
    // that actually changes a password (e.g. :change-password).
    for (const f of formFieldKeys(formDef)) {
      if (formDef[f]['widget'] !== 'password-new') continue
      const pw = typeof formValues[f] === 'string'
        ? formValues[f] : ''
      const confirm = passwordConfirm[f] || ''
      if (pw === '' && confirm === '') continue
      if (pw !== confirm) {
        alert(`Password entries for "${formDef[f].label}" do not match`)
        return
      }
    }
    // Form values for hooks that read typed input (e.g. :change-password
    // reads :current-password / :new-password). Whitelist: string-valued
    // fields the form schema knows (password-new, password-read,
    // textbox, textarea, select, code, date-time, heading — edited as a
    // textbox, so a hook reading the field must not lose it when a
    // model moves that field from :textbox to :heading), with
    // untouched passwords normalized to '' — never the raw formValues
    // spread (File objects, array-valued roles, and status companions
    // are not JSON-representable form data).
    const actionData: Record<string, string> = {}
    for (const f of formFieldKeys(formDef)) {
      const w = formDef[f]['widget']
      if (!['password-new', 'password-read', 'textbox', 'textarea',
            'select', 'code', 'date-time', 'heading'].includes(w)) continue
      const v = formValues[f]
      actionData[f] = (typeof v === 'string') ? v : ''
    }
    setPendingActions(prev => new Set(prev).add(fieldKey))
    try {
      const res = await apiFetch('/api/actions', {
        method: 'POST',
        body: JSON.stringify({
          type,
          id,
          field: fieldKey,
          data: actionData
        })
      })
      // Parse the body exactly once — a Response body is
      // single-read, so the alert and the status check must share
      // this parse.
      let body: any = null
      try {
        body = await res.json()
      } catch {
        // A 200 whose body is not JSON is not a success; leave
        // body null. The re-open branch below is the safe
        // direction — never close on doubt.
      }
      if (!res.ok) {
        // 400 bodies (permissions, already-running) put the
        // message in top-level error — the same lookup
        // errorMessage() performs, minus the second body read.
        alert(body?.error || 'Action failed')
      }
      // One decision, three continuations (the rule lives in
      // actionOutcome.ts): keep the form open on a synchronous
      // "keep-open": true answer, close on a plain synchronous
      // "complete", re-open on everything else.
      const outcome = actionOutcome(res.ok, body)
      if (outcome.kind === 'keep-open') {
        // Sync hook that changed nothing the form must reload
        // (e.g. :check-model: a verdict, written only to its own
        // status companion). The form stays exactly as the user
        // left it: a close would discard unsaved edits, and a
        // re-open re-fetches the saved row and overwrites
        // formValues with it — wiping the pasted code the verdict
        // is about. Only the companion changes, on both copies:
        // the button block reads editRecord[statusKey], the
        // read-only "<Button> Status" row reads
        // formValues[statusKey]. Functional updates, never the
        // captured formValues: the user may have kept typing in
        // the textarea while the request was in flight, and a
        // spread of the captured object would drop what they
        // typed. Both copies take the same value, so submitForm's
        // diff (formValues[k] against editRecord[k]) keeps the
        // companion out of the next /api/update payload. A
        // terminal verdict is not "running", so no poll starts.
        // Once-guard first: a navigation during the await fences
        // the continuation.
        if (attemptRef.current?.attemptId
            !== openAttempt?.attemptId) return
        const statusKey = `${fieldKey}-status`
        setEditRecord((prev: any) => prev
          ? { ...prev, [statusKey]: outcome.nextStatus } : prev)
        setFormValues(prev => ({
          ...prev, [statusKey]: outcome.nextStatus
        }))
        // The list behind the form stays fresh (a status column on
        // the list row), through the ref so the current query runs.
        await fetchListRef.current()
      } else if (outcome.kind === 'close') {
        // Sync success: the action changed the record under the
        // form (e.g. :spawn closed it and spawned a successor).
        // Close, don't re-open — the form would sit open on
        // stale history and invite edits. Same shape as
        // submitForm's close outcome (close, then refresh); the
        // order is cosmetic — closeForm only clears React state
        // and fetchList doesn't read the form. Once-guard: a
        // navigation during the await fences the continuation.
        if (attemptRef.current?.attemptId
            !== openAttempt?.attemptId) return
        if (viewMode === 'settings') {
          // Not awaited, and no fetchList: returnToLanding closes
          // the form and triggers its own landing fetch
          // (/api/info → type change → the list effect). A second
          // fetchList here would race it.
          returnToLanding()
        } else {
          if (recordId != null) {
            pendingUrlCause.current = 'push'
          }
          closeForm()
          await fetchListRef.current()
        }
      } else {
        // HTTP error, sync "failed", async "accepted", or
        // unparseable body: keep today's behavior. The re-opened
        // form is where the failure message shows and where the
        // running-status spinner / 3s poll live.
        // Once-guard first: a navigation during the response
        // (including a terminal metadata decision that advanced
        // navGen / cleared attemptRef) must not be followed by an
        // unwanted reopen.
        if (attemptRef.current?.attemptId
            !== openAttempt?.attemptId) return
        // Reload the list with the current page/sort/search, then
        // re-open the edit form by id: an action that changes a
        // sort key can move the row off the current page, so the
        // row must not be looked up in the current page's records.
        // fetchListRef.current, never the captured fetchList
        // closure — a same-type sort/page change during the
        // action does not advance navGen, so the once-guard alone
        // cannot fence it; the ref call issues the current query.
        await fetchListRef.current()
        if (attemptRef.current?.attemptId
            !== openAttempt?.attemptId) return
        // This re-open keeps terminal statuses: the user just
        // pressed the button and earned the "failed: …"
        // feedback. preserveStatus travels as the attempt-owned
        // option; a discarded/failed reopen leaves nothing for a
        // later unrelated open to consume. The reopen preserves
        // the form's URL-facing-ness: a URL-facing reopen
        // re-installs the target as URL state (same target, one
        // new push-marked entry only when the id was live); a
        // non-URL reopen (the settings auto-open) stays id-free
        // — the hash never gains id.
        const wasUrlOpen = recordId != null
          && normId(recordId) === normId(id)
          && navRef.current.type === type
        if (wasUrlOpen) pendingUrlCause.current = 'push'
        openEditForm({ id }, false, {
          url: wasUrlOpen,
          preserveStatus: true
        })
      }
    } catch {
      alert('Network error during action')
    } finally {
      setPendingActions(prev => {
        const next = new Set(prev)
        next.delete(fieldKey)
        return next
      })
    }
  }

  const submitForm = async () => {
    // View mode has no submit control; this guard is insurance
    // against future wiring mistakes.
    if (formViewing) return
    // Find file field if present. Rollup types emit no add/update
    // forms (read-only), so the form lookup is guarded.
    const formDef = isEditMode
      ? data!.result['update-form'] || {}
      : data!.result['add-form'] || {}

    // Password confirmation gate: every :widget :password-new field
    // on the form must match its confirmation box before anything
    // is sent (covers both the JSON and file-upload paths below).
    for (const f of formFieldKeys(formDef)) {
      if (formDef[f]['widget'] !== 'password-new') continue
      // An untouched edit-form password arrives from the backend
      // as [] (the JSON form of nil), which is truthy and !== '' —
      // normalize non-strings to '' so blank means "keep current
      // password" (see the matching normalization in the render).
      const pw = typeof formValues[f] === 'string'
        ? formValues[f] : ''
      const confirm = passwordConfirm[f] || ''
      if (pw === '' && confirm === '') continue
      if (pw !== confirm) {
        alert(`Password entries for "${formDef[f].label}" do not match`)
        return
      }
    }

    // Once-guard capture, shared by both submit paths: the
    // navigation generation at submit, taken before the first
    // await. Each success branch checks it once, through settle,
    // after its awaits — a navigation during the request(s) (type
    // or view switch, another open, a close, logout) owns the screen,
    // and the continuation must not close a newer form or
    // refresh a departed query over it. The capture must precede
    // the awaits: navGen and navRef advance together, so a
    // capture beside the check would compare the generation
    // against itself and fence nothing.
    const gen = navGen.current
    const submitOk = () =>
      navRef.current.generation === gen

    // settle — what a successful submit does with the screen (the
    // backlog item "Update button returns to view form"). Both
    // submit paths' success branches call it with one fact — whether
    // this request was a POST /api/update — and submitOutcome.ts
    // names the continuation from that and the open type (the rule
    // lives there); this performs it. The once-guard fences the
    // whole continuation or none of it: submitOk is checked in each
    // branch, and no await sits between the check and the state
    // writes, so a navigation during the request (Cancel, a tab
    // click, a row click, Back, logout) owns the screen. The
    // refresh after the writes rides beside the outcome, through
    // the ref — fetchListRef.current, never the captured fetchList
    // closure (the old query under a new sequence).
    const settle = async (updated: boolean) => {
      // A Styling row just saved: the slots the app shows are that
      // type's rows, so re-read them now — a stylesheet takes
      // effect without a reload, and a cleared or renamed row
      // goes. Guarded by the session generation like the landing
      // read; a failure keeps the last good slots.
      if (type === 'styling') refreshSlots()
      const outcome = submitOutcome({
        settings: viewMode === 'settings',
        updated,
        hasViewForm
      })
      if (outcome === 'landing') {
        // Not awaited, and no fetchList: returnToLanding closes
        // the form and triggers its own landing fetch
        // (/api/info → type change → the list effect). A second
        // fetchList here would race it.
        if (submitOk()) returnToLanding()
        return
      }
      if (!submitOk()) return
      if (outcome === 'reopen-view') {
        // A successful /api/update on a type with a view form: land
        // on the updated record's view form, by the id the update
        // was sent for (the open record's). Strict, because the
        // alternative is openEditForm's non-strict fallback to the
        // record it was handed — here { id }, an empty form. A
        // reopen that cannot load fails closed to the record error
        // box, with Retry and Dismiss. URL-facing-ness is kept as
        // the post-action reopen keeps it: a URL-facing edit open
        // reopens URL-facing behind one push-marked entry — the
        // view permalink, `mode` never written for a view — and a
        // non-URL open reopens non-URL and writes nothing. No
        // preserveStatus: the user pressed Update, not a button, so
        // this is a fresh open like a row click. Issued before the
        // list refresh, not after: openEditForm's synchronous part
        // has already cleared the loaded form, so no live Update
        // button outlives the response to resend the same diff.
        const id = editRecord.id
        const wasUrlOpen = recordId != null
          && normId(recordId) === normId(id)
          && navRef.current.type === type
        if (wasUrlOpen) pendingUrlCause.current = 'push'
        openEditForm({ id }, true,
          { url: wasUrlOpen, strict: true })
      } else {
        // The Add landing: the Add form's Submit, the two-phase
        // file path (an insert on either form), and an update on a
        // type with no view form — close to the list, as every
        // successful submit landed before.
        if (recordId != null) {
          pendingUrlCause.current = 'push'
        }
        closeForm()
      }
      await fetchListRef.current()
    }

    const fileField = formFieldKeys(formDef)
      .find(f => formDef[f]['widget'] === 'file')
    const fileValue = fileField ? formValues[fileField] : null

    if (fileField && fileValue instanceof File) {
      // Two-phase upload.
      //
      // POST 1: multipart/form-data to /api/upload with all add-form
      // fields, including the file field. The browser sets the
      // multipart boundary automatically (see apiFetch).
      const formData = new FormData()
      formData.append('type', type)
      for (const f of formFieldKeys(formDef)) {
        const value = formValues[f]
        if (value === undefined || value === null) continue
        if (f === fileField) {
          formData.append(f, value)
        } else if (Array.isArray(value)) {
          value.forEach(v => formData.append(f, v))
        } else {
          formData.append(f, value)
        }
      }
      if (formValues.roles) {
        // roles may be array or single value; send as-is
        const roles = formValues.roles
        if (Array.isArray(roles)) {
          roles.forEach(r => formData.append('roles', r))
        } else {
          formData.append('roles', roles)
        }
      }

      const uploadRes = await apiFetch('/api/upload', {
        method: 'POST',
        body: formData
      })

      if (!uploadRes.ok) {
        let detail = `${uploadRes.status} ${uploadRes.statusText}`.trim()
        const errText = await uploadRes.text().catch(() => '')
        if (errText) {
          try {
            const errJson = JSON.parse(errText)
            detail =
              errJson?.result?.message ||
              errJson?.message ||
              errJson?.error ||
              detail
          } catch {
            // Body wasn't JSON; use the raw text.
            detail = errText
          }
        }
        alert(`File upload failed: ${detail}`)
        return
      }

      // Extract the file-token returned by the upload.
      const uploadJson = await uploadRes.json()
      const fileToken =
        uploadJson?.['file-token'] ?? uploadJson?.result?.['file-token']

      if (!fileToken) {
        alert('File upload did not return a file-token')
        return
      }

      // POST 2: JSON to /api/insert with the add-form fields plus a
      // top-level file-token (sibling of type). The file field itself
      // is omitted from the metadata payload.
      // A form writes only the fields it renders. formValues is
      // seeded from the whole record (openEditForm), so off-form keys
      // (e.g. the [] echo of a NULL timestamp hidden from the form)
      // are stale echoes — drop them. hasOwnProperty, not `k in
      // formDef`: `in` walks the prototype chain, so a field
      // literally named toString or constructor would false-positive.
      // Membership through formFieldKeys keeps the own-property
      // protection while excluding the form-level 'hide-list' key —
      // a seeded formValues['hide-list'] must never ride to the
      // server (POST 1 appends it to FormData directly otherwise).
      // On-form empty arrays (checkbox-list / image-list "clear
      // all") still go out; empty strings stay dropped as today.
      const { roles, [fileField]: _omit, ...rest } = formValues
      const allowedKeys = new Set(formFieldKeys(formDef))
      const filteredRest = Object.fromEntries(
        Object.entries(rest).filter(
          ([k, v]) =>
            allowedKeys.has(k) &&
            (typeof v !== 'string' || v.trim() !== '')
        )
      )
      const payload: any = { type, 'file-token': fileToken, data: filteredRest }
      if (roles) payload.roles = Array.isArray(roles) ? roles : [roles]

      const res = await apiFetch('/api/insert', {
        method: 'POST',
        body: JSON.stringify(payload)
      })

      if (res.ok) {
        // An insert on either form (the file input renders on the
        // edit form too), so nothing was updated: always the Add
        // landing, never a reopen of a record the request did not
        // touch. The once-guard and the refresh discipline live on
        // settle.
        await settle(false)
      } else {
        alert(await errorMessage(res, isEditMode ? 'Failed to update' : 'Failed to insert'))
      }
      return
    }

    // Normal (no file) path. Same form-membership rule as the
    // file-upload POST 2 above: formValues is seeded from the whole
    // record in edit mode, and off-form keys (e.g. the [] echo of a
    // NULL timestamp the update form does not render) must not ride
    // along on the update — absent keys leave their columns
    // untouched. Membership through formFieldKeys (own-property
    // derived, 'hide-list' excluded — the seeded phantom-field
    // leak). On-form empty arrays (checkbox-list / image-list
    // "clear all") still go out; empty strings stay dropped.
    // Update diff (edit mode): only fields whose value differs from
    // the loaded record go out — an untouched field stays absent and
    // its column untouched (be-update's full-data fills absent keys
    // from the record). Sending an untouched empty field was not a
    // no-op: an empty write-through field (a raterless viewer's My
    // Rating) decoded to an explicit clear and inserted a NULL row.
    // A changed field cleared to blank (textbox emptied, star ✕)
    // goes out as null, the clear-to-NULL spelling, instead of being
    // dropped. Password widgets keep the old rule (blank means keep).
    const { roles, ...rest } = formValues
    const allowedKeys = new Set(formFieldKeys(formDef))
    const filteredRest = Object.fromEntries(
      Object.entries(rest)
        .filter(([k]) => allowedKeys.has(k))
        .flatMap(([k, v]): [string, any][] => {
          const blank = typeof v === 'string' && v.trim() === ''
          const widget = formDef[k]['widget'] || ''
          if (!isEditMode
              || widget === 'password-new'
              || widget === 'password-read') {
            return blank ? [] : [[k, v]]
          }
          const before = editRecord?.[k]
          const next = blank ? null : v
          if (sameWireValue(next, before)
              || (blank && before === '')) return []
          return [[k, next]]
        })
    )
    const payload: any = { type, data: filteredRest }
    if (roles) payload.roles = roles

    let res
    if (isEditMode) {
      payload.filters = editRecord.id
      res = await apiFetch('/api/update', {
        method: 'POST',
        body: JSON.stringify(payload)
      })
    } else {
      res = await apiFetch('/api/insert', {
        method: 'POST',
        body: JSON.stringify(payload)
      })
    }

    if (res.ok) {
      // /api/update was posted exactly when isEditMode, and that is
      // settle's `updated` — what the request did, never the form's
      // label.
      await settle(isEditMode)
    } else {
      alert(await errorMessage(res, isEditMode ? 'Failed to update' : 'Failed to insert'))
    }
  }

  const toggleSelect = (id: string) => {
    if (selectedIds.includes(id)) {
      setSelectedIds(selectedIds.filter(x => x !== id))
    } else {
      setSelectedIds([...selectedIds, id])
    }
  }

  const deleteSelected = async () => {
    if (selectedIds.length === 0 || deleting != null) return

    const toDelete = records.filter((r: any) => selectedIds.includes(r.id))
    // Per-row label ladder (rowLabel.ts): identity field →
    // title → name → first readable text column → id — instead
    // of the old listFields[0] heuristic, which read whatever
    // key the wire form happened to lead with (a timestamp on
    // types that redeclare them). The optional chaining is
    // required, not stylistic: the `if (!data || ...)` guard
    // that narrows `data` sits lexically after this closure, so
    // inside it `data` keeps its declared ListResponse | null
    // type (TS18047 without the ?.). At runtime the delete
    // button only renders past the guard; rowLabel's
    // undefined-form rung covers it regardless.
    const nameOf = (r: any) => rowLabel(data?.result['list-form'], r)
    const names = toDelete.map(nameOf).join(', ')

    if (!confirm(`Delete ${names}?`)) return

    // Once-guard: capture the navigation generation; the
    // trailing selection clear + refresh run only when no
    // navigation superseded the delete.
    const gen = navGen.current
    const ids = [...selectedIds]
    // Reload guard: every pending delete dies with the document
    // on a reload/navigation, silently leaving selected rows
    // undeleted (the "only some rows deleted" bug — the access
    // log showed a reload landing mid-loop). Confirm before
    // leaving while deletes are still in flight.
    const guard = (e: BeforeUnloadEvent) => {
      e.preventDefault()
      // Legacy browsers ignore preventDefault and read
      // returnValue instead.
      e.returnValue = ''
    }
    window.addEventListener('beforeunload', guard)
    setDeleting({ done: 0, total: ids.length })
    // A new run supersedes any lingering completion notice (and
    // its clear timer) from the previous one.
    if (deleteSummaryTimer.current != null) {
      clearTimeout(deleteSummaryTimer.current)
      deleteSummaryTimer.current = null
    }
    setDeleteSummary(null)
    const failures: { name: string; message: string }[] = []
    let ok = 0
    try {
      // Delete concurrency: 1 (sequential). The 5-wide pool
      // triggered a server-side deadlock in the dev image
      // (2026-11-13: concurrent be-deletes wedged every SBCL
      // thread in futex waits — 0% CPU, no request processed
      // again until restart; an earlier 5-wide run survived, so
      // it is an intermittent race in the backend/RBAC path, not
      // a deterministic count). Sequential requests cannot
      // produce concurrent be-deletes from one client. The real
      // fix is server-side (a batch endpoint processing rows in
      // one handler thread); until then, one at a time — the
      // banner, vanishing rows, and reload guard keep the run
      // observable.
      const queue = [...ids]
      const worker = async () => {
        for (let id = queue.shift(); id != null; id = queue.shift()) {
          const payload = { type, filters: id }
          let message: string | null = null
          try {
            const res = await apiFetch('/api/delete', {
              method: 'POST',
              body: JSON.stringify(payload)
            })
            if (!res.ok) {
              message = await errorMessage(res, 'Failed to delete')
            }
          } catch (err) {
            // A network-level throw used to escape the loop as
            // an unhandled rejection — the run stopped with no
            // feedback at all. Report it like any other failure.
            message = err instanceof Error ? err.message
              : 'Failed to delete'
          }
          if (message != null) {
            const row = toDelete.find((r: any) => r.id === id)
            failures.push({ name: row ? nameOf(row) : id, message })
          } else {
            // Success: drop the row from the table immediately
            // (goneIds) — the shrinking list is the progress
            // feedback; the post-run refetch reconciles.
            ok++
            setGoneIds(prev => {
              const next = new Set(prev)
              next.add(id)
              return next
            })
          }
          setDeleting(d => d == null ? d : { ...d, done: d.done + 1 })
        }
      }
      await Promise.all(
        Array.from({ length: Math.min(1, ids.length) }, worker))
    } finally {
      window.removeEventListener('beforeunload', guard)
      setDeleting(null)
    }
    // Completion notice: the run ends with an explicit tally
    // instead of silence (failures still get the detailed
    // alert). Self-clearing; the refetch below is the durable
    // truth.
    setDeleteSummary({ ok, failed: failures.length, total: ids.length })
    // a deleted Styling row is a cleared slot: re-read the slots
    if (type === 'styling' && ok > 0) refreshSlots()
    deleteSummaryTimer.current = setTimeout(() => {
      deleteSummaryTimer.current = null
      setDeleteSummary(null)
    }, 6000)
    if (failures.length > 0) {
      alert(`Failed to delete ${failures.length} of ${ids.length}: `
        + failures.map(f => `${f.name} (${f.message})`).join('; '))
    }
    if (navRef.current.generation === gen) {
      setSelectedIds([])
      fetchListRef.current()
    }
  }

  // ---- Column visibility (Columns control) ----
  // Handlers close over the render-derived values, the same
  // posture as deleteSelected (it closes over the fetch state):
  // each writes localStorage and bumps the invalidator; the
  // next render re-reads the store. No key until modelName
  // is known — writes no-op pre-login.

  const toggleHiddenColumn = (name: string) => {
    if (!modelName) return
    const next = hiddenColumns.includes(name)
      ? hiddenColumns.filter(n => n !== name)
      : [...hiddenColumns, name]
    // Always store the array, "[]" included: an absent entry means
    // "use the model default", so clearing an emptied entry would
    // re-hide every default-hidden column.
    writeStored(columnsStorageKey(modelName, type),
                JSON.stringify(next))
    bumpHiddenColumns(v => v + 1)
  }

  const showAllColumns = () => {
    if (!modelName) return
    // All visible, never the model default: the explicit empty
    // array, not a cleared entry.
    writeStored(columnsStorageKey(modelName, type), '[]')
    bumpHiddenColumns(v => v + 1)
  }

  const toggleDeleteColumn = () => {
    if (!modelName) return
    const key = deleteColumnStorageKey(modelName, type)
    if (deleteColumnShown) {
      clearStored(key)
      // A selection with no checkboxes is a trap (the
      // sort-change handler clears it for the same reason).
      setSelectedIds([])
    } else {
      writeStored(key, 'true')
    }
    bumpHiddenColumns(v => v + 1)
  }

  useEffect(() => {
    if (!loggedIn) return
    // Fetch landing page + types in parallel on login
    // The seed's generation: captured before the awaits; the
    // continuation (resolution OR rejection) applies its
    // assignments only when the current navRef generation still
    // is the seed's (logout or newer navigation wins; a
    // superseded seed assigns nothing — the old .catch(() =>
    // setTypes([])) would erase a newer session's types).
    // Capture, not allocation: the seed is not a navigation
    // invalidator and owns no target until its continuation
    // installs one, so it must not advance the clock — every
    // legitimate fence bumps navGen AND writes navRef together,
    // keeping navRef.generation === navGen.current; a fresh
    // login has both at 0.
    const seedGen = navGen.current
    Promise.all([
      apiFetch('/api/info').then(r => r.json()),
      apiFetch('/api/types').then(r => r.json())
    ]).then(([info, typesJson]) => {
      if (navRef.current.generation !== seedGen) return
      const typeInfos: TypeInfo[] =
        (typesJson.result || []).map((t: any) => ({
          name: typeof t === 'string' ? t : t.name,
          category: typeof t === 'string'
            ? 'user' : t.category,
          userSetting: typeof t === 'string'
            ? false : !!t['user-setting'],
          // Page projection flag: the === true presence test (the
          // pageDescriptionOpen style, not !!), so an absent key is
          // not-a-page and an explicit false stays false. Absent
          // means not a page — every existing payload stays
          // byte-identical.
          pageType: typeof t === 'string'
            ? undefined : t['page-type'] === true,
          hideTab: typeof t !== 'string' && t['hide-tab'] === true,
          // Wire presence → boolean | undefined. Not !!t[...] —
          // that would collapse an explicit false (declared
          // :page-description-open nil) into undefined-ish loss.
          // The === true split preserves declared-false; the
          // legacy-string branch renders no block.
          pageDescription: typeof t === 'string'
            ? undefined : t['page-description'],
          pageDescriptionOpen:
            typeof t === 'string'
            || t['page-description-open'] === undefined
              ? undefined
              : t['page-description-open'] === true
        }))
      setTypes(typeInfos)
      // Accepted login seed unparks history (step 13): the
      // browser's initial permalink entry is the live entry and
      // the echoes may replace into it.
      parkedHistoryRef.current = false
      const t = info.result?.['title']
      if (t) setTitle(String(t))
      const mn = info.result?.['name']
      if (typeof mn === 'string' && mn !== '') {
        setModelName(mn)
      }
      setBanner(slotFromInfo(info.result, 'banner'))
      setFooter(slotFromInfo(info.result, 'footer'))
      setHeadingStyle(
        headingStyleFromInfo(slotFromInfo(info.result, 'heading')))
      setStylesheet(slotFromInfo(info.result, 'stylesheet'))
      const lp = info.result?.['landing-page']
      // App state in the URL, Step 3: seed state ← URL. Parse
      // the LIVE hash on every login transition (not once per
      // mount): nothing writes the hash while logged out, so at
      // first login the live hash IS the parked hash; at a
      // relogin it is the last-written hash — exactly the view
      // the previous session showed. A consume-once ref would
      // fail the plan's own relogin test. The seed *requests*
      // the incoming record target: navRef installs it and
      // attemptRef clears (the arrival effect attempts).
      const seed = parseHash()
      const byName = (n: string) =>
        typeInfos.find(
          t => t.name.toLowerCase() === n.toLowerCase())
      const target = seed?.type ? byName(seed.type) : null

      if (seed && seed.type && !target) {
        // Shared link naming a type this user/model does not
        // have (typo, cross-model, stale bookmark, role
        // mismatch — /api/types returns only routable types).
        console.warn('app-state-url: unknown or invisible type',
                     seed.type)
      }

      // Clear any previous loaded form and pending settings
      // auto-open before assignment (the seed requests; the
      // arrival effect attempts).
      clearLoadedForm()
      settingsAutoOpenSuppressedRef.current = null

      if (target && seed) {
        setType(target.name)
        setViewMode(
          target.category === 'system' ? 'admin'
          : target.category === 'settings' ? 'settings'
          : 'app')

        // The canonical entry: the raw seed can carry what
        // canonicalization drops (page=1, hide-exclusive off a
        // non-roles type, bool={}, a values-based-empty
        // filters) — assign from the canonical form so absent
        // keys are really absent. target.name folds canonical
        // case in too.
        const c = canonicalize({ ...seed, type: target.name })

        // Record target assignment in the same React batch as
        // the other URL fields: the requested id/mode ride the
        // seed exactly like list state, retained across
        // password, restored-session, and guest login.
        setRecordId(c.id ?? null)
        setRecordMode(c.mode ?? 'view')
        navRef.current = {
          generation: navGen.current,
          type: target.name,
          id: c.id ?? null,
          mode: c.id != null ? (c.mode ?? 'view') : null
        }
        attemptRef.current = null

        // Full assignment, not present-key merging: every query
        // field gets exactly one write from one source — c.
        // Absent keys assign their defaults; nothing from a
        // previous session survives. The writer effect fires on
        // this commit and canonical-compares against the hash
        // the browser already shows — equal (or one corrected
        // entry for a case-variant type), never a seed entry.
        // Clear the debounce timers BEFORE assigning the pairs:
        // resetListQuery's shape, generalized — a pending
        // commit would otherwise overwrite the seeded query.
        if (searchTimer.current) clearTimeout(searchTimer.current)
        if (notTimer.current) clearTimeout(notTimer.current)
        const q = c.q ?? ''
        setSearchTerm(q); setDebouncedSearch(q)
        const nq = c.notq ?? ''
        setNotTerm(nq); setDebouncedNotTerm(nq)
        setListFilters(c.filters ?? {})
        setBoolFilters(c.bool ?? {})
      setDateFilters(c.dates ?? {})
        setHideExclusive(c.hideExclusive ?? true)
        // Post scope (plan 04): full assignment, same source
        // (c) as every other query field — the canonical fk
        // string re-parsed by the shared pure helper, never a
        // re-derived grammar.
        setScope(c.fk != null ? parseScope(c.fk) : SCOPE_NONE)
        const sf = c.sort
          ? (c.sort.startsWith('-')
             ? c.sort.slice(1) : c.sort)
          : null
        setSortField(sf)
        setSortDir(
          c.sort && c.sort.startsWith('-') ? 'desc' : 'asc')
        setCurrentPage(c.page ?? 1)
        setSelectedIds([])

        // defaultSortRef is query state (resetListQuery nulls
        // it): a stale name from the previous session's last
        // type would steer the next sort-header click. The
        // fetch echo re-caches it — the only writer allowed.
        defaultSortRef.current = null

        // URL bools are the explicit intent: the link author
        // picked them, so authored defaults must not overwrite
        // them when data arrives. Absent bool = Any: leave the
        // latch null so authored defaults seed as usual — a
        // link that says nothing gets the type's natural view.
        // Checked on c, not seed — raw bool={} is truthy and
        // would suppress the defaults.
        if (c.bool) boolSeededForRef.current = target.name
      } else {
        // No seed, seed with no type at all (#/app?q=x — the q
        // is discarded; a search without a type is not a view,
        // and the writer never produces such an entry), or seed
        // dropped as invalid: choose among visible tabs only.
        const resolved = landingType(typeInfos, lp, 'login')
        if (resolved) {
          setLandingTarget(resolved.name)
          setType(resolved.name)
          // Align viewMode with the resolved type's category so a
          // fresh login never inherits the previous session's mode
          // (e.g. logging out of Admin used to leave the next user
          // on the admin tab strip).
          const cat = resolved.category
          setViewMode(
            cat === 'system' ? 'admin'
            : cat === 'settings' ? 'settings'
            : 'app'
          )
        }
        // No record target when the seed carried none or was
        // dropped: navRef holds the no-target sentinel.
        setRecordId(null)
        setRecordMode('view')
        // Post scope (plan 04): the no-target arm clears it —
        // a canonical fk never survives without its type.
        setScope(SCOPE_NONE)
        navRef.current = {
          generation: navGen.current,
          type: null, id: null, mode: null
        }
        attemptRef.current = null
      }
    }).catch(() => {
      // Rejection arm, same generation guard: a superseded
      // seed assigns nothing (an old session's failure must not
      // erase a newer session's types).
      if (navRef.current.generation !== seedGen) return
      setTypes([])
    })
  }, [loggedIn])

  // ---- record-arrival effect (step 15) ----
  // Runs only while logged in with a desired id, after the
  // metadata-usable check; owns the attempt registration for
  // history/login arrivals. Never fetches twice for the same
  // target (an identical registered attempt means a direct open
  // or this effect's earlier run already fetched). listError is
  // an explicit dependency: a repeated metadata failure after a
  // Retry leaves data already null and changes only listError;
  // without it in the deps the effect never re-runs and the app
  // sits in the silent wait step 17 exists to prevent.
  useEffect(() => {
    if (!loggedIn) return
    // Page types are not record-addressable: no /api/item call, no
    // URL grammar, and the content row's id is never written into
    // recordId (that would look like a permalink, and /api/item on
    // a page type 400s). The guard goes with the first guards,
    // before the metadata arm, so no recordError can be set for a
    // page type by any path under this effect — without it, a
    // pasted id does not stop at the metadata arm (the page
    // envelope carries a view-form, so the requested-form check
    // passes) and reaches openEditForm strict, whose /api/item
    // call 400s and paints the record-error box; the page branch's
    // render suppression is the second wall. A URL that names an id
    // on a page type is type-only: changeType already clears the
    // record target on a tab click, and the id is dropped on the
    // next URL write — the address is the tab, not the row. The
    // re-entry on every list response is free (the guard returns
    // before any fetch); do not restructure the effect or prune
    // deps to "skip pages" — the deps serve every other type.
    if (types.find(t => t.name === type)?.pageType === true) return
    if (recordId == null) return
    if (data?.result?.['type-key'] !== type) {
      // Metadata not arrived yet for the target type — but
      // first, step 17's ownership check: a *failed* current
      // list fetch for the target type routes to the metadata
      // error, never a silent wait. The no-list-form shell (a
      // type declaring :view-form but no :list-form) cannot
      // pass the early render return — this error surface is
      // what renders there.
      const err = listError
      const metaFailed =
        err != null && err.type === type
        && err.sequence === listSeq.current
      if (metaFailed && attemptRef.current == null) {
        // Terminal metadata failure: invalidate the outstanding
        // item attempt, clear the loaded form, advance the
        // clock, preserve the target + URL (a direct cross-type
        // open may already have committed editRecord before the
        // metadata failed; a generation-only action continuation
        // must not reopen it afterward; the poller keyed to the
        // dropped form dies with its editRecordId dependency).
        attemptRef.current = null
        clearLoadedForm()
        ++navGen.current
        navRef.current = {
          generation: navGen.current,
          type, id: recordId, mode: recordMode
        }
        setRecordError({
          kind: 'metadata',
          message: "Unable to load the record's page metadata"
        })
      }
      return
    }
    // Metadata usable. Requested-form check (terminal, step
    // 15): no view-form for View, no update-form for edit — set
    // recordError immediately, never a wait, never a fallback
    // to the other form.
    const requestedForm = recordMode === 'edit'
      ? 'update-form' : 'view-form'
    if (data.result[requestedForm] == null) {
      attemptRef.current = null
      clearLoadedForm()
      ++navGen.current
      navRef.current = {
        generation: navGen.current,
        type, id: recordId, mode: recordMode
      }
      setRecordError({
        kind: 'metadata',
        message: recordMode === 'edit'
          ? 'This record cannot be edited here'
          : 'This record has no view form'
      })
      return
    }
    // Identical registered attempt = already fetched (a direct
    // open, this effect's earlier run — StrictMode included —
    // or an item-failure Retry's direct call).
    const att = attemptRef.current
    if (att != null
        && att.type === type
        && normId(att.id) === normId(recordId)
        && att.mode === recordMode) {
      return
    }
    // Register the attempt first, then fetch through it (a
    // write placed after the call re-registers under a new
    // attemptId and strands the in-flight guards). The failed
    // attempt stays marked — no refetch loop; retry only on a
    // new target, an explicit Retry, or a new login session.
    const attempt: Attempt = {
      attemptId: ++attemptSeq.current,
      generation: navGen.current,
      type, id: normId(recordId)!, mode: recordMode
    }
    attemptRef.current = attempt
    openEditForm(
      { id: recordId },
      recordMode === 'view',
      { strict: true, attempt, url: false, type })
  }, [loggedIn, data, type, recordId, recordMode, listError])

  // ---- Copy-link button copy (step 27; Public Link / Link,
  // formerly Best Link) ----
  // The pending write is fenced by the clipboard-operation
  // token (record A's in-flight writeText must not paint
  // confirmation on record B's button); confirmation clears on
  // its timer, re-click, unmount, and any record or mode
  // change. The cleanup also resets copyState itself: the token
  // bump used to make the timer's own clear a no-op, so a
  // "Copied" suffix painted on record A survived onto record B
  // until the next click. The dependency list includes the loaded
  // record's identity: a non-URL A → B transition (the
  // dismissRecordError recovery) leaves recordId and recordMode
  // unchanged, so without it B's button could show A's suffix.
  useEffect(() => {
    return () => {
      if (copyTimer.current) clearTimeout(copyTimer.current)
      clipboardToken.current++
      setCopyState(null)
    }
  }, [recordId, recordMode, editRecord?.id])
  const copyBestLink = () => {
    // The loaded record's own id, not the URL-facing recordId: a
    // non-URL open (the one-row recovery) leaves recordId null (or
    // pointing at a failed id) with a loaded record, and the button
    // must not silently no-op or build the wrong hash there.
    const id = editRecord?.id ?? recordId
    if (id == null) return
    const token = ++clipboardToken.current
    if (copyTimer.current) clearTimeout(copyTimer.current)
    const url = bestLinkUrl(
      editRecord?.['public-url'],
      hashPermalink(window.location.origin,
        window.location.pathname, type, id))
    const finish = (s: 'copied' | 'failed') => {
      if (clipboardToken.current !== token) return
      setCopyState(s)
      if (copyTimer.current) clearTimeout(copyTimer.current)
      copyTimer.current = setTimeout(() => {
        if (clipboardToken.current === token) {
          setCopyState(null)
        }
      }, 2000)
    }
    try {
      if (navigator.clipboard == null
          || typeof navigator.clipboard.writeText
            !== 'function') {
        finish('failed')
        return
      }
      navigator.clipboard.writeText(url)
        .then(() => finish('copied'))
        .catch(() => finish('failed'))
    } catch {
      finish('failed')
    }
  }

  // ---- recordError surfaces (step 18) ----
  // Retry by cause: 'item' re-fetches the item directly through
  // the strict open (one /api/item request; it registers the
  // attempt itself, so the arrival effect cannot double-fetch);
  // 'metadata' re-issues the list fetch (clearing recordError
  // and the current listError, bumping the sequence) and lets
  // the arrival effect fetch the item once the new envelope's
  // gates pass. Every Retry preserves the failed target and the
  // URL. Dismiss is the ordinary close path and preserves the
  // settings suppression latch (step 16).
  const retryRecord = () => {
    if (recordId == null) return
    if (recordError?.kind === 'metadata') {
      setRecordError(null)
      setListError(null)
      ++listSeq.current
      fetchListRef.current()
    } else {
      setRecordError(null)
      attemptRef.current = null
      pendingUrlCause.current = 'push'
      openEditForm({ id: recordId },
        recordMode === 'view',
        { strict: true, url: true })
    }
  }
  const dismissRecordError = () => {
    // Dismiss destination (hide-list types): a bare close
    // strands the page — the requested form hides the list, so
    // nothing renders under the header. A-then-landing: exactly
    // one visible row on the current type's envelope with a
    // declared view-form → open that row's view form (the
    // auto-open's non-URL pattern: the URL keeps type-only, so
    // Back revisits the failed permalink; read-only by design,
    // Edit is one click away on the form). Anything else → the
    // landing page (returnToLanding performs its own close and
    // arms the settings-exit latch). Non-hide-list types keep
    // the bare close — the list renders under where the box was.
    const meta = data?.result
    const sameType = meta?.['type-key'] === type
    const formMeta = (sameType
      ? (recordMode === 'edit'
          ? meta['update-form'] : meta['view-form']) || {}
      : {}) as Record<string, any>
    if (formMeta['hide-list'] === true) {
      const rows = sameType ? (meta?.records || []) : []
      if (rows.length === 1 && meta?.['view-form']) {
        if (recordId != null) pendingUrlCause.current = 'push'
        clearRecordTarget({ invalidateList: false })
        setShowAddForm(false)
        // Non-URL open: no url option, no push mark. The
        // closure recordId is still the old (non-null) value,
        // so openEditForm takes its permalink-wins no-op branch
        // and writes no URL state — exactly what we want.
        openEditForm(rows[0], true)
      } else {
        returnToLanding()
      }
      return
    }
    if (recordId != null) pendingUrlCause.current = 'push'
    clearRecordTarget({ invalidateList: false })
    setShowAddForm(false)
  }

  useEffect(() => {
    if (!loggedIn || type === '__init__') return
    fetchList()
  }, [loggedIn, type, sortField, sortDir, debouncedSearch,
      debouncedNotTerm, currentPage, listFilters, boolFilters,
      dateFilters, hideExclusive, scope])

  // App state in the URL, Step 2: mirror state → URL. Same deps
  // as the main fetch effect above plus the record target — the
  // URL mirrors committed state, one history entry per commit
  // (the debounce already collapses keystrokes; sort clicks,
  // chip toggles, and page turns are single commits — do not add
  // extra batching). viewMode is not a dep and not encoded:
  // every view change lands in the same batch as a type change
  // (switchViewMode sets the new category's first type,
  // returnToLanding the landing type), so the type dep covers
  // view switches. The guards keep the login screen and the
  // empty-app shell from writing URLs. Echo/clamp commits write
  // correctly (rollup default sort, clamped page — shared links
  // reproduce the on-screen order); the canonical compare in
  // writeUrl no-ops the agreeing ones.
  // The echo rule (automatic reconciliation writes replace; user
  // writes push): the pending-cause ref is consulted and cleared
  // on every fire — 'replace' pending and no 'push' →
  // replaceState; otherwise push. While parkedHistoryRef is
  // set, an automatic replace is suppressed entirely (the parked
  // non-app / hand-edited entry must not be overwritten by an
  // app URL); an intentional push remains allowed and unparks
  // history after writing. No mark defaults to push (the safe
  // default).
  useEffect(() => {
    if (!loggedIn || type === '__init__') return
    const cause = pendingUrlCause.current
    pendingUrlCause.current = null
    const replace = cause === 'replace'
    if (replace && parkedHistoryRef.current) {
      // Parked history: suppress the automatic replace, keep
      // the latch (only an accepted app arrival or an
      // intentional push unparks).
      return
    }
    writeUrl(buildUrlState({
      type, recordId, recordMode, scope,
      debouncedSearch, debouncedNotTerm,
      listFilters, boolFilters, dateFilters, hideExclusive,
      sortField, sortDir, currentPage
    }), cause === 'replace' ? { replace: true }
      : undefined)
    if (cause !== 'replace') {
      // An intentional push unparks history (a user navigation
      // is an accepted app write).
      parkedHistoryRef.current = false
    }
  }, [loggedIn, type, recordId, recordMode, sortField, sortDir,
      debouncedSearch, debouncedNotTerm, currentPage,
      listFilters, boolFilters, dateFilters, hideExclusive, scope])

  // App state in the URL, Step 2.5: fire the one-shot refetch
  // once data belongs to the type whose first fetch went out
  // without its form-dependent rows (armed in fetchList).
  // Freshness: a dep-triggered effect body is re-created every
  // render — React runs the function from the render whose deps
  // changed, so fetchList here is the one that closed over the
  // data this effect observes (formReady is true on the
  // refetch). Only a persisting callback (the 3s poll's
  // setInterval) needs fetchListRef; calling it here would be
  // harmless but implies a staleness that does not exist — same
  // reason the bool-seeding effect above reads
  // data.result['list-form'] directly.
  useEffect(() => {
    if (!loggedIn) return
    // Keep the type-key compare: it is what stops a same-type
    // commit (data already this type's) from ever arming or
    // firing. Do NOT "simplify" it to !!data.
    if (data?.result?.['type-key'] !== type) return
    if (pendingFormRefetchRef.current !== type) return
    // One-shot by construction: the ref is cleared before the
    // refetch; the refetch's own data arrival re-runs this
    // effect, finds the ref null, and returns. No loop, and
    // data stays out of the main fetch effect's deps.
    // Do NOT null the ref on the type-key bail above: the
    // mismatched run is this effect's normal first run (the
    // departed type's data is still mounted in the commit that
    // armed it); nulling there wipes it in the commit that
    // armed it and the refetch never fires.
    pendingFormRefetchRef.current = null
    fetchList()
  }, [data, type])

  // Seed the boolean selects' authored initial state once per type
  // entry. The ref survives fetches; resetListQuery clears it so
  // the next type entry seeds fresh. This ref is the only thing
  // standing between every list refetch (sort, search, page, the
  // seeding fetch itself) and re-clobbering the user's filters.
  // Must live here with the other effects — an unconditional hook
  // call — never in the post-data-guard render body.
  useEffect(() => {
    // Stale-form guard: on a type change the old data is still
    // mounted when this effect first runs with the new type —
    // seed only from the form that belongs to the requested
    // type, or the ref would be set against the old form and the
    // new type's defaults would never seed.
    if (data?.result?.['type-key'] !== type) return
    if (boolSeededForRef.current === type) return
    boolSeededForRef.current = type
    const defaults = boolDefaultsOf(data?.result?.['list-form'])
    if (Object.keys(defaults).length > 0) {
      setBoolFilters(defaults)
    }
  }, [data, type])

  // ---- scope title resolution (plan 04) ----
  // Raw FK metadata from the arrived list form, only when it
  // belongs to the listed type: Field.target is the
  // authoritative FK target and Field.column the target
  // identity field's wire key — never buildChipFieldMeta (a
  // legal :via need not declare :filter-with :reference) and
  // never Field.table (the display source table). Missing
  // metadata means no lookup and the generic "Post" chip (the
  // accepted v1 limitation for generic :children models).
  const scopeVia = scope.kind === 'valid' ? scope.via : null
  const scopeId = scope.kind === 'valid' ? scope.id : null
  const viaMeta: Field | undefined =
    scopeVia != null
    && data?.result?.['type-key'] === type
      ? data?.result?.['list-form']?.[scopeVia]
      : undefined
  const scopeTargetType =
    typeof viaMeta?.target === 'string'
      ? viaMeta.target : null
  const scopeTitleKey =
    typeof viaMeta?.column === 'string'
      ? viaMeta.column : null
  // The current title key, assigned during RENDER (the
  // fetchListRef pattern): a promise resolving between the
  // scope-B render and its effect must not commit A's title —
  // the ref is current before any callback can run. Primitive
  // inputs only (never the whole data object), so the effect
  // below re-runs exactly when the lookup identity changes.
  const currentTitleKey = scopeTargetType != null
    && scopeTitleKey != null && scopeId != null
    ? sessionEpochRef.current + '|' + scopeTargetType
      + '|' + scopeId.toLowerCase()
    : null
  titleKeyRef.current = currentTitleKey
  useEffect(() => {
    if (!loggedIn) return
    const key = titleKeyRef.current
    if (key == null) {
      // No valid scope, or no metadata for it: the visible
      // title clears (a same-value null setState bails).
      setScopeTitle(null)
      return
    }
    const cached = titleCacheRef.current.get(key)
    if (cached !== undefined) {
      setScopeTitle(cached)
      return
    }
    // Capture the epoch and request identity before the fetch:
    // a cache write requires the same epoch (a privileged
    // response delayed until after guest login writes
    // nothing); a visible commit additionally requires the
    // latest title sequence and the same current key (A→B and
    // A→clear responses may populate only their own
    // same-session cache entry, never the visible chip).
    const seq = ++titleSeqRef.current
    const epoch = sessionEpochRef.current
    const targetType = scopeTargetType!
    const titleKey = scopeTitleKey!
    const id = scopeId!
    const commit = (title: string | null) => {
      if (sessionEpochRef.current !== epoch) return
      if (titleSeqRef.current !== seq) return
      if (titleKeyRef.current !== key) return
      setScopeTitle(title)
    }
    // In-flight dedup by cache key: "one fetch" is literal
    // across renders (a re-run for the same key — StrictMode,
    // an A→B→A return — reuses the pending promise and
    // registers its own current commit).
    const pending = titleInFlightRef.current.get(key)
    if (pending != null) {
      pending.then(commit)
      return
    }
    const p = (async (): Promise<string | null> => {
      try {
        // form=view-form explicitly — the REST default is not
        // the title contract.
        const res = await apiFetch(
          `/api/item?type=${
            encodeURIComponent(targetType)}` +
          `&id=${encodeURIComponent(id)}` +
          `&form=view-form`)
        if (!res.ok) return null
        const json = await res.json()
        const rec = json?.result?.record
        if (rec == null || Array.isArray(rec)
            || typeof rec !== 'object') return null
        if (typeof rec.id !== 'string'
            || rec.id.toLowerCase()
              !== id.toLowerCase()) return null
        const rt = json?.result?.type
        if (typeof rt === 'string' && rt !== targetType
            && rt.toLowerCase()
              !== targetType.toLowerCase()) return null
        const t = rec[titleKey]
        if (typeof t !== 'string' || t.trim() === '') {
          return null
        }
        return t
      } catch {
        return null
      }
    })().then(title => {
      // Cache success and failure alike, same epoch only.
      if (sessionEpochRef.current === epoch) {
        titleCacheRef.current.set(key, title)
      }
      titleInFlightRef.current.delete(key)
      return title
    })
    titleInFlightRef.current.set(key, p)
    p.then(commit)
  }, [loggedIn, type, scopeVia, scopeId, scopeTargetType,
      scopeTitleKey])

  // ---- chip-to-record lookups (M2M chips) ----
  // Resolves each highlighted M2M chip value to its target row
  // id via GET /api/value-id, so the cell chip can show its
  // navigate arrow (the lookup facts ride the wire
  // record-lookup; the reference family needs no lookup — its
  // ids are the rows' "<field>-id" siblings). Same shape as the
  // scope-title machinery: epoch in every key (a guest miss
  // cannot suppress a later session's hit), in-flight dedup,
  // and a generation fence dropping commits across clears. A
  // miss / unreadable row / ambiguity (the 500) / network error
  // caches null — an absent affordance, never listError — so
  // there is no retry storm. Gated on the arrived form (the
  // fetchList guard) so it never resolves against a departed
  // type's form. Must stay before the render body's early
  // returns (React #310).
  useEffect(() => {
    if (!loggedIn) return
    if (data?.result?.['type-key'] !== type) return
    const meta = buildChipFieldMeta(
      data.result['list-form'] || {}, type)
    const visible =
      types.map(t => t.name.toLowerCase())
    const epoch = sessionEpochRef.current
    const gen = chipNavGen.current
    for (const [f, values] of Object.entries(listFilters)) {
      const m = meta[f]
      if (!m || !m.m2m || !m.lookup) continue
      if (!visible.includes(
            m.lookup.type.toLowerCase())) continue
      for (const v of values) {
        const key = lookupKey(epoch, m.lookup.type,
                              m.lookup.field, v)
        if (key in chipNavIds
            || chipNavInFlight.current.has(key))
          continue
        chipNavInFlight.current.add(key)
        const { type: lt, field: lf } = m.lookup
        ;(async () => {
          let id: string | null = null
          try {
            const res = await apiFetch(
              `/api/value-id?type=${
                  encodeURIComponent(lt)}` +
                `&field=${encodeURIComponent(lf)}` +
                `&value=${encodeURIComponent(v)}`)
            if (res.ok)
              id = parseValueIdResult(await res.json())
          } catch { id = null }
          if (chipNavGen.current !== gen
              || sessionEpochRef.current !== epoch)
            return
          chipNavInFlight.current.delete(key)
          setChipNavIds(prev =>
            ({ ...prev, [key]: id }))
        })()
      }
    }
  }, [loggedIn, type, data, listFilters, types,
      chipNavIds])

  // App state in the URL, Step 4: the history listener
  // (back / forward). The writer above mirrors state → URL on
  // commit; this mirrors URL → state on history navigation.
  // Both events, one idempotent handler (hash-only navigation
  // is delivered as hashchange in some browsers, popstate in
  // others, both in the rest — listening to only one means Back
  // updates the address bar while the list stays put, on some
  // browser). Own writes re-enter only via hashchange (Safari;
  // pushState never fires popstate), and the equality gate
  // below turns that into a no-op.
  useEffect(() => {
    const onPop = () => {
      if (!loggedIn) return
      const s = parseHash()
      // A viewer with only hidden pages has no initial selection.
      // Allow an explicit link once the type registry is available.
      if (type === '__init__' && (!s?.type || !types.length)) return
      // Not ours: an out-of-app entry — the pre-login '#', a
      // bare load, an anchor someone else owns (including the
      // title <a href="#"> link on a missed
      // preventDefault — a modifier or middle click, a future
      // edit that drops the handler). IGNORE, deliberately:
      // state is never reset on history nav, and the arrival
      // parks automatic replacement (an echo must not replace
      // the non-app entry with an app URL). Do NOT
      // "helpfully" reset here: the park-and-restore path
      // lives on state outliving non-app entries.
      if (!s) {
        parkedHistoryRef.current = true
        return
      }
      const byName = (n: string) =>
        types.find(
          t => t.name.toLowerCase() === n.toLowerCase())
      const target = s.type ? byName(s.type) : null
      if (s.type && !target) {
        // hand-edited / unknown / invisible type: park too —
        // the URL is not an app entry we may replace.
        parkedHistoryRef.current = true
        return
      }
      // An accepted app arrival unparks history — BEFORE the
      // canonical-equality gate, so even a canonically equal
      // arrival clears the latch and later echoes can replace
      // normally.
      parkedHistoryRef.current = false
      // Case-fold by resolution, BEFORE the gate: byName
      // matches case-insensitively and live state is always
      // canonical, so a case-only edit ('#/app?type=Todo' with
      // state 'todo') changes nothing — without this the gate
      // fails it and the full assignment below closes the form
      // and pushes a corrected entry.
      const entry = target ? { ...s, type: target.name } : s
      // The canonical entry — the gate's left side AND the
      // assignment source for everything below it: the raw
      // parse can carry values canonicalization drops (page=1,
      // hide-exclusive off a non-roles type, bool={}, a
      // values-based-empty filters), and assigning one would
      // ride a canonically-absent value into state with nothing
      // to reconcile it (the writer canonical-compares and
      // no-ops).
      const c = canonicalize(entry)
      // The equality gate — before ANY state is touched. BOTH
      // sides through canonicalize: buildUrlState is the raw
      // mirror (page: 1, empty q / notq, empty filters / bool,
      // null sort, raw hideExclusive), so a bare build on one
      // side compares canonical against raw and misses on every
      // default it carries. Equal → this arrival changes
      // nothing: return before the close, the selection clear,
      // the timer clears, the assignments, the ref writes.
      // Machine-written Back entries are never equal (the
      // writer never pushes an entry identical to the live
      // hash), so no required close is lost. This gate is also
      // what makes own-write hashchange re-entry harmless
      // wherever the browser delivers it.
      if (urlStatesEqual(
            c,
            canonicalize(buildUrlState(
              { type, recordId, recordMode, scope,
                debouncedSearch, debouncedNotTerm,
                listFilters, boolFilters, dateFilters, hideExclusive,
                sortField, sortDir, currentPage }))))
        return
      // Invalidate outstanding list work synchronously FIRST
      // (the sequence bump, before any state assignment — the
      // listener runs synchronously, the refetch effect later),
      // then invalidate outstanding opens (navRef rewrite with
      // the new generation; attemptRef cleared so the arrival
      // effect will attempt the incoming target — the bug
      // class the two-ref split closes), then clear the old
      // form in both arms.
      ++listSeq.current
      // A scope transition must not leave the previous query's
      // records painted while the replacement request is
      // pending (plan 04): clear the old envelope
      // synchronously when the incoming scope differs (the
      // param form compares states; over-clearing on a case
      // variant is harmless — a refetch lands either way).
      if (c.fk !== scopeToParam(scope)) {
        setData(null)
      }
      ++navGen.current
      navRef.current = {
        generation: navGen.current,
        type: c.type ?? null,
        id: c.id ?? null,
        mode: c.id != null ? (c.mode ?? 'view') : null
      }
      attemptRef.current = null
      clearLoadedForm()
      if (target) {
        // Derive the view from the type's actual category —
        // exactly the [loggedIn] effect's rule. Entries never
        // carry view; the derivation is the only rule, so a
        // hand-crafted admin type cannot land under the user
        // tab strip.
        setViewMode(
          target.category === 'system' ? 'admin'
          : target.category === 'settings' ? 'settings'
          : 'app')
        if (target.name !== type) setType(target.name)
      }
      // No type in the entry (same-type nav: sort, page, chips,
      // bool): keep both type and view — the entry was written
      // against them.
      // The form and row selection close on every applied entry
      // that changed something (the gate has established this
      // one did): an open edit form is session chrome the
      // history entry did not have — a same-type back from page
      // 2 to page 1 must not leave it mounted over the restored
      // list. The desired record target is assigned from the
      // entry (with an id it defers opening to the arrival
      // effect until the target type's metadata arrives).
      setRecordId(c.id ?? null)
      setRecordMode(c.id != null ? (c.mode ?? 'view') : 'view')
      setSelectedIds([])
      // NOT changeType: changeType → resetListQuery, whose
      // setters land in the same batch and fight the seed
      // assignments below — last write wins on call order
      // inside one handler. Full assignment, absent keys =
      // defaults — same rule as the login seed: every field
      // gets exactly one write, sourced from the canonical
      // entry alone; nothing from the pre-nav state survives.
      // Clear the debounce timers BEFORE assigning the pairs:
      // a Back landing inside the 300 ms window would
      // otherwise leave the timer alive to commit the PRE-NAV
      // trimmed query over the restored one — overwriting both
      // the input and the URL.
      if (searchTimer.current) clearTimeout(searchTimer.current)
      if (notTimer.current) clearTimeout(notTimer.current)
      const q = c.q ?? ''
      setSearchTerm(q); setDebouncedSearch(q)
      const nq = c.notq ?? ''
      setNotTerm(nq); setDebouncedNotTerm(nq)
      setListFilters(c.filters ?? {})
      setBoolFilters(c.bool ?? {})
      setDateFilters(c.dates ?? {})
      setHideExclusive(c.hideExclusive ?? true)
      // Post scope (plan 04): full assignment from the
      // canonical entry — the existing full-assignment
      // protocol, now including scope (an omitted assignment
      // here would make the scope invisible to Back).
      setScope(c.fk != null ? parseScope(c.fk) : SCOPE_NONE)
      const sf = c.sort
        ? (c.sort.startsWith('-')
           ? c.sort.slice(1) : c.sort)
        : null
      setSortField(sf)
      setSortDir(c.sort && c.sort.startsWith('-')
                 ? 'desc' : 'asc')
      setCurrentPage(c.page ?? 1)
      // defaultSortRef is query state: a stale name from the
      // previous type would steer the next sort-header click on
      // a same-named column into the toggle branch instead of
      // the clear branch. The fetch echo re-caches it — the
      // only writer allowed.
      defaultSortRef.current = null
      // Latch on EVERY applied entry: URL bools when present
      // (they win by being applied above), otherwise the
      // arrived type's name — never the pre-nav value. Nulling
      // here instead would re-seed authored defaults the entry
      // never had and push an echo entry whose Back-revisit
      // regenerates it — a loop.
      boolSeededForRef.current = target ? target.name : type
    }
    window.addEventListener('popstate', onPop)
    window.addEventListener('hashchange', onPop)
    return () => {
      window.removeEventListener('popstate', onPop)
      window.removeEventListener('hashchange', onPop)
    }
  }, [loggedIn, type, types, recordId, recordMode, sortField,
      sortDir, debouncedSearch, debouncedNotTerm, currentPage,
      listFilters, boolFilters, dateFilters, hideExclusive, scope])

  // Clear the row selection whenever the page changes (button
  // navigation or the post-delete clamp inside fetchList), so
  // Delete Selected never targets off-page rows. Same-page filter
  // changes are cleared explicitly in their handlers.
  useEffect(() => { setSelectedIds([]) }, [currentPage])

  // Fresh list data supersedes local delete bookkeeping: whatever
  // the new envelope carries is live, whatever it dropped is gone
  // (the post-delete refetch lands here, as does any mid-run
  // fetch — both are fresher than the goneIds set).
  useEffect(() => { setGoneIds(new Set()) }, [data])

  // Poll for status updates when a button field's status starts
  // with "running". Re-fetches the record via /api/item and
  // updates editRecord + formValues so the status text updates
  // live in the open form. Prefix match on "running" means
  // intermediate statuses like "running: building image" keep
  // polling automatically.
  //
  // Also tracks elapsed time since running started, with a 1s
  // ticker for the display.
  const editRecordId = editRecord?.id
  const hasRunningStatus = Object.keys(editRecord || {}).some(
    k => k.endsWith('-status') &&
         String(editRecord?.[k]).startsWith('running')
  )

  // Elapsed time keyed by the loaded record's type + id (not
  // only by hasRunningStatus — running A → running B keeps that
  // boolean true and must not show A's elapsed on B).
  const runningKey = hasRunningStatus
    ? `${type}:${editRecordId}` : null
  useEffect(() => {
    if (runningKey != null && runningStartRef.current === null) {
      runningStartRef.current = Date.now()
      setElapsed(0)
    } else if (runningKey == null) {
      runningStartRef.current = null
      setElapsed(null)
    }
  }, [runningKey])

  // 1s ticker for elapsed display
  useEffect(() => {
    if (runningKey == null) return
    const ticker = setInterval(() => {
      if (runningStartRef.current !== null) {
        setElapsed(Math.floor(
          (Date.now() - runningStartRef.current) / 1000
        ))
      }
    }, 1000)
    return () => clearInterval(ticker)
  }, [runningKey])

  // 3s poll for record updates. Same-record request sequence +
  // attempt guard: an out-of-order response must not regress a
  // terminal status back to running, and a stale poll (record
  // closed / newer open / terminal decision) must not overwrite
  // a newer open or resurrect a closed form.
  useEffect(() => {
    if (!editRecordId || !type || !hasRunningStatus) return
    const attempt = attemptRef.current
    let pollSeq = 0
    const interval = setInterval(async () => {
      const seq = ++pollSeq
      try {
        const res = await apiFetch(
          `/api/item?type=${type}&id=${editRecordId}` +
          `&form=${openFormName}`
        )
        if (!res.ok) return
        const json = await res.json()
        const updated = json?.result?.record
        if (!updated) return
        if (seq !== pollSeq) return  // out-of-order poll
        if (attemptRef.current?.attemptId
            !== attempt?.attemptId) return  // stale attempt
        setEditRecord(updated)
        // Merge all fields from the polled record into formValues.
        // This keeps the form synced with server state so fields
        // written by async workers (e.g. :model from Generate)
        // appear without a page reload.  Safe because buttons are
        // disabled while status is "running".
        setFormValues(prev => {
          const next = { ...prev }
          for (const k of Object.keys(updated)) {
            next[k] = updated[k]
          }
          return next
        })
        // Also refresh the list so list-view statuses stay fresh.
        // Call through the ref so the poll always uses the current
        // page/sort/search (not a stale closure from this render).
        if (attemptRef.current?.attemptId
            === attempt?.attemptId) {
          fetchListRef.current()
        }
      } catch {
        // Network errors during polling are non-fatal
      }
    }, 3000)

    return () => clearInterval(interval)
  }, [editRecordId, hasRunningStatus, type, openFormName])

  // In settings mode, auto-enter edit mode with the single record.
  // Depends on `type` too: when switching to settings, viewMode changes
  // first (firing this effect with stale data), then type changes and
  // fetchList delivers the correct record. Without `type` in the deps,
  // the stale-data call sets isEditMode=true and the guard prevents the
  // correct record from ever loading.
  // A record permalink wins over the one-row convenience behavior:
  // while recordId is non-null the auto-open returns outright, and
  // the current settings target's latch is set BEFORE every
  // data/records early return so a Dismiss before the list arrives
  // cannot lose it to the no-records guard.
  useEffect(() => {
    if (viewMode !== 'settings') return
    // Arm the latch only while an explicit record target stands
    // (step 16's wording): a permalink to this settings record
    // suppresses the convenience auto-open. Without the
    // recordId guard the latch arms on the stale-data run of a
    // plain header entry (switchViewMode commits viewMode/type
    // before the list swaps) and the auto-open never fires.
    if (recordId != null
        && types.find(t => t.name === type)?.userSetting) {
      settingsAutoOpenSuppressedRef.current = type
    }
    if (recordId != null) return
    if (!data?.result?.records?.length) return
    if (data.result['type-key'] !== type) return
    if (isEditMode) return
    if (settingsAutoOpenSuppressedRef.current === type) return
    // Auto-open only for :user-setting types (one record per user
    // by nature, e.g. preferences). Multi-record settings types
    // like secrets display as a normal list — even when they
    // happen to hold exactly one row. Read-only users get the
    // view form — an Update button that can only fail is worse
    // than none.
    const info = types.find(t => t.name === type)
    if (!info?.userSetting) return
    if (data.result.records.length > 1) return
    // Three-way auto-open: update-capable → edit; else the view
    // form when the payload declares one; else don't open (the
    // row shows in the list — an Update button that can only
    // fail is worse than none, and view mode without a declared
    // view form has no payload form to render). The edit-vs-view
    // test reads the list record's own per-row flag (base-type
    // degeneration makes it equal to the envelope flag here;
    // the row flag is the honest source the View form's Edit
    // button also gates on). The auto-open is a legacy non-URL
    // open: openEditForm allocates its nav/attempt identity
    // through the ordinary guarded path, but no url option —
    // the writer never encodes its id, and no push is marked.
    if (data.result.records[0]?.update === true) {
      openEditForm(data.result.records[0])
    } else if (data.result['view-form']) {
      openEditForm(data.result.records[0], true)
    }
  }, [data, viewMode, type, types, recordId, recordMode,
      isEditMode])

  // Cursor in first field (the backlog item "Cursor in first field
  // on Edit forms"). Every Edit-form open — the View form's Edit
  // button, an edit permalink or history arrival, the settings
  // auto-open, the post-action reopen — goes through openEditForm,
  // which clears editRecord before its fetch and sets it after. So
  // the loaded record's identity changes exactly once per open
  // (id → null → id, each in its own commit) and this effect runs
  // once per open, after the commit that mounts the form — every
  // control is rendered in that commit, so the DOM is complete.
  // The dependency is the identity, never the editRecord object:
  // the running-status poll replaces editRecord in place every 3s
  // (setEditRecord(updated)) and must never pull the cursor back to
  // the first field while the user types in another.
  // View and Add change nothing here: a View form has no caret to
  // place, and the Add form is outside the item's scope.
  // The target is the first field-value control that takes typing
  // (the rule and its reasons live in formFocus.ts); none means no
  // focus move at all — exactly today's behavior. Buttons and
  // selects are never candidates: the selector reads input /
  // textarea inside field values only, so the form's Update /
  // Cancel row, a :button field, a star's clear ✕ and a label's "?"
  // help toggle cannot take the cursor.
  // The caret lands at the end of the existing text so typing
  // appends; setSelectionRange is the explicit spelling because a
  // bare focus() leaves the caret position to the browser. The
  // focus runs after openEditForm's window.scrollTo(0, 0) and never
  // scrolls a field that is already in view.
  useEffect(() => {
    if (editRecordId == null || isViewMode) return
    const form = editFormRef.current
    if (form == null) return
    const target = firstTextFieldControl(
      Array.from(form.querySelectorAll<
        HTMLInputElement | HTMLTextAreaElement>(
        '.field-value input, .field-value textarea')))
    if (target == null) return
    target.focus()
    try {
      const end = target.value.length
      target.setSelectionRange(end, end)
    } catch {
      // A control that rejects a selection keeps the focus and
      // loses only the explicit caret.
    }
  }, [editRecordId, isViewMode])

  // Saved list views: one fetch per session, and one more after
  // every write (savedViewsRev). An unconditional hook — it sits
  // above the early returns. Guests get no request: the server
  // gate is the type role, and this check only spares a request
  // that would be refused. A non-OK response or a thrown fetch
  // keeps the previous list and warns — never an alert on load;
  // against an older backend the request 404s and the bar simply
  // shows no names. Each row's query is parsed here, once, when
  // the fetch lands. The spread order is the rule that the row's
  // list type wins over a disagreeing stored type param.
  useEffect(() => {
    const seq = ++savedViewsSeq.current
    if (!loggedIn || loggedInUser === 'guest') {
      setSavedViews(prev => prev.length === 0 ? prev : [])
      return
    }
    apiFetch('/api/list?type=saved-views&limit=200')
      .then(async res => {
        if (seq !== savedViewsSeq.current) return
        if (!res.ok) {
          console.warn('saved-views: list failed', res.status)
          return
        }
        const json = await res.json()
        if (seq !== savedViewsSeq.current) return
        const records = json?.result?.records
        setSavedViews(
          (Array.isArray(records) ? records : [])
            .map(viewFromRecord)
            .filter((v): v is SavedView => v != null)
            .map(v => {
              const state = viewQueryOf({
                ...parseQueryString(v.query), type: v.listType
              })
              return { ...v, state, href: hashFor(state) }
            }))
      })
      .catch(err => {
        console.warn('saved-views: list failed', err)
      })
  }, [loggedIn, loggedInUser, savedViewsRev])

  // Safe mode — the site stylesheet is installed in the slot but
  // not applied in this page load — is read once, on the first
  // render, before anything can be installed: `?nostyle=1` or
  // `?nostyle=0` in the location's query (the part before the #),
  // else the tab's remembered switch (siteStylesheet.ts). It is a
  // page-load fact, not state nothing can change: the way back is
  // the notice's link, `/?nostyle=0`, a navigation.
  const [safeMode] = useState<boolean>(() => {
    if (typeof window === 'undefined') return false
    let storage: Storage | null = null
    try { storage = window.sessionStorage } catch { storage = null }
    return readNostyle(window.location.search, storage)
  })

  // The runtime stylesheet: one <style id="dui-site-stylesheet">,
  // last in <head>, holding the slot's CSS as textContent — never
  // markup — whenever that CSS changes; taken out in safe mode,
  // when the slot is cleared or omitted (null), on logout and on
  // unmount. The installer keeps the element and replaces its text,
  // so a save is one style recalculation.
  useLayoutEffect(() => {
    if (safeMode) {
      removeSiteStylesheet(document)
    } else {
      applySiteStylesheet(stylesheet, document)
    }
  }, [stylesheet, safeMode])
  useLayoutEffect(() => () => { removeSiteStylesheet(document) }, [])

  // The view context on <body> — data-dui-view, -type, -section,
  // -guest, -landing and -safe-mode, the designer's navigation
  // hooks (docs/styling.md → Context attributes), classified by
  // appContext.ts and applied on every commit, before paint, and
  // cleaned on unmount. The map describes the state the screen
  // shows now: the resolved current type (never the pre-login
  // placeholder, and never the previous screen's data during a
  // history transition), the requested record state before its
  // data lands, a page or a list by the type's own flag, the
  // switcher's section, guest by the signed-in name, and the
  // landing page by the target the login and Home rules resolved.
  // data-dui-theme is not managed here: applyCssVariables owns it,
  // with the .dark class it mirrors, so the classifier is given no
  // theme. No behavior reads any of these attributes.
  const contextRef = useRef<AttrMap>({})
  const contextType = types.some(t => t.name === type) ? type : null
  const contextView = showAddForm ? 'add'
    : isEditMode ? (isViewMode ? 'record' : 'edit')
    : recordId != null ? (recordMode === 'edit' ? 'edit' : 'record')
    : contextType === null ? null
    : types.find(t => t.name === type)?.pageType === true
      ? 'page' : 'list'
  useLayoutEffect(() => {
    const next = appContext({
      loggedIn,
      type: contextType,
      section: viewMode === 'admin' ? 'admin'
        : viewMode === 'settings' ? 'settings' : 'home',
      view: contextView,
      guest: loggedInUser === 'guest',
      landing: landingTarget === null ? null
        : landingTarget === contextType,
      theme: null,
      safeMode,
    })
    applyAppContext(document.body, next, contextRef.current)
    contextRef.current = next
  })
  useLayoutEffect(() => () => {
    clearAppContext(document.body, contextRef.current)
  }, [])

  if (!loggedIn) {
    return (
      <div className={`${DUI_CLASS.shell} ${DUI_CLASS.login}`}
        style={{ maxWidth: 320, margin: '100px auto', padding: 20 }}>
        {safeMode && <StylesheetOffNotice />}
        <h1>{title}</h1>
        <h2>Login</h2>
        <form onSubmit={e => { e.preventDefault(); handleLogin() }}>
          <input
            type="text"
            name="username"
            autoComplete="username"
            placeholder="Username"
            value={username}
            onChange={e => setUsername(e.target.value)}
            style={{ width: '100%', marginBottom: 8 }}
          />
          <input
            type="password"
            name="password"
            autoComplete="current-password"
            placeholder="Password"
            value={password}
            onChange={e => setPassword(e.target.value)}
            style={{ width: '100%', marginBottom: 12 }}
          />
          <button
            type="submit"
            onMouseEnter={handleLoginButtonHover}
            style={{ width: '100%' }}
          >Login</button>
        </form>
        {guestAllowed && (
          <button
            onClick={handleContinueAsGuest}
            onMouseEnter={handleLoginButtonHover}
            style={{ width: '100%', marginTop: 8 }}
          >
            Continue as guest
          </button>
        )}
        {loginError && <p style={{ color: 'var(--error-bright)' }}>{loginError}</p>}
      </div>
    )
  }

  if (!data || !data.result || Array.isArray(data.result) || !data.result['list-form']) {
    // Description block lookup for the "No records" shell (the
    // types state is in scope here; listFields etc. are not yet
    // bound — they belong to the list-carrying render below).
    const shellTypeInfo = types.find(t => t.name === type)
    return (
      <div className={DUI_CLASS.shell}>
        {safeMode && <StylesheetOffNotice />}
        <AppHeader title={title} banner={banner} privateSite={privateSite}
          viewMode={viewMode} loggedInUser={loggedInUser}
          systemTypes={systemTypes} settingsTypes={settingsTypes}
          onHome={returnToLanding} onSwitch={switchViewMode}
          onLogout={handleLogout} />
        <AppTabs types={activeTypes} type={type} onChange={changeType} />
        <main className={DUI_CLASS.content}>
        {/* List-mode shell (empty list / fetch error): the
            description block renders here too — the empty list is
            exactly the page the description exists to orient. The
            !(showAddForm || isEditMode) guard is kept for symmetry
            with the main return; forms never mount in this shell.
            A page type renders no description (the compiler
            forbids declaring one on a page) — the page body below
            replaces every surface in this shell. */}
        {!(showAddForm || isEditMode)
          && !shellTypeInfo?.pageType
          && shellTypeInfo?.pageDescription && (
          <PageDescription
            text={shellTypeInfo.pageDescription}
            open={pageDescOpen[type]
              ?? shellTypeInfo.pageDescriptionOpen === true}
            onToggle={() =>
              setPageDescOpen(prev => ({
                ...prev,
                [type]: !(prev[type]
                  ?? shellTypeInfo.pageDescriptionOpen === true)
              }))}
          />
        )}
        {/* Page body — a :page t type's whole surface. The dead
            shell is where a page response lands (it has no
            list-form), and the pageType flag is known from
            /api/types, so the branch does not wait on the
            envelope to decide it is a page. The dead shell is
            also the loading shell, so the empty-page sentence is
            gated on an envelope whose type-key is this page
            (ungated, every navigation would flash "has not been
            written yet"). FieldRow / renderReadOnlyField stay
            unexported and the page uses the form row layout (the
            view-form surface the item asked to render — the heading
            widget alone renders bare, no FieldRow: an h2 inside the
            label gutter would be the property sheet with a bigger
            font). The wrapper is .page-body: the public renderer's
            44rem measure, left-aligned, and form-no-labels when no
            field draws a label so an all-hidden page does not keep
            the empty gutter beside the title. No Close, no Edit,
            no Add, no recordId write. No widget skip of the page's
            own: every page-legal widget has a read-only render,
            and the widgets the view-mode branch skips are already
            compile errors on a page field. When the page record
            carries a nonempty `public-url` wire key, PagePublicLink
            renders right-aligned on its own row above the body in
            the same measure. */}
        {shellTypeInfo?.pageType && (() => {
          const meta = data?.result
          const sameType = meta?.['type-key'] === type
          const err = listError as ListErrorOwner | null
          const errCurrent = err != null && err.type === type
            && err.sequence === listSeq.current
          // Every branch of the page surface carries .dui-page-body
          // (the selector contract's page hook, docs/styling.md) —
          // the empty page and the loading line included, so a
          // page rule holds before and after the record lands.
          const bodyClass = `page-body ${DUI_CLASS.pageBody}`
          if (errCurrent) {
            return <p className={bodyClass}
              style={{ color: 'var(--error)' }}>{err.message}</p>
          }
          if (!sameType) {
            return <p className={bodyClass}
              style={{ color: 'var(--muted-2)' }}>Loading…</p>
          }
          const rec = (meta.records || [])[0]
          if (!rec) {
            // Same sentence for every caller: the reader may not
            // hold read on the content type, and naming it would
            // leak the model.
            return <p className={bodyClass} style={{ color: 'var(--muted-2)' }}>
              This page has not been written yet.
            </p>
          }
          const viewForm =
            (meta as Record<string, any>)['view-form'] || {}
          // The heading never draws a label (bare h2, above),
          // and a :hide-label that hides on the view form (:view,
          // :everywhere, or the legacy true) never does either —
          // the record form's form-no-labels rule, through the one
          // reader on the view form this body renders. About hides
          // both, so without the class the empty 180px gutter
          // shoves the prose right of the title. A page that does
          // draw a label keeps the gutter for those rows.
          const anyLabelShown = formFieldKeys(viewForm).some(f =>
            !labelHidden(viewForm[f], 'view-form')
            && viewForm[f]['widget'] !== 'heading')
          // A markdown field on this page gets the view-form TOC
          // treatment (isViewForm above), so its row needs room
          // for the TOC column: the envelope widens by the TOC
          // width while the prose still stops at the measure
          // (.markdown-body on Markdown.tsx's wrapper). Gutter-
          // aware: FieldRow emits the label cell even for a hidden
          // label (it only blanks the text — the :other-page
          // shape is exactly this), so a labelled page widens by
          // the 180px + 1rem gutter too.
          const anyTocField = formFieldKeys(viewForm).some(f =>
            viewForm[f]['widget'] === 'markdown')
          const pageBodyClass = [
            'page-body', DUI_CLASS.pageBody,
            anyTocField ? 'page-body-toc' : '',
            anyTocField && anyLabelShown
              ? 'page-body-toc-gutter' : ''
          ].filter(Boolean).join(' ')
          return (
            <>
              {hasPublicUrl(rec['public-url']) && (
                <div className="page-body"
                  style={{ display: 'flex', justifyContent: 'flex-end' }}>
                  <PagePublicLink url={rec['public-url']} />
                </div>
              )}
              <div className={anyLabelShown
                ? pageBodyClass
                : pageBodyClass + ' form-no-labels'}>
                {formFieldKeys(viewForm).map(f => {
                  const fieldMeta = viewForm[f]
                  // The heading renders bare — no FieldRow: FieldRow
                  // always emits both columns, the .field-label
                  // gutter survives a hidden label (it only blanks the
                  // label text), and an <h2> inside the value column
                  // would be the property sheet with a bigger font.
                  // Every other field keeps its row.
                  if (fieldMeta['widget'] === 'heading') {
                    return (
                      <Fragment key={f}>
                        {renderReadOnlyField(fieldMeta, rec[f], {
                          fieldKey: f, record: rec,
                          viewTypeList: [], isViewForm: true, open: null,
                          headingStyle, privateSite
                        })}
                      </Fragment>
                    )
                  }
                  return (
                    <FieldRow key={f} fieldKey={f} field={fieldMeta}
                      form="view-form">
                      {renderReadOnlyField(fieldMeta, rec[f], {
                        fieldKey: f, record: rec,
                        viewTypeList: [], isViewForm: true, open: null,
                        privateSite
                      })}
                    </FieldRow>
                  )
                })}
              </div>
            </>
          )
        })()}
        {/* recordError surface, no-data/error shell (step 18):
            a metadata failure or missing-form decision lands
            while data is null / unusable, so the surface must
            render here too — the form block belongs to the
            list-carrying render this shell never reaches.
            Terminal decisions clear the loaded form before
            setting recordError, so the box renders alone; Retry
            is by cause, Dismiss the close path (stranding rule
            included). Suppressed on a page: a page is not
            record-addressable, so a recordError that survives to
            a page render is stale by definition (the arrival
            effect's page guard is what keeps it unset; this is
            the belt). */}
        {recordError != null && !shellTypeInfo?.pageType && (
          <RecordErrorBox
            message={recordError.message}
            onRetry={retryRecord}
            onDismiss={dismissRecordError}
          />
        )}
        {/* Post-scope surfaces, no-data shell (plan 04): a
            fail-closed scope needs a surface here — the filter
            bar below belongs to the list-carrying render. A
            valid scope renders the generic Post × control
            (no metadata here to resolve a title); invalid
            structural input renders the neutral error with its
            Clear scope action. Both call clearScope; no
            invalid-scope path renders the previous list or an
            unscoped list. On a page the valid-scope chip is
            suppressed (a page renders no scope surface; the
            invalid-scope notice still renders — fetchList's page
            branch stands down under a broken scope). */}
        {scope.kind === 'valid' && !shellTypeInfo?.pageType && (
          <ScopeChip title={null} onClear={clearScope} />
        )}
        {scope.kind === 'invalid' && (
          <InvalidScopeNotice onClear={clearScope} />
        )}
        {!shellTypeInfo?.pageType && (
          <p style={{ color: listError ? 'var(--error)' : undefined }}>
            {listError ? (listError as ListErrorOwner).message
              : 'No records'}
          </p>
        )}
        </main>
        <AppFooter footer={footer} privateSite={privateSite} />
      </div>
    )
  }

  const listFields = formFieldKeys(data.result['list-form'])
  // Local delete bookkeeping bridges the gap between the first
  // successful delete of a run and the post-run refetch: rows in
  // goneIds are hidden here (and in the record count) so the list
  // visibly shrinks as deletes settle. A fresh envelope clears
  // goneIds (below) — server truth supersedes local state.
  const records = goneIds.size > 0
    ? data.result.records.filter((r: any) => !goneIds.has(r.id))
    : data.result.records
  // Visible type names (lowercased) for the FK link gate; the
  // openPermalink callback routes an intercepted link click
  // and highlighted cell chips (chip-to-record navigation)
  // through the same open path as a permalink arrival.
  const viewTypeNames = types.map(t => t.name.toLowerCase())
  const openPermalink = (t: string, id: string) => {
    // Already-open no-op: openEditForm's target check handles
    // it (same type + id re-open is guarded as identical).
    pendingUrlCause.current = 'push'
    openEditForm({ id }, true,
      { type: t, url: true, strict: true })
  }
  // Page-level ✕ gate: any visible row deletable under its own
  // per-record flag (a creator-delete user holds no type-level
  // delete, so the envelope flag would hide the column over
  // deletable rows). Hoisted once — the th and every td read
  // the same const, so header and cells cannot drift on
  // column count. A page of all-non-deletable rows shows no ✕
  // column while a later page might: the accepted lie — the
  // alternative is a type-level OR that reintroduces the lie
  // the per-row gate exists to remove. "Delete Selected"
  // stays on the envelope flag on purpose (type-level
  // question).
  const anyDeletable =
    records.some((r: any) => r.delete === true)
  // ---- Column visibility, derived per render ----
  // The store is the state: localStorage is read here, beside
  // listFields (the compute-at-render posture — chipFieldMeta,
  // anyDeletable), and writes bump bumpHiddenColumns to
  // re-render. No modelName yet → all-visible defaults, writes
  // no-op (pre-login belt-and-suspenders: no table renders
  // before /api/info lands). Stored names not in the live
  // listFields drop out here (model drift ignored by
  // construction; new fields appear automatically). No stored
  // entry → the model default: the list-form fields flagged
  // :hidden-by-default (effectiveHiddenColumns, columns.ts).
  // Rollup exclusion via the forms-presence proxy (see
  // columns.ts): a rollup never carries forms, so it never
  // gets the control; an ordinary type declaring no forms is
  // wrongly excluded too — accepted v1 scope.
  const supportsColumns =
    supportsColumnVisibility(data.result)
  // No stored entry → the model's :hidden-by-default default, and
  // only where the Columns control renders (a rollup or a form-less
  // ordinary type could never bring a column back). A stored array
  // is the complete answer, "[]" included.
  const hiddenColumns = effectiveHiddenColumns(
    modelName
      ? readStored(columnsStorageKey(modelName, type))
      : null,
    supportsColumns ? data.result['list-form'] : undefined)
  // The ✕ column's stored preference: "true" = shown, absent
  // = hidden (the default — the amendment). Page-level
  // anyDeletable still gates the column itself; this is only
  // the user's on/off.
  const deleteColumnShown = modelName
    ? readStored(
        deleteColumnStorageKey(modelName, type)) === 'true'
    : false
  const visibleFields =
    visibleListFields(listFields, hiddenColumns)
  const columnOptions = listFields.map(f => ({
    name: f,
    label: data.result['list-form']![f].label || f
  }))
  // Description block lookup; both list-mode render sites (main
  // return + the "No records" early-return shell) consume it.
  const typeInfo = types.find(t => t.name === type)

  // Chip eligibility, both families, via buildChipFieldMeta (the
  // same function fetchList and the chip-nav lookup effect call —
  // one membership rule): M2M
  // (checkbox-list whose source table differs from the listed
  // type; e.g. users.roles, table "roles" ≠ "users") and
  // reference (:filter-with :reference, table is the :target,
  // column is the target's identity display column). Cell
  // click-to-filter follows membership for both families — the
  // per-family render guards at the cell site own the [] nil
  // encoding of a NULL FK (M2M needs an array, reference a
  // non-empty string). Plain call, not useMemo: this site sits
  // after the "No records" early return, and a conditional hook
  // would change the hook count between renders (React #310). The
  // walk is a cheap object scan over the form — memo bought
  // nothing.
  const chipFieldMeta = buildChipFieldMeta(
    data.result['list-form'] || {}, type)
  const hasChipFields = Object.keys(chipFieldMeta).length > 0
  const hasSearchable =
    Object.values(data.result['list-form'])
      .some(f => f.searchable === true)
  // :filter-with :boolean fields on the list form. Scans the whole
  // form (not listFields — listFields is the rendered column set
  // and can diverge from the form the query covers); a field
  // excluded from :list-form renders no control, intended.
  const boolFilterFields = Object.entries(data.result['list-form'])
    .filter(([, f]) => filterWithKind(f['filter-with']) === 'boolean')
    .map(([fieldKey, f]) => ({ fieldKey, label: f.label }))
  // Date controls are discovered from the whole arrived list form, not
  // from visible columns: :hidden-by-default must not hide the control.
  const dateFilterFields = Object.entries(data.result['list-form'])
    .filter(([, f]) => filterWithKind(f['filter-with']) === 'date')
    .map(([fieldKey, f]) => ({ fieldKey, label: f.label }))
  // Authored initial state for the boolean selects, same source
  // (the whole list-form). Empty when the type declares no
  // defaults — Clear filters then restores today's bare-Any
  // behavior (setBoolFilters({}) equivalence). The seeding effect
  // (with the other effects, above) computes its own copy via
  // boolDefaultsOf.
  const boolDefaults = boolDefaultsOf(data.result['list-form'])
  // "Any filter active" is some values array with length > 0, not
  // Object.keys(listFilters).length — clearing the last chip leaves
  // { field: [] } in state, which the key count would still report.
  // Boolean selects count too: they are data filters under the
  // same Clear filters button. Hide exclusive stays out of it.
  // A present scope counts (plan 04): a scope-only list lights
  // the button.
  const anyFilterActive =
    Object.values(listFilters).some(vals => vals.length > 0)
    || Object.keys(boolFilters).length > 0
    || Object.keys(dateFilters).length > 0
    || scope.kind !== 'none'

  // ---- Saved list views, derived per render ----
  // Plain computations, not hooks (the chipFieldMeta posture): this
  // site sits after the early returns. `live` is exactly the writer
  // effect's argument, so the highlight compares the saved views
  // against the state the URL itself carries. currentView is the
  // view-query — the canonical state without the open record and the
  // page, the projection every view stores; currentFull is the whole
  // canonical state, so a view equal to it is the one already
  // applied, hash included.
  const viewsEnabled = loggedInUser !== 'guest'
  const live = buildUrlState({
    type, recordId, recordMode, scope,
    debouncedSearch, debouncedNotTerm,
    listFilters, boolFilters, dateFilters, hideExclusive,
    sortField, sortDir, currentPage
  })
  const currentFull = canonicalize(live)
  const currentView = viewQueryOf(live)
  const typeViews = viewsForType(savedViews, type)
  const savedViewLinks = typeViews.map(v => ({
    id: v.id, name: v.name, href: v.href,
    selected: urlStatesEqual(v.state, currentView),
    current: urlStatesEqual(v.state, currentFull)
  }))
  // Saved list views: the two writes. Both go through apiFetch
  // directly — never submitForm, whose Add path seeds
  // formValues.roles from the envelope's type-roles without
  // public and would attach `settings` to every row. Neither
  // sends a roles key (the
  // row is private by default) nor a user key (the server stamps
  // the owner). Each bumps the revision afterwards, so the bar
  // always shows the server's truth.
  const saveView = async (rawName: string) => {
    const plan = planSave(typeViews, rawName)
    if (plan.kind === 'none') return
    const query = serializeUrlState(currentView)
    try {
      const res = await apiFetch(
        plan.kind === 'update' ? '/api/update' : '/api/insert',
        {
          method: 'POST',
          body: JSON.stringify(plan.kind === 'update'
            ? { type: 'saved-views', filters: plan.id,
                data: { query } }
            : { type: 'saved-views',
                data: { name: plan.name, 'list-type': type,
                        query } })
        })
      if (!res.ok) {
        alert(await errorMessage(res, 'Failed to save view'))
      } else {
        // inserted:false on an OK insert (an identical double
        // submit) is a success too.
        setSaveViewOpen(false)
      }
    } catch {
      alert('Failed to save view')
    }
    bumpSavedViews(n => n + 1)
  }
  const deleteSavedView = async (id: string) => {
    // Destructive with no undo: confirm first (deleteSelected's
    // precedent).
    const view = savedViews.find(v => v.id === id)
    if (!confirm(`Delete view "${view ? view.name : ''}"?`)) return
    try {
      const res = await apiFetch('/api/delete', {
        method: 'POST',
        body: JSON.stringify({ type: 'saved-views', filters: id })
      })
      if (!res.ok) {
        alert(await errorMessage(res, 'Failed to delete view'))
      }
    } catch {
      alert('Failed to delete view')
    }
    bumpSavedViews(n => n + 1)
  }

  const reloadList = (
    <ReloadButton key={type} label="Reload list" onReload={fetchList} />
  )

  // The filter bar's gate, named: the saved-views names row renders
  // under it too, directly above the bar — no bar, no row. The bar's
  // own comment (in the JSX below) explains the disjuncts.
  const filterBarShown = !(showAddForm || isEditMode)
    && recordError == null
    && (scope.kind !== 'none' || hasSearchable
        || hasChipFields || boolFilterFields.length > 0
        || dateFilterFields.length > 0
        || (supportsColumns && !hideList
            && listFields.length > 0))

  return (
    <div className={DUI_CLASS.shell}>
      {safeMode && <StylesheetOffNotice />}
      <AppHeader title={title} banner={banner} privateSite={privateSite}
        viewMode={viewMode} loggedInUser={loggedInUser}
        systemTypes={systemTypes} settingsTypes={settingsTypes}
        onHome={returnToLanding} onSwitch={switchViewMode}
        onLogout={handleLogout} />
      <AppTabs types={activeTypes} type={type} onChange={changeType} />
      <main className={DUI_CLASS.content}>

      {/* Toolbar and filter row stand down while a record
          error owns the page (the dialog is the content; an Add
          button or filter controls above it are the same
          commingle the box exists to end). Rows below on
          non-hide-list types stay — a row click is a new open
          that clears the error. */}
      {!(showAddForm || isEditMode) && recordError == null && (
        <div className={DUI_CLASS.toolbar} style={{ marginBottom: '0.5rem' }}>
          {typeInfo?.pageDescription && (
            <PageDescription
              text={typeInfo.pageDescription}
              open={pageDescOpen[type]
                ?? typeInfo.pageDescriptionOpen === true}
              onToggle={() =>
                setPageDescOpen(prev => ({
                  ...prev,
                  [type]: !(prev[type]
                    ?? typeInfo.pageDescriptionOpen === true)
                }))}
            />
          )}
          {data.result.create && (
            <button data-dui-control={DUI_CONTROL.add} onClick={() => {
              setShowAddForm(true)
              setEditRecord(null)
              setFormViewing(false)
              // Parent-type Add clears the retained region spec
              // with editRecord (plan 03: cleared on the
              // setShowAddForm(true) sites).
              setChildSpec(null)
              // Add is a new form session: a lingering
              // recordError from a dismissed-then-abandoned
              // target must not ride along (the error box and
              // the Add form are mutually exclusive states).
              setRecordError(null)
              const typeRoles = data.result['type-roles'] || []
              // users pre-fills memberships, not row roles: as
              // before, verbatim.
              const seed = type === 'users' ? typeRoles : seedRoles(typeRoles)
              if (seed.length > 0) {
                setFormValues({ roles: [...seed] })
              } else {
                setFormValues({})
              }
            }}>
              Add
            </button>
          )}
          {/* Delete Selected: the type-level delete envelope
              keeps its position as the first conjunct
              (deliberately type-level, per the anyDeletable
              comment); the second conjunct is the page-visible
              ✕ truth — with the ✕ column hidden there is
              nothing to select, so the button goes with it
              (deleting means enabling the ✕ column through
              the Columns control first — the accepted trade,
              view-form Delete button Post MVP). */}
          {data.result.delete && deleteColumnShown && (
            <button onClick={deleteSelected} style={{ marginLeft: '0.5rem' }}
                    data-dui-control={DUI_CONTROL.delete}
                    disabled={deleting != null}>
              {deleting != null
                ? `Deleting ${deleting.done}/${deleting.total}\u2026`
                : 'Delete Selected'}
            </button>
          )}
          {/* Lists without a filter bar (e.g. rollups). */}
          {!filterBarShown && !hideList && reloadList}
        </div>
      )}
      {/* The saved-views names row: directly above the filter bar,
          under the bar's own gate, and only when the user has views
          on this type — a user who has saved nothing sees no new
          row. Applying a view is the browser following its link. */}
      {filterBarShown && viewsEnabled && savedViewLinks.length > 0 && (
        <SavedViewsRow views={savedViewLinks}
          onDelete={deleteSavedView} />
      )}
      {/* The filter bar (gated by filterBarShown, named above). The
          Columns disjunct: a type with no search, no chips, no
          boolean filters, and no scope still renders a bar with
          the ▦ icon — column curation is not a data filter
          (precedent: "Hide exclusive" renders on roles
          regardless of the other controls). hideList types get
          nothing (no table, nothing to curate) and rollups are
          excluded by the forms proxy. */}
      {filterBarShown && (
        <div className={DUI_CLASS.filters} style={{ marginBottom: '0.75rem', display: 'flex', gap: '0.5rem', alignItems: 'center', flexWrap: 'wrap' }}>
          {hasSearchable && (
            <>
              <input
                type="text"
                placeholder="Search…"
                value={searchTerm}
                onChange={e => handleListSearch(e.target.value)}
                style={{ flex: '0 1 20rem', padding: '0.35rem 0.5rem' }}
                data-dui-control={DUI_CONTROL.search}
              />
              {searchTerm && (
                <button
                  type="button"
                  onClick={() => handleListSearch('')}
                  title="Clear search"
                  style={{ padding: '0.25rem 0.5rem' }}
                  data-dui-control={DUI_CONTROL.clear}
                >
                  ×
                </button>
              )}
              {/* Phase 2: negative search. Placeholder documents the
                  wire truth: filter like/ilike values are raw SQL
                  patterns (% and _ act as wildcards; the operator
                  path has no ESCAPE clause). */}
              <input
                type="text"
                placeholder="Not… (wildcards: % and _)"
                value={notTerm}
                onChange={e => handleListNot(e.target.value)}
                style={{ flex: '0 1 20rem', padding: '0.35rem 0.5rem' }}
                data-dui-control={DUI_CONTROL.search}
              />
              {notTerm && (
                <button
                  type="button"
                  onClick={() => handleListNot('')}
                  title="Clear not-search"
                  style={{ padding: '0.25rem 0.5rem' }}
                  data-dui-control={DUI_CONTROL.clear}
                >
                  ×
                </button>
              )}
            </>
          )}
          {/* Phase 1: hide-exclusive view preference, roles list
              only. Inline with the search box, ahead of the chips —
              chips are data filters the user built; this curates
              the default view. */}
          {type === 'roles' && (
            <label style={{ whiteSpace: 'nowrap' }}>
              <input
                type="checkbox"
                checked={hideExclusive}
                onChange={e => {
                  setHideExclusive(e.target.checked)
                  setCurrentPage(1)
                  setSelectedIds([])
                }}
              />
              {' '}Hide exclusive
            </label>
          )}
          {/* :filter-with :boolean selects — one per declared
              field, labeled with the field's label. Any / Yes / No;
              absence in boolFilters is Any. Same restart contract
              as chips / search / sort: page 1, selection cleared. */}
          {boolFilterFields.map(({ fieldKey, label }) => (
            <label key={fieldKey} style={{ whiteSpace: 'nowrap' }}>
              <select
                value={boolFilters[fieldKey] || 'any'}
                onChange={e => {
                  const v = e.target.value
                  setBoolFilters(prev => {
                    const next = { ...prev }
                    if (v === 'yes' || v === 'no') {
                      next[fieldKey] = v
                    } else {
                      delete next[fieldKey]
                    }
                    return next
                  })
                  setCurrentPage(1)
                  setSelectedIds([])
                }}
              >
                <option value="any">{label}: Any</option>
                <option value="yes">{label}: Yes</option>
                <option value="no">{label}: No</option>
              </select>
            </label>
          ))}
          {/* :filter-with :date controls — one compact icon per
              declared timestamp field. The active range is a separate
              removable chip below; the panel itself has no footer. */}
          {dateFilterFields.map(({ fieldKey, label }) => (
            <DateRangePicker
              key={fieldKey}
              label={label}
              value={dateFilters[fieldKey] ?? null}
              open={datePickerOpen === fieldKey}
              onOpenChange={o => {
                setDatePickerOpen(o ? fieldKey : null)
                if (o) {
                  setChipPickerOpen(null)
                  setColumnsPickerOpen(false)
                  setSaveViewOpen(false)
                }
              }}
              onApply={next => applyDateFilter(fieldKey, next)}
            />
          ))}
          {/* Searchable chip pickers, both families: one per
              chip-eligible field, in form order. Lets the user
              name a chip value that is not on the current page; the
              palette is the same allowed-values the edit-form
              CheckboxList / SearchSelect uses. Button hidden on an
              empty palette (nothing to pick — decision 4 does not
              rescue it; allowed-values rides the /api/list
              response and is stable across pages). A URL-carried
              selection against an empty palette still filters —
              the active-chip row below never consults the
              palette. */}
          {Object.keys(chipFieldMeta).map(f => {
            const opts =
              data.result['allowed-values']?.[f] || []
            if (opts.length === 0) return null
            return (
              <ChipPicker
                key={f}
                label={chipFieldMeta[f].label}
                options={opts}
                selected={listFilters[f] || []}
                open={chipPickerOpen === f}
                onOpenChange={o => {
                  setChipPickerOpen(o ? f : null)
                  // One popover at a time: a chip picker
                  // opening closes the Columns popover and the
                  // Save view popover (both reciprocate).
                  if (o) {
                    setDatePickerOpen(null)
                    setColumnsPickerOpen(false)
                    setSaveViewOpen(false)
                  }
                }}
                onToggle={v => toggleChipFilter(f, v)}
              />
            )
          })}
          {/* Columns control (column visibility): after the
              chip pickers, before the scope chip — near the
              filters, per the item's own wording. Self-gates
              on the same conjunction as the bar's disjunct:
              forms-bearing list type (rollup proxy), a table
              to curate, and at least one column. Opening it
              closes any chip picker (the mutual-exclusion
              contract, the picker's onOpenChange above).
              Hiding every column is allowed — the control
              itself is the way back, and the row click (view
              form) is not a column, never governed by the
              selector. */}
          {supportsColumns && !hideList
            && listFields.length > 0 && (
            <ColumnsPicker
              fields={columnOptions}
              hidden={hiddenColumns}
              showDeleteEntry={anyDeletable}
              deleteColumnShown={deleteColumnShown}
              open={columnsPickerOpen}
              onOpenChange={o => {
                setColumnsPickerOpen(o)
                // One popover at a time: Columns opening
                // closes any open chip picker and the Save view
                // popover (both reciprocate).
                if (o) {
                  setDatePickerOpen(null)
                  setChipPickerOpen(null)
                  setSaveViewOpen(false)
                }
              }}
              onToggleField={toggleHiddenColumn}
              onToggleDeleteColumn={toggleDeleteColumn}
              onShowAll={showAllColumns}
            />
          )}
          {/* Post-scope chip (plan 04): a sibling of the active
              chip spans with its own × — never an entry in
              listFilters. "Post: <title> ×" when resolved,
              "Post ×" while unresolved or after a failed
              lookup; never the uuid. */}
          {scope.kind === 'valid' && (
            <ScopeChip title={scopeTitle} onClear={clearScope} />
          )}
          {/* One removable chip per active, declared date range. An
              undeclared URL entry deliberately has no chip; Clear filters
              still removes it from the canonical state. */}
          {dateFilterFields.map(({ fieldKey, label }) => {
            const state = dateFilters[fieldKey]
            if (!state) return null
            const text = dateRangeChipText(state)
            return (
              <button
                key={`date:${fieldKey}`}
                type="button"
                className="chip chip-active"
                title={`Remove date filter: ${label}`}
                onClick={() => clearDateFilter(fieldKey)}
              >
                {label}: {text}
                <span className="chip-x" aria-hidden="true">×</span>
              </button>
            )
          })}
          {/* Active chip filters, filter region (chip-to-record):
              the whole chip is one button that removes the
              filter — removal lives only here, so a body click
              anywhere on the chip clears it (the × is a glyph,
              not a nested button). */}
          {Object.entries(listFilters)
            .filter(([, values]) => values.length > 0)
            .map(([fieldKey, values]) => {
              const label = chipFieldMeta[fieldKey]
                ? `${chipFieldMeta[fieldKey].label}: ` : ''
              return values.map(v => (
                <button
                  key={`${fieldKey}:${v}`}
                  type="button"
                  className="chip chip-active"
                  title={`Remove filter: ${label}${v}`}
                  onClick={() => toggleChipFilter(fieldKey, v)}
                >
                  {label}{v}
                  <span
                    className="chip-x"
                    aria-hidden="true">×</span>
                </button>
              ))
            })}
          {anyFilterActive && (
            <button
              type="button"
              onClick={() => {
                // Clear filters (plan 04): clears chips, bools,
                // AND the scope; restores the authored boolean
                // defaults; preserves q / notq; resets page and
                // selection; synchronously invalidates old list
                // work and marks the user push (both additions
                // in plan 04 — the old handler relied on the
                // dep-driven refetch and the writer's no-mark
                // push default). When it clears a scope it also
                // clears the old envelope — no stale scoped
                // rows under the pending unscoped refetch.
                const hadScope = scope.kind !== 'none'
                ++listSeq.current
                if (hadScope) {
                  setScope(SCOPE_NONE)
                  setData(null)
                }
                pendingUrlCause.current = 'push'
                setListFilters({})
                // Restore the authored initial view, not bare Any
                // (with no defaults on the type this is {}, the
                // previous behavior).
                setBoolFilters(boolDefaults)
                setDateFilters({})
                setCurrentPage(1)
                setSelectedIds([])
              }}
              style={{ padding: '0.25rem 0.5rem' }}
              data-dui-control={DUI_CONTROL.clear}
            >
              Clear filters
            </button>
          )}
          {/* Save view renders whenever the bar does for signed-in
              users — the bare list is a savable cut
              too (on a type with an authored boolean default, "Any"
              can be exactly the cut to keep beside it). */}
          {viewsEnabled && (
            <SaveViewControl
              views={typeViews}
              open={saveViewOpen}
              onOpenChange={o => {
                setSaveViewOpen(o)
                // One popover at a time: Save view opening
                // closes any chip picker and the Columns popover
                // (both reciprocate).
                if (o) {
                  setDatePickerOpen(null)
                  setChipPickerOpen(null)
                  setColumnsPickerOpen(false)
                }
              }}
              onSave={saveView}
            />
          )}
          {!hideList && reloadList}
        </div>
      )}

      {/* Failed-target surface (step 18): recordError implies
          editRecord == null (every error path clears the loaded
          form, and every new open / Add clears the error), so
          the box and a real form never coexist — it mounts here,
          alone, above where the form would sit. On hide-list
          types the list below is hidden (hideList reads the
          requested form), making this the page's only content. */}
      {recordError != null && editRecord == null && (
        <RecordErrorBox
          message={recordError.message}
          onRetry={retryRecord}
          onDismiss={dismissRecordError}
        />
      )}

      {/* No native submission, ever: every button here is
          type="button" and every write goes through apiFetch.
          Without this the browser's implicit submission applies
          (HTML 4.10.22.2): a form with no submit button and at
          most one single-line text input submits when Enter is
          pressed in it — a GET navigation off the page that drops
          an unsaved edit. The permissions, secrets and saved-views
          edit forms always qualify, and todos, tags and roles do
          whenever no list field reaches its 10-option search box.
          Cancel the event: Enter stays inert, as it already is on a
          form with two or more single-line inputs. The guard rides
          the shared element, so the Add form keeps the same
          protection. */}
      {(showAddForm || isEditMode) && (
        <form
          ref={editFormRef}
          onSubmit={e => e.preventDefault()}
          data-dui-form={openFieldForm}
          className={(() => {
            // Label gutter: render it iff at least one field on
            // the OPEN form draws a label in this mode. Skipped
            // widgets (view mode skips password / file / button /
            // hidden; edit mode skips hidden) never keep the
            // gutter alive, and a label hidden on this form never
            // does either — read through labelHidden on
            // openFieldForm, the form actually on screen (the Add
            // form during Add, never the update-form openFormName
            // names then), the same predicate and form every row
            // below renders with. :settings' (:fields t) view form
            // is the live case (its only labeled fields are
            // password/button widgets that never draw there).
            // Computed once from the open form's field set, never
            // per row. View mode also counts a :heading field among
            // the skipped: it renders there, but bare — outside any
            // FieldRow, as the page body's rule has it — so it draws
            // no label and never keeps the gutter alive; a View form
            // of one heading and otherwise hidden labels drops the
            // empty gutter. Add and Edit are unchanged: there the
            // heading is a labeled textbox row and counts as today.
            const skippedInMode = isViewMode
              ? new Set(['password-new', 'password-read',
                         'file', 'button', 'hidden', 'heading'])
              : new Set(['hidden'])
            const formMeta = data.result[openFieldForm] || {}
            const anyLabelShown = formFieldKeys(formMeta).some(f =>
              !labelHidden(formMeta[f], openFieldForm)
              && !skippedInMode.has(formMeta[f]['widget']))
            // .dui-form (every Add / Edit / View form) and
            // .dui-record (the View form alone) are the contract's
            // hooks (docs/styling.md); the gutter class is the one
            // computed here.
            return [DUI_CLASS.form,
                    isViewMode ? DUI_CLASS.record : '',
                    anyLabelShown ? '' : 'form-no-labels']
              .filter(Boolean).join(' ')
          })()}
          style={{ marginTop: '1rem', marginLeft: '1.5rem' }}
        >
          <h3 className={DUI_CLASS.formTitle}>{isViewMode ? 'View' : isEditMode ? 'Edit' : 'Add'} {data.result['type-key']}</h3>

          {/* Button row, shared by the Add / Edit / View forms. In
              view mode only it is a flex row: Edit and Close keep
              their cluster at the left, and the copy-link button
              (Public Link / Link; formerly Best Link) — last in the
              DOM, so tab order still follows visual order — sits
              flush against the right edge (margin-left: auto is zero
              on a plain block row). Centered cross-axis, so a link
              button that wraps on a narrow screen never stretches
              Edit and Close to its height. The Add and Edit rows
              keep their inline layout. */}
                    <div
            className={DUI_CLASS.formActions}
            style={isViewMode
              ? { marginBottom: '1rem', display: 'flex',
                  alignItems: 'center' }
              : { marginBottom: '1rem' }}
          >
            {!isViewMode && (
              <button type="button" onClick={submitForm}
                data-dui-control={isEditMode ? DUI_CONTROL.update
                  : DUI_CONTROL.submit}>
                {isEditMode ? 'Update' : 'Submit'}
              </button>
            )}
            {isViewMode && editRecord?.update === true && (
              <button
                type="button"
                onClick={() => {
                  // View → Edit: a direct user open of the
                  // already-loaded record (URL-facing, same
                  // target, mode change).
                  pendingUrlCause.current = 'push'
                  openEditForm(editRecord, false,
                    { url: true })
                }}
                data-dui-control={DUI_CONTROL.edit}
              >
                Edit
              </button>
            )}
            <button
              type="button" onClick={handleCancel}
              style={{ marginLeft: '0.5rem' }}
              data-dui-control={isViewMode ? DUI_CONTROL.close
                : DUI_CONTROL.cancel}
            >
              {isViewMode ? 'Close' : 'Cancel'}
            </button>
            {isViewMode && (
              <button
                type="button"
                onClick={copyBestLink}
                className={DUI_CLASS.publicLink}
                data-dui-control={DUI_CONTROL.publicLink}
                title={hasPublicUrl(editRecord?.['public-url'])
                  ? "Copies this record's public page URL"
                    + ' (readable without signing in).'
                  : "Copies this record's link in the app. Opening it"
                    + ' requires access to the app. Unlike the address'
                    + ' bar, it carries no filters.'}
                style={{ marginLeft: 'auto' }}
              >
                <LinkIcon />{linkLabel(editRecord?.['public-url'])}
                {copyState === 'copied'
                  ? ' — Copied'
                  : copyState === 'failed'
                    ? ' — Copy failed' : ''}
              </button>
            )}
          </div>

          {(formFieldKeys(data.result[openFieldForm] || {})).map(f => {
            const fieldMeta = (data.result[openFieldForm] || {})[f]
            const allowed = data.result['allowed-values']?.[f] || []
            // View mode renders every field read-only; password,
            // file, and button fields are skipped first — nothing
            // about them is displayable (a view-mode status
            // companion renders through its own read-only
            // branch).
            if (isViewMode) {
              const w = fieldMeta['widget'] || ''
              if (w === 'password-new' || w === 'password-read'
                  || w === 'file' || w === 'button'
                  || w === 'hidden') {
                return null
              }
              // A heading field renders bare — no FieldRow, the page
              // body's rule: FieldRow always emits both columns, the
              // .field-label gutter survives a hidden label (it only
              // blanks the label text), and an <h2> inside the value
              // column would be the property sheet with a bigger
              // font. The same ctx the row below passes, plus
              // headingStyle — the heading slot's lifted style, so
              // the record's headline takes the publisher's override
              // exactly as a page's headline does.
              if (w === 'heading') {
                return (
                  <Fragment key={f}>
                    {renderReadOnlyField(fieldMeta, formValues[f], {
                      fieldKey: f,
                      record: formValues,
                      viewTypeList: viewTypeNames,
                      isViewForm: true,
                      open: openPermalink,
                      chipMeta: chipFieldMeta,
                      headingStyle,
                      privateSite
                    })}
                  </Fragment>
                )
              }
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  {renderReadOnlyField(
                    fieldMeta, formValues[f],
                    {
                      fieldKey: f,
                      record: formValues,
                      viewTypeList: viewTypeNames,
                      isViewForm: true,
                      open: openPermalink,
                      chipMeta: chipFieldMeta,
                      privateSite
                    }
                  )}
                </FieldRow>
              )
            }
            const isCheckboxList = fieldMeta['widget'] === 'checkbox-list'
            const isCheckbox = fieldMeta['widget'] === 'checkbox'

            if (isCheckboxList) {
              const selected = formValues[f] || []
              // Safety net: the backend palette already excludes the
              // viewer's own exclusive role (auto-injected at write
              // time).
              const isRolesField = f === 'roles'
              const myExclusive = `${loggedInUser}:exclusive`
              const options = isRolesField
                ? allowed.filter((r: string) => r !== myExclusive)
                : allowed

              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <CheckboxList
                    options={options}
                    selected={selected}
                    onToggle={(val, checked) => {
                      const next = checked
                        ? [...selected, val]
                        : selected.filter((v: string) => v !== val)
                      setFormValues({ ...formValues, [f]: next })
                    }}
                  />
                </FieldRow>
              )
            }

            if (isCheckbox) {
              // Label moves to the left column like every other
              // field; the value column holds the bare checkbox
              // (the old inline "☑ Label" put this field's label
              // in a different place than every other widget's).
              // Strict: a NULL boolean (null, or [] from an older
              // backend) is unchecked, matching the list cell and
              // View mode.
              const checked = formValues[f] === true
                || formValues[f] === 'true'
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <input
                    type="checkbox"
                    checked={checked}
                    onChange={e => setFormValues({ ...formValues, [f]: e.target.checked })}
                  />
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'select') {
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <select
                    value={typeof formValues[f] === 'string'
                      || typeof formValues[f] === 'number'
                      ? String(formValues[f]) : ''}
                    onChange={e =>
                      setFormValues({ ...formValues, [f]: e.target.value })
                    }
                  >
                    <option value="" disabled>Select...</option>
                    {allowed.map((val: string) => (
                      <option key={val} value={val}>{val}</option>
                    ))}
                  </select>
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'search-select') {
              // Searchable single-select over the same
              // allowed-values palette :select consumes. ✕ (clear
              // to null) only on a nullable field — fe-fields
              // emits :not-null as a JSON boolean; absent means
              // clearable (older payloads / synthesized fields).
              // The branch is load-bearing for the clear path:
              // renderFormField's onChange is (v: string) => void,
              // so null must go through here, not the fallback.
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <SearchSelect
                    options={allowed}
                    value={formValues[f] ?? null}
                    clearable={fieldMeta['not-null'] !== true}
                    onChange={v =>
                      setFormValues({ ...formValues, [f]: v })
                    }
                  />
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'file') {
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <input
                    type="file"
                    onChange={e => {
                      const file = e.target.files?.[0] || null
                      setFormValues({ ...formValues, [f]: file })
                    }}
                  />
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'file-path'
                || (fieldMeta['widget'] === 'image'
                    && fieldMeta.path === true)) {
              // Folder select + editable filename (plus thumbnail for
              // :widget :image on a :path t leaf field). Lives beside
              // the file branch (not inside renderFormField): the
              // suggested filename and live preview file come from the
              // sibling :widget :file field's File object, which only
              // this form map can see. At most one file field exists
              // today (submitForm's find makes the same assumption).
              const activeFormDef = data.result[openFieldForm] || {}
              const { file: siblingFile, suggested } =
                findSiblingFile(activeFormDef, formValues)
              const picker = (
                <FilePath
                  directoryType={
                    fieldMeta['directory-type'] || ''}
                  value={
                    typeof formValues[f] === 'string'
                      ? formValues[f] : ''}
                  onChange={v =>
                    setFormValues(prev => ({ ...prev, [f]: v }))
                  }
                  suggestedName={suggested}
                />
              )
              if (fieldMeta['widget'] === 'image') {
                const storedPath = typeof editRecord?.[f] === 'string'
                  ? editRecord[f] : ''
                const thumb = siblingFile
                  ? <LocalFileThumb file={siblingFile} size={60} />
                  : (isEditMode && storedPath)
                    ? (
                      <ImagePreview
                        type={fieldMeta.table || ''}
                        path={storedPath}
                        captions={fieldCaptions(
                          editRecord, fieldMeta, f)}
                      />
                    )
                    : null
                return (
                  <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                    <div style={{
                      display: 'inline-flex', alignItems: 'center',
                      gap: '0.75rem', flexWrap: 'wrap', maxWidth: '100%'
                    }}>
                      {picker}
                      {thumb}
                    </div>
                  </FieldRow>
                )
              }
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  {picker}
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'password-new') {
              // Same [] normalization as the submit gate: an
              // untouched edit-form password arrives as [] (JSON
              // nil) and must read as blank, not as a mismatch.
              const pw = typeof formValues[f] === 'string'
                ? formValues[f] : ''
              const confirm = passwordConfirm[f] || ''
              const touched =
                pw !== '' || confirm !== ''
              const mismatched =
                touched && pw !== confirm
              const matchHint = !touched ? '' : mismatched
                ? ' — entries do not match'
                : ' — entries match'
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <input
                    type="password"
                    autoComplete="new-password"
                    placeholder={isEditMode
                      ? 'Leave blank to keep current password'
                      : ''}
                    value={pw}
                    onChange={e =>
                      setFormValues({ ...formValues, [f]: e.target.value })
                    }
                  /><br />
                  <input
                    type="password"
                    autoComplete="new-password"
                    placeholder="Confirm password"
                    style={{
                      marginTop: '0.25rem',
                      ...(touched
                        ? { borderColor: mismatched
                            ? 'var(--error, red)'
                            : 'var(--success, green)' }
                        : {})
                    }}
                    value={confirm}
                    onChange={e =>
                      setPasswordConfirm({
                        ...passwordConfirm, [f]: e.target.value
                      })
                    }
                  />
                  <span style={{
                    marginLeft: '0.5rem',
                    fontSize: '0.85em',
                    color: mismatched
                      ? 'var(--error, red)'
                      : 'var(--muted, gray)'
                  }}>
                    {matchHint}
                  </span>
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'password-read') {
              // Collect an existing secret (e.g. settings
              // Current Password for :change-password): one
              // masked box, no confirm, no blank-keeps placeholder,
              // autoComplete="current-password" so browsers offer
              // saved credentials, not generation.
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <input
                    type="password"
                    autoComplete="current-password"
                    value={typeof formValues[f] === 'string'
                      ? formValues[f] : ''}
                    onChange={e =>
                      setFormValues({ ...formValues, [f]: e.target.value })
                    }
                  />
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'hidden') {
              return null
            }

            if (fieldMeta['read-only'] === true) {
              // Edit/Add read-only fields stay plain: the ctx
              // carries the record for captions only — the link
              // branch stays shut because isViewForm is false and
              // open is null (the page body's existing spelling).
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  {renderReadOnlyField(
                    fieldMeta, formValues[f],
                    { fieldKey: f, record: formValues,
                      viewTypeList: [], isViewForm: false,
                      open: null })}
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'textarea'
                || fieldMeta['widget'] === 'markdown') {
              // markdown edits through the same plain textarea —
              // no preview pane, no editor (View mode is the
              // reading surface).
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <textarea
                    value={formValues[f] || ''}
                    onChange={e =>
                      setFormValues({ ...formValues, [f]: e.target.value })
                    }
                    rows={8}
                    style={{ width: '100%', resize: 'vertical' }}
                  />
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'code') {
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <textarea
                    value={formValues[f] || ''}
                    onChange={e =>
                      setFormValues({ ...formValues, [f]: e.target.value })
                    }
                    rows={12}
                    style={{
                      width: '100%',
                      resize: 'vertical',
                      fontFamily: 'monospace',
                      fontSize: '0.95em'
                    }}
                  />
                </FieldRow>
              )
            }

            if (fieldMeta['widget'] === 'button') {
              const statusKey = `${f}-status`
              const statusVal = editRecord?.[statusKey] || ''
              const isRunning = statusVal.startsWith('running')
              const isPending = pendingActions.has(f)
              // State gate (:enabled-when): the shared evaluator
              // against the open record; disabled is UX, the
              // backend rejects independently.
              const isGatedOff = !evalEnabledWhen(
                fieldMeta['enabled-when'], editRecord)
              return (
                <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                  <button
                    type="button"
                    disabled={isRunning || isPending || isGatedOff}
                    onClick={() => handleAction(f)}
                  >
                    {isPending ? 'Working...' : fieldMeta.label}
                  </button>
                  {isRunning && (
                    <span style={{
                      marginLeft: '0.5rem',
                      fontSize: '0.85em',
                      display: 'inline-flex',
                      alignItems: 'center',
                      gap: '0.4rem',
                      color: 'var(--muted)'
                    }}>
                      <span className="du-spinner" />
                      {elapsed !== null && (
                        <span>{elapsed}s</span>
                      )}
                      {statusVal !== 'running' && (
                        <span>({statusVal})</span>
                      )}
                    </span>
                  )}
                  {!isRunning && statusVal && (
                    <span style={{
                      marginLeft: '0.5rem',
                      fontSize: '0.85em',
                      color: statusVal === 'complete'
                        ? 'var(--success, green)'
                        : statusVal.startsWith('failed')
                          ? 'var(--error)'
                          : 'var(--muted)'
                    }}>
                      {statusVal}
                    </span>
                  )}
                </FieldRow>
              )
            }

            return (
              <FieldRow key={f} fieldKey={f} field={fieldMeta} form={openFieldForm}>
                {renderFormField(fieldMeta, formValues[f], v =>
                  setFormValues({ ...formValues, [f]: v })
                )}
              </FieldRow>
            )
          })}

          {!isViewMode && (
            <>
              <button type="button" onClick={submitForm}>
                {isEditMode ? 'Update' : 'Submit'}
              </button>
              <button type="button" onClick={handleCancel} style={{ marginLeft: '0.5rem' }}>
                Cancel
              </button>
            </>
          )}
          {isViewMode && (
            <button type="button" onClick={handleCancel}>
              Close
            </button>
          )}
        </form>
      )}

      {/* Embedded child region (plan 03): under the parent's
          view form, outside every !hideList block (the flag
          suppresses the parent table, not the region). Keyed by
          the full region identity — parent id + normalized
          spec — so a parent or spec change unmounts the old
          instance and mounts a fresh one (page, expansion,
          Reply, request sequence, error state reset by
          construction). No footer link here: the scoped-tab
          hop is item 4. */}
      {isViewMode && childSpec != null
        && typeof editRecord?.id === 'string'
        && editRecord.id !== '' && (
        <Region
          key={[childSpec.type, childSpec.via,
               childSpec.sort.join(':'),
               editRecord.id].join('|')}
          spec={childSpec}
          parentId={editRecord.id}
          hopsAllowed={regionHopsAllowed(childSpec.type, viewTypeNames)}
          onShowAll={onShowAll}
        />
      )}

      {/* Multi-delete status: an unmissable progress line while
          the batch runs (the button label is easy to miss — real
          report: "I had to wait a long time wondering if the
          delete was working"), and a brief explicit tally when it
          finishes, so the run never ends in silence. Rendered only
          in the main list view; region tables don't multi-delete. */}
      {(deleting != null || deleteSummary != null) && !hideList && (
        <div
          role="status"
          style={{
            margin: '0.75rem 0 0 1.5rem',
            display: 'flex',
            alignItems: 'center',
            gap: '0.75rem',
            color: deleteSummary != null && deleteSummary.failed > 0
              ? 'var(--error)' : 'var(--muted)'
          }}
        >
          {deleting != null ? (
            <>
              <progress value={deleting.done} max={deleting.total} />
              <span>
                Deleting rows… {deleting.done} of {deleting.total}
              </span>
            </>
          ) : deleteSummary != null && (
            <span>
              Deleted {deleteSummary.ok} of {deleteSummary.total}
              {' rows'}
              {deleteSummary.failed > 0
                ? ` — ${deleteSummary.failed} failed` : ''}
            </span>
          )}
        </div>
      )}

      {!hideList && (
      <table className={DUI_CLASS.list} data-dui-form={DUI_FORM.list}>
        <thead>
          <tr>
            {anyDeletable && deleteColumnShown && (
              <th style={{ width: '42px', textAlign: 'center', color: 'var(--error-bright)' }}>✕</th>
            )}
            {visibleFields.map(f => {
              const field = data.result['list-form']![f]
              if (field.sortable === true) {
                const isActive = sortField === f
                const indicator = isActive
                  ? (sortDir === 'asc' ? ' ▲' : ' ▼')
                  : ''
                return (
                  <th
                    key={f}
                    data-dui-field={f}
                    data-dui-widget={field['widget'] || ''}
                    data-dui-control={DUI_CONTROL.sort}
                    data-dui-sort={isActive
                      ? (sortDir === 'asc' ? DUI_SORT.asc : DUI_SORT.desc)
                      : undefined}
                    aria-sort={isActive
                      ? (sortDir === 'asc' ? 'ascending' : 'descending')
                      : undefined}
                    onClick={() => {
                      // Any sort change (field or direction) restarts
                      // the result set, so drop back to page 1 and
                      // clear the row selection.
                      setCurrentPage(1)
                      setSelectedIds([])
                      if (isActive) {
                        if (defaultSortRef.current === f) {
                          // The ranking default column only toggles
                          // desc <-> asc; clearing would re-echo the
                          // same default, so the third (unsorted)
                          // state is a no-op that would stick the
                          // board on desc.
                          setSortDir(sortDir === 'asc' ? 'desc' : 'asc')
                        } else if (sortDir === 'asc') {
                          setSortDir('desc')
                        } else {
                          setSortField(null)
                          setSortDir('asc')
                        }
                      } else {
                        setSortField(f)
                        setSortDir('asc')
                      }
                    }}
                    style={{
                      cursor: 'pointer',
                      userSelect: 'none',
                    }}
                  >
                    {field.label}{indicator}
                  </th>
                )
              }
              return <th key={f} data-dui-field={f}
                data-dui-widget={field['widget'] || ''}>{field.label}</th>
            })}
          </tr>
        </thead>
        <tbody>
          {records.map((rec, idx) => (
            <tr
              key={idx}
              data-dui-form={DUI_FORM.list}
              className={hasViewForm
                ? 'row-clickable' : undefined}
              tabIndex={hasViewForm ? 0 : undefined}
              role={hasViewForm ? 'button' : undefined}
              aria-label={hasViewForm
                ? `Open ${type} record ${rec.id}` : undefined}
              onClick={hasViewForm
                ? e => handleRowClick(e, rec) : undefined}
              onKeyDown={hasViewForm
                ? e => handleRowKeyDown(e, rec) : undefined}
            >
              {anyDeletable && deleteColumnShown && (
                <td style={{ textAlign: 'center' }}>
                  {(rec as RecordCaps).delete === true && (
                    <input
                      className="row-select"
                      type="checkbox"
                      checked={selectedIds.includes(rec.id)}
                      onChange={() => toggleSelect(rec.id)}
                    />
                  )}
                </td>
              )}
              {visibleFields.map(f => {
                const field = data.result['list-form']![f]
                // Global one-line rule: text cells clamp to one
                // line with an ellipsis; the full value rides
                // along as the hover tooltip. Media, link actions
                // and chip cells (M2M arrays, reference scalars)
                // keep their own layout (chips wrap).
                const widget = field['widget'] || ''
                const isMedia =
                  widget === 'image' || widget === 'image-list'
                // Chip membership is the shared chipFieldMeta
                // rule (the picker's own), tested as an own
                // property — the object literal's prototype
                // would otherwise hand a non-chip field named
                // constructor / toString inherited metadata
                // through `in`. Membership gates the render
                // branches below; the clamp follows what
                // actually renders (per-family guards: M2M
                // needs an array — an empty array renders the
                // empty chip-cell span, as today; reference
                // needs a non-empty string — NULL FKs arrive
                // as the [] nil encoding and fall through,
                // clamped). A future chip family without its
                // own branch here renders via renderCellValue,
                // clamped — safe.
                const meta =
                  Object.prototype.hasOwnProperty.call(
                    chipFieldMeta, f)
                  ? chipFieldMeta[f] : undefined
                // Reference scalar chip value, computed in the
                // component body (JSX children cannot hold a
                // bare IIFE — only expressions in {}).
                const refVal = meta && !meta.m2m
                  && typeof rec[f] === 'string' && rec[f] !== ''
                    ? rec[f] : null
                // M2M chip navigation target (chip-to-record):
                // the epoch-keyed lookup id for this value —
                // {type, id} when the /api/value-id lookup has
                // landed with a hit, null while pending,
                // missed, or absent (no wire record-lookup
                // facts — a bare :list field filters but never
                // navigates). Computed in the component body
                // like refVal, same reason.
                const m2mNav = (
                  m: { lookup?:
                        { type: string, field: string } }
                    | undefined,
                  v: string
                ): { type: string, id: string } | null => {
                  if (!m || !m.lookup) return null
                  const id = chipNavIds[lookupKey(
                    sessionEpochRef.current, m.lookup.type,
                    m.lookup.field, v)]
                  return typeof id === 'string' && id !== ''
                    ? { type: m.lookup.type, id } : null
                }
                // Reference chip active flag, hoisted for the
                // CellChip props (nav is gated on it — an
                // unhighlighted chip always filters).
                const refActive = refVal !== null
                  && (listFilters[f] || []).includes(refVal)
                // Clamp exemption couples to the render
                // branches, not membership alone.
                const chipRendered =
                  (meta && meta.m2m
                    && Array.isArray(rec[f])) || refVal !== null
                const clamp = !(isMedia || chipRendered || widget === 'link')
                const cellStyle: React.CSSProperties | undefined =
                  clamp ? {
                    maxWidth: '22rem',
                    overflow: 'hidden',
                    textOverflow: 'ellipsis',
                    whiteSpace: 'nowrap'
                  } : undefined
                const tip =
                  clamp ? cellText(rec[f], field) : ''
                // The copy control's target (item "Copy file URL
                // (H)"): the :path t marker — the same one the
                // folder picker and the region file payload read —
                // names a file-path field; publicFileUrl's
                // directory guard keeps directory rows
                // control-less (the route 404s them). NULL for
                // every other field: no control, the clamp stays
                // as today. When the wrapper renders, the four raw
                // clamp properties come off the <td> (the wrapper
                // carries the 22rem cap itself, under the tables'
                // table-layout: auto).
                const url = field.path === true
                  ? publicFileUrl(field.table, rec[f]) : null
                return (
                  <td
                    key={f}
                    data-dui-field={f}
                    data-dui-widget={widget}
                    style={url !== null ? undefined : cellStyle}
                    title={tip || undefined}
                  >
                    {meta && meta.m2m && Array.isArray(rec[f])
                      ? (
                        <span className="chip-cell">
                          {(rec[f] as string[])
                            .slice(0, CELL_CHIP_LIMIT).map(v => {
                            const active =
                              (listFilters[f] || []).includes(v)
                            return (
                              <CellChip
                                key={v}
                                value={String(v)}
                                label={field.timestamp === true
                                  ? formatTimestamp(
                                      v, getTimestampFormat())
                                  : undefined}
                                active={active}
                                nav={active
                                  ? m2mNav(meta, String(v))
                                  : null}
                                onFilter={() =>
                                  toggleChipFilter(f, String(v))}
                                onOpen={openPermalink}
                                clickGuard={chipClickGuard(
                                  f, String(v))}
                              />
                            )
                          })}
                          {(rec[f] as string[]).length
                            > CELL_CHIP_LIMIT && (
                            <span className="chip-more">
                              +{(rec[f] as string[]).length
                                - CELL_CHIP_LIMIT} more
                            </span>
                          )}
                        </span>
                      )
                      : meta && !meta.m2m && refVal !== null
                      ? (
                        <span className="chip-cell">
                          <CellChip
                            value={refVal}
                            label={field.timestamp === true
                              ? formatTimestamp(
                                  refVal, getTimestampFormat())
                              : undefined}
                            active={refActive}
                            nav={refActive
                              ? refNavTarget(meta.target,
                                  rec[`${f}-id`], refVal,
                                  viewTypeNames)
                              : null}
                            onFilter={() =>
                              toggleChipFilter(f, refVal)}
                            onOpen={openPermalink}
                            clickGuard={chipClickGuard(
                              f, refVal)}
                          />
                        </span>
                      )
                      : url !== null
                      ? (
                        <PathCellContent url={url}>
                          {renderCellValue(
                            rec[f], field,
                            fieldCaptions(rec, field, f))}
                        </PathCellContent>
                      )
                      : renderCellValue(
                          rec[f], field,
                          fieldCaptions(rec, field, f))}
                  </td>
                )
              })}
            </tr>
          ))}
        </tbody>
      </table>
      )}

      {!hideList && (
      <div className={`list-footer ${DUI_CLASS.listFooter}`}>
        {totalPages > 1 && (
          <div className="pagination">
            <button
              onClick={() => setCurrentPage(1)}
              disabled={currentPage === 1}
              data-dui-control={DUI_CONTROL.previous}
            >
              « First
            </button>
            <button
              onClick={() => setCurrentPage(p => p - 1)}
              disabled={currentPage === 1}
              data-dui-control={DUI_CONTROL.previous}
            >
              ‹ Prev
            </button>
            <span>Page {currentPage} of {totalPages}</span>
            <button
              onClick={() => setCurrentPage(p => p + 1)}
              disabled={currentPage === totalPages}
              data-dui-control={DUI_CONTROL.next}
            >
              Next ›
            </button>
            <button
              onClick={() => setCurrentPage(totalPages)}
              disabled={currentPage === totalPages}
              data-dui-control={DUI_CONTROL.next}
            >
              Last »
            </button>
          </div>
        )}
        <span className="record-count">
          {/* goneIds subtraction keeps the count in step with the
              rows already removed mid-run (selection is
              current-page only, so every gone id counts against
              this total); the post-run refetch lands the durable
              number. */}
          {Math.max(0, totalRecords - goneIds.size)} records
        </span>
      </div>
      )}
      </main>
      <AppFooter footer={footer} privateSite={privateSite} />
    </div>
  )
}

export default App
