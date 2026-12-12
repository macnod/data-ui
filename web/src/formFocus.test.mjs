// Dependency-free formFocus.ts tests — same transpile + data-URL
// import pattern as fileKind.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:form-focus
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'formFocus.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { takesTyping, firstTextFieldControl } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

const text = (name, extra = {}) =>
  ({ tagName: 'INPUT', type: 'text', name, ...extra })
const password = (name, extra = {}) =>
  ({ tagName: 'INPUT', type: 'password', name, ...extra })
const search = (name, extra = {}) =>
  ({ tagName: 'INPUT', type: 'search', name, ...extra })
const textarea = (name, extra = {}) =>
  ({ tagName: 'TEXTAREA', name, ...extra })
const select = (name, extra = {}) =>
  ({ tagName: 'SELECT', type: 'select-one', name, ...extra })
const checkbox = (name, extra = {}) =>
  ({ tagName: 'INPUT', type: 'checkbox', name, ...extra })
const radio = (name, extra = {}) =>
  ({ tagName: 'INPUT', type: 'radio', name, ...extra })
const file = (name, extra = {}) =>
  ({ tagName: 'INPUT', type: 'file', name, ...extra })
const hidden = (name, extra = {}) =>
  ({ tagName: 'INPUT', type: 'hidden', name, ...extra })

// ---- takesTyping ----

ok('a text input takes typing', () => {
  assert.equal(takesTyping(text('todo')), true)
})

ok('password, search, url, tel and email inputs take typing', () => {
  for (const t of ['password', 'search', 'url', 'tel', 'email']) {
    assert.equal(
      takesTyping({ tagName: 'INPUT', type: t }), true)
  }
})

ok('a textarea takes typing', () => {
  assert.equal(takesTyping(textarea('body')), true)
})

ok('an input with no stated type is a text input', () => {
  assert.equal(takesTyping({ tagName: 'INPUT' }), true)
})

ok('a select takes no typing', () => {
  assert.equal(takesTyping(select('slot')), false)
})

ok('checkbox, radio, file and hidden inputs take no typing', () => {
  assert.equal(takesTyping(checkbox('done')), false)
  assert.equal(takesTyping(radio('choice')), false)
  assert.equal(takesTyping(file('upload')), false)
  assert.equal(takesTyping(hidden('token')), false)
})

ok('the date and number pickers take no typing', () => {
  for (const t of ['date', 'datetime-local', 'time', 'number']) {
    assert.equal(
      takesTyping({ tagName: 'INPUT', type: t }), false)
  }
})

ok('anything that is not a control takes no typing', () => {
  assert.equal(takesTyping({ tagName: 'BUTTON' }), false)
  assert.equal(
    takesTyping({ tagName: 'BUTTON', type: 'button' }), false)
  assert.equal(takesTyping({ tagName: 'DIV' }), false)
})

ok('tag and type case do not matter', () => {
  assert.equal(
    takesTyping({ tagName: 'input', type: 'TEXT' }), true)
  assert.equal(
    takesTyping({ tagName: 'Input', type: 'Password' }), true)
  assert.equal(
    takesTyping({ tagName: 'textarea' }), true)
  assert.equal(
    takesTyping({ tagName: 'input', type: 'CHECKBOX' }), false)
  assert.equal(
    takesTyping({ tagName: 'select', type: 'SELECT-ONE' }), false)
})

// ---- firstTextFieldControl ----

ok('todos form: To Do wins (leading read-only fields render no control)',
  () => {
    const todo = text('to-do')
    assert.equal(
      firstTextFieldControl([
        todo, checkbox('done'), checkbox('tag-1'), checkbox('role-1')
      ]),
      todo)
  })

ok('tags form: Tag wins', () => {
  const tag = text('tag')
  assert.equal(
    firstTextFieldControl([tag, checkbox('role-1')]),
    tag)
})

ok('users form: Username wins', () => {
  const username = text('username')
  assert.equal(
    firstTextFieldControl([
      username, password('pw'), password('pw-confirm'),
      checkbox('role-1')
    ]),
    username)
})

ok('leading checkbox is skipped — settings: Dark Mode then Real Name',
  () => {
    const realName = text('real-name')
    assert.equal(
      firstTextFieldControl([
        checkbox('dark-mode'), realName, textarea('bio')
      ]),
      realName)
  })

ok('leading select is skipped — styling: Slot then Value textarea',
  () => {
    const value = textarea('value')
    assert.equal(
      firstTextFieldControl([select('slot'), value]),
      value)
  })

ok('password-new targets its entry box, not the confirm box', () => {
  const entry = password('entry')
  const confirm = password('confirm')
  assert.equal(
    firstTextFieldControl([entry, confirm]),
    entry)
})

ok('password-read box is a text field', () => {
  const secret = password('secret')
  assert.equal(
    firstTextFieldControl([checkbox('active'), secret]),
    secret)
})

ok('file-path targets the filename box, not the folder select', () => {
  const filename = text('filename')
  assert.equal(
    firstTextFieldControl([select('folder'), filename]),
    filename)
})

ok('checkbox-list search box wins when the list shows one', () => {
  const filter = text('tags-search')
  assert.equal(
    firstTextFieldControl([
      checkbox('done'), filter, checkbox('tag-1'), checkbox('tag-2'),
      text('later')
    ]),
    filter)
})

ok('search-select search box wins when the picker shows one', () => {
  const filter = search('owner-search')
  assert.equal(
    firstTextFieldControl([
      filter, radio('owner-1'), radio('owner-2'), text('later')
    ]),
    filter)
})

ok('a picker with no search box contributes nothing', () => {
  const notes = textarea('notes')
  assert.equal(
    firstTextFieldControl([
      checkbox('tag-1'), checkbox('tag-2'),
      radio('owner-1'), radio('owner-2'),
      notes
    ]),
    notes)
})

ok('a file input is skipped', () => {
  const caption = text('caption')
  assert.equal(
    firstTextFieldControl([file('photo'), caption]),
    caption)
})

ok('a disabled text control is skipped for the next enabled one',
  () => {
    const second = text('second')
    assert.equal(
      firstTextFieldControl([
        text('first', { disabled: true }),
        textarea('also-disabled', { disabled: true }),
        second
      ]),
      second)
  })

ok('a lone disabled text control yields null', () => {
  assert.equal(
    firstTextFieldControl([text('only', { disabled: true })]),
    null)
})

ok('no controls yields null', () => {
  assert.equal(firstTextFieldControl([]), null)
})

ok('only non-typing controls yields null', () => {
  assert.equal(
    firstTextFieldControl([
      checkbox('done'), select('slot'), radio('choice'),
      file('upload'), hidden('token')
    ]),
    null)
})

ok('of several text controls the first in the order given wins', () => {
  const first = textarea('summary')
  const second = text('title')
  const third = password('secret')
  assert.equal(
    firstTextFieldControl([first, second, third]),
    first)
})

console.log(`${passed} tests passed`)
