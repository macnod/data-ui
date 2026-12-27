// Dependency-free formRoles.ts tests — same transpile + data-URL
// import pattern as formFocus.test.mjs (this host's Node 22 lacks
// native TS stripping). Run: npm run test:form-roles
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const src = fs.readFileSync(
  path.join(here, 'formRoles.ts'), 'utf8')
const out = ts.transpileModule(src, {
  compilerOptions: {
    module: ts.ModuleKind.ESNext,
    target: ts.ScriptTarget.ES2020
  }
}).outputText
const mod = await import(
  'data:text/javascript;base64,'
  + Buffer.from(out).toString('base64'))
const { PUBLISH_ROLE, seedRoles } = mod

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

// ---- PUBLISH_ROLE ----

ok('the publish role is named public', () => {
  assert.equal(PUBLISH_ROLE, 'public')
})

// ---- seedRoles ----

ok('the backlog list: order kept, public gone', () => {
  assert.deepEqual(
    seedRoles(['backlog-agents', 'contributors', 'public']),
    ['backlog-agents', 'contributors'])
})

ok('a type whose only role publishes seeds nothing', () => {
  assert.deepEqual(seedRoles(['public']), [])
})

ok('a type that does not declare it is unchanged', () => {
  assert.deepEqual(seedRoles(['todo-users']), ['todo-users'])
})

ok('an empty list stays empty', () => {
  assert.deepEqual(seedRoles([]), [])
})

ok('nested entries pass through unopened, the same object', () => {
  const entry = ['models-user', 'create', 'read']
  const result = seedRoles(['public', entry])
  assert.equal(result.length, 1)
  assert.equal(result[0], entry)
  assert.deepEqual(result, [entry])
})

ok('nested entries keep their place among other roles', () => {
  const entry = ['models-user', 'create', 'read']
  const result = seedRoles([entry, 'public', 'contributors'])
  assert.equal(result[0], entry)
  assert.deepEqual(result, [entry, 'contributors'])
})

ok('the seed never holds the publish role', () => {
  const entry = ['models-user', 'create', 'read']
  const lists = [
    ['backlog-agents', 'contributors', 'public'],
    ['public'],
    ['todo-users'],
    [],
    ['public', entry]
  ]
  for (const list of lists) {
    assert.equal(seedRoles(list).includes('public'), false)
  }
})

ok('the input list is never mutated', () => {
  const list = ['backlog-agents', 'public', 'contributors']
  const seed = seedRoles(list)
  assert.deepEqual(
    list, ['backlog-agents', 'public', 'contributors'])
  assert.deepEqual(seed, ['backlog-agents', 'contributors'])
  assert.notEqual(seed, list)
})

console.log(`${passed} tests passed`)
