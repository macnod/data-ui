// Pure civil-date range tests. The module is import-free; transpile it
// to CommonJS so the same loader can be reused by the picker tests.
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'
import url from 'node:url'
import ts from 'typescript'
import { createRequire } from 'node:module'

const here = path.dirname(url.fileURLToPath(import.meta.url))
const require = createRequire(import.meta.url)
const out = ts.transpileModule(
  fs.readFileSync(path.join(here, 'dateTime.ts'), 'utf8'), {
    compilerOptions: {
      module: ts.ModuleKind.CommonJS,
      target: ts.ScriptTarget.ES2020
    }
  }).outputText
const mod = { exports: {} }
new Function('require', 'module', 'exports', out)(require, mod, mod.exports)
const {
  addDays, subtractDays, dateRangePresets, normalizeDateRange,
  normalizeDateFilterState, dateFilterStatesEqual, dateRangeBounds,
  dateRangeFilterRows, dateRangeChipText
} = mod.exports

let passed = 0
function ok(name, fn) {
  fn()
  passed++
  console.log(`ok - ${name}`)
}

ok('civil arithmetic crosses month, year and leap day without a zone', () => {
  assert.equal(addDays('2026-12-31', 1), '2027-01-01')
  assert.equal(subtractDays('2027-01-01', 1), '2026-12-31')
  assert.equal(addDays('2024-02-28', 1), '2024-02-29')
  assert.equal(addDays('2023-02-28', 1), '2023-03-01')
  assert.equal(addDays('2026-01-01', -1), '2025-12-31')
})

ok('presets are inclusive civil-date ranges', () => {
  const presets = dateRangePresets('2026-12-30')
  assert.deepEqual(presets.today,
    { from: '2026-12-30', to: '2026-12-30' })
  assert.deepEqual(presets['this-week'],
    { from: '2026-12-27', to: '2027-01-02' })
  assert.deepEqual(presets['next-7-days'],
    { from: '2026-12-30', to: '2027-01-05' })
  assert.deepEqual(presets['last-7-days'],
    { from: '2026-12-24', to: '2026-12-30' })
  assert.deepEqual(presets['last-30-days'],
    { from: '2026-12-01', to: '2026-12-30' })
  assert.deepEqual(presets['this-month'],
    { from: '2026-12-01', to: '2026-12-31' })
  assert.deepEqual(presets['last-month'],
    { from: '2026-11-01', to: '2026-11-30' })
  assert.deepEqual(dateRangePresets('2027-01-01')['last-month'],
    { from: '2026-12-01', to: '2026-12-31' })
})

ok('This week changes on Sunday, including across the year boundary', () => {
  const week = { from: '2026-12-27', to: '2027-01-02' }
  for (const day of ['2026-12-27', '2027-01-01', '2027-01-02']) {
    assert.deepEqual(dateRangePresets(day)['this-week'], week)
  }
  assert.deepEqual(dateRangeBounds({ preset: 'this-week' }, '2027-01-03'),
    ['2027-01-03T00:00:00', '2027-01-10T00:00:00'])
})

ok('Next 7 days includes today and rolls across leap day', () => {
  const state = { preset: 'next-7-days' }
  assert.deepEqual(dateRangeBounds(state, '2024-02-27'),
    ['2024-02-27T00:00:00', '2024-03-05T00:00:00'])
  assert.equal(dateRangeChipText(state, '2024-02-28'),
    'Next 7 days: 2024-02-28 → 2024-03-05')
})

ok('typed pairs normalize padding and reject blank, invalid or reversed input', () => {
  assert.deepEqual(normalizeDateRange('2026-1-2', '2026-01-03'),
    { from: '2026-01-02', to: '2026-01-03' })
  for (const pair of [
    ['', '2026-01-01'], ['2026-01-01', ''],
    ['2026-02-30', '2026-03-01'], ['2026-01-03', '2026-01-02'],
    ['not-a-date', '2026-01-01'], [null, '2026-01-01']
  ]) assert.equal(normalizeDateRange(...pair), null)
})

ok('state entries have one canonical shape and equality preserves preset semantics', () => {
  assert.deepEqual(normalizeDateFilterState({ preset: 'today' }),
    { preset: 'today' })
  assert.deepEqual(normalizeDateFilterState(
    { from: '2026-1-2', to: '2026-1-3' }),
    { from: '2026-01-02', to: '2026-01-03' })
  assert.equal(normalizeDateFilterState(
    { preset: 'today', from: '2026-01-01' }), null)
  assert.equal(normalizeDateFilterState({ from: '2026-01-02' }), null)
  assert.equal(normalizeDateFilterState({ preset: 'bogus' }), null)
  assert.equal(dateFilterStatesEqual(
    { preset: 'today' }, { preset: 'today' }), true)
  assert.equal(dateFilterStatesEqual(
    { preset: 'today' },
    { from: '2026-12-30', to: '2026-12-30' }), false)
  assert.equal(dateFilterStatesEqual(null, undefined), true)
})

ok('bounds and rows are full timestamps with an exclusive day-after upper bound', () => {
  const typed = { from: '2026-12-01', to: '2026-12-31' }
  assert.deepEqual(dateRangeBounds(typed), [
    '2026-12-01T00:00:00', '2027-01-01T00:00:00'
  ])
  assert.deepEqual(dateRangeFilterRows('events', 'starts-at', typed), [
    ['events', 'starts-at', 'gte', '2026-12-01T00:00:00'],
    ['events', 'starts-at', 'lt', '2027-01-01T00:00:00']
  ])
  assert.deepEqual(dateRangeBounds({ preset: 'last-7-days' },
    '2026-12-30'), [
    '2026-12-24T00:00:00', '2026-12-31T00:00:00'
  ])
  assert.deepEqual(dateRangeFilterRows('events', 'starts-at', null), [])
})

ok('chip text names a rolling preset and shows the resolved dates', () => {
  assert.equal(dateRangeChipText({ preset: 'last-7-days' }, '2026-12-30'),
    'Last 7 days: 2026-12-24 → 2026-12-30')
  assert.equal(dateRangeChipText(
    { from: '2026-12-01', to: '2026-12-31' }),
    '2026-12-01 → 2026-12-31')
})

console.log(`\n${passed} tests passed`)
