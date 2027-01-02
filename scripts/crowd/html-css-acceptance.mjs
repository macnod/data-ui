#!/usr/bin/env node
//
// html-css-acceptance.mjs — the live-browser proof of the HTML widget,
// the runtime stylesheet and the SPA selector contract (backlog item
// "HTML widget, stylesheet slot, and CSS selectors").
//
// It drives this machine's own Google Chrome through the pinned
// playwright-core against ONE app: a disposable, local deployment of the
// models/test/html-widget-test.lisp fixture. It logs in once by the API
// (the server keeps one refresh token per account), hands that session to
// its browser contexts, seeds a few rows by the API, runs its checks as
// guest, as the signed-in editor and with JavaScript off, and puts every
// row back the way it found it in a finally — whatever happened.
//
// Usage, from the repo root
//
//   npm ci --prefix scripts/crowd          # once, for playwright-core
//   npm run acceptance:html-css --prefix scripts/crowd -- [options]
//   scripts/crowd/html-css-acceptance.mjs [options]
//
// Options
//
//   --base URL        the app (required). Loopback only: this script
//                     writes rows and a stylesheet, and refuses any
//                     other host outright — there is no override flag
//   --user NAME       the editor account (default "admin"; it needs the
//                     styling role and update on the fixture's types)
//   --password-file F  a file with that account's password, or set
//                     ACCEPTANCE_PASSWORD (required: the script signs
//                     in before it reads anything)
//   --disposable      required: your word that this app is a throwaway
//                     copy of the fixture. The script still refuses to
//                     write unless the authenticated /api/info names the
//                     model "html-widget-test" — it never switches a
//                     populated app to that model, and neither should you
//   --headed          show the Chrome windows (default: headless)
//   --timeout MS      how long a step waits (default 20000)
//   --out DIR         where the report goes (default: beside this script)
//   --help
//
// What it proves, each step a line of the report
//
//   - The guest landing page under the docs' worked-example stylesheet
//     (docs/styling.md's own HTML and CSS, read from that file): the
//     body's context attributes, one <style id="dui-site-stylesheet">
//     last in <head>, the computed colours and column counts at 1280px
//     and at 390px (three cards to one), no horizontal overflow, a
//     visible focus ring, an in-fragment link that navigates.
//   - The examples list: sort, chip filter, a record, Back / Forward
//     and Home — and that on every non-Home screen the computed styles
//     equal the stylesheet-off baseline (?nostyle=1).
//   - Safe mode: ?nostyle=1 shows the notice, installs nothing and
//     survives hash navigation; ?nostyle=0 installs it again.
//   - The login screen is never styled by the stylesheet (read-only).
//   - The editor: Add and Edit of an HTML field (a 16-row monospace
//     textarea; the stored value is the sanitized source), dark mode's
//     data-dui-theme, and the stylesheet row through the app itself:
//     save, clear, an invalid value refused whole, and recovery from
//     * { display: none }.
//   - /p/ with JavaScript off: the body-only Home document's single
//     <h1>, its text, its image and its links; a record's fragment.
//   - /p/files/ authorizes each request: a private image is 404 to a
//     guest, a public one is 200.
//   - No page load requests anything off-origin.
//
// Exit status 0 when every step passed, 1 when one failed, 2 for a setup
// error (wrong model, refused host, no password, no Chrome).
//
// The suite of record is `scripts/data-ui tests`; this script is the
// proof a unit test cannot give — real computed styles — and is run by
// hand against a throwaway app, never in CI.

import { chromium } from 'playwright-core';
import { parseArgs } from 'node:util';
import { setTimeout as sleep } from 'node:timers/promises';
import { fileURLToPath } from 'node:url';
import fs from 'node:fs';
import path from 'node:path';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const REPO = path.resolve(HERE, '..', '..');
const DOC = path.join(REPO, 'docs', 'styling.md');
const HEADER = fs.readFileSync(fileURLToPath(import.meta.url), 'utf8')
  .split('\n').slice(1);
const BODY_AT = HEADER.findIndex((l) => !l.startsWith('//'));
const USAGE = HEADER.slice(0, BODY_AT)
  .map((l) => l.replace(/^\/\/ ?/, '')).join('\n').replace(/^\n/, '');

const MODEL = 'html-widget-test';
const SESSION_KEY = 'data-ui-session';
const LOOPBACK = ['localhost', '127.0.0.1', '[::1]'];
// A 1x1 PNG: the seeded image must be a real one for the JS-off check.
const PNG = Buffer.from(
  'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlE'
  + 'QVR42mNkYPhfDwAChwGA60e6kgAAAABJRU5ErkJggg==', 'base64');

function fail(msg) {
  console.error(`html-css-acceptance: ${msg}`);
  process.exit(2);
}

let o = {};
try {
  o = parseArgs({
    options: {
      base: { type: 'string' }, user: { type: 'string' },
      'password-file': { type: 'string' }, disposable: { type: 'boolean' },
      headed: { type: 'boolean' }, timeout: { type: 'string' },
      out: { type: 'string' }, help: { type: 'boolean' },
    },
  }).values;
} catch (e) {
  fail(String(e.message).split('\n')[0]);
}
if (o.help) { console.log(USAGE); process.exit(0); }
if (!o.base) fail('pass --base URL: the disposable fixture app to drive');

const BASE = new URL(o.base.replace(/\/+$/, ''));
if (!LOOPBACK.includes(BASE.hostname)) {
  fail(`${BASE.origin} is not loopback. This script writes rows and a `
    + 'stylesheet and runs against a disposable local fixture only.');
}
if (!o.disposable) {
  fail('pass --disposable: your word that this app is a throwaway copy '
    + `of ${MODEL}.lisp (the script seeds and restores rows there).`);
}
const TIMEOUT = Number(o.timeout ?? 20000);
if (!Number.isFinite(TIMEOUT) || TIMEOUT < 1000) {
  fail(`--timeout: expected a number of milliseconds >= 1000, got "${o.timeout}"`);
}
const USER = o.user ?? 'admin';
let PASSWORD = process.env.ACCEPTANCE_PASSWORD ?? null;
if (o['password-file']) {
  try { PASSWORD = fs.readFileSync(o['password-file'], 'utf8').trim(); }
  catch (e) { fail(`--password-file: ${e.message}`); }
}
if (!PASSWORD) {
  fail('no password: set ACCEPTANCE_PASSWORD or pass --password-file '
    + '(the script signs in before it reads anything).');
}
const OUT = path.resolve(o.out ?? HERE, 'runs',
  `html-css-${new Date().toISOString().replace(/[:.]/g, '-')}`);

// ---- API -------------------------------------------------------------------

async function api(route, { method = 'GET', body, token } = {}) {
  const headers = {};
  if (token) headers.Authorization = `Bearer ${token}`;
  if (body !== undefined) headers['Content-Type'] = 'application/json';
  const res = await fetch(`${BASE.origin}${route}`, {
    method, headers, body: body === undefined ? undefined : JSON.stringify(body),
  });
  const text = await res.text();
  let json = null;
  try { json = JSON.parse(text); } catch { /* not JSON: the status says it */ }
  return { status: res.status, json, text };
}

const listRecords = async (type, token) => {
  const r = await api(`/api/list?type=${encodeURIComponent(type)}`, { token });
  return r.json?.result?.records ?? [];
};

// ---- the worked example, shared with the docs ------------------------------

function fenced(text, language) {
  const lines = text.split('\n');
  const blocks = [];
  let open = false;
  let block = null;
  for (const line of lines) {
    if (!open && line === '```' + language) { open = true; block = []; }
    else if (open && line === '```') { open = false; blocks.push(block.join('\n')); }
    else if (open) block.push(line);
  }
  return blocks;
}

let DOC_HTML = '';
let DOC_CSS = '';
try {
  const doc = fs.readFileSync(DOC, 'utf8');
  DOC_HTML = fenced(doc, 'html')[0] ?? '';
  DOC_CSS = fenced(doc, 'css')[0] ?? '';
} catch (e) {
  fail(`docs/styling.md: ${e.message}`);
}
if (!DOC_HTML || !DOC_CSS) fail('docs/styling.md has no worked example to seed');
const HEADLINE = /\s<h1>([^<]*)<\/h1>/.exec(DOC_HTML)?.[1] ?? '';

// ---- report ----------------------------------------------------------------

const steps = [];
const requests = [];
let stepName = '';

function record(name, ok, detail) {
  steps.push({ name, ok, detail: detail ?? '' });
  process.stdout.write(`${ok ? 'ok  ' : 'FAIL'} ${name}${detail ? ` — ${detail}` : ''}\n`);
}

async function step(name, fn) {
  stepName = name;
  try {
    await fn();
    record(name, true);
  } catch (e) {
    record(name, false, String(e?.message ?? e).split('\n')[0].slice(0, 300));
  }
}

function check(cond, message) {
  if (!cond) throw new Error(message);
}

function same(actual, expected, what) {
  const a = JSON.stringify(actual);
  const b = JSON.stringify(expected);
  check(a === b, `${what}: expected ${b}, got ${a}`);
}

async function until(fn, message, ms = TIMEOUT) {
  const end = Date.now() + ms;
  let last;
  while (Date.now() < end) {
    try {
      const v = await fn();
      if (v) return v;
    } catch (e) { last = e; }
    await sleep(50);
  }
  throw new Error(`${message}${last ? ` (${String(last.message).split('\n')[0]})` : ''}`);
}

// ---- browser helpers -------------------------------------------------------

const watch = (ctx, label) => ctx.on('request', (r) => {
  requests.push({ step: stepName, label, url: r.url() });
});

const attr = (page, name) => page.evaluate((n) => document.body.getAttribute(n), name);

async function waitView(page, view, type) {
  await until(async () => {
    const v = await attr(page, 'data-dui-view');
    const t = await attr(page, 'data-dui-type');
    return v === view && (type === undefined || t === type);
  }, `the view never became ${view}${type ? ` of ${type}` : ''}`);
}

async function open(page, hash, query = '') {
  await page.goto(`${BASE.origin}/${query}#/${hash}`,
    { waitUntil: 'load', timeout: TIMEOUT });
  await until(() => attr(page, 'data-dui-view'), 'no view was ever resolved');
}

const computed = (page, selector, prop) => page.evaluate(
  ([s, p]) => {
    const el = document.querySelector(s);
    return el ? getComputedStyle(el)[p] : null;
  }, [selector, prop]);

const columns = (page, selector) => page.evaluate((s) => {
  const el = document.querySelector(s);
  return el ? getComputedStyle(el).gridTemplateColumns.split(' ').length : 0;
}, selector);

// The list's title cells in row order — the header's cell excluded.
const rowTitles = (page) => page.evaluate(() => Array.from(
  document.querySelectorAll('[data-dui-form="list-form"] [data-dui-field="title"]:not(th)'),
).map((c) => c.textContent.trim()).filter((t) => t.length > 0));

async function tabIntoFragment(page) {
  for (let i = 0; i < 40; i++) {
    await page.keyboard.press('Tab');
    if (await page.evaluate(() => Boolean(document.activeElement
      && document.activeElement.closest('.dui-html')))) {
      return page.evaluate(() => {
        const el = document.activeElement;
        const cs = getComputedStyle(el);
        return { tag: el.tagName, href: el.getAttribute('href'),
          style: cs.outlineStyle, width: parseFloat(cs.outlineWidth) };
      });
    }
  }
  throw new Error('Tab never reached a focusable element inside the fragment');
}

const styleState = (page) => page.evaluate(() => {
  const els = document.querySelectorAll('#dui-site-stylesheet');
  const head = document.head;
  return { count: els.length,
    last: Boolean(head.lastElementChild)
      && head.lastElementChild.id === 'dui-site-stylesheet',
    text: els.length ? els[0].textContent : '' };
});

// The styles a landing-scoped stylesheet must not move: sampled on a
// non-Home screen with the stylesheet on, and on the same screen off.
const SAMPLES = [
  ['body', 'backgroundColor'], ['body', 'paddingTop'],
  ['.dui-header', 'backgroundColor'], ['.dui-header', 'color'],
  ['.dui-header', 'paddingTop'], ['.dui-content', 'maxWidth'],
  ['.dui-content', 'marginTop'], ['.dui-tabs', 'display'],
];
const sample = (page) => page.evaluate((pairs) => pairs.map(([s, p]) => {
  const el = document.querySelector(s);
  return el ? `${s}|${p}=${getComputedStyle(el)[p]}` : `${s}|${p}=null`;
}), SAMPLES);

// ---- main ------------------------------------------------------------------

const seeded = { examples: [], tags: [], images: [], home: null,
  stylesheet: null, dark: null };
let token = null;
let browser = null;

async function restore() {
  const t = token;
  if (!t) return;
  const del = async (type, id) => {
    if (id) await api('/api/delete', { method: 'POST', token: t,
      body: { type, filters: id } });
  };
  try {
    // the stylesheet first: whatever else failed, the app must be usable
    if (seeded.stylesheet) {
      if (seeded.stylesheet.created) await del('styling', seeded.stylesheet.id);
      else await api('/api/update', { method: 'POST', token: t,
        body: { type: 'styling', filters: seeded.stylesheet.id,
          data: { value: seeded.stylesheet.before ?? '' } } });
    }
    for (const id of seeded.examples) await del('examples', id);
    for (const id of seeded.images) await del('images', id);
    for (const id of seeded.tags) await del('tags', id);
    if (seeded.home) {
      if (seeded.home.created) await del('pages', seeded.home.id);
      else await api('/api/update', { method: 'POST', token: t,
        body: { type: 'pages', filters: seeded.home.id,
          data: { body: seeded.home.before ?? '' } } });
    }
    if (seeded.dark) {
      await api('/api/update', { method: 'POST', token: t,
        body: { type: 'settings', filters: seeded.dark.id,
          data: { 'dark-mode': seeded.dark.before } } });
    }
  } catch (e) {
    process.stderr.write(`html-css-acceptance: restore incomplete: ${e.message}\n`
      + `  the app at ${BASE.origin} may hold rows named hw-acceptance-*\n`);
  }
}

async function sessionContext() {
  const ctx = await browser.newContext(
    { viewport: { width: 1280, height: 900 } });
  // The one login's session, seeded the way a returning visitor's is.
  await ctx.addInitScript(([k, v]) => {
    try { if (!localStorage.getItem(k)) localStorage.setItem(k, v); }
    catch { /* a page with no storage is not the app */ }
  }, [SESSION_KEY, JSON.stringify(session)]);
  return ctx;
}

let session = null;

async function main() {
  fs.mkdirSync(OUT, { recursive: true });

  // ---- guards: sign in, then prove this is the fixture before any write
  const login = await api('/api/login', { method: 'POST',
    body: { username: USER, password: PASSWORD } });
  const result = login.json?.result ?? {};
  if (login.status !== 200 || !result['access-token']) {
    fail(`login as ${USER} failed on ${BASE.origin} — HTTP ${login.status}`
      + `${login.json?.error ? `, "${login.json.error}"` : ''}`);
  }
  token = result['access-token'];
  session = { access: token, refresh: result['refresh-token'], username: USER };
  const info = await api('/api/info', { token });
  const name = info.json?.result?.name;
  if (info.status !== 200 || name !== MODEL) {
    fail(`${BASE.origin} is not the fixture: the authenticated /api/info names `
      + `the model ${JSON.stringify(name)}, not "${MODEL}". This script writes `
      + 'rows and a stylesheet, so it runs against a disposable copy of that '
      + 'fixture only — and it never switches a populated app to it.');
  }

  browser = await chromium.launch({ channel: 'chrome', headless: !o.headed,
    handleSIGINT: false, handleSIGTERM: false, handleSIGHUP: false });

  try {
    // ---- seed (the API's writer is the engine's: every value is sanitized)
    const tagNames = ['lisp', 'web'];
    const haveTags = await listRecords('tags', token);
    for (const n of tagNames) {
      if (!haveTags.some((r) => r.name === n)) {
        const r = await api('/api/insert', { method: 'POST', token,
          body: { type: 'tags', data: { name: n }, roles: ['public'] } });
        check(r.status === 200 && r.json?.result,
          `seeding tag ${n}: HTTP ${r.status} ${r.text.slice(0, 120)}`);
        seeded.tags.push(r.json.result);
      }
    }
    const upload = async (logicalPath, roles) => {
      const form = new FormData();
      form.set('type', 'images');
      form.set('name', logicalPath);
      for (const role of roles) form.append('roles', role);
      form.append('file', new Blob([PNG], { type: 'image/png' }),
        path.basename(logicalPath));
      const res = await fetch(`${BASE.origin}/api/upload`, { method: 'POST',
        headers: { Authorization: `Bearer ${token}` }, body: form });
      const json = await res.json().catch(() => null);
      const fileToken = json?.result?.['file-token'];
      check(res.status === 200 && fileToken,
        `uploading ${logicalPath}: HTTP ${res.status}`);
      const ins = await api('/api/insert', { method: 'POST', token,
        body: { type: 'images', 'file-token': fileToken,
          data: { name: logicalPath, user: USER }, roles } });
      check(ins.status === 200 && ins.json?.result,
        `inserting the image ${logicalPath}: HTTP ${ins.status} ${ins.text.slice(0, 120)}`);
      return ins.json.result;
    };
    const haveImages = await listRecords('images', token);
    for (const [logicalPath, roles] of [['/hw-one.png', ['public']],
      ['/hw-private.png', ['hw-editor']]]) {
      if (!haveImages.some((r) => r.name === logicalPath)) {
        seeded.images.push(await upload(logicalPath, roles));
      }
    }
    const pages = await listRecords('pages', token);
    const home = pages.find((r) => r.slug === 'home');
    if (home) {
      seeded.home = { id: home.id, created: false, before: home.body ?? '' };
      await api('/api/update', { method: 'POST', token,
        body: { type: 'pages', filters: home.id, data: { body: DOC_HTML } } });
    } else {
      const r = await api('/api/insert', { method: 'POST', token,
        body: { type: 'pages', data: { slug: 'home', title: 'Home',
          body: DOC_HTML } } });
      check(r.status === 200 && r.json?.result,
        `seeding the home page: HTTP ${r.status} ${r.text.slice(0, 120)}`);
      seeded.home = { id: r.json.result, created: true };
    }
    const examples = [
      ['hw-acceptance-alpha', 'Alpha', ['lisp'],
        '<h2>Alpha</h2><p>The <b>first</b> example.</p>'],
      ['hw-acceptance-bravo', 'Bravo', ['web'],
        '<h2>Bravo</h2><p>The <b>second</b> example.</p>'],
      ['hw-acceptance-charlie', 'Charlie', ['lisp', 'web'],
        '<h2>Charlie</h2><p>The <b>third</b> example.</p>'],
    ];
    for (const [key, title, tags, detail] of examples) {
      const r = await api('/api/insert', { method: 'POST', token,
        body: { type: 'examples', roles: ['public'],
          data: { title, summary: `Summary of ${key}.`, detail, tags } } });
      check(r.status === 200 && r.json?.result,
        `seeding ${title}: HTTP ${r.status} ${r.text.slice(0, 120)}`);
      seeded.examples.push(r.json.result);
    }
    const alphaId = seeded.examples[0];
    const styling = await listRecords('styling', token);
    const sheet = styling.find((r) => r.name === 'stylesheet');
    if (sheet) {
      seeded.stylesheet = { id: sheet.id, created: false, before: sheet.value ?? '' };
      await api('/api/update', { method: 'POST', token,
        body: { type: 'styling', filters: sheet.id, data: { value: DOC_CSS } } });
    } else {
      const r = await api('/api/insert', { method: 'POST', token,
        body: { type: 'styling', data: { name: 'stylesheet', value: DOC_CSS } } });
      check(r.status === 200 && r.json?.result,
        `seeding the stylesheet: HTTP ${r.status} ${r.text.slice(0, 120)}`);
      seeded.stylesheet = { id: r.json.result, created: true };
    }
    const sheetId = seeded.stylesheet.id;
    record('seed', true,
      `${seeded.examples.length} examples, home, images, the stylesheet row ${sheetId}`);

    const contexts = [];
    const newContext = async (options, label) => {
      const ctx = await browser.newContext(options);
      contexts.push(ctx);
      watch(ctx, label);
      return ctx;
    };
    const offOrigin = () => requests
      .filter((r) => new URL(r.url).origin !== BASE.origin)
      .map((r) => `${r.step}: ${r.label} ${r.url}`);

    // ---- the guest landing page, desktop
    const guest = await newContext(
      { viewport: { width: 1280, height: 900 } }, 'guest-desktop');
    const page = await guest.newPage();
    await step('guest landing at 1280px', async () => {
      await open(page, 'app');
      await waitView(page, 'page', 'home');
      same([await attr(page, 'data-dui-view'), await attr(page, 'data-dui-type'),
        await attr(page, 'data-dui-section'), await attr(page, 'data-dui-guest'),
        await attr(page, 'data-dui-landing')],
      ['page', 'home', 'home', 'true', 'true'], 'the context attributes');
      check(['light', 'dark'].includes(await attr(page, 'data-dui-theme')),
        'data-dui-theme is missing');
      check((await attr(page, 'data-dui-safe-mode')) === null,
        'data-dui-safe-mode is set with the stylesheet on');
      const st = await styleState(page);
      check(st.count === 1 && st.last, `the stylesheet element: ${JSON.stringify({ count: st.count, last: st.last })}`);
      check(st.text.includes('--lp-navy'), 'the installed CSS is not the saved one');
      same(await page.evaluate(() => document.querySelectorAll('.dui-content h1').length),
        1, 'the h1 count in the content');
      same(await page.evaluate(() => document.querySelector('.dui-html .lp-hero h1')?.textContent ?? ''),
        HEADLINE, 'the fragment headline');
      await until(async () => (await computed(page, 'body', 'backgroundColor'))
        !== 'rgba(0, 0, 0, 0)', 'the stylesheet never applied');
      same(await computed(page, 'body', 'backgroundColor'), 'rgb(246, 241, 231)', 'body background');
      same(await computed(page, '.dui-header', 'backgroundColor'), 'rgb(11, 31, 58)', 'header background');
      same(await computed(page, '.dui-tabs', 'display'), 'none', 'the tab row');
      same(await columns(page, '.dui-html .lp-hero'), 2, 'hero columns');
      same(await columns(page, '.dui-html .lp-cards'), 3, 'card columns');
      check(await page.evaluate(() => document.documentElement.scrollWidth
        <= document.documentElement.clientWidth), 'horizontal overflow');
      check(await page.evaluate(() => Boolean(document.querySelector('.dui-header [data-dui-control="logout"], .dui-view-switcher button'))),
        'the guest lost sign-in access: the switcher is gone');
    });
    await step('focus ring and link activation', async () => {
      const f = await tabIntoFragment(page);
      check(f.tag === 'A' && f.style !== 'none' && f.width >= 2,
        `the focused fragment link shows no outline: ${JSON.stringify(f)}`);
      await page.click('.dui-html .lp-nav a');
      await waitView(page, 'list', 'examples');
      same(await attr(page, 'data-dui-landing'), 'false', 'landing off Home');
      same(await computed(page, 'body', 'backgroundColor'),
        await (async () => {
          const off = await newContext({ viewport: { width: 1280, height: 900 } }, 'baseline-off');
          const p = off.newPage();
          await open(p, 'app?type=examples', '?nostyle=1');
          await waitView(p, 'list', 'examples');
          const v = await computed(p, 'body', 'backgroundColor');
          await off.close();
          return v;
        })(), 'the list body against the stylesheet-off baseline');
      same(await sample(page), await (async () => {
        const off = await newContext({ viewport: { width: 1280, height: 900 } }, 'baseline-off');
        const p = off.newPage();
        await open(p, 'app?type=examples', '?nostyle=1');
        await waitView(p, 'list', 'examples');
        const v = await sample(p);
        await off.close();
        return v;
      })(), 'the sampled non-Home styles against the stylesheet-off baseline');
    });

    // ---- list, filter, sort, record, history, Home
    await step('sort, filter, record, Back / Forward, Home', async () => {
      await open(page, 'app?type=examples&sort=-title');
      await waitView(page, 'list', 'examples');
      same((await rowTitles(page))[0], 'Charlie', 'descending sort');
      await open(page, `app?type=examples&filters=${encodeURIComponent('{"tags":["lisp"]}')}`);
      await waitView(page, 'list', 'examples');
      same(await rowTitles(page), ['Alpha', 'Charlie'], 'the lisp chip filter');
      await open(page, `app?type=examples&id=${alphaId}`);
      await waitView(page, 'record', 'examples');
      same(await page.evaluate(() => document.querySelectorAll('.dui-record .dui-html b').length),
        1, 'the record fragment');
      await page.goBack();
      await waitView(page, 'list', 'examples');
      await page.goForward();
      await waitView(page, 'record', 'examples');
      await page.click('[data-dui-control="home"]');
      await waitView(page, 'page', 'home');
      same(await computed(page, 'body', 'backgroundColor'), 'rgb(246, 241, 231)', 'the landing skin is back');
    });

    // ---- the guest landing page, phone
    await step('guest landing at 390px', async () => {
      const phone = await newContext(
        { viewport: { width: 390, height: 844 }, isMobile: true,
          hasTouch: true, deviceScaleFactor: 2 }, 'guest-phone');
      const p = await phone.newPage();
      await open(p, 'app');
      await waitView(p, 'page', 'home');
      same(await attr(p, 'data-dui-view'), 'page', 'the view');
      same(await columns(p, '.dui-html .lp-hero'), 1, 'hero columns');
      same(await columns(p, '.dui-html .lp-cards'), 1, 'card columns');
      same(await computed(p, 'body', 'backgroundColor'), 'rgb(246, 241, 231)', 'body background');
      same(await computed(p, '.dui-header', 'backgroundColor'), 'rgb(11, 31, 58)', 'header background');
      check(await p.evaluate(() => document.documentElement.scrollWidth
        <= document.documentElement.clientWidth), 'horizontal overflow');
      const order = await p.evaluate(() => Array.from(document.querySelectorAll('.dui-html .lp-card h3'))
        .map((h) => h.textContent.trim()));
      same(order, ['First', 'Second', 'Third'], 'the cards keep their source order');
      await phone.close();
    });

    // ---- safe mode
    await step('safe mode', async () => {
      const safe = await newContext({ viewport: { width: 1280, height: 900 } }, 'safe-mode');
      const p = await safe.newPage();
      await open(p, 'app', '?nostyle=1');
      await waitView(p, 'page', 'home');
      same(await attr(p, 'data-dui-safe-mode'), 'true', 'data-dui-safe-mode');
      same((await styleState(p)).count, 0, 'nothing is installed in safe mode');
      same(await computed(p, 'body', 'backgroundColor'),
        await (async () => {
          const off = await newContext({ viewport: { width: 1280, height: 900 } }, 'baseline-off');
          const q = off.newPage();
          await open(q, 'app', '?nostyle=1');
          await waitView(q, 'page', 'home');
          const v = await computed(q, 'body', 'backgroundColor');
          await off.close();
          return v;
        })(), 'safe mode styles like the baseline');
      const notice = await p.evaluate(() => {
        const n = document.querySelector('.dui-shell > .dui-notice');
        return n ? getComputedStyle(n).display !== 'none' : false;
      });
      check(notice, 'the safe-mode notice is not shown');
      await p.click('.dui-html .lp-nav a');
      await waitView(p, 'list', 'examples');
      same(await attr(p, 'data-dui-safe-mode'), 'true', 'safe mode after a hash navigation');
      await open(p, 'app', '?nostyle=0');
      await waitView(p, 'page', 'home');
      same(await attr(p, 'data-dui-safe-mode'), null, 'data-dui-safe-mode after ?nostyle=0');
      check((await styleState(p)).count === 1, 'the stylesheet was not reinstalled');
      await safe.close();
    });

    // ---- the login screen, read-only: never styled by the stylesheet
    await step('login screen unchanged', async () => {
      const anon = await newContext({ viewport: { width: 1280, height: 900 } }, 'anonymous');
      // guest-auto would sign the context in as guest: block the guest
      // login by giving the context no storage for a session, and read
      // the login screen the app shows before any sign-in.
      const p = await anon.newPage();
      await p.route('**/api/login', (route) => route.fulfill({
        status: 401, contentType: 'application/json',
        body: JSON.stringify({ status: 'error', error: 'guest sign-in off for this check' }) }));
      await open(p, 'app');
      await waitView(p, 'login');
      same((await styleState(p)).count, 0, 'a style element on the login screen');
      check(await p.evaluate(() => Boolean(document.querySelector('.dui-shell.dui-login'))),
        'the login root lacks the contract classes');
      for (const n of ['data-dui-type', 'data-dui-section', 'data-dui-guest', 'data-dui-landing']) {
        check((await attr(p, n)) === null, `${n} is set while signed out`);
      }
      await anon.close();
    });

    // ---- the signed-in editor
    const editor = await sessionContext();
    contexts.push(editor);
    watch(editor, 'editor');
    const ep = await editor.newPage();
    let createdId = null;

    await step('editor: Add and Edit an HTML field', async () => {
      await open(ep, 'app?type=examples');
      await waitView(ep, 'list', 'examples');
      same(await attr(ep, 'data-dui-guest'), 'false', 'a signed-in user');
      await ep.click('[data-dui-control="add"]');
      await waitView(ep, 'add', 'examples');
      const editor_ = '[data-dui-form="add-form"] [data-dui-field="detail"] textarea';
      const shape = await ep.evaluate((s) => {
        const t = document.querySelector(s);
        return t ? { rows: t.rows, mono: getComputedStyle(t).fontFamily.toLowerCase().includes('monospace') }
          : null;
      }, editor_);
      check(shape && shape.rows === 16 && shape.mono,
        `the HTML editor's textarea: ${JSON.stringify(shape)}`);
      const title = `hw-acceptance-${Date.now()}`;
      const source = '<P CLASS="lp-x" onclick="x()">Hi <script>bad()</script><B>there</B></P>';
      await ep.fill('[data-dui-form="add-form"] [data-dui-field="title"] input', title);
      await ep.fill(editor_, source);
      await ep.click('[data-dui-control="submit"]');
      // the app leaves the Add form for the new record or the list
      await until(async () => !['add', null].includes(await attr(ep, 'data-dui-view')),
        'the Add form never closed');
      await until(async () => (await listRecords('examples', token))
        .some((r) => r.title === title), 'the new row never appeared');
      createdId = (await listRecords('examples', token)).find((r) => r.title === title).id;
      seeded.examples.push(createdId);
      await open(ep, `app?type=examples&id=${createdId}`);
      await waitView(ep, 'record', 'examples');
      const shown = await ep.evaluate(() => {
        const frag = document.querySelector('.dui-record .dui-html');
        return frag ? { html: frag.innerHTML, scripts: frag.querySelectorAll('script').length }
          : null;
      });
      check(shown && shown.scripts === 0, `the View form's fragment: ${JSON.stringify(shown)}`);
      check(shown.html.includes('<b>there</b>') && !shown.html.includes('onclick'),
        `the View form shows unsanitized markup: ${shown.html}`);
      const stored = (await api(`/api/item?type=examples&id=${createdId}`, { token })).json?.result?.record?.detail;
      same(stored, '<p class="lp-x">Hi <b>there</b></p>', 'the stored source');
      await ep.click('[data-dui-control="edit"]');
      await waitView(ep, 'edit', 'examples');
      same(await ep.inputValue('[data-dui-form="update-form"] [data-dui-field="detail"] textarea'),
        '<p class="lp-x">Hi <b>there</b></p>', 'the reopened source');
      await ep.fill('[data-dui-form="update-form"] [data-dui-field="detail"] textarea',
        '<p>edited</p>');
      await ep.click('[data-dui-control="update"]');
      await waitView(ep, 'record', 'examples');
      same(await ep.evaluate(() => document.querySelector('.dui-record .dui-html')?.textContent ?? ''),
        'edited', 'the updated fragment');
    });

    await step('dark mode', async () => {
      const settings = await listRecords('settings', token);
      const row = settings[0];
      check(row, 'the editor has no settings row');
      seeded.dark = { id: row.id, before: row['dark-mode'] };
      for (const on of [true, false]) {
        const r = await api('/api/update', { method: 'POST', token,
          body: { type: 'settings', filters: row.id, data: { 'dark-mode': on } } });
        check(r.status === 200, `saving dark-mode ${on}: HTTP ${r.status}`);
        await open(ep, 'app?type=examples');
        await waitView(ep, 'list', 'examples');
        same([await attr(ep, 'data-dui-theme'),
          await ep.evaluate(() => document.body.classList.contains('dark'))],
        [on ? 'dark' : 'light', on], `dark mode ${on}`);
      }
    });

    const openSheetEdit = async () => {
      await open(ep, `app?type=styling&id=${sheetId}&mode=edit`);
      await waitView(ep, 'edit', 'styling');
      return '[data-dui-form="update-form"] [data-dui-field="value"] textarea';
    };
    const sheetValue = async () => (await api(`/api/item?type=styling&id=${sheetId}`, { token }))
      .json?.result?.record?.value ?? null;

    await step('stylesheet: save, clear, an invalid value refused', async () => {
      const sel = await openSheetEdit();
      await ep.fill(sel, '');
      await ep.click('[data-dui-control="update"]');
      await waitView(ep, 'record', 'styling');
      await until(async () => (await styleState(ep)).count === 0,
        'the style element stayed after the clear');
      same(await sheetValue(), '', 'the cleared slot');
      await ep.click('[data-dui-control="edit"]');
      await waitView(ep, 'edit', 'styling');
      await ep.fill(sel, DOC_CSS);
      await ep.click('[data-dui-control="update"]');
      await waitView(ep, 'record', 'styling');
      await until(async () => (await styleState(ep)).text.includes('--lp-navy'),
        'the saved stylesheet was not installed');
      same((await styleState(ep)).count, 1, 'one style element after the save');
      same(await sheetValue(), DOC_CSS, 'the saved slot, byte for byte');
      // an invalid value: refused whole, the form stays, the slot stands
      await ep.click('[data-dui-control="edit"]');
      await waitView(ep, 'edit', 'styling');
      await ep.fill(sel, 'a { position: fixed }');
      await ep.click('[data-dui-control="update"]');
      await sleep(1500);
      same(await attr(ep, 'data-dui-view'), 'edit', 'the view after a refused save');
      same(await sheetValue(), DOC_CSS, 'the slot after a refused save');
      check((await styleState(ep)).text.includes('--lp-navy'),
        'the installed stylesheet changed after a refused save');
      const r = await api('/api/update', { method: 'POST', token,
        body: { type: 'styling', filters: sheetId, data: { value: 'a { position: fixed }' } } });
      check(r.status === 400 && /line 1, column 5/.test(r.text)
        && /position is not in the allowed set/.test(r.text),
      `the API's refusal: HTTP ${r.status} ${r.text.slice(0, 160)}`);
    });

    await step('recovery from * { display: none }', async () => {
      const r = await api('/api/update', { method: 'POST', token,
        body: { type: 'styling', filters: sheetId,
          data: { value: '* { display: none }' } } });
      check(r.status === 200, `hiding everything: HTTP ${r.status} ${r.text.slice(0, 120)}`);
      await open(ep, 'app?type=examples');
      await until(async () => ep.evaluate(() => Array.from(document.body.children)
        .every((el) => getComputedStyle(el).display === 'none')),
      'the hiding stylesheet did not apply');
      // the way out: the query switch, then the Styling row, then back
      const sel = '[data-dui-form="update-form"] [data-dui-field="value"] textarea';
      await open(ep, `app?type=styling&id=${sheetId}&mode=edit`, '?nostyle=1');
      await waitView(ep, 'edit', 'styling');
      same(await attr(ep, 'data-dui-safe-mode'), 'true', 'safe mode');
      same((await styleState(ep)).count, 0, 'nothing installed in safe mode');
      await ep.fill(sel, DOC_CSS);
      await ep.click('[data-dui-control="update"]');
      await waitView(ep, 'record', 'styling');
      await open(ep, 'app?type=examples', '?nostyle=0');
      await waitView(ep, 'list', 'examples');
      same(await attr(ep, 'data-dui-safe-mode'), null, 'safe mode after ?nostyle=0');
      check((await styleState(ep)).count === 1, 'the repaired stylesheet is not installed');
      check(await ep.evaluate(() => getComputedStyle(document.querySelector('.dui-shell')).display !== 'none'),
        'the app is still hidden');
    });

    // ---- /p/ with JavaScript off
    await step('/p/ with JavaScript off', async () => {
      const nojs = await newContext({ javaScriptEnabled: false,
        viewport: { width: 1280, height: 900 } }, 'no-js');
      const p = await nojs.newPage();
      // with no script the browser renders what the server wrote; the
      // document is read as text for its shape
      await p.goto(`${BASE.origin}/p/`, { waitUntil: 'load', timeout: TIMEOUT });
      const html = await (await fetch(`${BASE.origin}/p/`)).text();
      const article = html.slice(html.indexOf('<article'), html.indexOf('</article>'));
      check((article.match(/<h1/g) ?? []).length === 1, `the article's h1 count in ${article.length} characters`);
      check(article.includes(`<h1>${HEADLINE}</h1>`), 'the fragment headline is not the article headline');
      check(article.includes('<div class="html-body">'), 'no fragment wrapper');
      check(article.includes('href="/#/app?type=examples"'), 'no app link');
      check(!html.includes('data-dui-') && !/class="[^"]*\bdui-/.test(html),
        'the public document carries the app contract');
      check(!html.includes('dui-site-stylesheet'), 'the public document carries the stylesheet');
      // the image loads (a real file, authorized) — the browser fetches it
      const img = p.locator('article .html-body img').first();
      check(await img.count() === 1, 'no image in the document');
      const loaded = await nojs.request.get(`${BASE.origin}${await img.getAttribute('src')}`);
      check(loaded.status() === 200 && (await loaded.body()).length > 0,
        `the image: HTTP ${loaded.status()}`);
      const index = await (await fetch(`${BASE.origin}/p/examples/`)).text();
      check(index.includes('hw-one') || index.includes('Alpha'),
        'the examples index names none of the seeded records');
    });

    await step('/p/files/ authorizes each request', async () => {
      const pub = await fetch(`${BASE.origin}/p/files/images/hw-one.png`);
      const priv = await fetch(`${BASE.origin}/p/files/images/hw-private.png`);
      check(pub.status === 200, `the public image: HTTP ${pub.status}`);
      check(priv.status === 404, `the private image to a guest: HTTP ${priv.status}`);
    });

    await step('no off-origin loads', async () => {
      const bad = offOrigin();
      check(bad.length === 0, bad.slice(0, 5).join('; '));
    });
  } finally {
    try { if (browser) await browser.close(); } catch { /* closing */ }
    await restore();
  }

  // ---- the report
  const failed = steps.filter((s) => !s.ok);
  const lines = [
    `html-css-acceptance — ${new Date().toISOString()}`,
    `app: ${BASE.origin}  model: ${MODEL}  user: ${USER}`,
    `seeded: ${seeded.examples.length} examples, ${seeded.images.length} images, `
      + `${seeded.tags.length} tags, home ${seeded.home?.created ? 'created' : 'overwritten'}, `
      + `stylesheet ${seeded.stylesheet?.created ? 'created' : 'overwritten'} — all restored`,
    ...steps.map((s) => `${s.ok ? 'ok  ' : 'FAIL'} ${s.name}${s.detail ? ` — ${s.detail}` : ''}`),
    `${steps.length - failed.length}/${steps.length} steps passed; `
      + `${requests.length} browser requests, all on-origin unless a step says otherwise`,
  ];
  const report = lines.join('\n');
  fs.writeFileSync(path.join(OUT, 'report.txt'), `${report}\n`);
  process.stdout.write(`\n${report}\n`);
  process.exit(failed.length ? 1 : 0);
}

main().catch((e) => {
  process.stderr.write(`html-css-acceptance: ${String(e?.stack ?? e).split('\n')[0]}\n`);
  // main's finally has restored what it seeded; a failure before that
  // point wrote nothing.
  process.exit(2);
});
