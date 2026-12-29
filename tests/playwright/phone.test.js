// The dose grid on a phone: a smaller suite than dose-grid.test.js, for
// what a phone does differently (a tap instead of a click, a value
// committed by tapping the next cell, the system's own list for a
// <select>).  It runs as an iPhone 15 in Playwright's WebKit, or with
// STANPUMPR_PHONE=android as a Pixel 7 in Chromium (touch, the phone's
// viewport and user agent).
//
// It was first written to run on real phones through BrowserStack (removed
// 2026-11-13), and keeps to the limits Playwright had there on a real
// iPhone, which cost nothing here:
//
// - one browser context and one page for the whole file, so every case
//   starts by loading the app afresh in that page (a new Shiny session each
//   time), where the desktop suite opens a new context per case;
// - no page.$$eval() and no pageerror event: the page is read with
//   page.evaluate(), and script errors are collected by a script added
//   before the app loads (page.addInitScript());
// - the server's state is read with a synchronous request;
// - text goes to a cell (locator.fill()), and a cell is committed by
//   tapping the next one; Enter is the desktop suite's;
// - no clipboard: nothing here is pasted.
//
// One context is also what a phone's browser is: the case a visit leaves is
// kept in the browser (R/session-restore.R, the end of inst/www/app.js), and
// the app opened again at its bare address offers it back in a card that
// covers the page.  Every case here but the last two is about the dose grid
// and starts as a first visit, so the case the one before it left is
// forgotten first (forgetKeptCase()).  Until 2026-12-29 nothing did that, and
// from the second case on the offer lay over the startup menu's Start, so
// seven of the eight cases timed out there: the suite predates the offer and
// is in no default run.  The last two cases are the offer itself, by tap.
//
//   node tests/playwright/run.js phone.test.js
//   STANPUMPR_PHONE=android node tests/playwright/run.js phone.test.js

'use strict';

const { describe, test, before, after, beforeEach, afterEach } = require('node:test');
const assert = require('node:assert/strict');
const playwright = require('playwright');
const H = require('./harness');

if (!process.env.STANPUMPR_URL) throw new Error('STANPUMPR_URL is not set: run the suite through run.js');
// The phone it stands in for
const LOCAL_PHONES = {
  iphone: { engine: 'webkit', device: 'iPhone 15' },
  android: { engine: 'chromium', device: 'Pixel 7' }
};
const LOCAL_PHONE = LOCAL_PHONES[process.env.STANPUMPR_PHONE || 'iphone'];
if (!LOCAL_PHONE) throw new Error('STANPUMPR_PHONE is iphone or android');
const APP = process.env.STANPUMPR_URL;
// Where the page keeps the case (CASE_KEY in inst/www/app.js)
const CASE_KEY = 'stanpumpR.case';
// A page of the app's own origin that starts no session: its stylesheet
const QUIET_PAGE = new URL('stanpumpr-assets/app.css', APP).href;

// The startup table: propofol (bolus, infusion), fentanyl, remifentanil
// (bolus, infusion), rocuronium; then blank rows
const FENTANYL = 2;
const FIRST_BLANK = 6;

const ROOT = '#doseGrid';
const row = r => `${ROOT} tbody tr:nth-child(${r + 1})`;
const input = (r, c) => `${row(r)} td:nth-child(${c + 1}) input`;
const unitCell = r => `${row(r)} td:nth-child(4)`;
const unitSelect = r => `${row(r)} td:nth-child(4) select`;

let browser, context, page;

before(async () => {
  browser = await playwright[LOCAL_PHONE.engine].launch();
  context = await browser.newContext(playwright.devices[LOCAL_PHONE.device]);
  page = await context.newPage();
  await page.addInitScript(() => {
    window.__errors = [];
    window.addEventListener('error', e => window.__errors.push(String(e.message)));
    window.addEventListener('unhandledrejection', e => window.__errors.push(String(e.reason)));
  });
});

// With no browser (the launch failed, and that error is the one to report)
// there is nothing to close
after(async () => {
  if (browser) await browser.close();
});

// The case the visit before left in the browser, forgotten.  The page goes
// first to one of the app's own origin that starts no session: the session
// before is then closed and can keep nothing more, and the storage reached
// from there is the app's
async function forgetKeptCase() {
  await page.goto(QUIET_PAGE, { waitUntil: 'load' });
  await page.evaluate(key => {
    window.localStorage.removeItem(key);
    window.sessionStorage.removeItem(key);
  }, CASE_KEY);
}

// The case the browser holds for the app, or null
async function keptCase() {
  return page.evaluate(key => {
    const raw = window.localStorage.getItem(key);
    return raw ? JSON.parse(raw) : null;
  }, CASE_KEY);
}

// The startup menu's four drugs ticked and Started
async function startWithDefaultDrugs() {
  await page.waitForSelector('#startup_ok', { timeout: 120000 });
  await page.evaluate(ds => {
    for (const d of ds) {
      const box = document.querySelector('.modal input[type=checkbox][value="' + d + '"]');
      box.checked = true;
      window.jQuery(box).trigger('change');
    }
  }, H.DEFAULT_DRUGS);
  await tapOn('#startup_ok');
  await page.waitForFunction(() => !document.querySelector('.modal.show'), null, { timeout: 60000 });
  await waitForRows(rows => rows.length > FIRST_BLANK && rows[0][0] === 'propofol');
  await H.settle(page);
  await openDoseTable();
}

// The app loaded afresh as a first visit, the startup menu's four drugs
// ticked and Started
beforeEach(async () => {
  await forgetKeptCase();
  await page.goto(APP, { waitUntil: 'load' });
  await startWithDefaultDrugs();
  // a first visit is offered nothing
  assert.equal(await page.evaluate(() => !!document.getElementById('session-restore')), false,
               'a case was offered on a first visit');
});

// On a phone the dose table's sidebar starts collapsed: a user opens it with
// its toggle (the arrow at the top right), as this does
async function openDoseTable() {
  if (await page.isVisible(input(0, 0))) return;
  const id = await page.evaluate(() => document.querySelector('aside.dose-sidebar').id);
  await tapOn(`.collapse-toggle[aria-controls="${id}"]`);
  await page.waitForSelector(input(0, 0), { state: 'visible', timeout: 15000 });
  await H.settle(page, 300);
}

// Whatever a case did, the session must still be there and no script must
// have failed
afterEach(async () => {
  const state = await page.evaluate(() => ({
    connected: !!(window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected()),
    errors: window.__errors || []
  }));
  assert.ok(state.connected, 'the Shiny session was closed');
  assert.deepEqual(state.errors, [], 'the page raised script errors');
});

// What the grid shows, row by row: Drug, Time, Dose, Units
// The page reloads itself, and this waits until the new page is up: a
// marker set before the reload is gone, and Shiny is connected.  A call made
// while the page unloads can fail, and is tried again
async function reloadInPage(timeout = 60000) {
  await page.evaluate(() => { window.__beforeReload = true; setTimeout(() => location.reload(), 50); });
  const deadline = Date.now() + timeout;
  while (Date.now() < deadline) {
    await page.waitForTimeout(500);
    // a connected Shiny is what the case needs
    const ready = await page.evaluate(() => !window.__beforeReload &&
      !!(window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected())).catch(() => false);
    if (ready) return;
  }
  throw new Error('the page did not reload within ' + timeout + ' ms');
}

async function readRows() {
  return page.evaluate(sel => Array.from(document.querySelectorAll(sel + ' tbody tr')).map(tr => {
    const tds = tr.querySelectorAll('td');
    return [tds[0].querySelector('input').value, tds[1].querySelector('input').value,
            tds[2].querySelector('input').value,
            tds[3].querySelector('.dose-grid-unit-text').textContent.replace(/ /g, ' ')];
  }), ROOT);
}

async function waitForRows(predicate, timeout = 30000) {
  const deadline = Date.now() + timeout;
  let rows;
  while (Date.now() < deadline) {
    rows = await readRows();
    if (predicate(rows)) return rows;
    await page.waitForTimeout(250);
  }
  throw new Error('grid never reached the expected state; it shows ' + JSON.stringify(rows));
}

async function notifications() {
  return page.evaluate(() => Array.from(document.querySelectorAll(
    '#shiny-notification-panel .shiny-notification-content-text')).map(n => n.textContent));
}

// Both the screen and the server's draft hold `expected` in row r
async function holds(r, expected) {
  const same = x => JSON.stringify(x) === JSON.stringify(expected);
  await waitForRows(rows => same(rows[r]));
  await waitForDraft(d => same(d[r]));
}

// A tap on a cell, the text, then a tap on the next cell: how a phone
// enters a value, the grid committing the cell as the focus leaves it
// (onFocusOut in dose-grid.js).  Enter is the desktop suite's
// (dose-grid.test.js)
async function enter(r, c, text) {
  await tapOn(input(r, c));
  await typeInto(input(r, c), text);
  await tapOn(input(r, c === 1 ? 2 : 1));
  await H.settle(page, 300);
}

// A tap on a selector or a locator
async function tapOn(target) {
  const locator = typeof target === 'string' ? page.locator(target) : target;
  await locator.tap();
}

async function typeInto(selector, text) {
  await page.locator(selector).fill(text);
}

// The server's state (exportTestValues(), test mode), read with a
// synchronous request
async function serverState() {
  const text = await page.evaluate(() => {
    const u = window.Shiny.shinyapp.getTestSnapshotBaseUrl({ fullUrl: true }) + '&input=0&output=0&export=1&format=json';
    const x = new XMLHttpRequest();
    x.open('GET', u, false);
    x.send();
    return x.responseText;
  });
  const json = JSON.parse(text).export;
  const rowsOf = t => (t && t.Drug) ? t.Drug.map((d, i) => [d, t.Time[i], t.Dose[i], t.Units[i]]) : [];
  return { draft: rowsOf(json.doseTableDraft), table: rowsOf(json.doseTable) };
}

async function waitForDraft(predicate, timeout = 30000) {
  const deadline = Date.now() + timeout;
  let state;
  while (Date.now() < deadline) {
    state = await serverState();
    if (predicate(state.draft)) return state;
    await page.waitForTimeout(250);
  }
  throw new Error('server draft never reached the expected state; it holds ' + JSON.stringify(state && state.draft));
}

describe('the dose grid on a phone', () => {
  test('the startup menu fills the dose table', async () => {
    const rows = await readRows();
    assert.deepEqual(rows.slice(0, FIRST_BLANK).map(r => r[0]),
                     ['propofol', 'propofol', 'fentanyl', 'remifentanil', 'remifentanil', 'rocuronium']);
    assert.deepEqual(rows[FENTANYL], ['fentanyl', '0', '0', 'mcg']);
  });

  // What is typed after a tap must replace the value, not add to it, and the
  // tap must leave the row menu closed.  The menu bug this guards against
  // (a tap that selected a cell's text sent a contextmenu event at once,
  // Gemini's final pass, 2026-11-06) was mobile Chromium's: WebKit sends no
  // contextmenu on a tap, so with the guard in dose-grid.js removed this case
  // still passes here (checked 2026-11-09).  dose-grid.test.js catches that
  // bug under Chromium's touch emulation; this checks only that an iPhone
  // tap behaves
  test('a tap selects the whole value without opening the row menu', async () => {
    await tapOn(input(0, 2));
    await H.settle(page, 500);
    const state = await page.evaluate(sel => {
      const el = document.querySelector(sel);
      const menu = document.querySelector('.dose-grid-menu');
      return {
        focused: document.activeElement === el,
        selected: [el.selectionStart, el.selectionEnd, el.value.length],
        menuOpen: !!menu && !menu.hidden
      };
    }, input(0, 2));
    assert.ok(state.focused, 'the tapped cell has the focus');
    assert.equal(state.selected[0], 0, 'the selection starts at the beginning');
    assert.equal(state.selected[1], state.selected[2], 'the selection runs to the end');
    assert.equal(state.menuOpen, false, 'a tap opened the row menu');
  });

  test('a dose typed after a tap replaces the old one, on the screen and on the server', async () => {
    await enter(FENTANYL, 2, '25');
    await holds(FENTANYL, ['fentanyl', '0', '25', 'mcg']);
  });

  test('an entry a number cannot hold is refused, said, and the dose kept', async () => {
    await enter(FENTANYL, 2, '25');
    await holds(FENTANYL, ['fentanyl', '0', '25', 'mcg']);
    await enter(FENTANYL, 2, '4,5');
    await page.waitForTimeout(500);
    await holds(FENTANYL, ['fentanyl', '0', '25', 'mcg']);
    const notes = await notifications();
    assert.ok(notes.some(n => n.includes('"4,5" was not accepted')), JSON.stringify(notes));
  });

  test('the drug list offers the drugs that match, and a tap on one chooses it', async () => {
    await tapOn(input(FIRST_BLANK, 0));
    await typeInto(input(FIRST_BLANK, 0), 'fent');
    const option = page.locator(`${ROOT} [role=listbox]:not([hidden]) [role=option]`).filter({ hasText: /^fentanyl$/ });
    await option.waitFor({ state: 'visible', timeout: 15000 });
    await tapOn(option);
    await H.settle(page, 300);
    await holds(FIRST_BLANK, ['fentanyl', '0', '0', 'mcg']);
  });

  // A tap on a Units cell anywhere but its arrow was suppressed, so its list
  // never opened (Gemini's final pass, 2026-11-06).  The list that opens is
  // the system's own, which a test cannot drive, so the unit is then chosen
  // as the list would choose it (selectOption)
  test('a tap on Units reaches its list, and a unit chosen there is stored', async () => {
    await page.evaluate(() => {
      window.__mousedown = [];
      window.addEventListener('mousedown', e => window.__mousedown.push(e.defaultPrevented));
    });
    // the cell's centre, clear of the arrow at its right
    await tapOn(unitCell(FENTANYL));
    await H.settle(page, 300);
    const prevented = await page.evaluate(() => window.__mousedown);
    assert.ok(prevented.length > 0, 'the tap sent no mousedown, so this checked nothing');
    assert.ok(!prevented.includes(true), 'the tap on Units was suppressed: ' + JSON.stringify(prevented));
    const units = await page.evaluate(sel => Array.from(document.querySelectorAll(sel + ' option'))
      .map(o => o.value).filter(u => u !== ''), unitSelect(FENTANYL));
    const other = units.find(u => u !== 'mcg');
    assert.ok(other, 'fentanyl offers more than one unit: ' + JSON.stringify(units));
    await page.locator(unitSelect(FENTANYL)).selectOption(other);
    await H.settle(page, 300);
    await waitForDraft(d => d[FENTANYL][3] === other);
  });

  test('Apply commits the dose and draws the plot', async () => {
    // The startup table's drugs are all at 0, and each is drawn flat (Shafer,
    // 2026-11-19: an empty page on a phone looked like a failure), so there
    // is a plot before the dose is applied
    await page.waitForFunction(() => document.querySelector('#PlotSimulation img'), null, { timeout: 60000 });
    const plotBefore = await page.evaluate(() =>
      document.querySelector('#PlotSimulation img').getAttribute('src'));
    await enter(FENTANYL, 2, '50');
    await holds(FENTANYL, ['fentanyl', '0', '50', 'mcg']);
    await page.waitForFunction(() => !document.getElementById('dosetable_apply').disabled, null, { timeout: 15000 });
    await tapOn('#dosetable_apply');
    await H.settle(page, 1000);
    const state = await serverState();
    assert.deepEqual(state.table[FENTANYL], ['fentanyl', '0', '50', 'mcg']);
    await page.waitForFunction(src => {
      const img = document.querySelector('#PlotSimulation img');
      return img && img.getAttribute('src') !== src;
    }, plotBefore, { timeout: 60000 });
  });

  // The link in the address bar after Apply, opened afresh in the same page,
  // restores the table applied.  The page reloads itself (location.reload()),
  // which opens that same address in a new session, and the wait is a poll of
  // page.evaluate()
  test('the bookmark after Apply restores the table applied', async () => {
    await enter(FENTANYL, 2, '357');
    await holds(FENTANYL, ['fentanyl', '0', '357', 'mcg']);
    await page.waitForFunction(() => !document.getElementById('dosetable_apply').disabled, null, { timeout: 15000 });
    await tapOn('#dosetable_apply');
    await page.waitForFunction(() => decodeURIComponent(location.search).includes('357'), null, { timeout: 30000 });
    const link = await page.evaluate(() => location.href);
    await reloadInPage();
    try {
      await waitForRows(rows => rows.some(r => r[2] === '357'), 60000);
    } catch (e) {
      // what the page showed instead, so a failure says why
      const seen = await page.evaluate(l => ({
        sameAddress: location.href === l,
        addressLength: location.href.length,
        readyState: document.readyState,
        shiny: !!(window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected()),
        startupMenu: !!document.getElementById('startup_ok'),
        grid: !!document.querySelector('#doseGrid'),
        body: document.body ? document.body.innerText.slice(0, 200) : null
      }), link).catch(err => ({ evaluateFailed: String(err) }));
      throw new Error(e.message + '\nthe page: ' + JSON.stringify(seen));
    }
    await openDoseTable();
    assert.deepEqual((await readRows())[FENTANYL], ['fentanyl', '0', '357', 'mcg']);
    // the grid shows the draft; the bookmark must restore the applied table
    // too (CodeRabbit, PR #697)
    assert.deepEqual((await serverState()).table[FENTANYL], ['fentanyl', '0', '357', 'mcg']);
  });
});

// A visit that follows another in the same browser: a phone reloads the
// page, or brings back a tab it had discarded, at the address it shows,
// which under stanpumpR.io's frame is the bare one.  The case the visit
// before left is offered in a card over the page, and its two buttons are
// taps here
describe('the case kept from the last visit, on a phone', () => {
  // A dose applied, and the browser holding the case that has it
  async function leaveACase(dose) {
    await enter(FENTANYL, 2, dose);
    await holds(FENTANYL, ['fentanyl', '0', dose, 'mcg']);
    await page.waitForFunction(() => !document.getElementById('dosetable_apply').disabled, null, { timeout: 15000 });
    await tapOn('#dosetable_apply');
    await page.waitForFunction(d => decodeURIComponent(location.search).includes(d), dose, { timeout: 30000 });
    const deadline = Date.now() + 30000;
    let kept = null;
    while (Date.now() < deadline) {
      kept = await keptCase();
      if (kept && typeof kept.url === 'string' && decodeURIComponent(kept.url).includes(dose)) return kept;
      await page.waitForTimeout(250);
    }
    throw new Error('the browser never held the case; it holds ' + JSON.stringify(kept));
  }

  // The app opened again at its bare address, and the offer up
  async function comeBack() {
    await page.goto(APP, { waitUntil: 'load' });
    await page.waitForSelector('#session-restore', { state: 'visible', timeout: 120000 });
    // the startup menu arrives after the offer, and is held under it
    await page.waitForSelector('#startup_ok', { state: 'attached', timeout: 120000 });
    await H.settle(page, 500);
  }

  const offerButton = name => page.locator('#session-restore button').filter({ hasText: name });

  test('it is offered over the startup menu, and a tap on Restore this case brings it back', async () => {
    const kept = await leaveACase('75');
    await comeBack();
    const offer = await page.evaluate(() => {
      const card = document.getElementById('session-restore');
      const start = document.getElementById('startup_ok');
      return {
        text: card.textContent,
        buttons: Array.from(card.querySelectorAll('button')).map(b => b.textContent),
        // what is under the card cannot be reached while it is up
        startHeld: !!start.closest('[inert]')
      };
    });
    assert.match(offer.text, /Restore your case\?/);
    assert.deepEqual(offer.buttons, ['Restore this case', 'Start fresh']);
    assert.ok(offer.startHeld, 'the startup menu can be reached under the offer');
    await tapOn(offerButton('Restore this case'));
    // the page goes to the kept address, where the case is restored with no
    // startup menu and no second offer
    await page.waitForFunction(url => location.href === url, kept.url, { timeout: 60000 });
    await waitForRows(rows => rows.some(r => r[0] === 'fentanyl' && r[2] === '75'), 60000);
    await openDoseTable();
    assert.deepEqual((await readRows())[FENTANYL], ['fentanyl', '0', '75', 'mcg']);
    assert.deepEqual((await serverState()).table[FENTANYL], ['fentanyl', '0', '75', 'mcg']);
    const after = await page.evaluate(() => ({
      offer: !!document.getElementById('session-restore'),
      menu: !!document.querySelector('.modal.show #startup_ok')
    }));
    assert.deepEqual(after, { offer: false, menu: false });
  });

  test('a tap on Start fresh forgets it, and the startup menu underneath then works', async () => {
    await leaveACase('85');
    await comeBack();
    await tapOn(offerButton('Start fresh'));
    await page.waitForFunction(() => !document.getElementById('session-restore'), null, { timeout: 15000 });
    assert.equal(await keptCase(), null, 'the case was kept after Start fresh');
    const held = await page.evaluate(() => !!document.getElementById('startup_ok').closest('[inert]'));
    assert.equal(held, false, 'the startup menu is still held after the offer has gone');
    // the menu the offer lay over is the ordinary one: the table it fills is
    // the startup table, with nothing of the case that was forgotten
    await startWithDefaultDrugs();
    const rows = await readRows();
    assert.deepEqual(rows[FENTANYL], ['fentanyl', '0', '0', 'mcg']);
    assert.ok(!rows.some(r => r[2] === '85'), 'the forgotten case came back: ' + JSON.stringify(rows.slice(0, FIRST_BLANK)));
  });
});
