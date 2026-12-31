// TDMEngineR's drug link: "?drug=<name>" in the page's address opens the page
// for that one drug (R/tdmEngineApp.R; Steven L. Shafer, 2026-12-31).
//
// The page a browser is served is always TDMEngineR's own: Posit Connect
// Cloud, where it is published, does not give the page build its query
// string.  The server, which the browser tells its address as it connects,
// takes that page's shell out and puts the drug's edition in.  So what only a
// browser can show is what these cases are for: the page hides its shell
// while it waits, and every frame from the first is read, none of which may
// show TDMEngineR's own page on the way to a drug's.
//
// This file is about another app than the rest of the suite, so it starts
// TDMEngineR for itself (STANPUMPR_TDM_URL names one already running):
//
//   node tests/playwright/run.js tdm-drug-link.test.js

'use strict';

const { test, before, after } = require('node:test');
const assert = require('node:assert/strict');
const playwright = require('playwright');
const H = require('./harness');

// STANPUMPR_BROWSER: chromium (the default), firefox or webkit
const BROWSER = process.env.STANPUMPR_BROWSER || 'chromium';

let browser, app, URL;
before(async () => {
  URL = process.env.STANPUMPR_TDM_URL;
  if (!URL) {
    app = await H.startApp(7401, 'run_tdm_app()');
    URL = app.url;
  }
  browser = await playwright[BROWSER].launch();
});
after(async () => {
  if (browser) await browser.close();
  if (app) app.stop();
});

// A page at `query`, with what is on screen noted at every frame from the
// first: no shell, a hidden one, or the heading shown and whether the menu
// that chooses a drug is beside it
async function open(context, query) {
  const page = await context.newPage();
  page.pageErrors = [];
  page.on('pageerror', e => page.pageErrors.push(e.message));
  page.on('console', m => { if (m.type() === 'error') page.pageErrors.push('console: ' + m.text()); });
  await page.addInitScript(() => {
    window.__seen = [];
    const look = () => {
      const shell = document.querySelector('.tdm-shell');
      const heading = document.querySelector('.tdm-side h3');
      const state = !shell ? 'none'
        : getComputedStyle(shell).visibility === 'hidden' ? 'hidden'
        : (heading ? heading.textContent : '?') + (document.getElementById('tdmDrug') ? ' +menu' : '');
      if (window.__seen[window.__seen.length - 1] !== state) window.__seen.push(state);
      requestAnimationFrame(look);
    };
    requestAnimationFrame(look);
  });
  await page.goto(URL + query, { waitUntil: 'domcontentloaded' });
  await page.waitForFunction(() => window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected(),
                             null, { timeout: 120000 });
  await page.waitForFunction(() => !document.documentElement.classList.contains('tdm-link-pending'),
                             null, { timeout: 30000 });
  await H.settle(page, 800);
  return page;
}

const seen = page => page.evaluate(() => window.__seen);

const shown = page => page.evaluate(() => {
  const text = sel => { const e = document.querySelector(sel); return e ? e.textContent.replace(/\s+/g, ' ').trim() : null; };
  const value = id => { const e = document.getElementById(id); return e ? e.value : null; };
  return {
    title: document.title, heading: text('.tdm-side h3'),
    shells: document.querySelectorAll('.tdm-shell').length,
    menu: !!document.getElementById('tdmDrug'),
    notice: text('.tdm-notice'),
    noticeLinks: Array.from(document.querySelectorAll('.tdm-notice a')).map(a => a.getAttribute('href')),
    examples: Array.from(document.querySelectorAll('#tdmExample option')).map(o => o.value),
    sliders: [value('tdmPkCV'), value('tdmVolCV'), value('tdmResCV')],
    unit: value('tdmUnit'), estimate: text('#tdmEstimate'),
    grids: document.querySelectorAll('#tdmDosesGrid table').length + document.querySelectorAll('#tdmLevelsGrid table').length
  };
});

async function loadExample(page) {
  await page.click('#tdmExampleLoad');
  await page.waitForFunction(() => /Clearance x/.test((document.getElementById('tdmEstimate') || {}).textContent || ''),
                             null, { timeout: 120000 });
  await H.settle(page, 500);
}

test('a drug\'s link opens the page for that drug, and TDMEngineR\'s own page is never seen', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 } });
  const page = await open(context, '?drug=Tacrolimus');
  const s = await shown(page);
  assert.equal(s.heading, 'TDMEngineR: tacrolimus');
  assert.equal(s.title, 'TDMEngineR: tacrolimus', 'the tab is named for the edition');
  assert.equal(s.shells, 1, 'one shell: the drug\'s in place of the page\'s own');
  assert.equal(s.menu, false, 'no control chooses the drug');
  assert.equal(s.notice, null);
  assert.equal(s.grids, 2, 'the doses and the levels grids are drawn in the new shell');
  assert.deepEqual(s.examples, ['tacrolimus-trough-guided']);
  assert.equal(s.unit, 'days', 'the page opens in the unit its teaching case needs');

  // every frame: hidden, or the drug's own page.  TDMEngineR's page, with its
  // drug menu, is what must not have been on screen
  const frames = await seen(page);
  assert.ok(frames.length > 0);
  for (const f of frames)
    assert.ok(f === 'none' || f === 'hidden' || f === 'TDMEngineR: tacrolimus', 'seen on the way: ' + JSON.stringify(frames));
  assert.equal(frames[frames.length - 1], 'TDMEngineR: tacrolimus');

  // The parameter's name written encoded is the parameter all the same: the
  // server opens the drug for it, so the page must hide its shell for it too
  // (CodeRabbit's review of pull request 1502: it showed TDMEngineR's own
  // page until the server had replaced it)
  const encoded = await open(context, '?%64rug=tacrolimus');
  assert.equal((await shown(encoded)).heading, 'TDMEngineR: tacrolimus');
  const encodedFrames = await seen(encoded);
  for (const f of encodedFrames)
    assert.ok(f === 'none' || f === 'hidden' || f === 'TDMEngineR: tacrolimus', 'seen on the way: ' + JSON.stringify(encodedFrames));
  assert.deepEqual(encoded.pageErrors, []);
  await encoded.close();

  // The page works as that drug's: its teaching case loads and is fitted as
  // its scenario's page says, a clearance 0.69 of the model's.  It is loaded
  // with the page set to hours, whose plot ends at a day: the page moves to
  // the unit the case needs, where its level on the fifth day is fitted
  // rather than set aside
  await page.evaluate(() => document.getElementById('tdmUnit').selectize.setValue('hours'));
  await H.settle(page, 500);
  assert.equal(await page.inputValue('#tdmUnit'), 'hours');
  await loadExample(page);
  const fitted = await shown(page);
  assert.equal(fitted.unit, 'days');
  assert.match(fitted.estimate, /Clearance x 0\.69, volume x 1\.05 \(from 1 level\)/);
  assert.doesNotMatch(fitted.estimate, /not used/);
  assert.ok(await page.evaluate(() => !!document.querySelector('#tdmPlot img')), 'the plot is drawn');
  assert.deepEqual(page.pageErrors, []);
  await context.close();
});

test('a case\'s covariate goes with it: voriconazole\'s intermediate metabolizer', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 } });
  const page = await open(context, '?drug=voriconazole');
  assert.equal(await page.inputValue('#tdmCov_cyp2c19'), 'normal', 'the page opens at the model\'s default');
  await loadExample(page);
  assert.equal(await page.inputValue('#tdmCov_cyp2c19'), 'intermediate');
  assert.match((await shown(page)).estimate, /Clearance x 0\.56/);
  assert.deepEqual(page.pageErrors, []);
  await context.close();
});

test('amiodarone\'s link is AmiodaroneR\'s own page', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 } });
  const page = await open(context, '?drug=amiodarone');
  const s = await shown(page);
  assert.equal(s.heading, 'AmiodaroneR');
  assert.equal(s.title, 'AmiodaroneR');
  assert.equal(s.menu, false);
  // its own starting values, from the variability registry, and its own units
  assert.deepEqual(s.sliders, ['33', '100', '29']);
  assert.equal(s.unit, 'days');
  // (the menu's widget keeps only the chosen option in the page, so its own list is read)
  assert.deepEqual(await page.evaluate(() => Object.keys(document.getElementById('tdmUnit').selectize.options)),
                   ['days', 'weeks']);
  for (const f of await seen(page)) assert.ok(f === 'none' || f === 'hidden' || f === 'AmiodaroneR', f);
  assert.deepEqual(page.pageErrors, []);
  await context.close();
});

test('a name the page has not is said, and the page opens as it always does', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 } });
  // Shafer's own example, as he typed it: cefazolin, which is in stanpumpR's
  // library and has no range drawn, one letter out
  let page = await open(context, '?drug=cefazolim');
  let s = await shown(page);
  assert.equal(s.heading, 'TDMEngineR');
  assert.equal(s.title, 'TDMEngineR');
  assert.equal(s.menu, true, 'the page offers its drugs');
  // read as the page shows it: no blank before the comma that follows the name
  assert.match(s.notice, /^TDMEngineR has no drug named "cefazolim"\. The nearest name in stanpumpR's library is cefazolin, which TDMEngineR does not offer/);
  assert.match(s.notice, /library: stanpumpR\. Choose a drug below\.$/);
  assert.ok(!s.noticeLinks.some(h => /drug=/.test(h)), 'nothing is offered that the page cannot open');
  assert.deepEqual(page.pageErrors, []);
  await page.close();

  // one letter out of a drug the page has: said, the drug offered as a link,
  // and not opened
  page = await open(context, '?drug=tacrolimis');
  s = await shown(page);
  assert.equal(s.heading, 'TDMEngineR');
  assert.match(s.notice, /Did you mean tacrolimus\? Choose a drug below\.$/);
  assert.deepEqual(s.noticeLinks, ['?drug=tacrolimus']);
  await Promise.all([page.waitForNavigation({ waitUntil: 'domcontentloaded' }), page.click('.tdm-notice a')]);
  await page.waitForFunction(() => (document.querySelector('.tdm-side h3') || {}).textContent === 'TDMEngineR: tacrolimus',
                             null, { timeout: 60000 });
  await page.close();

  // markup in the address is never on the page
  page = await open(context, '?drug=%3Cimg%20src%3Dx%20onerror%3D%22window.__hit%3D1%22%3E');
  s = await shown(page);
  assert.equal(s.notice, 'This link names a drug in a way TDMEngineR cannot read. Choose a drug below.');
  assert.equal(await page.evaluate(() => window.__hit), undefined);
  assert.equal(await page.evaluate(() => document.querySelectorAll('.tdm-notice img').length), 0);
  assert.deepEqual(page.pageErrors, []);
  await page.close();

  // a value with an "=" of its own is no drug's name, whatever it starts with:
  // Shiny's reader keeps the piece before the second "=", and this opened
  // warfarin's page (Devin's review of pull request 1502)
  page = await open(context, '?drug=warfarin=tacrolimus');
  s = await shown(page);
  assert.equal(s.heading, 'TDMEngineR');
  assert.equal(s.menu, true);
  assert.equal(s.notice, 'This link names a drug in a way TDMEngineR cannot read. Choose a drug below.');
  assert.deepEqual(page.pageErrors, []);
  await context.close();
});

test('with no drug named the page is as it was, and links to the page for the drug chosen', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 } });
  const page = await open(context, '');
  const s = await shown(page);
  assert.equal(s.heading, 'TDMEngineR');
  assert.equal(s.menu, true);
  assert.equal(s.notice, null);
  assert.deepEqual(s.sliders, ['35', '35', '23']);
  // never hidden: nothing waits where no drug is named
  assert.deepEqual(await seen(page), ['TDMEngineR +menu']);
  assert.equal(await page.getAttribute('#tdmDrugLink a', 'href'), '?drug=warfarin');
  await Promise.all([page.waitForNavigation({ waitUntil: 'domcontentloaded' }), page.click('#tdmDrugLink a')]);
  await page.waitForFunction(() => (document.querySelector('.tdm-side h3') || {}).textContent === 'TDMEngineR: warfarin',
                             null, { timeout: 60000 });
  // and from a drug's page, back to the page that offers every drug
  await H.settle(page, 500);
  await Promise.all([page.waitForNavigation({ waitUntil: 'domcontentloaded' }),
                     page.click('.tdm-side a[href="./"]')]);
  await page.waitForFunction(() => !!document.getElementById('tdmDrug'), null, { timeout: 60000 });
  assert.equal(new globalThis.URL(page.url()).search, '');
  assert.deepEqual(page.pageErrors, []);
  await context.close();
});
