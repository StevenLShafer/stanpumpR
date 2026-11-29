// Back to the app from a page it linked to: the browser restored its form
// fields onto the wrong controls (selectize rebuilds the selects and Shiny
// adds controls, so their order differs from the page it saved), and the
// Time Display came back as Actual time with a Procedure start of "0", the
// plot replaced by a clock-time error (Devin's browser QA of PR 1043,
// 2026-11-29).  withoutFormRestore() in R/app_ui.R turns that restore off,
// and the page is rebuilt from its address, the bookmark of what was shown.
//
//   node tests/playwright/run.js back-navigation.test.js

'use strict';

const { test, before, after } = require('node:test');
const assert = require('node:assert/strict');
const playwright = require('playwright');
const H = require('./harness');

const URL = process.env.STANPUMPR_URL;
if (!URL) throw new Error('STANPUMPR_URL is not set: run the suite through run.js');
const adapter = require('./adapters/native');

// STANPUMPR_BROWSER: chromium (the default), firefox or webkit
const BROWSER = process.env.STANPUMPR_BROWSER || 'chromium';

let browser;
before(async () => { browser = await playwright[BROWSER].launch(); });
after(async () => { await browser.close(); });

const timeSettings = page => page.evaluate(() => ({
  mode: document.querySelector('#timeMode').value,
  start: document.querySelector('#referenceTime').value,
  plot: (document.querySelector('#PlotSimulation') || {}).innerText || ''
}));

test('Back to the app keeps the Time Display and the Procedure start', async () => {
  const context = await browser.newContext();
  try {
    const page = await H.openSession(context, URL, adapter, ['propofol']);
    const before = await timeSettings(page);
    assert.equal(before.mode, 'relative');
    // Away to another page of the same server, then Back
    await page.goto(new globalThis.URL('api', URL).href, { waitUntil: 'load' });
    await page.goBack({ waitUntil: 'networkidle' });
    await H.settle(page, 2000);
    // The session is connected again and has drawn a plot, so an empty plot
    // area cannot pass for one without the error
    assert.ok(await H.connected(page), 'the session did not reconnect after Back');
    await page.waitForSelector('#PlotSimulation img', { timeout: 60000 });
    const after = await timeSettings(page);
    assert.equal(after.mode, 'relative');
    assert.equal(after.start, before.start);
    assert.doesNotMatch(after.plot, /is not a clock time/);
  } finally {
    await context.close();
  }
});
