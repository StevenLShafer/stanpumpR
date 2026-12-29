// To the Help tab and back.  The page measures the plot's section and sends
// its width (input$plotWidth), and while the Help tab is open the section is
// not on screen and measures 0.  That 0 was sent as a width, the server
// called it invalid, and coming back showed "The simulation could not be
// drawn. Invalid plot width." until the real width had arrived and the plot
// had been drawn again (Devin's browser QA of pull request 1478, 2026-12-28).
// The page no longer sends it (watchPlotWidth() in inst/www/app.js), and the
// server keeps the width it has for a browser that still does (plotWidth()
// in R/app_server.R), which the second case holds by serving the page the
// script's old observer.
//
//   node tests/playwright/run.js help-return.test.js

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

// What the page sends as the plot's width, every value or error the plot is
// given, and anything the plot area says in words, each with the part of the
// case it happened in
const watch = page => page.evaluate(() => {
  window.plotLog = { phase: 'before', widths: [], events: [], said: [], last: performance.now() };
  const log = window.plotLog;
  const send = window.Shiny.setInputValue;
  window.Shiny.setInputValue = function (name, value) {
    if (name === 'plotWidth') log.widths.push(value);
    return send.apply(this, arguments);
  };
  window.jQuery(document).on('shiny:value shiny:error', e => {
    if (e.name !== 'PlotSimulation') return;
    log.events.push(log.phase + ' ' + e.type);
    log.last = performance.now();
  });
  log.timer = setInterval(() => {
    const text = ((document.querySelector('#PlotSimulation') || {}).innerText || '').trim();
    if (text && log.said.indexOf(text) < 0) log.said.push(text);
  }, 25);
});
const phase = (page, name) => page.evaluate(n => { window.plotLog.phase = n; }, name);
const seen = page => page.evaluate(() => {
  const log = window.plotLog;
  return { widths: log.widths, events: log.events, said: log.said };
});

// Until the plot has been given nothing new for `ms`: as a session starts the
// page measures the plot's height more than once and the plot is drawn for
// each, and one of those arriving late must not pass for a redraw on the way
// back from Help
const quiet = (page, ms) => page.waitForFunction(
  wait => performance.now() - window.plotLog.last > wait, ms, { timeout: 120000 });

// Until the server has answered everything the page has sent it so far, and
// the page has taken the answers.  The first visit to Help starts the help's
// search index, built in slices on the one R thread, so the server's answer
// to coming back can be seconds late: without this the message this file is
// about arrived after the part of the case that looks for it.  The snapshot
// is a request to the same R process, answered in its turn.
async function answered(page) {
  await H.settle(page, 300);
  await H.serverState(page);
  await H.settle(page, 500);
}

// To Help and back, then a real change of the window's width
async function helpAndBack(page) {
  await page.waitForSelector('#PlotSimulation img', { timeout: 60000 });
  await H.settle(page, 500);
  await watch(page);
  await quiet(page, 4000);
  await phase(page, 'help');
  await page.getByRole('tab', { name: 'Help' }).click();
  await answered(page);
  await phase(page, 'back');
  await page.getByRole('tab', { name: 'Simulator' }).click();
  await answered(page);
  const back = await seen(page);
  const drawn = await page.locator('#PlotSimulation img').count();
  await phase(page, 'resized');
  await page.setViewportSize({ width: 1000, height: 900 });
  await page.waitForFunction(() => window.plotLog.events.indexOf('resized shiny:value') >= 0,
                             null, { timeout: 60000 });
  await answered(page);
  return { back, drawn, resized: await seen(page) };
}

function check(result, oldScript) {
  const { back, drawn, resized } = result;
  // Nothing is said in the plot's place, and the plot is there
  assert.deepEqual(back.said, [], 'the plot area said: ' + back.said.join(' | '));
  assert.equal(drawn, 1, 'the plot is not on the page after coming back');
  // Coming back is no change of width, so the plot is not drawn again
  assert.deepEqual(back.events.filter(e => e.startsWith('back ')), [],
                   'the plot was given a new value on the way back');
  if (oldScript) {
    // the old observer does send the 0, which is what this case is for
    assert.ok(back.widths.indexOf(0) >= 0, 'the old observer sent no 0: ' + JSON.stringify(back.widths));
  } else {
    assert.ok(back.widths.every(w => w > 0), 'a width of 0 was sent: ' + JSON.stringify(back.widths));
  }
  // A real change of width is still sent and drawn, and still says nothing
  const last = resized.widths[resized.widths.length - 1];
  assert.ok(last > 0 && last !== back.widths.filter(w => w > 0).pop() || resized.widths.length > back.widths.length,
            'the new width was not sent: ' + JSON.stringify(resized.widths));
  assert.deepEqual(resized.said, [], 'the plot area said: ' + resized.said.join(' | '));
}

test('back from Help the plot is as it was: nothing said, nothing drawn again', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 900 } });
  try {
    const page = await H.openSession(context, URL, adapter, ['propofol']);
    check(await helpAndBack(page), false);
    assert.deepEqual(page.pageErrors, []);
  } finally {
    await context.close();
  }
});

test('a browser that still holds the old script is answered the same way', async () => {
  // app.js is loaded with no version in its address, so a browser may use the
  // copy it has: the observer as it was, which sends the 0
  const context = await browser.newContext({ viewport: { width: 1280, height: 900 } });
  try {
    let served = false;
    await context.route('**/stanpumpr-assets/app.js', async route => {
      const response = await route.fetch();
      const now = await response.text();
      const old = now.replace('if (!plotWidthOnScreen(width)) return;', '');
      served = old !== now;
      await route.fulfill({ response, body: old });
    });
    const page = await H.openSession(context, URL, adapter, ['propofol']);
    assert.ok(served, 'the script was not served without its rule: the case tests nothing');
    check(await helpAndBack(page), true);
  } finally {
    await context.close();
  }
});
