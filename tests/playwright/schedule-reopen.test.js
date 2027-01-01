// Suggest a schedule, opened a second time.  The dialog's form was built when
// the drug chosen in it changed and at no other time, and a browser draws an
// output it is handed again with the last value it was sent: so a second
// opening for the same drug drew the first opening's form, whatever had been
// changed in between, while Suggest read its entries in the time format in
// force.  In days the form's own hold-to time was 182; after the Time units
// were set to weeks the same form came back and its 182 was refused as 182
// weeks (Devin's browser check of pull request 1494's preview, 2026-12-31).
//
// The form is now built for each showing, in the flush that asks for the
// dialog, and the dialog is shown after it (R/tdm-schedule-server.R).  A
// server test cannot see what a browser draws from its own memory, which is
// what these cases are for: every frame from the click on is read, and none
// may show the last showing's form or result.
//
//   node tests/playwright/run.js schedule-reopen.test.js

'use strict';

const { test, before, after } = require('node:test');
const assert = require('node:assert/strict');
const playwright = require('playwright');
const H = require('./harness');

const URL = process.env.STANPUMPR_URL;
if (!URL) throw new Error('STANPUMPR_URL is not set: run the suite through run.js');

// STANPUMPR_BROWSER: chromium (the default), firefox or webkit
const BROWSER = process.env.STANPUMPR_BROWSER || 'chromium';

let browser;
before(async () => { browser = await playwright[BROWSER].launch(); });
after(async () => { await browser.close(); });

// The teaching case Devin's check used: amiodarone in days, a level at day 28
async function openCase(context) {
  const page = await context.newPage();
  page.pageErrors = [];
  page.on('pageerror', e => page.pageErrors.push(e.message));
  await page.goto(URL + '?scenario=amiodarone-level-taper', { waitUntil: 'networkidle' });
  await page.waitForSelector('#PlotSimulation img', { timeout: 120000 });
  await H.settle(page, 1000);
  return page;
}

// What the dialog shows now: the form's time unit and three of its times, the
// level it says it was fitted to, and whether a result is under it
const shown = page => page.evaluate(() => {
  const label = id => {
    const l = document.querySelector('label[for="' + id + '"]');
    return l ? l.textContent.trim() : null;
  };
  const value = id => { const e = document.getElementById(id); return e ? e.value : null; };
  const first = document.querySelector('#tdmScheduleForm p');
  const result = document.getElementById('tdmScheduleResult');
  return {
    start: label('tdmScheduleStart'), startAt: value('tdmScheduleStart'),
    reachBy: value('tdmScheduleReachBy'), hold: label('tdmScheduleHoldTo'),
    holdTo: value('tdmScheduleHoldTo'),
    fitted: first ? first.textContent.trim() : null,
    result: result ? result.innerText.trim() : ''
  };
});

// Ask for the dialog, and keep every different thing it shows from the click
// on, frame by frame: the form's first label and hold-to time, and whether a
// result is drawn
async function openWatched(page) {
  await page.evaluate(() => {
    const watch = window.scheduleWatch = { states: [], done: false };
    const read = () => {
      const label = document.querySelector('label[for="tdmScheduleStart"]');
      const hold = document.getElementById('tdmScheduleHoldTo');
      const result = document.getElementById('tdmScheduleResult');
      const state = JSON.stringify({
        dialog: !!document.querySelector('.modal'),
        start: label ? label.textContent.trim() : null,
        holdTo: hold ? hold.value : null,
        result: !!(result && result.innerText.trim())
      });
      if (watch.states[watch.states.length - 1] !== state) watch.states.push(state);
      if (!watch.done) requestAnimationFrame(read);
    };
    requestAnimationFrame(read);
    document.getElementById('tdmScheduleOpen').click();
  });
  await page.waitForSelector('.modal #tdmScheduleStart', { timeout: 60000 });
  // long enough for an answer that comes after the dialog to be drawn
  await H.settle(page, 1500);
  return page.evaluate(() => {
    window.scheduleWatch.done = true;
    return window.scheduleWatch.states.map(s => JSON.parse(s));
  });
}

async function closeDialog(page) {
  await page.click('.modal-footer button[data-dismiss="modal"], .modal-footer button[data-bs-dismiss="modal"]');
  await page.waitForSelector('.modal', { state: 'detached' });
  await H.settle(page);
}

// Suggest, and what came of it: the result's text, or what the page said.
// What the page said before (a scenario loaded, dose times converted) is not
// about the dialog, and is cleared first.
async function suggest(page) {
  await H.clearNotifications(page);
  await page.click('#tdmScheduleSuggest');
  await page.waitForFunction(() => {
    const result = document.getElementById('tdmScheduleResult');
    return (result && result.innerText.trim()) || document.querySelector('.shiny-notification-content');
  }, null, { timeout: 180000 });
  await H.settle(page, 500);
  return { result: (await shown(page)).result, said: await H.notifications(page) };
}

async function setTimeUnits(page, unit) {
  await page.evaluate(u => window.jQuery('#timeUnits')[0].selectize.setValue(u), unit);
  await H.settle(page, 2000);
  await page.waitForSelector('#PlotSimulation img', { timeout: 120000 });
  await H.settle(page, 500);
}

test('opened again after the Time units change, the form is in weeks from its first frame', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 } });
  try {
    const page = await openCase(context);

    // In days: fitted to the level at day 28, the target held to day 182
    const first = await openWatched(page);
    const days = await shown(page);
    assert.equal(days.start, 'Start (days)');
    assert.equal(days.startAt, '28');
    assert.equal(days.holdTo, '182');
    // the dialog comes with its form: no frame shows it without one
    assert.deepEqual(first.filter(s => s.dialog && s.start === null), [],
                     'the dialog was shown before its form: ' + JSON.stringify(first));
    const inDays = await suggest(page);
    assert.deepEqual(inDays.said, []);
    assert.match(inDays.result, /From 28: \d+ mg\/day PO/);
    const dose = inDays.result.match(/From 28: (\d+ mg\/day PO)/)[1];
    await closeDialog(page);

    await setTimeUnits(page, 'weeks');
    const states = await openWatched(page);
    // No frame shows the form of the first showing, or its result
    const formed = states.filter(s => s.start !== null);
    assert.ok(formed.length > 0, 'no form was shown: ' + JSON.stringify(states));
    assert.deepEqual(formed.filter(s => s.start !== 'Start (weeks)' || s.holdTo !== '26'), [],
                     'a frame showed another form: ' + JSON.stringify(states));
    assert.deepEqual(states.filter(s => s.result), [],
                     'a frame showed the last result: ' + JSON.stringify(states));
    const weeks = await shown(page);
    assert.equal(weeks.start, 'Start (weeks)');
    assert.equal(weeks.hold, 'Hold it to (weeks)');
    assert.equal(weeks.startAt, '4');
    assert.equal(weeks.reachBy, '7');
    assert.equal(weeks.holdTo, '26');
    assert.equal(weeks.fitted, 'Fitted to 1 measured level; the last at 4.');

    // The form as shown is taken, and gives the schedule it gave in days
    const inWeeks = await suggest(page);
    assert.deepEqual(inWeeks.said, [], 'the form as shown was refused: ' + inWeeks.said.join(' | '));
    assert.ok(inWeeks.result.includes('From 4: ' + dose),
              'not the schedule of the days: ' + inWeeks.result.slice(0, 200));
    assert.deepEqual(page.pageErrors, []);
  } finally {
    await context.close();
  }
});

test('opened again with nothing changed, the dialog shows its form and no earlier result', async () => {
  const context = await browser.newContext({ viewport: { width: 1280, height: 1000 } });
  try {
    const page = await openCase(context);
    await openWatched(page);
    const before = await shown(page);
    const made = await suggest(page);
    assert.match(made.result, /From 28: \d+ mg\/day PO/);
    await closeDialog(page);

    const states = await openWatched(page);
    assert.deepEqual(states.filter(s => s.result), [],
                     'a frame showed the last result: ' + JSON.stringify(states));
    assert.deepEqual(states.filter(s => s.dialog && s.start === null), [],
                     'the dialog was shown before its form: ' + JSON.stringify(states));
    const again = await shown(page);
    assert.equal(again.result, '');
    assert.deepEqual([again.start, again.startAt, again.reachBy, again.holdTo, again.fitted],
                     [before.start, before.startAt, before.reachBy, before.holdTo, before.fitted]);
    // and what is typed in an open dialog stays while the server answers
    await page.fill('#tdmScheduleHoldTo', '150');
    await page.fill('#tdmScheduleTarget', '1.8');
    await H.settle(page, 1500);
    const typed = await shown(page);
    assert.equal(typed.holdTo, '150');
    assert.equal(await page.inputValue('#tdmScheduleTarget'), '1.8');
    assert.deepEqual(page.pageErrors, []);
  } finally {
    await context.close();
  }
});
