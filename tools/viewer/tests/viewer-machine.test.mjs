// stanpumpR viewer — the machine screen (machine.js)
//
// Written for stanpumpR by Claude Code (Anthropic), 2026-12-03.
//
// Copyright (c) 2026 Charles Minto and Thomas Schnider
//
// Permission is hereby granted, free of charge, to any person obtaining a copy
// of this software and associated documentation files (the "Software"), to deal
// in the Software without restriction, including without limitation the rights
// to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
// copies of the Software, and to permit persons to whom the Software is
// furnished to do so, subject to the following conditions:
//
// The above copyright notice and this permission notice shall be included in all
// copies or substantial portions of the Software.
//
// THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
// IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
// FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
// AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
// LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
// OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
// SOFTWARE.
//
// The built viewer, inst/www/stanpumpR-viewer.html, is served over HTTP from
// this process and driven in headless Chrome or Edge, as the companion tests
// are. A gas run that carries the whole-machine series (run.machine,
// R/gasMachine.R) offers the machine screen: the M button and the m key open
// it in a window of its own, which shows the run's own numbers at the time
// shown and follows the first window's clock. Any other run offers nothing.
//
// Run them with:  cd tools/viewer/build; npm install; npm test
// The browser is env CHROME_PATH if set, else the first of Chrome, Edge or a
// Linux Chrome/Chromium that exists; with none the suite skips.

import { test, before, after } from 'node:test';
import assert from 'node:assert/strict';
import { createRequire } from 'node:module';
import { existsSync, readFileSync } from 'node:fs';
import { createServer } from 'node:http';
import { fileURLToPath } from 'node:url';
import path from 'node:path';

const require = createRequire(path.resolve(fileURLToPath(import.meta.url), '../../build/package.json'));
const puppeteer = require('puppeteer-core');

const HERE = path.dirname(fileURLToPath(import.meta.url));
const VIEWER = process.env.VIEWER_HTML
  ? path.resolve(process.env.VIEWER_HTML)
  : path.resolve(HERE, '..', '..', '..', 'inst', 'www', 'stanpumpR-viewer.html');
const DRUG = JSON.parse(readFileSync(path.resolve(HERE, '..', 'examples', 'propofol-tci-e.json'), 'utf8'));
const GAS = JSON.parse(readFileSync(path.resolve(HERE, '..', 'examples', 'sevoflurane-washin.json'), 'utf8'));

// The example gas run with a whole-machine part of the shape viewerMachine()
// (R/viewerRun.R) sends: series that change with time, so that a number read
// at one time cannot be another time's, and settings that step half way.
function withMachine(run) {
  const n = run.t.length, half = n >> 1;
  const ramp = (a, b) => run.t.map((_, i) => a + (b - a) * i / (n - 1));
  const step = (a, b) => run.t.map((_, i) => i < half ? a : b);
  const loss = [{ gas: 'oxygen', flow: ramp(0.26, 0.26) }, { gas: 'carbonDioxide', flow: ramp(0.20, 0.22) },
                { gas: 'nitrousOxide', flow: ramp(0, 0) }, { gas: 'sevoflurane', flow: ramp(0.08, 0.02) }];
  const lossTotal = run.t.map((_, i) => loss.reduce((s, l) => s + (l.gas === 'carbonDioxide' ? 0 : l.flow[i]), 0));
  const freshGas = step(6, 1);
  return { ...run, machine: {
    gases: [{ gas: 'oxygen', label: 'O2', inspired: ramp(21, 49), expired: ramp(15, 43) },
            { gas: 'nitrousOxide', label: 'N2O', inspired: ramp(0, 0), expired: ramp(0, 0) },
            { gas: 'sevoflurane', label: 'Sevo', inspired: ramp(0, 2.4), expired: ramp(0, 1.8) }],
    mac: ramp(0, 1.4), age: 40, temperature: ramp(37, 37),
    etCO2: ramp(30, 38), inCO2: 0, spo2: ramp(95, 99), paO2: ramp(90, 180),
    ventilation: ramp(6.2, 6.2), ventilationSet: step(6.2, 6.2), compensated: step(true, true), ieRatio: 2,
    flows: [{ gas: 'nitrousOxide', label: 'N2O', flow: step(0, 0) }, { gas: 'air', label: 'Air', flow: step(3, 0.25) },
            { gas: 'oxygen', label: 'O2', flow: step(3, 0.75) }],
    freshGas, vaporizers: [{ gas: 'sevoflurane', label: 'Sevo', setting: step(3, 2.5) }],
    loss, lossTotal, surplus: 1,
    status: freshGas.map((f, i) => f > lossTotal[i] + 1 ? 1 : f < lossTotal[i] ? -1 : 0) } };
}
const MACHINE = withMachine(GAS);

const BROWSERS = [
  'C:\\Program Files\\Google\\Chrome\\Application\\chrome.exe',
  'C:\\Program Files (x86)\\Microsoft\\Edge\\Application\\msedge.exe',
  '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome',
  '/usr/bin/google-chrome',
  '/usr/bin/chromium',
];
const executablePath = process.env.CHROME_PATH || BROWSERS.find(existsSync);
const skip = executablePath ? false : 'no Chrome or Edge found (set CHROME_PATH)';

let browser, server, base;
before(async () => {
  if (skip) return;
  const html = readFileSync(VIEWER);
  server = createServer((req, res) => {
    if (req.url.split('?')[0] === '/viewer.html') { res.writeHead(200, { 'Content-Type': 'text/html' }); res.end(html); }
    else { res.writeHead(404); res.end(); }
  });
  await new Promise(r => server.listen(0, '127.0.0.1', r));
  base = `http://127.0.0.1:${server.address().port}/viewer.html`;
  browser = await puppeteer.launch({
    executablePath, headless: true,
    args: ['--enable-unsafe-swiftshader', '--use-angle=swiftshader'],
  });
});
after(async () => {
  if (browser) await browser.close();
  if (server) await new Promise(r => server.close(r));
});

const wait = ms => new Promise(r => setTimeout(r, ms));

function watch(page) {
  page.errors = [];
  page.on('pageerror', e => page.errors.push('pageerror: ' + e.message));
  page.on('console', m => {
    if (m.type() === 'error' && !/Failed to load resource/.test(m.text())) page.errors.push('console error: ' + m.text());
  });
  return page;
}
const assertClean = (...pages) => { for (const p of pages) assert.deepEqual(p.errors, [], 'page errors'); };

// A window as stanpumpR's pop-up is; with a run once it arrives.
async function open(t, run, query = '?t=1') {
  const page = watch(await browser.newPage());
  await page.setViewport({ width: 1280, height: 800 });
  await page.goto(base + query, { waitUntil: 'load' });
  await page.waitForFunction('typeof Player !== "undefined" && typeof Companions !== "undefined" && typeof Machine !== "undefined"');
  if (run) assert.equal(await page.evaluate(r => Player.load(r), run), true);
  t.after(() => page.close().catch(() => {}));
  return page;
}

// Press m (a key is a user gesture, so the window is not blocked) and take the machine window.
async function openMachine(t, page, how = 'key') {
  const opened = browser.waitForTarget(x => x.opener() === page.target(), { timeout: 10000 });
  await page.bringToFront();
  if (how === 'key') await page.keyboard.press('m'); else await page.click('#machineWindow');
  const comp = watch(await (await opened).page());
  await comp.setViewport({ width: 1280, height: 800 });
  await comp.waitForFunction('typeof Player !== "undefined" && Player.run && Clock.shared && Machine.built', { timeout: 10000 });
  await page.waitForFunction('Clock.shared && Companions.list.some(c => c.ready)');
  t.after(() => comp.close().catch(() => {}));
  return comp;
}

const button = page => page.evaluate(() => getComputedStyle(document.getElementById('machineWindow')).display !== 'none');

// What the screen says, as text
const screen = page => page.evaluate(() => {
  const M = Machine, text = e => e.textContent;
  return { clock: text(M.clock), gases: M.gasCells.map(c => [text(c.insp), text(c.exp)]), mac: text(M.macValue), macLabel: text(M.macLabel),
    et: text(M.etValue), inCO2: text(M.inValue), spo2: text(M.spo2Value), paO2: text(M.paO2Value),
    vent: text(M.ventValue), ventSet: text(M.ventSet), flows: M.tubes.map(t => text(t.value)), total: text(M.totalValue),
    dial: text(M.dial.value), dialGas: text(M.dial.chip), loss: text(M.lossValue), status: text(M.status), parts: text(M.parts),
    title: text(M.page.querySelector('.mtitle')) };
});

test('a gas run with the whole-machine series offers the machine screen; any other run does not', { skip }, async t => {
  const page = await open(t, MACHINE);
  assert.equal(await button(page), true, 'no M button for a run the machine screen can show');
  const b = await page.evaluate(() => { const e = document.getElementById('machineWindow');
    return { tag: e.tagName, tab: e.tabIndex, label: e.getAttribute('aria-label'), title: e.title }; });
  assert.equal(b.tag, 'BUTTON');
  assert.ok(b.tab >= 0, 'the button cannot be reached with the keyboard');
  assert.match(b.label, /machine/i);
  assert.match(b.title, /\(m\)/);
  // The cards of the 2D view are as tall as they are without it: the button is in the corner.
  for (const run of [GAS, DRUG]) {
    await page.evaluate(r => Player.load(r), run);
    assert.equal(await button(page), false, `an M button for ${run.kind === 'gas' ? 'a gas run without the machine series' : 'a drug'}`);
    const before = (await browser.pages()).length;
    await page.bringToFront();
    await page.keyboard.press('m');
    await page.evaluate(() => Machine.open());
    await wait(400);
    assert.equal((await browser.pages()).length, before, 'm opened a window for a run the machine screen cannot show');
    assert.equal(await page.evaluate(() => Views.get('machine').canShow(Player.run)), false);
  }
  await page.evaluate(r => Player.load(r), MACHINE);
  assert.equal(await button(page), true, 'the button did not come back with a run the screen can show');
  assertClean(page);
});

test('m opens the machine screen in a window of its own, which shows the run\'s numbers at the time shown', { skip }, async t => {
  const page = await open(t, MACHINE);
  const comp = await openMachine(t, page);
  const c = await comp.evaluate(() => ({ role: Companions.role, view: Player.view, extra: document.body.classList.contains('extra-view'),
    shown: getComputedStyle(document.getElementById('machine')).display, flat: getComputedStyle(document.getElementById('flat')).display,
    readout: getComputedStyle(document.getElementById('readout')).display, own: getComputedStyle(document.getElementById('machineWindow')).display }));
  assert.deepEqual(c, { role: 'companion', view: 'machine', extra: true, shown: 'block', flat: 'none', readout: 'none', own: 'none' });
  assert.equal(await page.evaluate(() => Player.view), '2d', 'the first window left its view');

  // A time on the run's own grid, in the first half, set in the first window.
  const m = MACHINE.machine, i = Math.floor(MACHINE.t.length / 4), T = MACHINE.t[i];
  await page.evaluate(T => { const s = document.getElementById('t'); s.value = T; s.dispatchEvent(new Event('input')); }, T);
  await comp.waitForFunction(T => Math.abs(Player.T - T) < 1e-9, {}, T);
  let s = await screen(comp);
  const hms = T => { const sec = Math.round(T); return `${Math.floor(sec / 3600)}:${String(Math.floor(sec / 60) % 60).padStart(2, '0')}:${String(sec % 60).padStart(2, '0')}`; };
  assert.equal(s.clock, hms(T));
  assert.deepEqual(s.gases, [[m.gases[0].inspired[i].toFixed(0), m.gases[0].expired[i].toFixed(0)], ['0', '0'],
    [m.gases[2].inspired[i].toFixed(1), m.gases[2].expired[i].toFixed(1)]]);
  assert.equal(s.mac, m.mac[i].toFixed(2));       // two decimals (Epstein, 2026-12-09)
  assert.match(s.macLabel, /^Age 40\s+Temp 37$/);
  assert.equal(s.et, m.etCO2[i].toFixed(0));
  assert.equal(s.inCO2, '0');
  assert.equal(s.spo2, m.spo2[i].toFixed(0));
  assert.equal(s.paO2, m.paO2[i].toFixed(0));
  assert.equal(s.vent, '6.2');
  assert.equal(s.ventSet, '6.2 L/min (FGC)');
  // The flowmeters and the vaporizer as set
  assert.deepEqual(s.flows, ['0.00', '3.00', '3.00']);
  assert.equal(s.total, '6.00');
  assert.deepEqual([s.dialGas, s.dial], ['Sevo', '3.0']);
  assert.equal(s.loss, m.lossTotal[i].toFixed(2));
  assert.equal(s.status, 'Too much');
  assert.match(s.parts, /O₂ taken up 0\.26 · sevoflurane taken up 0\.0\d \(CO₂ absorbed 0\.2\d, not counted\)/);
  assert.match(s.title, /sevoflurane in air and oxygen/);

  // The second half: the settings in force then.
  const j = Math.floor(MACHINE.t.length * 3 / 4), T2 = MACHINE.t[j];
  await page.evaluate(T => { const s = document.getElementById('t'); s.value = T; s.dispatchEvent(new Event('input')); }, T2);
  await comp.waitForFunction(T => Math.abs(Player.T - T) < 1e-9, {}, T2);
  s = await screen(comp);
  assert.deepEqual(s.flows, ['0.00', '0.25', '0.75']);
  assert.equal(s.total, '1.00');
  assert.equal(s.dial, '2.5');
  assert.equal(s.status, 'Efficient');
  assert.equal(s.et, m.etCO2[j].toFixed(0));
  assert.equal(s.spo2, m.spo2[j].toFixed(0));

  // Again: the same window comes to the front, not a second one.
  const before = (await browser.pages()).length;
  await page.bringToFront();
  await page.keyboard.press('m');
  await wait(500);
  assert.equal((await browser.pages()).length, before, 'a second m opened another window');
  assertClean(page, comp);
});

test('the machine window follows the first window\'s clock, and the capnogram sweeps only while it plays', { skip }, async t => {
  const page = await open(t, MACHINE);
  const comp = await openMachine(t, page, 'button');
  const clock = p => p.evaluate(() => ({ T: Player.T, playing: Player.playing, speed: Player.speed,
    anchorT: Clock.anchorT, anchorWall: Clock.anchorWall, now: Date.now(), sweep: Machine.sweepT }));
  const still = await clock(comp);
  await comp.bringToFront();        // a window behind another has no animation frames
  await wait(300);
  assert.equal((await clock(comp)).sweep, still.sweep, 'the capnogram swept while paused');
  await page.evaluate(() => Player.userPlay());
  await comp.waitForFunction('Player.playing');
  await comp.waitForFunction(s => Machine.sweepT > s + 0.2, { timeout: 10000 }, still.sweep);
  const a = await clock(page), b = await clock(comp);
  assert.equal(b.anchorT, a.anchorT, 'the windows play from different anchors');
  assert.equal(b.anchorWall, a.anchorWall);
  assert.equal(b.speed, a.speed);
  // Pause from the machine window: both stop at one time, and its clock says it.
  await comp.click('#pause');
  await page.waitForFunction('!Player.playing');
  const pa = await clock(page), pb = await clock(comp);
  assert.equal(pa.T, pb.T, 'paused at different times');
  const text = await comp.evaluate(() => [Machine.clock.textContent, document.getElementById('now').textContent]);
  assert.equal(text[0], text[1], 'the screen\'s clock is not the time bar\'s');
  // Stop in the first window: the machine window is back at the start.
  await page.click('#stop');
  await comp.waitForFunction(t0 => !Player.playing && Player.T === t0, {}, MACHINE.t[0]);
  assert.equal((await screen(comp)).clock, '0:00:00');
  assertClean(page, comp);
});

test('the machine view shown before any run does not throw, takes the run when it comes, and gives way to a run it cannot show', { skip }, async t => {
  // ?view=machine, as a companion's address has it, with no run yet
  const page = await open(t, null, '?t=1&view=machine');
  await wait(200);
  let s = await page.evaluate(() => ({ view: Player.view, run: !!Player.run, built: Machine.built, shown: Machine.shown,
    brand: document.getElementById('brandView').textContent }));
  assert.deepEqual(s, { view: 'machine', run: false, built: false, shown: true, brand: 'Machine' });
  // show(), resize(), draw() and frame() with no run
  await page.evaluate(async () => { const v = Views.get('machine'); v.show(); v.resize(); v.draw(null, 0); v.frame(0, true); v.frame(16, false);
    window.dispatchEvent(new Event('resize')); await new Promise(r => requestAnimationFrame(r)); });
  assertClean(page);
  // The run arrives: the screen is built and drawn at its first time.
  assert.equal(await page.evaluate(r => Player.load(r), MACHINE), true);
  s = await page.evaluate(() => ({ view: Player.view, built: Machine.built }));
  assert.deepEqual(s, { view: 'machine', built: true });
  const first = await screen(page);
  assert.equal(first.et, MACHINE.machine.etCO2[0].toFixed(0));
  assert.deepEqual(first.flows, ['0.00', '3.00', '3.00']);
  // The page fills its element without leaving it.
  const box = await page.evaluate(() => { const r = Machine.page.getBoundingClientRect(), e = document.getElementById('machine').getBoundingClientRect();
    return { in: r.left >= e.left - 0.5 && r.right <= e.right + 0.5 && r.top >= e.top - 0.5 && r.bottom <= e.bottom + 0.5,
             fills: Math.abs(r.width - e.width) < 1 || Math.abs(r.height - e.height) < 1 }; });
  assert.deepEqual(box, { in: true, fills: true });
  // The video card films only the 2D or 3D view.
  assert.equal(await page.evaluate(() => { Video.open(); return Video.shown(); }), false);
  // A run without the machine series, then a drug: the 2D view takes over.
  for (const run of [GAS, DRUG]) {
    await page.evaluate(r => Player.load(r), MACHINE);
    await page.evaluate(() => Player.setView('machine'));
    await page.evaluate(r => Player.load(r), run);
    s = await page.evaluate(() => ({ view: Player.view, shown: Machine.shown, el: getComputedStyle(document.getElementById('machine')).display,
      brand: getComputedStyle(document.getElementById('brand')).display }));
    assert.deepEqual(s, { view: '2d', shown: false, el: 'none', brand: 'block' });
  }
  assertClean(page);
});

// Gemini's round-5 audit, V-05: the machine screen covered the message.
test('the message is seen over the machine screen', { skip }, async t => {
  const page = await open(t, null, '?t=1&view=machine');
  await page.waitForFunction('document.getElementById("message").classList.contains("show")');
  const seen = () => page.evaluate(() => { const card = document.querySelector('#message .card'), b = card.getBoundingClientRect();
    const top = document.elementFromPoint(b.left + b.width / 2, b.top + b.height / 2);
    return { on: document.getElementById('machine').classList.contains('on'), top: !!top && card.contains(top), text: card.textContent }; });
  let s = await seen();
  assert.equal(s.on, true);
  assert.equal(s.top, true, 'the machine screen covers "Waiting for a run"');
  assert.match(s.text, /Waiting for a run/);
  // with the screen built, a note (the video card's refusal) is seen too
  assert.equal(await page.evaluate(r => Player.load(r), MACHINE), true);
  await page.evaluate(() => Video.open());
  s = await seen();
  assert.equal(s.top, true, 'the machine screen covers a note');
  assert.match(s.text, /Video saves the 2D or the 3D view/);
  assertClean(page);
});

// Gemini's round-5 audit, V-07: the status by the loss the bar draws.
test('gas given back does not make an efficient flow read "Too much"', { skip }, async t => {
  const run = withMachine(GAS), m = run.machine, n = run.t.length;
  // nitrous oxide washing out at low flow: a loss of 0.26 - 0.80, drawn as 0
  m.loss.find(l => l.gas === 'nitrousOxide').flow = run.t.map(() => -0.8);
  m.loss.find(l => l.gas === 'sevoflurane').flow = run.t.map(() => 0);
  m.freshGas = run.t.map(() => 0.9);
  const page = await open(t, run, '?t=1&view=machine');
  await page.evaluate(T => Player.seek(T), run.t[n >> 1]);
  const s = await screen(page);
  assert.equal(s.loss, '-0.54');
  assert.equal(s.status, 'Efficient', '0.9 L/min with the needle in the efficient part of the bar');
  const bar = await page.evaluate(() => { const u = Machine.use, x = +u.efficient.getAttribute('x');
    return { from: x, to: x + +u.efficient.getAttribute('width'), needle: +u.needle.getAttribute('transform').match(/translate\(([-\d.]+)/)[1] }; });
  assert.ok(bar.needle >= bar.from && bar.needle <= bar.to, 'the needle is outside the efficient part');
  assertClean(page);
});

// Gemini's round-5 audit, V-09: a machine part without what the screen reads.
test('a run whose machine part lacks the screen\'s series offers no machine screen and does not throw', { skip }, async t => {
  // loaded in a window that opened in the machine view: the 2D view takes over
  const page = await open(t, { ...GAS, machine: { etCO2: GAS.t.map(() => 35) } }, '?t=1&view=machine');
  assert.equal(await button(page), false, 'an M button for a machine part the screen cannot draw');
  assert.equal(await page.evaluate(() => Player.view), '2d');
  for (const drop of ['gases', 'flows', 'vaporizers', 'loss', 'freshGas', 'ventilation']) {
    const run = withMachine(GAS); delete run.machine[drop];
    assert.equal(await page.evaluate(r => Machine.canShow(r), run), false, 'shown without ' + drop);
  }
  // a series that is there and empty, short or not numbers (CodeRabbit on #1189)
  for (const [field, bad] of [['temperature', []], ['temperature', 'warm'], ['freshGas', []], ['etCO2', []], ['ventilation', [5]], ['mac', ['x']]]) {
    const run = withMachine(GAS); run.machine[field] = bad;
    assert.equal(await page.evaluate(r => Machine.canShow(r), run), false, `shown with ${field} = ${JSON.stringify(bad)}`);
  }
  for (const field of ['flows', 'vaporizers', 'loss']) {
    const run = withMachine(GAS), key = field === 'vaporizers' ? 'setting' : 'flow';
    if (!run.machine[field].length) continue;
    run.machine[field][0][key][0] = null;
    assert.equal(await page.evaluate(r => Machine.canShow(r), run), false, `shown with a null in ${field}`);
  }
  assert.equal(await page.evaluate(r => Machine.canShow(r), MACHINE), true);
  assertClean(page);
});

// Devin's round-6 audit, F-04: v, or the view button, turned a machine
// window into a 2D one with no way back.
test('a machine window keeps the machine screen: no 2D/3D switch, and v does nothing', { skip }, async t => {
  const page = await open(t, MACHINE);
  const comp = await openMachine(t, page);
  assert.equal(await comp.evaluate(() => getComputedStyle(document.getElementById('viewToggle')).display), 'none');
  await comp.bringToFront();
  await comp.keyboard.press('v');
  await wait(200);
  assert.equal(await comp.evaluate(() => Player.view), 'machine');
  // Antigravity's round-6 audit, V-03: Video there said to press v, which it ignores.
  const said = await comp.evaluate(() => { Video.open(); return { shown: Video.shown(), text: document.getElementById('message').textContent }; });
  assert.equal(said.shown, false);
  assert.match(said.text, /save it from the first Visualizer window/);
  assert.doesNotMatch(said.text, /\(v\)/);
  assertClean(page, comp);
});

// Antigravity's round-6 audit, V-06: a 0.5 kg neonate's 0.044 L/min of
// ventilation read 0.0 beside its setting, its loss 0.00, and its age 0.
test('a neonate\'s small flows keep two significant figures, and an infant\'s age is in months', { skip }, async t => {
  const run = withMachine(GAS), m = run.machine, n = run.t.length;
  m.ventilation = run.t.map(() => 0.044); m.ventilationSet = 0.044; m.age = 0.1;
  m.freshGas = run.t.map(() => 0.044); m.flows = [{ gas: 'air', label: 'Air', flow: run.t.map(() => 0.044) }];
  m.loss = [{ gas: 'oxygen', flow: run.t.map(() => 0.0023) }, { gas: 'carbonDioxide', flow: run.t.map(() => 0.0019) }];
  const page = await open(t, run, '?t=1&view=machine');
  await page.evaluate(T => Player.seek(T), run.t[n >> 1]);
  const s = await screen(page);
  assert.equal(s.vent, '0.044');
  assert.equal(s.ventSet, '0.044 L/min (FGC)');
  assert.deepEqual(s.flows, ['0.044']);
  assert.equal(s.total, '0.044');
  assert.equal(s.loss, '0.0023');
  assert.match(s.parts, /O₂ taken up 0\.0023 \(CO₂ absorbed 0\.0019, not counted\)/);
  assert.match(s.macLabel, /^Age 1 mo\s+Temp 37$/);
  assertClean(page);
});

// The same audit, V-08: a machine part with a value of the wrong kind (a
// string, Infinity) in a series draw() formats threw there, or read "Infinity".
test('a machine part with a value draw() cannot format offers no machine screen', { skip }, async t => {
  const page = await open(t, MACHINE);
  // (each applied in the page: Infinity does not survive the trip there)
  const bad = ['m.gases[0].inspired[3] = Infinity', 'm.etCO2[2] = -Infinity', "m.inCO2 = 'zero'",
    "m.inCO2 = m.etCO2.map(() => 'x')", "m.spo2 = m.etCO2.map(() => '99')", 'm.paO2 = 90', "m.age = '40'",
    "m.ieRatio = 'two'", "m.compensated = 'yes'", 'm.compensated = [true]'];
  for (const f of bad) {
    const shown = await page.evaluate((r, f) => { new Function('m', f)(r.machine); return Machine.canShow(r); }, withMachine(GAS), f);
    assert.equal(shown, false, `shown with ${f}`);
  }
  // what a run may leave out
  const run = withMachine(GAS);
  delete run.machine.inCO2; delete run.machine.spo2; delete run.machine.paO2; delete run.machine.age;
  delete run.machine.compensated; delete run.machine.ieRatio;
  assert.equal(await page.evaluate(r => Machine.canShow(r), run), true);
  assertClean(page);
});

// The same audit, V-04 (a): the physiology line ran 18 px under the M button.
test('the physiology line stops short of the M button', { skip }, async t => {
  const run = withMachine(GAS);
  run.physiology = { liver: 0.5, renal: 0.5, cardiac: 0.7, gi: 1.5, temperature: 34, altitude: 2000, pressure: 596,
                     endobronchial: true, shunt: 35, haemoglobin: 9, metabolism: 1.6, respiratoryQuotient: 0.9,
                     bicarbonate: 18, ieRatio: 1 };
  const page = await open(t, run);
  for (const [w, h] of [[1280, 720], [800, 600]]) {
    await page.setViewport({ width: w, height: h });
    await page.waitForFunction((w, h) => window.innerWidth === w && window.innerHeight === h, {}, w, h);
    for (const v of ['2d', '3d']) {
      const g = await page.evaluate(v => { Player.setView(v);
        const p = document.getElementById('physio').getBoundingClientRect(), m = document.getElementById('machineWindow').getBoundingClientRect();
        return { right: p.right, left: m.left, shown: getComputedStyle(document.getElementById('machineWindow')).display !== 'none' }; }, v);
      assert.equal(g.shown, true);
      assert.ok(g.right <= g.left - 8, `${w} x ${h} ${v}: the line reaches ${g.right}, the M button starts at ${g.left}`);
    }
  }
  assertClean(page);
});

// A LIVE run (the real-time gas simulator, step 3; Shafer, 2026-12-07:
// "reactive controls that could be set by the user (probably with up/down
// arrows)"): the machine screen, shown in a frame by its host page, steps each
// flowmeter, the vaporizer and the ventilation, tells the host, and takes the
// run's continuation the host sends back.
test('a machine screen opened in a window of its own passes its settings through the first window to the host', { skip }, async t => {
  // Devin's review of PR 1207: the companion's host is the first window,
  // which passed nothing on, so its controls changed only the screen
  const live = { ...MACHINE, live: { top: 8, flow: 50 } };
  live.machine = { ...MACHINE.machine,
    vaporizers: [{ gas: 'sevoflurane', label: 'Sevo', setting: MACHINE.machine.vaporizers[0].setting },
                 { gas: 'desflurane', label: 'Des', setting: MACHINE.t.map(() => 0) }] };
  const page = await open(t, live);
  await page.evaluate(() => { window.sent = []; window.viewerHost = () => ({ postMessage: m => window.sent.push(m) }); });
  const comp = await openMachine(t, page);
  // paused in every window, as the Pause button pauses them
  await comp.evaluate(() => { if (Player.playing) Player.userToggle(); });
  await page.waitForFunction('!Player.playing');
  await comp.evaluate(() => document.querySelector('#machine .mctl button[data-kind="flow"][data-gas="oxygen"][data-dir="1"]').click());
  await page.waitForFunction('window.sent.some(m => m.type === "stanpumpR-viewer-control")');
  const sent = await page.evaluate(() => window.sent.filter(m => m.type === 'stanpumpR-viewer-control'));
  assert.equal(sent.length, 1);
  assert.equal(sent[0].control.setting, 'oxygen');
  assert.equal(sent[0].token, new URL(page.url()).searchParams.get('t'));
  // Space on the agent's chip changes the agent and leaves play alone
  const before = await comp.evaluate(() => [Player.playing, Machine.dial.gas]);
  await comp.evaluate(() => Machine.dial.chip.focus());
  assert.equal(await comp.evaluate(() => document.activeElement === Machine.dial.chip), true);
  await comp.keyboard.press(' ');
  const after = await comp.evaluate(() => [Player.playing, Machine.dial.gas]);
  assert.equal(after[0], before[0]);
  assert.notEqual(after[1], before[1]);
});

test('a live run\'s machine screen, in a frame, sends its settings to the host and takes the continuation', { skip }, async t => {
  const page = await open(t, null);
  const live = { ...MACHINE, live: { top: 8, flow: 50 } };
  live.machine = { ...MACHINE.machine,
    vaporizers: [{ gas: 'sevoflurane', label: 'Sevo', setting: MACHINE.machine.vaporizers[0].setting },
                 { gas: 'desflurane', label: 'Des', setting: MACHINE.t.map(() => 0) }] };
  // The host: this page, with the machine screen in a frame of its own origin
  await page.evaluate(run => new Promise(resolve => {
    window.controls = [];
    window.addEventListener('message', e => {
      const f = document.getElementById('live');
      if (!f || e.source !== f.contentWindow) return;
      if (e.data.type === 'stanpumpR-viewer-ready') { f.contentWindow.postMessage({ type: 'stanpumpR-viewer-run', run }, location.origin); resolve(); }
      if (e.data.type === 'stanpumpR-viewer-control') window.controls.push(e.data.control);
    });
    const f = document.createElement('iframe');
    f.id = 'live'; f.style.width = '1250px'; f.style.height = '780px';
    f.src = location.pathname + '?t=7&view=machine';
    document.body.appendChild(f);
  }), live);
  const frame = page.frames().find(f => f.url().includes('view=machine'));
  await frame.waitForFunction('Player.run && Machine.built');
  await frame.evaluate(() => { Player.pause(); Player.seek(100); });
  // The host reads the time shown and seeks through the window (GasEngineR's
  // inst/www/gas-engine.js): a top-level const is not a property of the window
  assert.equal(await page.evaluate(() => document.getElementById('live').contentWindow.Player.T), 100);
  const half = MACHINE.t[MACHINE.t.length >> 1];
  // Oxygen at 3 L/min up one step, to 3.5; air down to 2.5
  const click = (kind, gas, dir) => frame.evaluate((kind, gas, dir) =>
    document.querySelector(`#machine .mctl button[data-kind="${kind}"][data-dir="${dir}"]${gas ? `[data-gas="${gas}"]` : ''}`).click(), kind, gas, dir);
  // Until the first change, a line under the screen says where the controls
  // are; the first change hides it (Steven L. Shafer, 2026-12-08: "I didn't
  // see the arrows")
  const hint = () => frame.evaluate(() => { const e = document.querySelector('#machine .mhint'); return e ? !e.hidden && e.offsetHeight > 0 : null; });
  assert.equal(await hint(), true);
  await click('flow', 'oxygen', 1);
  assert.equal(await hint(), false);
  await click('flow', 'air', -1);
  await click('ventilation', null, 1);
  // The vaporizer: sevoflurane at 3% up to 3.5; then desflurane chosen and opened, which closes sevoflurane
  await click('vaporizer', null, 1);
  await frame.evaluate(() => Machine.dial.chip.click());
  await click('vaporizer', null, 1);
  // Sent once the buttons are left alone, one control per setting: the
  // sevoflurane opened and closed again is sent as its last value
  // (Epstein, 2026-12-09: a hold or a double click is one change)
  await page.waitForFunction('window.controls.length >= 5');
  const sent = await page.evaluate(() => window.controls.map(c => [c.setting, c.value, Math.round(c.time)]));
  assert.deepEqual(sent, [['oxygen', 3.5, 100], ['air', 2.5, 100], ['ventilation', 6.5, 100],
                          ['sevoflurane', 0, 100], ['desflurane', 1, 100]]);
  // What was asked for shows at once
  const shown = await frame.evaluate(() => ({ flows: Machine.tubes.map(x => [x.f.gas, x.value.textContent]),
    vent: Machine.ventSet.textContent, dial: Machine.dial.value.textContent, gas: Machine.dial.gas }));
  assert.equal(Object.fromEntries(shown.flows).oxygen, '3.50');
  assert.match(shown.vent, /^6\.5 L\/min/);
  assert.equal(shown.gas, 'desflurane');
  assert.equal(shown.dial, '1.0');
  // The host's continuation from that time replaces what was asked for
  const ok = await page.evaluate((run, T0) => {
    const n = run.t.length, j = run.t.findIndex(x => x >= T0);
    const cut = x => Array.isArray(x)
      ? (x.length === n && x.every(v => v === null || typeof v !== 'object') ? x.slice(j) : x.map(v => (v && typeof v === 'object') ? cut(v) : v))
      : (x && typeof x === 'object' ? Object.fromEntries(Object.entries(x).map(([k, v]) => [k, cut(v)])) : x);
    const more = cut(run);
    more.machine.flows.find(f => f.gas === 'oxygen').flow = more.machine.flows.find(f => f.gas === 'oxygen').flow.map(() => 3.5);
    document.getElementById('live').contentWindow.postMessage({ type: 'stanpumpR-viewer-extend', run: more }, location.origin);
    return true;
  }, live, 100);
  assert.equal(ok, true);
  // Only what the continuation carries leaves the pending settings: oxygen's
  // 3.5 is in it, air's 2.5 is not yet (CodeRabbit on PR 1207)
  await frame.waitForFunction('!("oxygen" in Machine.pending)');
  assert.equal(await frame.evaluate(() => Machine.pending.air), 2.5);
  const after = await frame.evaluate(() => { Player.seek(100); return [Machine.tubes.find(x => x.f.gas === 'oxygen').value.textContent,
    Machine.tubes.find(x => x.f.gas === 'air').value.textContent]; });
  assert.deepEqual(after, ['3.50', '2.50']);
  // A setting the host refuses: the machine shows the one in force again
  // (CodeRabbit on PR 1208)
  // A refusal of an earlier request leaves a newer one for the same setting
  // pending; the refusal of the newer one clears it
  const airId = await frame.evaluate(() => Machine.pendingId.air);
  await page.evaluate(id => document.getElementById('live').contentWindow.postMessage({ type: 'stanpumpR-viewer-refuse', setting: 'air', id: id - 1 }, location.origin), airId);
  await page.evaluate(() => new Promise(r => setTimeout(r, 100)));
  assert.equal(await frame.evaluate(() => Machine.pending.air), 2.5);
  await page.evaluate(id => document.getElementById('live').contentWindow.postMessage({ type: 'stanpumpR-viewer-refuse', setting: 'air', id }, location.origin), airId);
  await frame.waitForFunction('!("air" in Machine.pending)');
  assert.notEqual(await frame.evaluate(() => Machine.tubes.find(x => x.f.gas === 'air').value.textContent), '2.50');
  // The steps land on the marks and stop at the limits
  const steps = await frame.evaluate(() => [machineStep(0.9, 1, 'flow'), machineStep(1, 1, 'flow'), machineStep(1, -1, 'flow'),
    machineStep(0, -1, 'flow'), machineStep(15, 1, 'flow'), machineStep(17, 1, 'vaporizer', 'desflurane'),
    machineStep(18, 1, 'vaporizer', 'desflurane'), machineStep(8, 1, 'vaporizer', 'sevoflurane'),
    // from between marks, to the nearer side's (Gemini's GasEngineR audit, G1-04)
    machineStep(6.2, -1, 'flow'), machineStep(6.2, 1, 'flow'), machineStep(6.2, -1, 'ventilation')]);
  assert.deepEqual(steps, [1, 1.5, 0.9, 0, 15, 18, 18, 8, 6, 6.5, 6]);
  // A new case shows its own vaporizer, not the agent chosen on the case
  // before (Codex's GasEngineR audit, G1-02: Des 0.0 on a case on sevoflurane)
  assert.equal(await frame.evaluate(() => Machine.agent), 'desflurane');
  await frame.evaluate(run => { Player.load(run); Player.pause(); Player.seek(100); }, live);
  assert.equal(await frame.evaluate(() => Machine.agent), null);
  assert.equal(await frame.evaluate(() => Machine.dial.gas), 'sevoflurane');
  // A setting asked for between two samples is read at the first sample at
  // or after it, where the run carries it: it was read at the sample before
  // and stayed pending for good (Gemini's GasEngineR audit, G1-02)
  const pendingLeft = await frame.evaluate(() => {
    const r = JSON.parse(JSON.stringify(Player.run)), i = 5;
    const f = r.machine.flows.find(x => x.gas === 'oxygen');
    f.flow = f.flow.map((v, j) => j > i ? 4.5 : v);
    Machine.pending = { oxygen: 4.5 }; Machine.pendingAt = { oxygen: (r.t[i] + r.t[i + 1]) / 2 };
    Machine.setRun(r, true);
    return Object.keys(Machine.pending);
  });
  assert.deepEqual(pendingLeft, []);
  // A run that is not live has no controls
  await frame.evaluate(run => Player.load(run), MACHINE);
  await frame.evaluate(() => { Machine.build(); });
  assert.equal(await frame.evaluate(() => document.querySelectorAll('#machine .mctl').length), 0);
  assert.equal(await hint(), null);
  void half;
});

// CodeRabbit on PR 1212: the time a host asks for, and a pause at a stop, come
// in the run's own message and take effect once the run is loaded
test('a host\'s seek and pause go with the run', { skip }, async t => {
  const page = await open(t, null);
  const live = { ...MACHINE, live: { top: 8, flow: 50 } };
  await page.evaluate(run => new Promise(resolve => {
    window.addEventListener('message', e => {
      const f = document.getElementById('live');
      if (!f || e.source !== f.contentWindow || e.data.type !== 'stanpumpR-viewer-ready') return;
      f.contentWindow.postMessage({ type: 'stanpumpR-viewer-run', run, seek: 300, pause: true }, location.origin);
      resolve();
    });
    const f = document.createElement('iframe');
    f.id = 'live'; f.style.width = '1250px'; f.style.height = '780px';
    f.src = location.pathname + '?t=8&view=machine';
    document.body.appendChild(f);
  }), live);
  const frame = page.frames().find(f => f.url().includes('t=8'));
  await frame.waitForFunction('Player.run && Machine.built');
  assert.equal(await frame.evaluate(() => Player.T), 300);
  assert.equal(await frame.evaluate(() => Player.playing), false);
  assertClean(page);
});

// GasEngineR step 8 (Steven L. Shafer, 2026-12-07): the graphs against time in
// a window of their own, opened by the Graphs button beside the machine's, or
// g, in stanpumpR's Visualizer and in GasEngineR alike
test('the Graphs button opens the graphs in a window that plays in step', { skip }, async t => {
  const page = await open(t, MACHINE);
  // beside the machine button, to its left, for a gas run; none for a drug
  const box = id => page.evaluate(i => { const b = document.getElementById(i).getBoundingClientRect(); return { l: b.left, r: b.right, w: b.width }; }, id);
  const g = await box('graphsWindow'), m = await box('machineWindow');
  assert.ok(g.w > 0, 'the Graphs button is shown');
  assert.ok(g.r <= m.l, 'it is to the left of the machine button, not over it');
  const drug = await open(t, DRUG);
  assert.equal(await drug.evaluate(() => document.getElementById('graphsWindow').hidden), true);
  // opened by its button
  const opened = browser.waitForTarget(x => x.opener() === page.target(), { timeout: 10000 });
  await page.bringToFront();
  await page.click('#graphsWindow');
  const comp = watch(await (await opened).page());
  await comp.setViewport({ width: 1280, height: 800 });
  await comp.waitForFunction('typeof Player !== "undefined" && Player.run && Clock.shared && Graphs.shown', { timeout: 10000 });
  // every quantity the run carries: the agent, MAC, SpO2, oxygen, CO2, ventilation, pH
  const titles = await comp.evaluate(() => Graphs.trends.panels.map(p => p.key));
  assert.deepEqual(titles.filter(k => ['agent', 'mac', 'spo2', 'co2', 'vent'].includes(k)), ['agent', 'mac', 'spo2', 'co2', 'vent']);
  assert.equal(await comp.$$eval('#graphs svg polyline', e => e.length > 0), true);
  // the agent's values are the machine's, at the time shown
  await page.evaluate(() => { Player.pause(); Player.seek(Player.run.t[Player.run.t.length - 1] / 2); Clock.announce(); });
  await comp.waitForFunction(() => Math.abs(Graphs.T - Player.run.t[Player.run.t.length - 1] / 2) < 1, { timeout: 10000 });
  const text = await comp.$eval('#graphs', e => e.textContent);
  assert.match(text, /MAC/);
  assert.match(text, /Ventilation/);
  // no window buttons in the companion
  assert.equal(await comp.evaluate(() => getComputedStyle(document.getElementById('graphsWindow')).display), 'none');
  assertClean(page, comp);
});

// Charles Minto and Devin, 2026-12-12: the picture was 14 px taller than its
// window (a gap below the last row, and an inline svg's baseline), so where a
// scroll bar takes room (Windows) it came and went on alternate frames while a
// run played, every graph drawn at two heights
test('the graphs fit their window, so no scroll bar comes and goes', { skip }, async t => {
  const page = await open(t, MACHINE, '?t=1&view=graphs');
  for (const [width, height] of [[1280, 800], [1280, 1100], [900, 700]]) {
    await page.setViewport({ width, height });
    await page.waitForFunction('Graphs.shown && Graphs.trends');
    await page.evaluate(() => Graphs.resize());
    const m = await page.evaluate(() => {
      const el = document.getElementById('graphs'), svg = el.querySelector('svg');
      return { client: el.clientHeight, scroll: el.scrollHeight, svg: +svg.getAttribute('height'),
        x: getComputedStyle(el).overflowX, d: getComputedStyle(svg).display, sw: el.scrollWidth, cw: el.clientWidth };
    });
    assert.equal(m.x, 'hidden');
    assert.equal(m.d, 'block');
    assert.ok(m.sw <= m.cw, `no sideways overflow at ${width} x ${height}`);
    // where every graph fits at its least height, the picture is the window's height exactly
    if (m.svg === m.client) assert.equal(m.scroll, m.client, `no overflow at ${width} x ${height}`);
    else assert.ok(m.svg > m.client, 'the picture is never shorter than its window');
  }
  assertClean(page);
});

// Charles Minto, 2026-12-12: in a window shorter than the help card, the
// card ran off the bottom and could not be scrolled
test('the help card fits a short window and scrolls', { skip }, async t => {
  const page = await open(t, MACHINE);
  await page.setViewport({ width: 760, height: 380 });
  await page.keyboard.press('h');
  await page.waitForFunction('document.getElementById("help").classList.contains("show")');
  const m = await page.evaluate(() => {
    const c = document.querySelector('#help .card'), r = c.getBoundingClientRect();
    return { top: r.top, bottom: r.bottom, h: innerHeight, scroll: c.scrollHeight, client: c.clientHeight };
  });
  assert.ok(m.top >= 0 && m.bottom <= m.h, `the card runs from ${m.top} to ${m.bottom} in a window ${m.h} px tall`);
  assert.ok(m.scroll > m.client, 'the card scrolls to show the rest');
  await page.evaluate(() => { const c = document.querySelector('#help .card'); c.scrollTop = c.scrollHeight; });
  const end = await page.evaluate(() => { const c = document.querySelector('#help .card'); return c.scrollTop + c.clientHeight >= c.scrollHeight - 1; });
  assert.ok(end, 'its foot can be scrolled into view');
  assertClean(page);
});

test('a live run draws what lies ahead of the time shown fainter', { skip }, async t => {
  const live = { ...MACHINE, live: { top: 8, flow: 500 } };
  const page = await open(t, live, '?t=1&view=graphs');
  await page.waitForFunction('Graphs.shown && Graphs.trends');
  await page.evaluate(() => { Player.pause(); Player.seek(Player.run.t[Player.run.t.length - 1] / 4); });
  await page.waitForFunction('document.querySelectorAll("#graphs rect.ahead").length > 0');
  assert.match(await page.$eval('#graphs .gtitle', e => e.textContent), /next few minutes if nothing is changed/);
  assertClean(page);
});

// GasEngineR step 11 (Steven L. Shafer, 2026-12-07): the machine's alarms
test('the machine raises its alarms from the readings it shows', { skip }, async t => {
  const page = await open(t, MACHINE, '?t=1&view=machine');
  await page.waitForFunction('Machine.built');
  // the rule itself
  const alarms = v => page.evaluate(x => machineAlarms(x).map(a => a.key), v);
  const normal = { vent: 6, spo2: 98, fio2: 50, et: 35, inco2: 0, mac: 1 };
  assert.deepEqual(await alarms(normal), []);
  assert.deepEqual(await alarms({ ...normal, spo2: 85, et: 55 }), ['spo2', 'etco2High']);
  // apnea: high priority first, and no end-tidal alarm without a breath
  assert.deepEqual(await alarms({ ...normal, vent: 0, et: 10, mac: 2.5 }), ['apnea', 'mac']);
  assert.deepEqual(await alarms({ ...normal, fio2: 15, et: 25, inco2: 7 }), ['fio2', 'etco2Low', 'inco2']);
  // a reading the run lacks raises nothing
  assert.deepEqual(await alarms({ vent: 6, spo2: null, fio2: undefined, et: NaN, inco2: 'x', mac: null }), []);
  // nor does a sample missing at either end of an interval, which is not 0
  // (CodeRabbit on PR 1217: [null, 98] read 49 at the midpoint)
  assert.deepEqual(await page.evaluate(() => [Machine.at([null, 98], { i: 0, f: 0.5 }),
    Machine.at([98, null], { i: 0, f: 0.5 }), Machine.at([98, 98], { i: 0, f: 0.5 }),
    Machine.at([90, 100], { i: 0, f: 0.5 })]), [null, null, 98, 95]);
  // on the screen: a run whose saturation falls below 90 shows the alarm in the
  // header and the reading in its colour, and not while it is above
  await page.evaluate(() => {
    const r = JSON.parse(JSON.stringify(Player.run));
    r.machine.spo2 = r.machine.spo2.map((v, i) => i < r.machine.spo2.length / 2 ? 98 : 84);
    Player.load(r); Player.pause();
  });
  await page.waitForFunction('Machine.built');
  await page.evaluate(() => { Player.seek(Player.run.t[1]); });
  assert.equal(await page.$eval('#machine .malarms', e => e.textContent.includes('SpO₂ low')), false);
  await page.evaluate(() => { Player.seek(Player.run.t[Player.run.t.length - 1]); });
  assert.equal(await page.$eval('#machine .malarms', e => e.textContent.includes('SpO₂ low')), true);
  assert.equal(await page.evaluate(() => Machine.spo2Value.classList.contains('alarm-high')), true);
  assertClean(page);
});

// The header's clock keeps clear of the corner's buttons, measured: with
// Graphs beside Anesthesia Machine and 3D it lay under them (found with the
// alarms, GasEngineR step 11)
test('the machine screen\'s clock is not under the window buttons', { skip }, async t => {
  const page = await open(t, MACHINE, '?t=1&view=machine');
  await page.waitForFunction('Machine.built');
  for (const width of [1280, 900]) {
    await page.setViewport({ width, height: 800 });
    // The screen lays itself out again after the window changes size; a fixed
    // 200 ms was sometimes too short on a loaded CI runner (a 372 px "overlap"
    // at 900 px, PR 1278), so measure until the layout settles, for up to 3 s.
    const measure = () => page.evaluate(() => {
      const c = Machine.page.querySelector('.mclock').getBoundingClientRect();
      const bs = ['newWindow', 'machineWindow', 'graphsWindow'].map(id => document.getElementById(id))
        .filter(b => !b.hidden && getComputedStyle(b).display !== 'none').map(b => b.getBoundingClientRect());
      // a clock below the buttons is not under them (the screen drawn below
      // them keeps its whole header; Gemini's GasEngineR audit, G6-04)
      if (c.top >= Math.max(...bs.map(b => b.bottom))) return 0;
      return Math.min(...bs.map(b => b.left)) - c.right;
    });
    await page.waitForFunction(w => window.innerWidth === w, {}, width);
    let gap = await measure();
    for (let i = 0; i < 30 && gap < 0; i++) {
      await wait(100);
      gap = await measure();
    }
    assert.ok(gap >= 0, `the clock runs ${-gap} px under the buttons at ${width} px`);
  }
  assertClean(page);
});

// GasEngineR step 13: on a phone the window buttons would lie over the screen
// scaled that small, so it is drawn below them
test('on a narrow window the machine screen is drawn below the window buttons', { skip }, async t => {
  const page = await open(t, MACHINE, '?t=1&view=machine');
  await page.waitForFunction('Machine.built');
  for (const [width, height] of [[390, 330], [844, 380], [1280, 800]]) {
    await page.setViewport({ width, height });
    await wait(200);
    const overlap = await page.evaluate(() => {
      const p = Machine.page.querySelector('header').getBoundingClientRect();
      const boxes = ['newWindow', 'machineWindow', 'graphsWindow'].map(id => document.getElementById(id))
        .filter(b => !b.hidden && getComputedStyle(b).display !== 'none').map(b => b.getBoundingClientRect());
      const clock = Machine.page.querySelector('.mclock').getBoundingClientRect();
      // the header's clock and title are not under a button
      const hit = r => boxes.some(b => r.left < b.right && r.right > b.left && r.top < b.bottom && r.bottom > b.top);
      return hit(clock) || hit(Machine.page.querySelector('.mtitle').getBoundingClientRect());
    });
    assert.equal(overlap, false, `the header lies under the buttons at ${width} x ${height}`);
  }
  assertClean(page);
});

// Devin's review of PR 1217: an alarm in force stays in the banner when an
// extension rebuilds the screen, and the graphs escape the agent's name
test('an alarm stays in the banner across a rebuild, and the graphs escape a run file\'s name', { skip }, async t => {
  const page = await open(t, MACHINE, '?t=1&view=machine');
  await page.waitForFunction('Machine.built');
  await page.evaluate(() => {
    const r = JSON.parse(JSON.stringify(Player.run));
    r.machine.spo2 = r.machine.spo2.map(() => 84);
    Player.load(r); Player.pause(); Player.seek(Player.run.t[2]);
  });
  await page.waitForFunction('Machine.built');
  assert.match(await page.$eval('#machine .malarms', e => e.textContent), /SpO₂ low/);
  // the screen rebuilt (as an extension's setRun does), the alarm unchanged
  await page.evaluate(() => { Machine.build(); Player.seek(Player.run.t[3]); });
  assert.match(await page.$eval('#machine .malarms', e => e.textContent), /SpO₂ low/);
  // a name that is markup is drawn as text
  const bad = await page.evaluate(() => {
    const r = JSON.parse(JSON.stringify(Player.run));
    r.drug = '<img src=x onerror="window.pwned=1">';
    return Graphs.panels(r).map(p => p.title);
  });
  assert.ok(bad.every(title => !title.includes('<img')), 'the title is escaped');
  assert.equal(await page.evaluate(() => window.pwned), undefined);
  assertClean(page);
});

// Tile (Steven L. Shafer, 2026-12-08): in GasEngineR only (its frame's address
// carries tile=1), one button puts the four windows in the quarters of the
// screen: the machine screen upper left, 2D upper right, 3D lower left,
// graphs lower right. The machine screen is a window of its own, scaled to its
// quarter without its title (Shafer, 2026-12-09: GasEngineR's tab cannot be
// moved or sized, and in the upper left it broke the symmetry). A second
// click opens nothing new.
test('the tile button, in GasEngineR only, opens the machine, 2D, 3D and graphs in the four quarters of the screen', { skip }, async t => {
  const plain = await open(t, MACHINE, '?t=1&view=machine');
  assert.equal(await plain.evaluate(() => document.getElementById('tileWindows').hidden), true, 'a tile button outside GasEngineR');
  const drug = await open(t, DRUG, '?t=1&tile=1');
  assert.equal(await drug.evaluate(() => document.getElementById('tileWindows').hidden), true, 'a tile button for a drug');

  const page = await open(t, MACHINE, '?t=1&view=machine&tile=1');
  const b = await page.evaluate(() => { const e = document.getElementById('tileWindows'), r = e.getBoundingClientRect();
    const g = document.getElementById('graphsWindow').getBoundingClientRect();
    return { hidden: e.hidden, shown: getComputedStyle(e).display !== 'none', quarters: e.querySelectorAll('rect').length,
      label: e.getAttribute('aria-label'), clear: r.right <= g.left }; });
  assert.deepEqual(b, { hidden: false, shown: true, quarters: 4, label: 'Tile the four windows, one to each quarter of the screen', clear: true });

  // what each window was asked for
  await page.evaluate(() => {
    window.asked = [];
    const real = window.open.bind(window);
    window.open = (url, name, features) => { window.asked.push({ view: new URL(url).searchParams.get('view'), features }); return real(url, name, features); };
  });
  const opened = [];
  const onTarget = async x => { if (x.opener() === page.target()) opened.push(x); };
  browser.on('targetcreated', onTarget);
  t.after(() => browser.off('targetcreated', onTarget));
  await page.bringToFront();
  await page.click('#tileWindows');
  // four windows load at once, one of them 3D in software WebGL: on CI's
  // runners that takes several times as long as here, so wait longer and say
  // which window did not answer
  try {
    await page.waitForFunction('Companions.list.filter(c => c.ready).length === 4', { timeout: 60000 });
  } catch (err) {
    const state = await page.evaluate(() => JSON.stringify(Companions.list.map(c => ({ view: c.view, ready: c.ready, closed: c.win.closed }))));
    throw new Error(`the tiled windows did not all answer: ${state} (${opened.length} opened)`);
  }
  for (const x of opened) { const p = await x.page(); if (p) t.after(() => p.close().catch(() => {})); }
  const s = await page.evaluate(() => ({ asked: window.asked, quarters: Companions.quarters(),
    views: Companions.list.map(c => c.view) }));
  assert.deepEqual(s.views, ['machine', '2d', '3d', 'graphs']);
  const q = s.quarters;
  assert.equal(q[1].x, q[0].x + q[0].w); assert.equal(q[2].y, q[0].y + q[0].h);
  s.asked.forEach((a, i) => {
    const p = q[i];
    assert.equal(a.features, `width=${p.w},height=${p.h},left=${p.x},top=${p.y}`, `the ${a.view} window's quarter`);
  });
  // the machine window: no title, and the whole screen inside the window
  const mtoken = await page.evaluate(() => Companions.list.find(c => c.slot === 1).token);
  const mpage = await Promise.all(opened.map(x => x.page())).then(ps => ps.find(p => p && p.url().includes(mtoken)));
  await mpage.waitForFunction(() => Player.view === 'machine' && !!document.querySelector('#machine .mpage'));
  const m = await mpage.evaluate(() => {
    const r = document.querySelector('#machine .mpage').getBoundingClientRect();
    return { title: document.querySelector('#machine .mtitle').hidden,
      inside: r.left >= -1 && r.top >= -1 && r.right <= innerWidth + 1 && r.bottom <= innerHeight + 1 };
  });
  assert.deepEqual(m, { title: true, inside: true });
  // a second click: the same four, put back in their quarters, no new window
  await page.click('#tileWindows');
  await wait(600);
  assert.equal(await page.evaluate(() => [window.asked.length, Companions.list.length].join()), '4,4');
  // the 3D window switched to 2D (v): a third click moves it back to its
  // quarter and opens no second 3D window (Devin's review of PR 1235)
  const three = await page.evaluate(() => Companions.list.find(c => c.slot === 3).token);
  const threePage = await Promise.all(opened.map(x => x.page())).then(ps => ps.find(p => p && p.url().includes(three)));
  await threePage.evaluate(() => Player.setView('2d'));
  await page.waitForFunction(tk => Companions.list.find(c => c.token === tk).view === '2d', {}, three);
  await page.click('#tileWindows');
  await wait(600);
  assert.equal(await page.evaluate(() => [window.asked.length, Companions.list.length, Companions.list.map(c => c.slot).join('')].join()), '4,4,1234');
  // ... and shows its own view again, so the three views are there (Gemini's
  // GasEngineR audit, G6-03: Tile left two of one view and none of another)
  await threePage.waitForFunction(() => Player.view === '3d');
  assert.deepEqual(await page.evaluate(() => Companions.list.map(c => c.view).sort()), ['2d', '3d', 'graphs', 'machine']);
  assertClean(page);
});

// The four panes (Steven L. Shafer, 2026-12-13): in GasEngineR only, a button
// shows the machine, 2D, 3D and graphs as four panes of the one page, in
// Tile's quarters; the pane the pointer rests in grows to 3/4 of the width and
// height from its own corner, over the others; resting on the centre button
// returns all four to quarters; a new run is sent to the panes, which stay.
test('the four panes: the pane under the pointer enlarges, the centre returns them to quarters', { skip }, async t => {
  const plain = await open(t, MACHINE, '?t=1&view=machine');
  assert.equal(await plain.evaluate(() => document.getElementById('paneView').hidden), true, 'a panes button outside GasEngineR');
  const page = await open(t, MACHINE, '?t=1&view=machine&tile=1');
  const b = await page.evaluate(() => { const e = document.getElementById('paneView'), r = e.getBoundingClientRect();
    const tile = document.getElementById('tileWindows').getBoundingClientRect();
    return { hidden: e.hidden, clear: r.right <= tile.left }; });
  assert.deepEqual(b, { hidden: false, clear: true });
  await page.bringToFront();
  await page.click('#paneView');
  try {
    await page.waitForFunction('Companions.list.filter(c => c.pane && c.ready).length === 4', { timeout: 60000 });
  } catch (err) {
    const state = await page.evaluate(() => JSON.stringify(Companions.list.map(c => ({ view: c.view, ready: c.ready }))));
    throw new Error(`the panes did not all answer: ${state}`);
  }
  const W = 1280, H = 800;
  const boxes = () => page.evaluate(() => [...document.querySelectorAll('#panes iframe.pane')].map(f => {
    const r = f.getBoundingClientRect();
    return [+f.dataset.slot, Math.round(r.left), Math.round(r.top), Math.round(r.width), Math.round(r.height), +getComputedStyle(f).zIndex];
  }));
  // quarters, in Tile's order, and no window opened
  assert.deepEqual(await page.evaluate(() => Companions.list.map(c => c.view)), ['machine', '2d', '3d', 'graphs']);
  assert.deepEqual(await boxes(), [[1, 0, 0, W / 2, H / 2, 1], [2, W / 2, 0, W / 2, H / 2, 1],
    [3, 0, H / 2, W / 2, H / 2, 1], [4, W / 2, H / 2, W / 2, H / 2, 1]]);
  // each pane plays the hub's run, without its title or a switch of view
  const frames = () => page.frames().filter(f => f.url().includes('pane=1'));
  for (const f of frames()) {
    await f.waitForFunction(() => !!Player.run && Clock.shared);
    assert.equal(await f.evaluate(() => getComputedStyle(document.getElementById('viewToggle')).display), 'none');
  }
  // the pointer rests in the lower right pane: it grows from its own corner
  await page.mouse.move(W * 0.8, H * 0.8);
  await page.mouse.move(W * 0.82, H * 0.82);
  await page.waitForFunction('Panes.expanded === 4', { timeout: 5000 });
  let bx = await boxes();
  assert.deepEqual(bx[3], [4, W / 4, H / 4, W * 3 / 4, H * 3 / 4, 2]);
  assert.ok(bx.slice(0, 3).every(x => x[3] === W / 2 && x[5] === 1), 'the others stay quarters, beneath');
  // a strip of the upper left pane that the lower right one leaves: that one now
  await page.mouse.move(W * 0.1, H * 0.1);
  await page.mouse.move(W * 0.12, H * 0.1);
  await page.waitForFunction('Panes.expanded === 1', { timeout: 5000 });
  bx = await boxes();
  assert.deepEqual(bx[0], [1, 0, 0, W * 3 / 4, H * 3 / 4, 2]);
  assert.equal(bx[3][3], W / 2);
  // passing over a pane without resting does not change it
  await page.mouse.move(W * 0.9, H * 0.2);
  await page.mouse.move(W * 0.12, H * 0.12);
  await wait(500);
  assert.equal(await page.evaluate(() => Panes.expanded), 1);
  // the centre button: all four quarters again
  const c = await page.evaluate(() => { const r = document.getElementById('panesRestore').getBoundingClientRect(); return [r.left + r.width / 2, r.top + r.height / 2]; });
  assert.ok(Math.abs(c[0] - W / 2) < 2 && Math.abs(c[1] - H / 2) < 2, 'the button at the centre');
  await page.mouse.move(c[0], c[1]);
  await page.waitForFunction('Panes.expanded === null', { timeout: 5000 });
  assert.ok((await boxes()).every(x => x[3] === W / 2 && x[4] === H / 2));
  // the button says what it does (Shafer, 2026-12-21)
  assert.equal(await page.evaluate(() => document.getElementById('panesRestore').textContent.trim()), 'All four');
  // the pointer leaving the window from an enlarged pane: all four at quarters
  await page.mouse.move(W * 0.8, H * 0.8);
  await page.mouse.move(W * 0.82, H * 0.82);
  await page.waitForFunction('Panes.expanded === 4', { timeout: 5000 });
  const lower = frames().find(f => f.url().includes('view=graphs'));
  await lower.evaluate(() => document.documentElement.dispatchEvent(new MouseEvent('mouseout', { bubbles: true, relatedTarget: null })));
  await page.waitForFunction('Panes.expanded === null', { timeout: 5000 });
  // ... but not when it only crosses into another pane, which then enlarges
  await page.mouse.move(W * 0.8, H * 0.8);
  await page.mouse.move(W * 0.82, H * 0.82);
  await page.waitForFunction('Panes.expanded === 4', { timeout: 5000 });
  await lower.evaluate(() => document.documentElement.dispatchEvent(new MouseEvent('mouseout', { bubbles: true, relatedTarget: null })));
  await page.mouse.move(W * 0.1, H * 0.1);
  await page.mouse.move(W * 0.12, H * 0.1);
  await page.waitForFunction('Panes.expanded === 1', { timeout: 5000 });
  // and from the hub's own page, off the window: quarters again
  await page.evaluate(() => document.getElementById('panes').dispatchEvent(new MouseEvent('mouseout', { bubbles: true, relatedTarget: null })));
  await page.waitForFunction('Panes.expanded === null', { timeout: 5000 });
  // a new run (a teaching case opened): the panes stay and take it
  const n = await page.evaluate(r => { r = JSON.parse(JSON.stringify(r)); r.t = r.t.map(x => x * 2); Player.load(r); return r.t[r.t.length - 1]; }, MACHINE);
  for (const f of frames()) await f.waitForFunction(end => Player.run && Player.run.t[Player.run.t.length - 1] === end, {}, n);
  assert.equal(await page.evaluate(() => Companions.list.filter(c => c.pane).length), 4);
  // the cross closes them
  await page.click('#panesClose');
  assert.deepEqual(await page.evaluate(() => [!!document.getElementById('panes'), Companions.list.length, Panes.shown()]), [false, 0, false]);
  assertClean(page);
});

// Richard Epstein's first impressions of GasEngineR (2026-12-09): a held ▲▼
// repeats and a double click goes to 0 or the maximum, each sent as one
// change; the oxygen ratio controller; the hypoxia stop said on the screen,
// the capnogram cleared; "Too little O₂" and the fresh gas use explained
test('a live machine screen: hold, quick clicks, Shift+click, a steady layout, the oxygen ratio, the hypoxia stop', { skip }, async t => {
  const page = await open(t, null);
  const live = { ...MACHINE, live: { top: 8, flow: 50, stop: 400 } };
  await page.evaluate(run => new Promise(resolve => {
    window.controls = [];
    window.addEventListener('message', e => {
      const f = document.getElementById('live');
      if (!f || e.source !== f.contentWindow) return;
      if (e.data.type === 'stanpumpR-viewer-ready') { f.contentWindow.postMessage({ type: 'stanpumpR-viewer-run', run }, location.origin); resolve(); }
      if (e.data.type === 'stanpumpR-viewer-control') window.controls.push(e.data.control);
    });
    const f = document.createElement('iframe');
    f.id = 'live'; f.style.width = '1250px'; f.style.height = '780px';
    f.src = location.pathname + '?t=9&view=machine';
    document.body.appendChild(f);
  }), live);
  const frame = page.frames().find(f => f.url().includes('t=9'));
  await frame.waitForFunction('Player.run && Machine.built');
  await frame.evaluate(() => { Player.pause(); Player.seek(100); });
  const button = (kind, gas, dir) => `#machine .mctl button[data-kind="${kind}"][data-dir="${dir}"]${gas ? `[data-gas="${gas}"]` : ''}`;
  const tube = gas => frame.evaluate(g => Machine.tubes.find(x => x.f.gas === g).value.textContent, gas);
  // Held: the ventilation steps on while the button is down, and one control is sent
  await frame.evaluate(sel => document.querySelector(sel).dispatchEvent(new PointerEvent('pointerdown', { button: 0, bubbles: true })), button('ventilation', null, 1));
  await page.evaluate(() => new Promise(r => setTimeout(r, 900)));
  await frame.evaluate(sel => document.querySelector(sel).dispatchEvent(new PointerEvent('pointerup', { bubbles: true })), button('ventilation', null, 1));
  await page.waitForFunction('window.controls.length >= 1');
  await page.evaluate(() => new Promise(r => setTimeout(r, 500)));
  const held = await page.evaluate(() => window.controls.map(c => [c.setting, c.value]));
  assert.equal(held.length, 1);
  assert.equal(held[0][0], 'ventilation');
  assert.ok(held[0][1] >= 8, `held to ${held[0][1]}`);
  // Three quick clicks are three steps: the browser reads two of them as a
  // double click, which went straight to the maximum (Shafer, 2026-12-21)
  const air0 = await frame.evaluate(() => Machine.current('flow', 'air', Machine.index(Player.T)));
  await frame.evaluate(sel => {
    const b = document.querySelector(sel);
    for (let n = 1; n <= 3; n++) {
      b.dispatchEvent(new PointerEvent('pointerdown', { button: 0, bubbles: true }));
      b.dispatchEvent(new PointerEvent('pointerup', { bubbles: true }));
      b.dispatchEvent(new MouseEvent('click', { detail: n, bubbles: true }));
      if (n === 2) b.dispatchEvent(new MouseEvent('dblclick', { detail: 2, bubbles: true }));
    }
  }, button('flow', 'air', 1));
  const air3 = await frame.evaluate(a => machineStep(machineStep(machineStep(a, 1, 'flow', 'air'), 1, 'flow', 'air'), 1, 'flow', 'air'), air0);
  assert.equal(await frame.evaluate(() => Machine.current('flow', 'air', Machine.index(Player.T))), air3);
  await page.waitForFunction('window.controls.length >= 2');
  await page.evaluate(() => new Promise(r => setTimeout(r, 500)));
  // The value and its arrows keep their place whatever the value's width
  const place = () => frame.evaluate(() => {
    const t = Machine.tubes.find(x => x.f.gas === 'air'), d = t.value.closest('.mtube');
    const r = e => { const b = e.getBoundingClientRect(); return [Math.round(b.top), Math.round(b.right)]; };
    return [r(t.value), r(d.querySelector('.mctl'))];
  });
  await frame.evaluate(() => { const t = Machine.tubes.find(x => x.f.gas === 'air'); t.value.textContent = '0.00'; });
  const p0 = await place();
  await frame.evaluate(() => { const t = Machine.tubes.find(x => x.f.gas === 'air'); t.value.textContent = '15.00'; });
  assert.deepEqual(await place(), p0);
  await frame.evaluate(() => { Machine.tubes.find(x => x.f.gas === 'air').last = null; });
  // A Shift+click on nitrous oxide's ▲: 15 L/min, and the oxygen ratio
  // controller takes oxygen up to 5 L/min, shown and left to the host
  await frame.evaluate(sel => document.querySelector(sel).dispatchEvent(new PointerEvent('pointerdown', { button: 0, shiftKey: true, bubbles: true })), button('flow', 'nitrousOxide', 1));
  await page.waitForFunction('window.controls.length >= 3');
  await page.evaluate(() => new Promise(r => setTimeout(r, 500)));
  assert.deepEqual(await page.evaluate(() => window.controls.slice(2).map(c => [c.setting, c.value])), [['nitrousOxide', 15]]);
  assert.equal(await tube('nitrousOxide'), '15.00');
  assert.equal(await tube('oxygen'), '5.00');
  // oxygen lowered takes nitrous oxide down: 0 by a Shift+click, so none
  await frame.evaluate(sel => document.querySelector(sel).dispatchEvent(new PointerEvent('pointerdown', { button: 0, shiftKey: true, bubbles: true })), button('flow', 'oxygen', -1));
  await page.waitForFunction('window.controls.length >= 4');
  assert.equal(await tube('nitrousOxide'), '0.00');
  assert.equal(await frame.evaluate(() => machineOxygenFloor(0.4)), 0.2);
  assert.equal(await frame.evaluate(() => machineN2OCeiling(0.1)), 0.3);
  // No oxygen in the fresh gas against 0.26 L/min taken up, once the air is off too
  await frame.evaluate(sel => document.querySelector(sel).dispatchEvent(new PointerEvent('pointerdown', { button: 0, shiftKey: true, bubbles: true })), button('flow', 'air', -1));
  await page.waitForFunction('window.controls.length >= 5');
  assert.equal(await frame.evaluate(() => Machine.status.textContent), 'Too little O₂');
  assert.match(await frame.evaluate(() => Machine.status.title), /oxygen the patient takes up/);
  assert.match(await frame.evaluate(() => Machine.status.closest('section').title), /gas loss/);
  // MAC to two decimals
  assert.match(await frame.evaluate(() => Machine.macValue.textContent), /^\d\.\d\d$/);
  // Past the stop: said across the screen, the capnogram cleared and still,
  // the controls inert; back before it, the screen as it was
  const stopShown = () => frame.evaluate(() => { const b = document.querySelector('#machine .mstopped'); return !!b && !b.hidden && b.offsetHeight > 0; });
  assert.equal(await stopShown(), false);
  await frame.evaluate(() => { Player.seek(Player.run.live.stop + 5); Machine.frame(1000, true); Machine.frame(2000, true); });
  assert.equal(await stopShown(), true);
  assert.match(await frame.evaluate(() => document.querySelector('#machine .mstopped').textContent), /unsustainable hypoxia/);
  assert.equal(await frame.evaluate(() => Machine.lastBin), -1);
  const before = await page.evaluate(() => window.controls.length);
  await frame.evaluate(sel => document.querySelector(sel).click(), button('flow', 'air', 1));
  await page.evaluate(() => new Promise(r => setTimeout(r, 500)));
  assert.equal(await page.evaluate(() => window.controls.length), before);
  await frame.evaluate(() => Player.seek(100));
  assert.equal(await stopShown(), false);
});

// Steven L. Shafer, 2026-12-10: one volatile agent for the case, the others
// gone from the vaporizer once it is chosen; and on the machine screen itself
// the corner's machine button opens the 2D view, not a second machine screen
test('a live machine screen keeps one volatile agent, and its corner opens the 2D view', { skip }, async t => {
  const page = await open(t, null);
  const live = { ...MACHINE, live: { top: 8, flow: 50 } };
  live.machine = { ...MACHINE.machine,
    vaporizers: [{ gas: 'sevoflurane', label: 'Sevo', setting: MACHINE.machine.vaporizers[0].setting },
                 { gas: 'desflurane', label: 'Des', setting: MACHINE.t.map(() => 0) }] };
  await page.evaluate(run => new Promise(resolve => {
    window.addEventListener('message', e => {
      const f = document.getElementById('live');
      if (!f || e.source !== f.contentWindow || e.data.type !== 'stanpumpR-viewer-ready') return;
      f.contentWindow.postMessage({ type: 'stanpumpR-viewer-run', run }, location.origin); resolve();
    });
    const f = document.createElement('iframe');
    f.id = 'live'; f.style.width = '1250px'; f.style.height = '780px';
    f.src = location.pathname + '?t=11&view=machine';
    document.body.appendChild(f);
  }), live);
  const frame = page.frames().find(f => f.url().includes('t=11'));
  await frame.waitForFunction('Player.run && Machine.built');
  // before a vaporizer is opened, the chip chooses the agent
  assert.equal(await frame.evaluate(() => Machine.dial.chip.classList.contains('pick')), true);
  // the case's volatile chosen: the chip is no longer a choice, and the dial shows it
  await frame.evaluate(run => { run = JSON.parse(JSON.stringify(run)); run.live.volatile = 'sevoflurane'; Player.load(run); Player.pause(); }, live);
  await frame.waitForFunction('Machine.built');
  assert.equal(await frame.evaluate(() => Machine.volatile), 'sevoflurane');
  assert.equal(await frame.evaluate(() => Machine.dial.chip.classList.contains('pick')), false);
  assert.equal(await frame.evaluate(() => Machine.dial.gas), 'sevoflurane');
  // the corner's buttons on the machine screen: 3D and 2D, no second machine
  const label = await frame.evaluate(() => document.querySelector('#machineWindow .long').textContent);
  assert.equal(label, '2D');
  assert.match(await frame.evaluate(() => document.getElementById('machineWindow').title), /2D view/);
  assert.equal(await frame.evaluate(() => document.getElementById('newWindow').textContent), '3D');
});

// Devin on PR 1253: nitrous oxide raised, then oxygen lowered before either
// was sent, reached the host as the oxygen alone; both are sent, nitrous
// oxide at the value the ratio controller shows
test('coupled flow changes made before a send all reach the host', { skip }, async t => {
  const page = await open(t, null);
  const live = { ...MACHINE, live: { top: 8, flow: 50 } };
  await page.evaluate(run => new Promise(resolve => {
    window.controls = [];
    window.addEventListener('message', e => {
      const f = document.getElementById('live');
      if (!f || e.source !== f.contentWindow) return;
      if (e.data.type === 'stanpumpR-viewer-ready') { f.contentWindow.postMessage({ type: 'stanpumpR-viewer-run', run }, location.origin); resolve(); }
      if (e.data.type === 'stanpumpR-viewer-control') window.controls.push(e.data.control);
    });
    const f = document.createElement('iframe');
    f.id = 'live'; f.style.width = '1250px'; f.style.height = '780px';
    f.src = location.pathname + '?t=12&view=machine';
    document.body.appendChild(f);
  }), live);
  const frame = page.frames().find(f => f.url().includes('t=12'));
  await frame.waitForFunction('Player.run && Machine.built');
  await frame.evaluate(() => { Player.pause(); Player.seek(100); const k = Machine.index(Machine.T);
    Machine.set('flow', 'nitrousOxide', 15, k); Machine.set('flow', 'oxygen', 4.5, k); });
  await page.waitForFunction('window.controls.length >= 2');
  await page.evaluate(() => new Promise(r => setTimeout(r, 500)));
  assert.deepEqual(await page.evaluate(() => window.controls.map(c => [c.setting, c.value])),
                   [['nitrousOxide', 13.5], ['oxygen', 4.5]]);
});

// CodeRabbit on PR 1253: nitrous oxide raised and lowered again before it
// was sent left the oxygen it had taken up on the screen
test('a coupled setting the controller showed goes when its cause is undone', { skip }, async t => {
  const page = await open(t, null);
  const live = { ...MACHINE, live: { top: 8, flow: 50 } };
  await page.evaluate(run => new Promise(resolve => {
    window.addEventListener('message', e => {
      const f = document.getElementById('live');
      if (!f || e.source !== f.contentWindow || e.data.type !== 'stanpumpR-viewer-ready') return;
      f.contentWindow.postMessage({ type: 'stanpumpR-viewer-run', run }, location.origin); resolve();
    });
    const f = document.createElement('iframe');
    f.id = 'live'; f.style.width = '1250px'; f.style.height = '780px';
    f.src = location.pathname + '?t=13&view=machine';
    document.body.appendChild(f);
  }), live);
  const frame = page.frames().find(f => f.url().includes('t=13'));
  await frame.waitForFunction('Player.run && Machine.built');
  const oxygen = await frame.evaluate(() => { Player.pause(); Player.seek(100); const k = Machine.index(Machine.T);
    const was = Machine.current('flow', 'oxygen', k);
    Machine.set('flow', 'nitrousOxide', 15, k);
    const raised = Machine.current('flow', 'oxygen', k);
    Machine.set('flow', 'nitrousOxide', 0, k);
    return [was, raised, Machine.current('flow', 'oxygen', k)]; });
  assert.equal(oxygen[1], 5);
  assert.equal(oxygen[2], oxygen[0]);
});

// Thomas Henthorn, 2026-12-10: the graphs' time axis spanned all the engine had
// worked out ahead, so it rescaled as a live case went on and at each change.
// A live run's graphs show 30 minutes unless the user chooses another span,
// kept for every window, and move on by half a span near the right edge.
test('the graphs show a fixed span of time, chosen by the user', { skip }, async t => {
  const live = { ...MACHINE, live: { top: 8, flow: 500 } };
  const page = await open(t, live, '?t=1&view=graphs');
  await page.waitForFunction('Graphs.shown && Graphs.trends');
  await page.evaluate(() => { localStorage.removeItem('stanpumpR-graph-span'); Player.pause(); Player.seek(60); });
  const range = T => page.evaluate(x => Graphs.trends.range(x), T);
  assert.deepEqual(await range(60), [0, 1800]);
  // the user's choice, from the window's own buttons
  await page.click('#graphs .gspans button[data-span="10"]');
  assert.equal(await page.evaluate(() => localStorage.getItem('stanpumpR-graph-span')), '10');
  assert.deepEqual(await range(60), [0, 600]);
  assert.equal(await page.$eval('#graphs .gspans button.on', e => e.textContent), '10 min');
  // past 85% of the span, it moves on by half of it
  assert.deepEqual(await range(540), [300, 900]);
  // while the run plays, the buttons are kept and a press held across frames
  // still chooses (Devin on PR 1264)
  await page.evaluate(() => { window.spanButton = document.querySelector('#graphs .gspans button[data-span="60"]'); Player.play(); });
  const box = await (await page.$('#graphs .gspans button[data-span="60"]')).boundingBox();
  await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
  await page.mouse.down();
  await page.evaluate(() => new Promise(r => setTimeout(r, 400)));
  await page.mouse.up();
  assert.equal(await page.evaluate(() => localStorage.getItem('stanpumpR-graph-span')), '60');
  assert.equal(await page.evaluate(() => document.querySelector('#graphs .gspans button[data-span="60"]') === window.spanButton), true);
  await page.evaluate(() => Player.pause());
  // the whole run
  await page.click('#graphs .gspans button[data-span="whole"]');
  const r = await page.evaluate(() => [Player.run.t[0], Player.run.t[Player.run.t.length - 1]]);
  assert.deepEqual(await range(60), r);
  // the t key moves to the next span, from the whole run to 10 minutes
  await page.keyboard.press('t');
  assert.deepEqual(await range(60), [0, 600]);
  // a choice holds where the browser refuses to store it (CodeRabbit on PR 1264)
  await page.evaluate(() => { Storage.prototype.setItem = () => { throw new Error('refused'); }; });
  await page.click('#graphs .gspans button[data-span="30"]');
  assert.deepEqual(await range(60), [0, 1800]);
  assert.equal(await page.$eval('#graphs .gspans button.on', e => e.textContent), '30 min');
  await page.evaluate(() => localStorage.removeItem('stanpumpR-graph-span'));
  assertClean(page);
});
