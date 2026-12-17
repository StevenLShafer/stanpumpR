// stanpumpR viewer — windows that play in step (companions.js)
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
// this process (the windows talk on the page's own origin, which a file://
// page does not have) and driven in headless Chrome or Edge: the first window
// opens a companion with w or its button, hands it the run, and the two play
// in step until the first closes or reloads. Messages from any other window
// are refused. A view added through Views.register is shown and drawn.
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

// The first window, with a run, as stanpumpR's pop-up is once its run arrives.
async function hub(t, run = DRUG) {
  const page = watch(await browser.newPage());
  await page.setViewport({ width: 1000, height: 700 });
  await page.goto(base + '?t=1', { waitUntil: 'load' });
  await page.waitForFunction('typeof Player !== "undefined" && typeof Companions !== "undefined"');
  assert.equal(await page.evaluate(r => Player.load(r), run), true);
  t.after(() => page.close().catch(() => {}));
  return page;
}

// Press w (a key is a user gesture, so the window is not blocked) and take the companion.
// A companion loads the whole page, three.js included, in software WebGL:
// on CI's runners that took more than 10 s now and then, and a different test
// timed out each time (the window that joins later, the reloaded companion,
// the companion closed by a new run, 2026-12-09 and 10), so the waits for a
// window to load are COMPANION_LOAD_MS, as the tile test allows 60 s.
const COMPANION_LOAD_MS = 45000;
async function openCompanion(t, page) {
  const opened = browser.waitForTarget(x => x.opener() === page.target(), { timeout: COMPANION_LOAD_MS });
  await page.bringToFront();
  await page.keyboard.press('w');
  const target = await opened;
  const comp = watch(await target.page());
  await comp.setViewport({ width: 1000, height: 700 });
  await comp.waitForFunction('typeof Player !== "undefined" && Player.run && Clock.shared', { timeout: COMPANION_LOAD_MS });
  await page.waitForFunction('Clock.shared && Companions.list.some(c => c.ready)', { timeout: COMPANION_LOAD_MS });
  t.after(() => comp.close().catch(() => {}));
  return comp;
}

// clockT: the time the window's clock gives now, which it draws at its next
// frame. Player.T is set only when a frame is drawn, and the browser draws no
// frames in a window behind another, so read alone it lagged by up to 65 s
// of the run in CI while the two clocks agreed.
const clock = page => page.evaluate(() => ({ T: Player.T, clockT: Clock.now(), playing: Player.playing, speed: Player.speed,
  anchorT: Clock.anchorT, anchorWall: Clock.anchorWall, view: Player.view, now: Date.now() }));

// Whether the window closed, as the browser saw it: an evaluate that fails
// while the page is still open (a navigation) is not taken for a close
// (CodeRabbit on #1182).
async function closed(page, ms = 15000) {
  for (const end = Date.now() + ms; Date.now() < end; await wait(100)) {
    if (page.isClosed()) return true;
    try { if (await page.evaluate(() => window.closed)) return true; }
    catch (err) { if (page.isClosed()) return true; }
  }
  return page.isClosed();
}

const assertClean = (...pages) => { for (const p of pages) assert.deepEqual(p.errors, [], 'page errors'); };

test('w opens the other view in a window of its own, which gets the run', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  const c = await comp.evaluate(() => ({ role: Companions.role, view: Player.view, drug: Player.run.drug,
    button: getComputedStyle(document.getElementById('newWindow')).display, brand: document.getElementById('brandView').textContent }));
  assert.equal(c.role, 'companion');
  assert.equal(c.view, '3d', 'the 2D window opens the 3D view');
  assert.equal(c.drug, DRUG.drug);
  assert.equal(c.button, 'none', 'a companion opens no windows of its own');
  assert.equal(c.brand, '3D');
  assert.equal((await clock(page)).view, '2d', 'the first window keeps its view');
  // Again: the same window comes to the front, not a second one.
  const before = (await browser.pages()).length;
  await page.keyboard.press('w');
  await wait(500);
  assert.equal((await browser.pages()).length, before, 'a second w opened another window');
  assertClean(page, comp);
});

test('the button opens it too, and the companion opens in 2D from a window showing 3D', { skip }, async t => {
  const page = await hub(t);
  await page.evaluate(() => Player.setView('3d'));
  const opened = browser.waitForTarget(x => x.opener() === page.target(), { timeout: COMPANION_LOAD_MS });
  await page.click('#newWindow');
  const comp = watch(await (await opened).page());
  t.after(() => comp.close().catch(() => {}));
  await comp.waitForFunction('typeof Player !== "undefined" && Player.run && Clock.shared', { timeout: COMPANION_LOAD_MS });
  assert.equal((await clock(comp)).view, '2d');
  assertClean(page, comp);
});

test('Play, Pause, the time bar, the speed and Stop move both windows, from either', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  const end = DRUG.t[DRUG.t.length - 1];

  // Play in the first window: both play, on one anchor.
  await page.click('#play');
  await comp.waitForFunction('Player.playing');
  await wait(600);
  let a = await clock(page), b = await clock(comp);
  assert.equal(b.playing, true);
  assert.equal(b.anchorT, a.anchorT, 'the windows play from different anchors');
  assert.equal(b.anchorWall, a.anchorWall);
  assert.equal(b.speed, a.speed);
  // Each read at its own moment: both carried to the later one.
  const at = Math.max(a.now, b.now), Ta = a.clockT + a.speed * (at - a.now) / 1000, Tb = b.clockT + b.speed * (at - b.now) / 1000;
  assert.ok(Math.abs(Ta - Tb) <= a.speed * 0.1, `out of step by ${Math.abs(Ta - Tb)} s of the run`);
  // ... and the window in front draws the time its clock gives, a frame
  // behind at most (allowed: 0.5 s)
  // (waited for: a window just brought to the front draws its next frame when
  // the browser gives it one, which on CI took more than 300 ms)
  await comp.bringToFront();
  await comp.waitForFunction(() => Math.abs(Player.T - Clock.now()) <= Player.speed * 0.5, { timeout: 10000 });

  // Pause in the companion: both stop at the same time.
  await comp.click('#pause');
  await page.waitForFunction('!Player.playing');
  a = await clock(page); b = await clock(comp);
  assert.equal(a.T, b.T, 'paused at different times');

  // The time bar in the first window.
  const T = DRUG.t[0] + 0.4 * (end - DRUG.t[0]);
  await page.evaluate(T => { const s = document.getElementById('t'); s.value = T; s.dispatchEvent(new Event('input')); }, T);
  await comp.waitForFunction(T => Math.abs(Player.T - T) < 1e-9, {}, T);

  // Faster in the companion (the + key): the first window follows.
  const speed0 = a.speed;
  await comp.bringToFront();
  await comp.keyboard.press('+');
  await page.waitForFunction(s => Player.speed > s, {}, speed0);
  assert.equal((await clock(page)).speed, (await clock(comp)).speed);

  // Play from the companion, then Stop in the first window: both back at the start, paused.
  await comp.click('#play');
  await page.waitForFunction('Player.playing');
  await page.click('#stop');
  await comp.waitForFunction(t0 => !Player.playing && Player.T === t0, {}, DRUG.t[0]);
  assertClean(page, comp);
});

test('a run played to its end stops at the end in both windows', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  const end = DRUG.t[DRUG.t.length - 1];
  await page.evaluate(end => { const s = document.getElementById('t'); s.value = end - 0.5; s.dispatchEvent(new Event('input')); }, end);
  await comp.waitForFunction(T => Math.abs(Player.T - T) < 1e-9, {}, end - 0.5);
  await page.click('#play');
  await page.waitForFunction(e => !Player.playing && Player.T === e, { timeout: 10000 }, end);
  await comp.waitForFunction(e => !Player.playing && Player.T === e, { timeout: 10000 }, end);
  assertClean(page, comp);
});

test('saving a video pauses every window', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.click('#play');
  await comp.waitForFunction('Player.playing');
  await comp.click('#saveVideo');
  await page.waitForFunction('!Player.playing');
  const a = await clock(page), b = await clock(comp);
  assert.equal(a.T, b.T);
  assertClean(page, comp);
});

// Devin's review of #1182: a Play from the other window set this one playing
// behind its open video card, and the save then filmed two different times.
test('a window with its video card open stays paused while the other plays, and joins it when the card closes', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.click('#saveVideo');
  await comp.waitForFunction('!Player.playing');
  const T0 = (await clock(page)).T;
  await comp.click('#play');
  await comp.waitForFunction(T0 => Player.T > T0 + 1, { timeout: 10000 }, T0);
  const held = await page.evaluate(() => ({ playing: Player.playing, T: Player.T, pending: !!Clock.pending }));
  assert.deepEqual(held, { playing: false, T: T0, pending: true }, 'the window behind the video card moved');
  // Closed, the card lets the window join the one playing.
  await page.keyboard.press('Escape');
  await page.waitForFunction('Player.playing && !Clock.pending', { timeout: 5000 });
  // Both readings carried to one moment (each playing at its speed).
  const a = await clock(page), b = await clock(comp);
  const aThen = a.T + (b.now - a.now) / 1000 * a.speed;
  assert.ok(Math.abs(aThen - b.T) <= b.speed * 0.5, `the windows are out of step: ${aThen} and ${b.T}`);
  // While a video is saved, its frames alone set the time shown.
  const still = await page.evaluate(async () => {
    Player.play(); Video.busy = true;      // playing as a save begins (play() itself refuses during one)
    const T = Player.T;
    for (let k = 0; k < 6; k++) await new Promise(r => requestAnimationFrame(r));
    const moved = Player.T !== T;
    Video.busy = false; Player.pause();
    return moved;
  });
  assert.equal(still, false, 'the player moved the time while a video was saved');
  assertClean(page, comp);
});

// CodeRabbit on #1182: a partner playing while the card was open kept playing
// through the save; now the save pauses every window, holds this one while it
// runs whatever the others do, and lets it join them once the card closes.
test('a save pauses every window and holds its own until its card closes', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.click('#saveVideo');
  await comp.click('#play');
  await comp.waitForFunction('Player.playing');
  // A recorder that waits until the test lets it finish (cancelled: null).
  await page.evaluate(() => {
    if (!('VideoEncoder' in window)) window.VideoEncoder = function () {};
    Video.record = () => new Promise(r => { window.finishSave = r; });
    Video.save();
  });
  await page.waitForFunction('Video.busy');
  await comp.waitForFunction('!Player.playing', { timeout: 5000 });
  const T0 = (await clock(page)).T;
  assert.equal((await clock(comp)).T, T0, 'the save paused the other window elsewhere');
  // The other window plays on during the save; this one does not move.
  await comp.click('#play');
  await comp.waitForFunction(T0 => Player.T > T0 + 1, { timeout: 10000 }, T0);
  const during = await page.evaluate(async () => {
    for (let k = 0; k < 6; k++) await new Promise(r => requestAnimationFrame(r));
    return { playing: Player.playing, T: Player.T };
  });
  assert.deepEqual(during, { playing: false, T: T0 }, 'the window moved during its save');
  // The save ends (cancelled): the card stays, and still holds the window.
  await page.evaluate(() => window.finishSave(null));
  await page.waitForFunction('!Video.busy');
  assert.equal(await page.evaluate(() => Player.playing), false);
  await page.keyboard.press('Escape');
  await page.waitForFunction('Player.playing', { timeout: 5000 });
  assertClean(page, comp);
});

// CodeRabbit on #1182: a seek in each window at once left them apart.
test('two changes that cross in flight end at the later one in both windows', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  const speed = (await clock(page)).speed;
  // The first window moves the time bar to 20 s ...
  await page.evaluate(() => { const b = document.getElementById('t'); b.value = 20; b.dispatchEvent(new Event('input')); });
  await comp.waitForFunction('Player.T === 20');
  const w = await page.evaluate(() => Clock.lastWall);
  // ... while a move to 40 s, made just before it, is still on its way from the other.
  await comp.evaluate((w, speed) => opener.postMessage({ type: 'stanpumpR-viewer-clock', T: 40, wall: w - 50, speed, playing: false }, location.origin), w, speed);
  // And the same the other way: the first window's older word reaches the other late.
  await page.evaluate((w, speed) => Companions.post({ type: 'stanpumpR-viewer-clock', T: 30, wall: w - 50, speed, playing: false }, null), w, speed);
  await wait(500);
  assert.equal((await clock(page)).T, 20, 'the first window took an older change');
  assert.equal((await clock(comp)).T, 20, 'the other window took an older change');
  assertClean(page, comp);
});

// CodeRabbit on #1182: a second companion re-anchored every window to the first window's last frame.
test('a window that joins later plays from the anchor the others play from', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.click('#play');
  await comp.waitForFunction('Player.playing');
  const before = await page.evaluate(() => ({ T: Clock.anchorT, wall: Clock.anchorWall }));
  await page.keyboard.press('v');               // the first window in 3D: w opens a 2D window
  const opened = browser.waitForTarget(x => x.opener() === page.target() && x !== comp.target(), { timeout: COMPANION_LOAD_MS });
  await page.keyboard.press('w');
  const third = watch(await (await opened).page());
  t.after(() => third.close().catch(() => {}));
  await third.waitForFunction('typeof Player !== "undefined" && Player.run && Player.playing', { timeout: COMPANION_LOAD_MS });
  await page.waitForFunction('Companions.list.filter(c => c.ready).length === 2');
  assert.deepEqual(await page.evaluate(() => ({ T: Clock.anchorT, wall: Clock.anchorWall })), before, 'the anchor moved when a window joined');
  assert.deepEqual(await third.evaluate(() => ({ T: Clock.anchorT, wall: Clock.anchorWall })), before);
  assertClean(page, comp, third);
});

// CodeRabbit on #1182: a speed change announced the last frame's time, a frame behind.
test('a change of speed while playing in step carries the time forward, never back', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.click('#play');
  await comp.waitForFunction('Player.playing');
  // A frame that lags the shared time (as a stalled one does), then a change of speed, at once.
  for (const how of ['key', 'slider']) {
    const r = await page.evaluate(how => {
      const shared = Clock.now();
      Player.seek(Player.T - 10);
      if (how === 'key') Player.userNextSpeed(-1);
      else { const sp = document.getElementById('speedSlider'); sp.value = Math.max(0, +sp.value - 1); sp.dispatchEvent(new Event('input')); }
      return { shared, anchor: Clock.anchorT };
    }, how);
    assert.ok(r.anchor >= r.shared, `${how}: the speed change moved the time back from ${r.shared} to ${r.anchor}`);
  }
  assertClean(page, comp);
});

// Devin's review of #1182: a run file dropped into either window split the pair.
test('a companion refuses a run file; a run loaded in the first window closes its companions', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  const drop = (p, text) => p.evaluate(text => Player.readFile(new File([text], 'run.json', { type: 'application/json' })), text);
  await drop(comp, JSON.stringify(GAS));
  await wait(300);
  assert.equal(await comp.evaluate(() => Player.run.drug), DRUG.drug, 'the companion took a run of its own');
  // A file that is not a run leaves the pair as it was.
  await drop(page, '{ not json');
  await wait(300);
  assert.equal(comp.isClosed(), false, 'a failed import closed the companion');
  assert.equal(await page.evaluate(() => Clock.shared), true);
  // A run the first window takes is a new run: the companion closes.
  await drop(page, JSON.stringify(GAS));
  assert.equal(await closed(comp), true, 'the companion outlived the run it was showing');
  assert.deepEqual(await page.evaluate(() => ({ gas: Player.gas, shared: Clock.shared, companions: Companions.list.length })),
    { gas: true, shared: false, companions: 0 });
  assertClean(page);
});

// Devin's review of #1182: a companion switched to 2D was brought forward for the 3D view.
test('a companion that changed its view is brought forward for the view it shows now', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await comp.bringToFront();
  await comp.keyboard.press('v');
  await page.waitForFunction('Companions.list[0].view === "2d"', { timeout: 5000 });
  // The first window asks for the 3D view again: no window shows it now, so one opens, in 3D.
  const opened = browser.waitForTarget(x => x.opener() === page.target() && x !== comp.target(), { timeout: COMPANION_LOAD_MS });
  await page.bringToFront();
  await page.keyboard.press('w');
  const third = watch(await (await opened).page());
  t.after(() => third.close().catch(() => {}));
  await third.waitForFunction('typeof Player !== "undefined" && Player.run && Clock.shared', { timeout: COMPANION_LOAD_MS });
  assert.equal(await third.evaluate(() => Player.view), '3d');
  assert.equal(await comp.evaluate(() => Player.view), '2d', 'the companion was sent back to 3D');
  // In 3D, the first window's w brings forward the companion that shows 2D, opening nothing.
  await page.keyboard.press('v');
  const before = (await browser.pages()).length;
  await page.keyboard.press('w');
  await wait(500);
  assert.equal((await browser.pages()).length, before, 'a window opened for a view a companion shows');
  assertClean(page, comp, third);
});

// Antigravity's round-6 audit, V-02: a companion that changed its view and
// was then reloaded came back in its address's view, while its first window
// still took it for the view it had changed to, so w opened a second window
// for a view a companion already showed.
test('a reloaded companion tells its first window the view it shows again', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await comp.bringToFront();
  // the key reaches the companion only once it has the focus; on a slow CI
  // runner the hub then heard of the change after the 5 s this waited
  // (viewer-tests on #1251, where the same code had passed a commit earlier)
  await comp.waitForFunction('document.hasFocus()', { timeout: 10000 });
  await comp.keyboard.press('v');
  await comp.waitForFunction('Player.view === "2d"', { timeout: 10000 });
  await page.waitForFunction('Companions.list[0].view === "2d"', { timeout: 10000 });
  await comp.reload({ waitUntil: 'load' });
  await comp.waitForFunction('typeof Player !== "undefined" && Player.run && Clock.shared', { timeout: COMPANION_LOAD_MS });
  assert.equal(await comp.evaluate(() => Player.view), '3d');
  await page.waitForFunction('Companions.list[0].view === "3d"', { timeout: 10000 });
  const before = (await browser.pages()).length;
  await page.bringToFront();
  await page.keyboard.press('w');
  await wait(500);
  assert.equal((await browser.pages()).length, before, 'w opened a second window for the view the reloaded companion shows');
  assertClean(page, comp);
});

test('the companion closes when the first window reloads for a new run', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.goto(base + '?t=2', { waitUntil: 'load' });       // what stanpumpR does with a new run
  assert.equal(await closed(comp), true, 'the companion outlived its first window\'s run');
});

// Devin's round-6 audit, F-01: a reload keeps the address, so the companion
// went on playing an old run beside a first window that waited for ever.
test('the companion closes when the first window reloads at the same address', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.reload({ waitUntil: 'load' });
  assert.equal(await closed(comp), true, 'the companion outlived its first window\'s reload');
});

// Codex's round-6 audit, V-01: without WebGL the renderer's error stopped the
// page's start, and even the 2D view stayed empty with no word.
test('without WebGL the 2D view plays and the 3D view says why it is not there', { skip }, async t => {
  const page = watch(await browser.newPage());
  t.after(() => page.close().catch(() => {}));
  await page.evaluateOnNewDocument(() => {
    const get = HTMLCanvasElement.prototype.getContext;
    HTMLCanvasElement.prototype.getContext = function (type, ...rest) {
      return /webgl/i.test(String(type)) ? null : get.call(this, type, ...rest);
    };
  });
  await page.setViewport({ width: 1000, height: 700 });
  await page.goto(base + '?t=1', { waitUntil: 'load' });
  await page.waitForFunction('typeof Player !== "undefined" && typeof Companions !== "undefined"');
  page.errors = page.errors.filter(e => !/WebGL/i.test(e));      // three.js's own report of the failure
  assert.equal(await page.evaluate(() => View.failed), true);
  assert.equal(await page.evaluate(r => Player.load(r), GAS), true);
  assert.equal(await page.evaluate(() => Player.view), '2d');
  assert.ok(await page.evaluate(() => document.querySelectorAll('#flat svg *').length) > 20, 'the 2D view drew nothing');
  await page.keyboard.press('v');
  assert.equal(await page.evaluate(() => Player.view), '2d');
  assert.match(await page.evaluate(() => document.body.innerText), /3D view needs WebGL/);
  await page.click('#play'); await wait(500);
  assert.ok(await page.evaluate(() => Player.T) > 0, 'the 2D view did not play');
  page.errors = page.errors.filter(e => !/WebGL/i.test(e));
  assertClean(page);
});

test('the companion closes when the first window closes', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  await page.close();
  assert.equal(await closed(comp), true, 'the companion outlived its first window');
});

test('a gas run opens its 3D view in a companion', { skip }, async t => {
  const page = await hub(t, GAS);
  const comp = await openCompanion(t, page);
  const c = await comp.evaluate(() => ({ kind: Player.run.kind, gas: Player.gas, view: Player.view }));
  assert.deepEqual(c, { kind: 'gas', gas: true, view: '3d' });
  await page.click('#play');
  await comp.waitForFunction('Player.playing');
  await page.click('#pause');
  await comp.waitForFunction('!Player.playing');
  assert.equal((await clock(page)).T, (await clock(comp)).T);
  assertClean(page, comp);
});

test('only the windows that belong together are heard', { skip }, async t => {
  const page = await hub(t);
  const comp = await openCompanion(t, page);
  const T0 = (await clock(page)).T;
  const forged = { type: 'stanpumpR-viewer-clock', T: T0 + 100, wall: Date.now(), speed: (await clock(page)).speed, playing: false };
  // From a frame inside the first window, and inside the companion: neither is the other's window.
  for (const p of [page, comp]) {
    await p.evaluate(m => {
      const f = document.createElement('iframe');
      document.body.appendChild(f);
      f.contentWindow.eval(`parent.postMessage(${JSON.stringify(m)}, parent.location.origin)`);
    }, forged);
  }
  // And the companion's own hub cannot be told to close it by anyone else.
  await comp.evaluate(() => { const f = document.createElement('iframe'); document.body.appendChild(f);
    f.contentWindow.eval("parent.postMessage({ type: 'stanpumpR-viewer-closing' }, parent.location.origin)"); });
  await wait(500);
  assert.equal((await clock(page)).T, T0, 'the first window took a clock from a frame');
  assert.equal((await clock(comp)).T, T0, 'the companion took a clock from a frame');
  assert.equal(comp.isClosed(), false, 'the companion closed on a frame\'s word');
  // A clock with a value no window sends is refused.
  const refused = await page.evaluate(() => [
    Clock.apply({ T: NaN, wall: 0, speed: 1, playing: false }),
    Clock.apply({ T: 0, wall: 0, speed: 0.123, playing: false }),
    Clock.apply({ T: 0, wall: 0, speed: SPEEDS[0], playing: 'yes' })]);
  assert.deepEqual(refused, [false, false, false]);
  assertClean(page, comp);
});

test('a companion opens no window of its own, and a window alone keeps its own clock', { skip }, async t => {
  const page = await hub(t);
  assert.equal(await page.evaluate(() => Clock.shared), false, 'a window alone shares its clock');
  const comp = await openCompanion(t, page);
  const before = (await browser.pages()).length;
  await comp.bringToFront();
  await comp.keyboard.press('w');
  await wait(500);
  assert.equal((await browser.pages()).length, before);
  await comp.close();
  await page.waitForFunction('!Clock.shared', { timeout: 5000 });
  // Alone again, it still plays.
  const T0 = (await clock(page)).T;
  await page.click('#play');
  await page.waitForFunction(T0 => Player.T > T0, { timeout: 10000 }, T0);
  assertClean(page);
});

test('a view added through Views.register is shown, drawn and given way when it cannot draw a run', { skip }, async t => {
  const page = await hub(t);
  const r = await page.evaluate(async run => {
    const el = document.createElement('div'); el.id = 'testView'; document.body.appendChild(el);
    const seen = { show: 0, hide: 0, draw: 0, frame: 0, lastT: null };
    Views.register('test', { element: 'testView', label: 'Test', canShow: r => r.kind !== 'gas',
      show() { seen.show++; }, hide() { seen.hide++; }, draw(st, T) { seen.draw++; seen.lastT = T; }, frame() { seen.frame++; } });
    Player.setView('test');
    // six animation frames, however long they take (a fixed 300 ms gave
    // GitHub's runner fewer than six)
    for (let k = 0; k < 6; k++) await new Promise(r => requestAnimationFrame(r));
    const shown = { el: el.style.display, flat: document.getElementById('flat').style.display,
      view: document.getElementById('view').style.display, extra: document.body.classList.contains('extra-view'),
      brand: document.getElementById('brandView').textContent, T: Player.T };
    // The video films only 2D or 3D.
    Video.open();
    const video = Video.shown();
    // A run this view cannot draw: the 2D view takes over.
    Player.load(run);
    const after = { view: Player.view, el: el.style.display };
    let bad = null;
    try { Views.register('3d', { element: 'x', label: 'x' }); } catch (e) { bad = e.message; }
    return { seen, shown, video, after, bad };
  }, GAS);
  assert.equal(r.seen.show, 1);
  assert.ok(r.seen.draw >= 1 && r.seen.lastT === r.shown.T, 'the view was not drawn at the time shown');
  assert.ok(r.seen.frame >= 5, `the view had ${r.seen.frame} animation frames in six`);
  assert.deepEqual([r.shown.el, r.shown.flat, r.shown.view, r.shown.extra, r.shown.brand], ['block', 'none', 'none', true, 'Test']);
  assert.equal(r.video, false, 'the video card opened in a view it cannot film');
  assert.equal(r.seen.hide, 1);
  assert.deepEqual(r.after, { view: '2d', el: 'none' });
  assert.match(r.bad, /not a name a view can have/);
  assertClean(page);
});

test('a view takes every run before it is drawn, and is told when it is shown or resized', { skip }, async t => {
  const page = await hub(t);
  const r = await page.evaluate(async other => {
    const el = document.createElement('div'); el.id = 'logView'; document.body.appendChild(el);
    const log = [];
    let run = null;
    Views.register('logged', { element: 'logView', label: 'Logged',
      setRun(x) { run = x; log.push('setRun:' + x.drug); }, show() { log.push('show'); }, resize() { log.push('resize'); },
      draw(st, T) { log.push(run ? 'draw' : 'draw-without-run'); } });
    const atRegister = log.slice();
    Player.setView('logged');
    const onShow = log.slice(atRegister.length);
    log.length = 0;
    window.dispatchEvent(new Event('resize'));
    const onResize = log.slice();
    log.length = 0;
    Player.load(other);
    return { atRegister, onShow, onResize, onLoad: log.slice(), T: Player.T, t0: other.t[0] };
  }, { ...DRUG, drug: 'another' });
  assert.deepEqual(r.atRegister, ['setRun:' + DRUG.drug], 'a view registered after a run did not take it');
  assert.deepEqual(r.onShow.slice(0, 3), ['show', 'resize', 'draw']);
  assert.deepEqual(r.onResize, ['resize']);
  assert.equal(r.onLoad[0], 'setRun:another', 'a new run was drawn before the view had it');
  assert.ok(!r.onLoad.includes('draw-without-run'));
  assert.ok(r.onLoad.includes('draw'));
  assertClean(page);
});
