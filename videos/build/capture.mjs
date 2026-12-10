// Screen capture, timed to the narration.
//
// The app is started from THIS working tree, the way tests/playwright/harness.js
// starts it, so a video is built against the code in front of you and not
// against production.  One continuous recording per episode; the scene actions
// are performed at the cumulative audio offsets, so nothing is aligned by hand.
//
// `buildTimeline()` is pure and is what `--plan` prints: the manifest and the
// clip durations decide the whole timeline before a browser is launched.

import { spawn } from 'node:child_process';
import { existsSync, mkdirSync } from 'node:fs';
import { join } from 'node:path';
import { createRequire } from 'node:module';
import { interpolate, repoRoot, rscript } from './manifest.mjs';

const SETTLE_MS = 400;             // after a redraw, before the next action
const OVERRUN_TOLERANCE_MS = 250;  // slack before a scene is called an overrun

export function buildTimeline(manifest, clips, values) {
  const byScene = new Map(clips.map(c => [c.scene, c]));
  const steps = [];
  let at = 0;
  for (const scene of manifest.scenes || []) {
    const clip = byScene.get(scene.id);
    const narrationMs = clip ? clip.durationMs : 0;
    const pauseMs = Math.round(Number(scene.pause_after || 0) * 1000);
    const actions = [];

    if (scene.open) actions.push({ do: 'open', url: interpolate(scene.open, values) });
    if (scene.click?.label) actions.push({ do: 'click', label: scene.click.label });
    if (scene.add_dose) actions.push({ do: 'addDoseRow', row: scene.add_dose });
    if (scene.open_help?.drug) actions.push({ do: 'openHelp', drug: scene.open_help.drug });
    if (scene.hover) {
      actions.push({
        do: 'hover',
        panel: scene.hover.panel,
        minutes: Number(interpolate(String(scene.hover.at_minutes ?? ''), values))
      });
    }
    if (scene.highlight) actions.push({ do: 'highlight', ...scene.highlight });
    // `focus` is the choreography (Shafer, 2026-12-09: zoom in on the dose
    // table, out to full, in on the graph, to the X axis, pan to the Y axis,
    // pan to the legend...).  `on` is either a DOM selector the app owns, or
    // a named region of the plot from plot-geometry.json, or "full".
    if (scene.focus) actions.push({ do: 'focus', ...(typeof scene.focus === 'string' ? { on: scene.focus } : scene.focus) });
    if (scene.wait === 'idle') actions.push({ do: 'waitIdle' });

    // `watch_seconds`: the narrator stops and lets the picture run (Shafer,
    // 2026-12-09 — "as shown here", "let's watch this run").  The frame is
    // held for at least this long whatever the narration's length, and the
    // silence costs nothing, because the next clip is simply delayed to the
    // later offset by the narration layout.
    const watchMs = Math.round(Number(scene.watch_seconds || 0) * 1000);
    const holdMs = Math.max(narrationMs + pauseMs, watchMs);

    steps.push({ scene: scene.id, atMs: at, narrationMs, pauseMs, watchMs, holdMs, actions });
    at += holdMs;
  }
  return { totalMs: at, steps };
}

// Is a saved recording still valid for the narration in hand?
//
// A recording cannot be re-timed, so it is only good for the clips it was shot
// against.  Compare the audio cache KEYS, which are sha256 of the narration
// text and the voice, not merely the durations: a reworded sentence of the
// same length, or a scene added or removed, passes a duration comparison and
// would mux a film whose narration no longer matches its picture (CodeRabbit,
// PR #1250).  Durations are still compared, because ffprobe appearing between
// the two stages changes them without changing a key.
export function staleNarration(captured, clips) {
  const was = captured?.clips || [];
  const now = clips.map(c => ({ scene: c.scene, key: c.key, durationMs: c.durationMs }));
  const stale = [];
  for (const old of was) {
    const match = now.find(c => c.scene === old.scene);
    if (!match) stale.push({ scene: old.scene, why: 'the scene is gone' });
    else if (old.key && match.key && old.key !== match.key) {
      stale.push({ scene: old.scene, why: 'the narration was reworded' });
    } else if (Math.abs((match.durationMs ?? 0) - (old.durationMs ?? 0)) > 50) {
      stale.push({ scene: old.scene, why: 'the clip is a different length' });
    }
  }
  for (const scene of now) {
    if (!was.find(c => c.scene === scene.scene)) {
      stale.push({ scene: scene.scene, why: 'the scene is new' });
    }
  }
  return stale;
}

// What the capture actually did, which is what the narration and the captions
// are then laid out on.  A redraw that takes longer than its narration is not
// a failure (an earlier version threw): the narrator pauses, the picture runs,
// and everything after it moves down by the difference.  Only the contract on
// the whole film's length can be broken by it, which the caller reports.
export function measuredTimeline(planned, actualHolds) {
  const steps = [];
  let at = 0;
  for (const step of planned.steps) {
    const held = Math.max(actualHolds.get(step.scene) ?? step.holdMs, step.narrationMs);
    steps.push({ ...step, atMs: at, holdMs: held });
    at += held;
  }
  return { totalMs: at, steps };
}

// --- driving the app ---------------------------------------------------------

function startApp(port) {
  const root = repoRoot();
  const code = `pkgload::load_all(".", quiet = TRUE); ` +
    `options(shiny.testmode = TRUE); ` +
    `shiny::runApp(run_app(), port = ${port}, launch.browser = FALSE)`;
  const child = spawn(rscript(), ['-e', code], {
    cwd: root, stdio: ['ignore', 'pipe', 'pipe']
  });
  child.stdout.on('data', d => process.stdout.write(`[app] ${d}`));
  child.stderr.on('data', d => process.stderr.write(`[app] ${d}`));
  return child;
}

async function waitForApp(url, timeoutMs = 120000) {
  const deadline = Date.now() + timeoutMs;
  while (Date.now() < deadline) {
    try {
      const r = await fetch(url, { method: 'GET' });
      if (r.ok) return true;
    } catch {}
    await new Promise(r => setTimeout(r, 500));
  }
  throw new Error(`the app did not answer at ${url}`);
}

// Shiny is idle when it is neither busy nor waiting on an output.  The grids
// suite waits on the same class the Working cover watches.
// Idle is not merely "the session is not busy": the first stills pass filmed
// the plot's spinner, because `shiny-busy` clears while the plot output is
// still recalculating and before its image exists. Wait for the picture
// itself — present, drawn, and not recalculating — which is what the viewer
// is waiting for too.
async function waitIdle(page, timeoutMs = 120000) {
  await page.waitForFunction(
    () => {
      if (document.documentElement.classList.contains('shiny-busy')) return false;
      const out = document.querySelector('#PlotSimulation');
      if (!out) return true;                       // a page with no plot
      // The Help tab leaves the Simulator's plot in the DOM but hidden, so a
      // scene that opens a help page waited two minutes for a picture nobody
      // was going to draw (the first full capture died here).
      if (out.offsetParent === null) return true;
      if (out.classList.contains('recalculating')) return false;
      const img = out.querySelector('img, canvas');
      return !!img && img.getBoundingClientRect().height > 50;
    },
    null, { timeout: timeoutMs }
  );
  await page.waitForTimeout(SETTLE_MS);
  // Now that the plot exists at its settled size, pin it — see pinPlotSize().
  // quietTheApp() runs straight after a navigation, when the plot is often not
  // drawn yet and there is no size to pin, so this is where it usually takes.
  await pinPlotSize(page);
}

// The app's own toasts and busy indicators are true to the program and wrong
// for a film: a scenario link raises "Loaded: ..." over the lower right, and
// Shiny draws a spinner over an output while it recalculates, which a zoom
// then magnifies into the middle of the picture. Both are suppressed for the
// capture only; nothing about the simulation changes.
async function quietTheApp(page) {
  await page.addStyleTag({
    content: `
      #shiny-notification-panel { display: none !important; }
      .recalculating::after, .recalculating::before { display: none !important; }
      .recalculating { opacity: 1 !important; filter: none !important; }
      .shiny-busy-indicator, shiny-busy-indicator,
      .shiny-spinner-output-container > .shiny-spinner-placeholder,
      #shiny-busy-indicator { display: none !important; }
      html.shiny-busy::after, body.shiny-busy::after { display: none !important; }
      :root { --shiny-spinner-url: none; }
      /* shinycssloaders, which is what the app actually uses: a blue three-bar
         loader sitting over the plot. A zoom magnifies it into the middle of
         the picture, which is how it was found. */
      .load-container, .loader, [id^="spinner-"] { display: none !important; }
      /* The Working cover (inst/www/app.js): the app tells a user it is
         thinking, which is right for a user and wrong for a film. The waits
         are cut, so the cover must never be in frame (Shafer, 2026-12-09:
         "the waiting screens should be edited out"). */
      #working-cover { display: none !important; }
    `
  }).catch(() => {});
  await pinPlotSize(page);
}

// The camera is a CSS transform on <body> (§3.4), and Shiny measures a plot
// output with getBoundingClientRect(), which reports the TRANSFORMED box. So
// while the camera is zoomed the app believes its plot element has grown by
// the zoom, and the next thing that talks to the server -- a hover, a click,
// any redraw -- re-renders the plot at that size. The new image overflows its
// container by the zoom factor, the camera is left pointing at white margin,
// and it stays there until something re-renders it at an unzoomed moment.
//
// That is not a subtle wrongness: it put 21% of the first full render of
// episode 1 on screen as pure white, 130 seconds of it in one stretch,
// starting at the first `hover` and ending several scenes later. Nothing in
// the build could notice, because every stage succeeded.
//
// So the plot's REPORTED size is pinned, on that element alone, to the size it
// has when the page settles. Shiny then never re-renders for a camera move.
// focusOn() measures with the transform cleared, so it sees the same number
// and the regions in plot-geometry.json stay valid. The cost is that a zoomed
// plot is an upscaled image rather than a freshly rendered one, which at the
// 3.2x cap is still clean (the alternative, letting it re-render, is what
// breaks). Re-applied after every navigation, since a reload drops it.
async function pinPlotSize(page) {
  await page.evaluate(() => {
    const el = document.querySelector('#PlotSimulation');
    if (!el || el.__sizePinned) return;
    const box = el.getBoundingClientRect();
    if (!box.width || !box.height) return;      // not drawn yet; leave it alone
    const width = box.width, height = box.height;
    const real = Element.prototype.getBoundingClientRect;
    el.getBoundingClientRect = function () {
      const b = real.call(this);
      return new DOMRect(b.x, b.y, width, height);
    };
    el.__sizePinned = true;
  }).catch(() => {});
}

// §3.3: the zoom is done in the page, not in post.  The plot is a
// server-rendered image, so a panel is a rectangle of that image rather than a
// DOM node: `region` is in fractions of the plot, and `panel`/`minutes` are
// convenience forms that need videos/build/plot-geometry.json, written by the
// first calibration run.  Without it we decline to guess and leave the frame
// alone, which is visibly wrong rather than quietly wrong.
async function highlight(page, step, geometry) {
  let region = step.region;
  if (!region && step.panel) region = geometry?.panels?.[step.panel];
  if (!region) {
    console.warn(`  highlight: no region for ${step.panel ?? '(none)'}; frame left alone`);
    return;
  }
  await page.evaluate(({ x, y, w, h }) => {
    const img = document.querySelector('#PlotSimulation img, #PlotSimulation canvas');
    if (!img) return;
    const scale = Math.min(1 / w, 1 / h, 2.2);
    img.style.transition = 'transform 700ms ease-in-out';
    img.style.transformOrigin = `${(x + w / 2) * 100}% ${(y + h / 2) * 100}%`;
    img.style.transform = `scale(${scale})`;
  }, region);
}

// Zoom to a named thing, panning from wherever the camera was.  The page is
// the camera: a CSS transform on <body>, transitioned, so a pan costs nothing
// and stays sharp (docs/video-series.md §3.4).
//
//   focus: full                 the whole screen
//   focus: "#doseGrid"          a DOM element the app owns
//   focus: { on: xaxis }        a named region of the plot (plot-geometry.json)
//   focus: { on: curves, seconds: 1.5 }   the pan's own duration
const FOCUS_MAX_SCALE = 3.2;

async function focusOn(page, step, geometry) {
  const on = String(step.on || 'full');
  const seconds = Number(step.seconds || 1.2);
  const region = (on === 'full' || on === 'screen' || on.startsWith('#') || on.startsWith('.'))
    ? null
    : (geometry?.regions?.[on] || geometry?.panels?.[on] || null);

  if (region === null && !(on === 'full' || on === 'screen' || on.startsWith('#') || on.startsWith('.'))) {
    console.warn(`  focus: no region called "${on}" in plot-geometry.json; the camera stays put`);
    return;
  }

  // Everything is measured INSIDE the page, with the camera's transform
  // momentarily cleared: getBoundingClientRect() reports post-transform
  // coordinates, so measuring while zoomed made each focus compound the last
  // and the second one flew off the screen. Clearing and restoring within one
  // evaluate() is invisible, because nothing paints until it returns.
  const ok = await page.evaluate(({ on, region, seconds, max, pad }) => {
    const body = document.body;
    const previous = body.style.transform;
    body.style.transition = 'none';
    body.style.transform = 'none';

    let rect = null;
    if (on === 'full' || on === 'screen') {
      rect = null;                                   // the whole screen
    } else if (on.startsWith('#') || on.startsWith('.')) {
      const el = document.querySelector(on);
      if (el) rect = el.getBoundingClientRect();
    } else {
      const plot = document.querySelector('#PlotSimulation');
      if (plot) {
        const p = plot.getBoundingClientRect();
        rect = { x: p.left + region.x * p.width, y: p.top + region.y * p.height,
                 width: region.w * p.width, height: region.h * p.height };
      }
    }

    body.style.transform = previous;                 // put the camera back
    void body.offsetWidth;                           // settle before easing
    body.style.transition = `transform ${seconds}s ease-in-out`;
    body.style.transformOrigin = '0 0';

    if (on === 'full' || on === 'screen') { body.style.transform = 'none'; return true; }
    if (!rect || !rect.width || !rect.height) { return false; }

    const vw = window.innerWidth, vh = window.innerHeight;
    const w = rect.width * (1 + pad * 2), h = rect.height * (1 + pad * 2);
    const scale = Math.min(vw / w, vh / h, max);
    const cx = (rect.x ?? rect.left) + rect.width / 2;
    const cy = (rect.y ?? rect.top) + rect.height / 2;
    body.style.transform =
      `translate(${vw / 2 - cx * scale}px, ${vh / 2 - cy * scale}px) scale(${scale})`;
    return true;
  }, { on, region, seconds, max: FOCUS_MAX_SCALE, pad: 0.06 });

  if (!ok) console.warn(`  focus: nothing to focus on for "${on}"; the camera stays put`);
  await page.waitForTimeout(seconds * 1000);
}

// Exported so a calibration run can verify the camera by screenshot without
// recording a whole episode.
export const __focusForTest = focusOn;

async function releaseHighlight(page) {
  await page.evaluate(() => {
    const img = document.querySelector('#PlotSimulation img, #PlotSimulation canvas');
    if (img) img.style.transform = 'none';
  });
}

export async function capture(manifest, timeline, values, { port = 7450, out } = {}) {
  // Resolve from videos/build/package.json, where playwright is declared,
  // not from the repository root, which has no package.json at all.
  const require = createRequire(join(import.meta.dirname, 'package.json'));
  let playwright;
  try {
    playwright = require('playwright');
  } catch {
    throw new Error(
      "require('playwright') failed. Playwright and Chromium are external " +
      'prerequisites, as they are for tests/playwright/ (videos/README.md).'
    );
  }

  const geometryFile = join(import.meta.dirname, 'plot-geometry.json');
  const geometry = existsSync(geometryFile)
    ? JSON.parse(await import('node:fs/promises').then(fs => fs.readFile(geometryFile, 'utf8')))
    : null;

  const base = `http://127.0.0.1:${port}`;
  const app = startApp(port);
  let browser = null;
  let context = null;
  const held = new Map();   // what each scene actually took
  const dir = out || join(repoRoot(), 'videos', 'cache', `capture-${manifest.episode}`);
  mkdirSync(dir, { recursive: true });

  try {
    await waitForApp(base);
    // `zoom` must enlarge the controls, which is what the legibility rule is
    // about (docs/video-series.md §8).  deviceScaleFactor alone only raises
    // the pixel density and leaves the CSS viewport — and so every control —
    // the same size (CodeRabbit, PR #1250).  Browser zoom is a smaller CSS
    // viewport at a higher device pixel ratio, recorded at the full frame
    // size: 1920x1080 at zoom 1.5 is a 1280x720 page drawn at 1.5x.
    const frame = {
      width: Number(manifest.viewport?.width || 1920),
      height: Number(manifest.viewport?.height || 1080)
    };
    const zoom = Number(manifest.viewport?.zoom || 1);
    const page_ = { width: Math.round(frame.width / zoom), height: Math.round(frame.height / zoom) };
    // Record at the CSS viewport's own size and let the assembly scale up to
    // the declared frame.  Playwright documents that it places the viewport at
    // the top left and scales DOWN to fit recordVideo.size; it does not promise
    // to scale UP to fill a larger frame, so asking it to record 1920x1080 from
    // a 1280x720 viewport could letterbox instead of filling (CodeRabbit,
    // PR #1250).  This way the geometry is ours, not an inference about
    // Playwright's.
    // VIDEO_CHROMIUM names a browser to use instead of the one Playwright
    // downloads for its own version: useful where a usable Chromium is already
    // on the machine, and on a machine whose download is blocked.
    browser = await playwright.chromium.launch(
      process.env.VIDEO_CHROMIUM ? { executablePath: process.env.VIDEO_CHROMIUM } : {}
    );
    context = await browser.newContext({
      viewport: page_,
      deviceScaleFactor: zoom,
      recordVideo: { dir, size: page_ }
    });
    const page = await context.newPage();

    for (const step of timeline.steps) {
      const started = Date.now();
      console.log(`  ${(step.atMs / 1000).toFixed(1)}s  ${step.scene}`);
      for (const action of step.actions) {
        if (action.do === 'open') {
          await page.goto(`${base}/${String(action.url).replace(/^\/+/, '')}`);
          await quietTheApp(page);
          await waitIdle(page);
        } else if (action.do === 'waitIdle') {
          await waitIdle(page);
        } else if (action.do === 'click') {
          await page.getByText(action.label, { exact: false }).first().click();
        } else if (action.do === 'addDoseRow') {
          await addDoseRow(page, action.row);
        } else if (action.do === 'openHelp') {
          await page.goto(`${base}/?help=drugs/${encodeURIComponent(action.drug)}`);
          await quietTheApp(page);
          await waitIdle(page);
        } else if (action.do === 'hover') {
          await hoverPlot(page, action, geometry);
        } else if (action.do === 'highlight') {
          await highlight(page, action, geometry);
        } else if (action.do === 'focus') {
          await focusOn(page, action, geometry);
        }
      }
      // Hold the frame for the rest of the scene's hold — its narration and
      // pause, or its `watch_seconds`, whichever is longer.  If the actions
      // took longer than that, the narrator simply pauses and the picture
      // runs on: the overrun is recorded and everything after it moves down
      // by the difference, so the audio laid out on the MEASURED timeline
      // stays with its picture (Shafer, 2026-12-09).  An earlier version
      // threw here, which refused a film that is merely slower than planned.
      const hold = step.holdMs - (Date.now() - started);
      if (hold > 0) await page.waitForTimeout(hold);
      await releaseHighlight(page);
      // Measure AFTER releasing the zoom: it is part of the scene on screen,
      // and leaving it out let a few hundred milliseconds a scene accumulate
      // into a picture that trails its narration (CodeRabbit, PR #1250).
      const spent = Date.now() - started;
      held.set(step.scene, Math.max(step.holdMs, spent));
      if (spent - step.holdMs > OVERRUN_TOLERANCE_MS) {
        console.log(
          `    (ran ${((spent - step.holdMs) / 1000).toFixed(1)}s long; the narration waits here)`
        );
      }
    }

    const video = page.video();
    // The context must close before the recording is final.
    await context.close();
    context = null;
    return {
      video: video ? await video.path() : null,
      timeline: measuredTimeline(timeline, held)
    };
  } finally {
    // On a failure the context was never closed, so the recording was left
    // unfinalised and the browser running (CodeRabbit, PR #1250).  Close both
    // without losing the original error.
    if (context) await context.close().catch(() => {});
    if (browser) await browser.close().catch(() => {});
    app.kill();
  }
}

// The dose grid is a table of form controls with its own binding
// (inst/www/dose-grid.js): type into the trailing blank row, which is what a
// user does.  Apply Changes is a separate scene, deliberately.
//
// Address the row by its data-row index and NOT with .last(): committing the
// drug cell runs ensureTrailingBlank() and renderAll(), which appends a new
// blank row, so a .last() locator re-resolves to that new row and the time,
// dose and units land in the wrong place (Devin, PR #1250).  Committing the
// drug also sets the row's time to 0, its dose to 0 and a default unit, which
// is why those cells are filled afterwards.
async function addDoseRow(page, row) {
  const grid = page.locator('#doseGrid');
  await grid.waitFor();
  const index = (await grid.locator('tbody tr').count()) - 1;
  const cell = kind => grid.locator(`tbody tr[data-row="${index}"] ${kind}`);

  await cell('input').nth(0).fill(String(row.drug));
  await cell('input').nth(0).press('Tab');          // commit: the grid redraws
  await cell('input').nth(1).fill(String(row.time));
  await cell('input').nth(1).press('Tab');
  await cell('input').nth(2).fill(String(row.dose));
  await cell('input').nth(2).press('Tab');
  if (row.units !== undefined) await cell('select').selectOption(String(row.units));
}

async function hoverPlot(page, action, geometry) {
  const box = await page.locator('#PlotSimulation').boundingBox();
  if (!box) return;
  const panel = geometry?.panels?.[action.panel];
  const axis = geometry?.timeAxis;
  if (!panel || !axis) {
    console.warn(`  hover: no geometry for ${action.panel}; hovering the plot's centre`);
    await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
    return;
  }
  const frac = (action.minutes - axis.minMinutes) / (axis.maxMinutes - axis.minMinutes);
  const x = box.x + (axis.left + frac * (axis.right - axis.left)) * box.width;
  const y = box.y + (panel.y + panel.h / 2) * box.height;
  await page.mouse.move(x, y);
}
