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
    if (scene.edit_dose_table?.add_row) actions.push({ do: 'addDoseRow', row: scene.edit_dose_table.add_row });
    if (scene.open_help?.drug) actions.push({ do: 'openHelp', drug: scene.open_help.drug });
    if (scene.hover) {
      actions.push({
        do: 'hover',
        panel: scene.hover.panel,
        minutes: Number(interpolate(String(scene.hover.at_minutes ?? ''), values))
      });
    }
    if (scene.highlight) actions.push({ do: 'highlight', ...scene.highlight });
    if (scene.wait === 'idle') actions.push({ do: 'waitIdle' });

    steps.push({ scene: scene.id, atMs: at, narrationMs, pauseMs, actions });
    at += narrationMs + pauseMs;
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
async function waitIdle(page, timeoutMs = 120000) {
  await page.waitForFunction(
    () => !document.documentElement.classList.contains('shiny-busy'),
    null, { timeout: timeoutMs }
  );
  await page.waitForTimeout(SETTLE_MS);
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

async function releaseHighlight(page) {
  await page.evaluate(() => {
    const img = document.querySelector('#PlotSimulation img, #PlotSimulation canvas');
    if (img) img.style.transform = 'none';
  });
}

export async function capture(manifest, timeline, values, { port = 7450, out } = {}) {
  const require = createRequire(join(repoRoot(), 'package.json'));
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
    browser = await playwright.chromium.launch();
    context = await browser.newContext({
      viewport: { width: Math.round(frame.width / zoom), height: Math.round(frame.height / zoom) },
      deviceScaleFactor: zoom,
      recordVideo: { dir, size: frame }
    });
    const page = await context.newPage();

    for (const step of timeline.steps) {
      const started = Date.now();
      console.log(`  ${(step.atMs / 1000).toFixed(1)}s  ${step.scene}`);
      for (const action of step.actions) {
        if (action.do === 'open') {
          await page.goto(`${base}/${String(action.url).replace(/^\/+/, '')}`);
          await waitIdle(page);
        } else if (action.do === 'waitIdle') {
          await waitIdle(page);
        } else if (action.do === 'click') {
          await page.getByText(action.label, { exact: false }).first().click();
        } else if (action.do === 'addDoseRow') {
          await addDoseRow(page, action.row);
        } else if (action.do === 'openHelp') {
          await page.goto(`${base}/?help=drugs/${encodeURIComponent(action.drug)}`);
          await waitIdle(page);
        } else if (action.do === 'hover') {
          await hoverPlot(page, action, geometry);
        } else if (action.do === 'highlight') {
          await highlight(page, action, geometry);
        }
      }
      // Hold the frame for the rest of this scene's narration and pause.
      // An overrun cannot be absorbed: the narration and the captions are
      // already laid out on this timeline, so a scene that takes longer than
      // its narration would put every later picture behind its sentence.
      // Fail loudly instead of returning a quietly misaligned film
      // (CodeRabbit, PR #1250).
      const spent = Date.now() - started;
      const hold = step.narrationMs + step.pauseMs - spent;
      if (hold < -OVERRUN_TOLERANCE_MS) {
        throw new Error(
          `scene "${step.scene}" took ${(spent / 1000).toFixed(1)}s but its narration and pause ` +
          `are only ${((step.narrationMs + step.pauseMs) / 1000).toFixed(1)}s: the film would run ` +
          'behind its narration from here on. Give the scene more narration, or less to do.'
        );
      }
      if (hold > 0) await page.waitForTimeout(hold);
      await releaseHighlight(page);
    }

    const video = page.video();
    // The context must close before the recording is final.
    await context.close();
    context = null;
    return video ? await video.path() : null;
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
