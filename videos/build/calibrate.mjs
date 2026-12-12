// Measure the plot's geometry from the plot itself, and write
// videos/build/plot-geometry.json.
//
//   node calibrate.mjs                       propofol-bolus, panel "propofol"
//   node calibrate.mjs --scenario X --panels a,b
//   node calibrate.mjs --dry-run             measure and print, write nothing
//
// Why a script and not a hand-measured file: the regions are fractions of
// #PlotSimulation, and ggplot's layout is in POINTS (axis text, strip text,
// the legend's box spacing), so the fractions depend on the device size the
// app happens to be drawn at.  They are only valid for the viewport the
// capture runs at, which is why this measures through the same browser, at the
// same viewport and zoom, as capture.mjs does -- and why changing the
// composition (collapsing the sidebar, a different frame) means running this
// again.  A hand-measured file silently rots instead.
//
// How the data area is found: by its AXIS LINES.  R/app_run.R:33 calls
// ggplot2::theme_update() with a white panel.background and
// `axis.line = element_line(linewidth = 1, color = "black")`, so each panel is
// bounded left and below by a black line as long as the panel itself, and the
// panel's interior is the same white as the page.  Long black runs are
// therefore the measurement: the longest horizontal one is the x axis (its
// extent is the panel's width, its row the panel's bottom) and the longest
// vertical one is the y axis.  Nothing else in the plot draws a straight black
// line of that length -- the curves are the library's colours and the
// threshold is dashed, which is why a run has to be CONTINUOUS to count.
//
// The first version of this script looked for grey92, ggplot's default panel
// fill, and found none: the theme is set in R/app_run.R, two thousand lines
// away from the plotting code, and nothing connects the two.  `--diagnose`
// prints what the image is actually made of -- the commonest colours and the
// longest runs -- so that the next time the theme moves, the answer is one run
// away instead of a guess.
//
// Why the time axis is exact rather than estimated: R/simulationPlot.R:1198
// draws `coord_cartesian(xlim = c(minimum, maximum))` with
// `scale_x_continuous(expand = c(0, 0))`, so the panel's left edge IS Min time
// and its right edge IS Max time, with no 5% expansion to allow for.  A hover
// at a given minute is therefore a linear interpolation and not a guess.

import { existsSync, mkdirSync, writeFileSync } from 'node:fs';
import { createRequire } from 'node:module';
import { dirname, join } from 'node:path';

import {
  __focusForTest as focusOn,
  __hoverForTest as hoverPlot,
  __setPanelsForTest as setPanels,
  COMPOSITIONS, geometryFor,
  quietTheApp, startApp, waitForApp, waitIdle, pinPlotSize
} from './capture.mjs';

// The axis lines are pure black; the threshold line is black too but dashed,
// and the gridlines are lightgrey (211).  A pixel counts as part of an axis
// only well below the gridlines, so a gridline can never be mistaken for one.
const BLACK = 90;
// A run counts as an axis when it is at least this share of the longest run in
// the image.  The longest run IS an axis line (nothing else in the plot is a
// continuous black line of a panel's width), so this is a tolerance for
// panels of unequal width, not a guess at a size.
const AXIS_RUN_SHARE = 0.5;
// A vertical run shorter than this is a tick, a letter or a dash, not an axis.
const MIN_VERTICAL_RUN = 8;
// How far apart the two axis lines of one panel may be found, in pixels: the
// horizontal line starts a pixel or two left of the vertical one, and ends a
// pixel or two below it, where a sub-pixel line lands across two rows.
const AXIS_SLOP = 3;

function repoRoot() {
  return dirname(dirname(import.meta.dirname));
}

function parseArgs(argv) {
  const args = { scenario: 'propofol-bolus', panels: ['propofol'], dryRun: false,
                 port: 7451, composition: 'open' };
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i];
    if (a === '--scenario') args.scenario = argv[++i];
    else if (a === '--panels') args.panels = String(argv[++i]).split(',').map(s => s.trim()).filter(Boolean);
    else if (a === '--dry-run') args.dryRun = true;
    else if (a === '--diagnose') args.diagnose = true;
    else if (a === '--verify') args.verify = true;
    else if (a === '--minutes') args.minutes = Number(argv[++i]);
    else if (a === '--port') args.port = Number(argv[++i]);
    else if (a === '--viewport') args.viewport = String(argv[++i]);
    else if (a === '--composition') args.composition = String(argv[++i]);
    else throw new Error(`unknown argument ${a}`);
  }
  return args;
}

// Everything is measured in the page, off the rendered image's own pixels, and
// returned in fractions of #PlotSimulation -- the units plot-geometry.json is
// written in, so that nothing is converted afterwards and no conversion can be
// got wrong.
// The pixel work both modes share, run once in the page: for every row the
// longest continuous black run, for every column the same vertically, the
// commonest colours, and the bounding box of the ink.  Returned raw, so that
// `--diagnose` prints the same numbers the measurement is derived from.
async function scanPlot(page, { black = BLACK, minRun = MIN_VERTICAL_RUN } = {}) {
  return await page.evaluate(({ black, minRun }) => {
    const container = document.querySelector('#PlotSimulation');
    const img = document.querySelector('#PlotSimulation img');
    if (!container || !img) return { error: 'no #PlotSimulation img on the page' };
    if (!img.naturalWidth || !img.naturalHeight) return { error: 'the plot image has not loaded' };

    const cBox = container.getBoundingClientRect();
    const iBox = img.getBoundingClientRect();
    if (!cBox.width || !cBox.height) return { error: 'the plot container has no size' };

    const W = img.naturalWidth, H = img.naturalHeight;
    const canvas = document.createElement('canvas');
    canvas.width = W; canvas.height = H;
    const ctx = canvas.getContext('2d', { willReadFrequently: true });
    ctx.drawImage(img, 0, 0, W, H);
    let data;
    try {
      data = ctx.getImageData(0, 0, W, H).data;
    } catch (e) {
      return { error: `the plot image could not be read: ${e.message}` };
    }

    const dark = new Uint8Array(W * H);
    const counts = new Map();
    let inkTop = H, inkBottom = -1, inkLeft = W, inkRight = -1;
    for (let y = 0; y < H; y++) {
      for (let x = 0; x < W; x++) {
        const i = (y * W + x) * 4;
        const r = data[i], g = data[i + 1], b = data[i + 2], a = data[i + 3];
        if (a < 8) continue;
        if (r <= black && g <= black && b <= black) dark[y * W + x] = 1;
        if (r < 250 || g < 250 || b < 250) {
          if (y < inkTop) inkTop = y;
          if (y > inkBottom) inkBottom = y;
          if (x < inkLeft) inkLeft = x;
          if (x > inkRight) inkRight = x;
        }
        const key = (r << 16) | (g << 8) | b;
        counts.set(key, (counts.get(key) || 0) + 1);
      }
    }

    // Longest continuous run per row and per column.
    const rows = [];
    for (let y = 0; y < H; y++) {
      let best = 0, bestFrom = -1, run = 0;
      for (let x = 0; x <= W; x++) {
        if (x < W && dark[y * W + x]) run++;
        else { if (run > best) { best = run; bestFrom = x - run; } run = 0; }
      }
      rows.push({ y, run: best, from: bestFrom, to: bestFrom + best - 1 });
    }
    // Vertically, the longest run per column is not enough: stacked panels
    // share the x position of their y axis lines, so one column holds one run
    // per panel and keeping only the longest describes only the tallest.  Keep
    // every run of a plausible length and let the caller match each to the
    // panel whose bottom it reaches.
    const cols = [];
    const colRuns = [];
    for (let x = 0; x < W; x++) {
      let best = 0, bestFrom = -1, run = 0;
      for (let y = 0; y <= H; y++) {
        if (y < H && dark[y * W + x]) run++;
        else {
          if (run > best) { best = run; bestFrom = y - run; }
          if (run >= minRun) colRuns.push({ x, from: y - run, to: y - 1, run });
          run = 0;
        }
      }
      cols.push({ x, run: best, from: bestFrom, to: bestFrom + best - 1 });
    }

    const palette = [...counts.entries()]
      .sort((a, b) => b[1] - a[1]).slice(0, 14)
      .map(([k, n]) => ({
        color: '#' + k.toString(16).padStart(6, '0'),
        share: n / (W * H)
      }));

    return {
      container: { width: cBox.width, height: cBox.height },
      imageBox: { left: iBox.left - cBox.left, top: iBox.top - cBox.top, width: iBox.width, height: iBox.height },
      image: { cssWidth: iBox.width, cssHeight: iBox.height, naturalWidth: W, naturalHeight: H },
      ink: { left: inkLeft, top: inkTop, right: inkRight, bottom: inkBottom },
      rows, cols, colRuns, palette
    };
  }, { black, minRun });
}

// Group the rows (or columns) whose longest run is a real axis line into one
// band per axis: a line of linewidth 1 is two or three pixels thick in the
// rendered image, so the qualifying indices come in adjacent clumps.
export function axisBands(lines, { share = AXIS_RUN_SHARE, key = 'y' } = {}) {
  const longest = lines.reduce((m, l) => Math.max(m, l.run), 0);
  if (!longest) return [];
  const threshold = longest * share;
  const bands = [];
  let current = null;
  for (const line of lines) {
    if (line.run >= threshold) {
      if (current && line[key] === current.last + 1) {
        current.last = line[key];
        current.lines.push(line);
      } else {
        if (current) bands.push(current);
        current = { first: line[key], last: line[key], lines: [line] };
      }
    }
  }
  if (current) bands.push(current);
  // Each band is described by its longest member: the axis line's own extent.
  return bands.map(b => {
    const best = b.lines.reduce((m, l) => (l.run > m.run ? l : m), b.lines[0]);
    return { first: b.first, last: b.last, from: best.from, to: best.to, run: best.run };
  });
}

// Each panel, in natural image pixels, from its own two axis lines.  One
// horizontal axis line per panel, top to bottom; the vertical one that belongs
// to it is the run at the panel's left edge that reaches the panel's bottom.
export function panelsFromScan(scan, { slop = AXIS_SLOP } = {}) {
  const xAxes = axisBands(scan.rows, { key: 'y' });
  if (!xAxes.length) return { error: 'no horizontal axis line was found in the plot image' };
  const runs = scan.colRuns || [];
  if (!runs.length) return { error: 'no vertical axis line was found in the plot image' };

  const panels = [];
  for (const x of xAxes) {
    const bottom = x.last;
    const candidates = runs.filter(r =>
      Math.abs(r.x - x.from) <= slop && Math.abs(r.to - bottom) <= slop);
    const own = candidates.reduce((m, r) => (!m || r.run > m.run ? r : m), null);
    if (!own) {
      return {
        error: `the panel whose x axis is at y ${bottom} has no y axis line at x ${x.from}`
      };
    }
    const left = Math.min(x.from, own.x);
    panels.push({
      top: own.from, bottom, left, right: x.to,
      width: x.to - left + 1, height: bottom - own.from + 1
    });
  }
  return { panels, xAxes, yAxes: axisBands(scan.cols, { key: 'x' }) };
}

// Everything is returned in fractions of #PlotSimulation -- the units
// plot-geometry.json is written in, so that nothing is converted afterwards
// and no conversion can be got wrong.
export async function measurePlot(page, options = {}) {
  const scan = await scanPlot(page, options);
  if (scan.error) return scan;

  const found = panelsFromScan(scan);
  if (found.error) return { ...scan, error: found.error };

  const { naturalWidth: W, naturalHeight: H } = scan.image;
  const i = scan.imageBox, c = scan.container;
  const toFrac = ({ left, top, width, height }) => ({
    x: (i.left + (left / W) * i.width) / c.width,
    y: (i.top + (top / H) * i.height) / c.height,
    w: ((width / W) * i.width) / c.width,
    h: ((height / H) * i.height) / c.height
  });

  const minutes = await page.evaluate(() => {
    const read = id => {
      const el = document.querySelector('#' + id);
      if (!el) return null;
      const v = Number(el.value);
      return Number.isFinite(v) ? v : null;
    };
    return { min: read('minimum'), max: read('maximum') };
  }).catch(() => ({ min: null, max: null }));

  return {
    container: scan.container,
    image: scan.image,
    ink: scan.ink,
    palette: scan.palette,
    panelsPx: found.panels,
    panels: found.panels.map(toFrac),
    inkFrac: toFrac({
      left: scan.ink.left, top: scan.ink.top,
      width: scan.ink.right - scan.ink.left + 1,
      height: scan.ink.bottom - scan.ink.top + 1
    }),
    minutes
  };
}

// What the image is actually made of.  Printed by `--diagnose`, for the next
// time the theme moves under the video code's feet.
export async function diagnosePlot(page) {
  const scan = await scanPlot(page);
  if (scan.error) throw new Error(scan.error);
  const lines = [];
  lines.push(`  image ${scan.image.naturalWidth}x${scan.image.naturalHeight} natural`);
  lines.push(`  ink   x ${scan.ink.left}-${scan.ink.right}, y ${scan.ink.top}-${scan.ink.bottom}`);
  lines.push('  commonest colours:');
  for (const p of scan.palette) lines.push(`    ${p.color}  ${(p.share * 100).toFixed(2)}%`);
  const top = (list, key) => [...list].sort((a, b) => b.run - a.run).slice(0, 12)
    .map(l => `    ${key} ${String(l[key]).padStart(4)}  run ${String(l.run).padStart(4)}  ${l.from}-${l.to}`);
  lines.push('  longest continuous black runs, by row:');
  lines.push(...top(scan.rows, 'y'));
  lines.push('  longest continuous black runs, by column:');
  lines.push(...top(scan.cols, 'x'));
  const found = panelsFromScan(scan);
  if (found.error) lines.push(`  panels: ${found.error}`);
  else {
    lines.push(`  ${found.xAxes.length} horizontal axis line(s), ${found.yAxes.length} vertical:`);
    for (const p of found.panels) {
      lines.push(`    panel x ${p.left}-${p.right} (${p.width}px), y ${p.top}-${p.bottom} (${p.height}px)`);
    }
  }
  return lines.join('\n');
}

// Turn the measurement into the file's shape.  Everything here is arithmetic
// on measured numbers; nothing is estimated.
export function geometryFrom(measured, names) {
  const px = measured.panelsPx;
  if (px.length !== names.length) {
    throw new Error(
      `found ${px.length} panel${px.length === 1 ? '' : 's'} in the plot but was given ` +
      `${names.length} name${names.length === 1 ? '' : 's'} (${names.join(', ')}). ` +
      'Pass --panels with one name per panel, top to bottom.'
    );
  }
  const f = measured.panels;
  const ink = measured.inkFrac;
  const inkRight = ink.x + ink.w;
  const inkBottom = ink.y + ink.h;

  const left = Math.min(...f.map(p => p.x));
  const right = Math.max(...f.map(p => p.x + p.w));
  const top = Math.min(...f.map(p => p.y));
  const bottom = Math.max(...f.map(p => p.y + p.h));

  const round = n => Math.round(n * 1e4) / 1e4;
  const box = b => ({ x: round(b.x), y: round(b.y), w: round(b.w), h: round(b.h) });

  const panels = {};
  names.forEach((name, i) => { panels[name] = box(f[i]); });

  return {
    measuredAt: {
      container: { width: round(measured.container.width), height: round(measured.container.height) },
      image: measured.image,
      panelsPx: px
    },
    panels,
    regions: {
      // The data area: the panels' interiors, inside the axis lines. Nothing
      // here is widened to work around the camera's zoom cap -- a frame that
      // would cut the legend or an axis strip in half is shifted off it by
      // `unsliced()` in capture.mjs, which is where the framing belongs.
      curves: box({ x: left, y: top, w: right - left, h: bottom - top }),
      yaxis: box({ x: ink.x, y: top, w: left - ink.x, h: bottom - top }),
      xaxis: box({ x: left, y: bottom, w: right - left, h: inkBottom - bottom }),
      legend: box({ x: right, y: top, w: inkRight - right, h: bottom - top }),
      // The whole drawing, axes and legend included.
      plot: box(ink)
    },
    // Exact, not fitted: scale_x_continuous(expand = c(0, 0)) with
    // coord_cartesian(xlim = c(minimum, maximum)) in R/simulationPlot.R.
    // minMinutes/maxMinutes are a fallback only: hoverPlot() reads the live
    // sliders first, so an episode that changes Max time still hovers at the
    // minute it names.
    timeAxis: {
      left: round(left),
      right: round(right),
      minMinutes: measured.minutes.min ?? 0,
      maxMinutes: measured.minutes.max ?? null
    }
  };
}

// The file: one measured set per composition, because the fractions are not
// the same numbers at two widths (capture.mjs, COMPOSITIONS).  `panels:
// collapsed` folds the sidebars away and the plot goes from 464 px to the
// width of the page, which moves the y axis strip from about 14% of the plot
// to about 5%; a single set would aim the camera at the wrong rectangle in one
// of the two.
export function geometryFile(measurements, names) {
  const compositions = {};
  for (const [composition, measured] of Object.entries(measurements)) {
    compositions[composition] = geometryFrom(measured, names);
  }
  return {
    note:
      'MEASURED by videos/build/calibrate.mjs -- do not hand-edit. Fractions of ' +
      '#PlotSimulation at the capture viewport, one set per COMPOSITION: "open" is the ' +
      'program as it opens, "collapsed" has the two flanking sidebars folded away so the ' +
      'plot fills the page (a scene asks for one with `panels:`). Each panel is its data ' +
      'area, found from the black axis lines R/app_run.R gives it; the axis strips and ' +
      "the legend are the gaps between those and the plot's ink. Only valid at this " +
      'viewport: change it and run the script again.',
    compositions
  };
}

async function main() {
  const args = parseArgs(process.argv.slice(2));
  const require = createRequire(join(import.meta.dirname, 'package.json'));
  const playwright = require('playwright');

  const port = args.port;
  const base = `http://127.0.0.1:${port}`;
  const app = startApp(port);
  let browser = null;

  try {
    await waitForApp(base);
    // The capture's own viewport: 1920x1080 at zoom 1.5 is a 1280x720 page
    // drawn at 1.5x. Measure what gets filmed, not something near it.
    const [fw, fh, zoom] = (args.viewport || '1920x1080@1.5')
      .split(/[x@]/).map(Number);
    const viewport = { width: Math.round(fw / zoom), height: Math.round(fh / zoom) };
    browser = await playwright.chromium.launch(
      process.env.VIDEO_CHROMIUM ? { executablePath: process.env.VIDEO_CHROMIUM } : {}
    );
    const context = await browser.newContext({ viewport, deviceScaleFactor: zoom });
    const page = await context.newPage();

    console.log(`  viewport ${viewport.width}x${viewport.height} at ${zoom}x`);
    console.log(`  opening ?scenario=${args.scenario}`);
    await page.goto(`${base}/?scenario=${encodeURIComponent(args.scenario)}`);
    await quietTheApp(page);
    await waitIdle(page);
    await pinPlotSize(page);

    if (args.diagnose) {
      console.log(await diagnosePlot(page));
      return;
    }

    // --verify films nothing: it points the camera at each named region in
    // turn and saves what the frame holds, so that "the legend is whole" and
    // "the pointer is at the peak" are things somebody has looked at rather
    // than things the arithmetic implies.
    if (args.verify) {
      const file = join(repoRoot(), 'videos', 'build', 'plot-geometry.json');
      if (!existsSync(file)) throw new Error('no plot-geometry.json yet: run without --verify first');
      const measured = JSON.parse(await import('node:fs/promises').then(fs => fs.readFile(file, 'utf8')));
      // Verify the composition asked for, and put the page in it first: the
      // fractions only describe the plot at that width.
      if (args.composition !== 'open') {
        await setPanels(page, { panels: args.composition });
        await pinPlotSize(page);
      }
      const geometry = geometryFor(measured, args.composition);
      if (!geometry) {
        throw new Error(
          `plot-geometry.json holds no "${args.composition}" composition ` +
          `(it has ${Object.keys(measured.compositions || { open: 1 }).join(', ')})`);
      }
      console.log(`  composition ${args.composition}`);
      const dir = join(repoRoot(), 'videos', 'cache', 'verify');
      mkdirSync(dir, { recursive: true });
      const where = await page.evaluate(() => {
        const r = el => {
          const e = document.querySelector(el);
          if (!e) return null;
          const b = e.getBoundingClientRect();
          return { left: Math.round(b.left), top: Math.round(b.top),
                   width: Math.round(b.width), height: Math.round(b.height) };
        };
        return {
          viewport: { w: window.innerWidth, h: window.innerHeight },
          plot: r('#PlotSimulation'),
          hoverInfo: r('#hover_info') || r('#hover_info_box')
        };
      });
      console.log(`  viewport ${where.viewport.w}x${where.viewport.h}`);
      console.log(`  #PlotSimulation ${JSON.stringify(where.plot)}`);
      console.log(`  hover readout   ${JSON.stringify(where.hoverInfo)}`);

      const shots = [];
      for (const on of ['full', ...Object.keys(geometry.regions), ...Object.keys(geometry.panels)]) {
        await focusOn(page, { on, seconds: 0.2 }, geometry);
        const t = await page.evaluate(() => document.body.style.transform);
        const shot = join(dir, `focus-${on}.png`);
        await page.screenshot({ path: shot });
        shots.push(shot);
        console.log(`  focus ${on.padEnd(8)} -> ${t || 'none'}`);
      }
      // The readout is uiOutput("hover_info"), a box UNDER the plot, so a frame
      // zoomed on the curves can never contain it: film the card that holds
      // both (#plotContainer), which is what a scene promising a readout has
      // to do as well.
      for (const at of ['start', 'middle', 'end']) {
        await focusOn(page, { on: 'full', seconds: 0.2 }, geometry);
        await hoverPlot(page, { panel: args.panels[0], at }, geometry);
        await page.waitForTimeout(300);
        const shot = join(dir, `hover-${at}.png`);
        await page.screenshot({ path: shot });
        shots.push(shot);
        console.log(`  hover ${at.padEnd(8)} -> ${shot}`);
      }
      // The same hover under a zoomed camera: #hover_info_box is
      // `position: fixed`, and a transformed <body> makes that resolve against
      // the body rather than the viewport, so the tip may not land where the
      // pointer is. Film it and see.
      if (args.minutes !== undefined) {
        await focusOn(page, { on: 'curves', seconds: 0.2 }, geometry);
        await hoverPlot(page, { panel: args.panels[0], minutes: args.minutes }, geometry);
        await page.waitForTimeout(400);
        const zoomed = join(dir, `hover-curves-${args.minutes}min.png`);
        await page.screenshot({ path: zoomed });
        console.log(`  hover ${args.minutes} min, zoomed -> ${zoomed}`);
      }

      if (args.minutes !== undefined) {
        await focusOn(page, { on: 'full', seconds: 0.2 }, geometry);
        await hoverPlot(page, { panel: args.panels[0], minutes: args.minutes }, geometry);
        await page.waitForTimeout(300);
        const shot = join(dir, `hover-${args.minutes}min.png`);
        await page.screenshot({ path: shot });
        console.log(`  hover ${args.minutes} min -> ${shot}`);
      }
      return;
    }

    // Both compositions, in one run and in one browser: `open` as the program
    // gives it, then the sidebars folded.  The folding goes through the
    // capture's own setPanels(), so what is measured is what is filmed.
    const measurements = {};
    for (const composition of COMPOSITIONS) {
      if (composition !== 'open') {
        console.log(`\n  folding the sidebars: panels: ${composition}`);
        await setPanels(page, { panels: composition });
        await pinPlotSize(page);
      }
      const measured = await measurePlot(page);
      if (measured.error) {
        throw new Error(
          `${composition}: ${measured.error}` +
          '\n  Run with --diagnose to see what the plot is made of.');
      }
      measurements[composition] = measured;

      console.log(`  [${composition}]`);
      console.log(`  container ${measured.container.width.toFixed(1)}x${measured.container.height.toFixed(1)} CSS px`);
      console.log(`  image     ${measured.image.naturalWidth}x${measured.image.naturalHeight} natural, ` +
                  `${measured.image.cssWidth.toFixed(1)}x${measured.image.cssHeight.toFixed(1)} CSS`);
      console.log(`  ink       x ${measured.ink.left}-${measured.ink.right}, y ${measured.ink.top}-${measured.ink.bottom}`);
      console.log(`  ${measured.panelsPx.length} panel(s), from their axis lines:`);
      for (const p of measured.panelsPx) {
        console.log(`    x ${p.left}-${p.right} (${p.width}px), y ${p.top}-${p.bottom} (${p.height}px)`);
      }
      console.log(`  Min time ${measured.minutes.min}, Max time ${measured.minutes.max} minutes`);
    }

    const geometry = geometryFile(measurements, args.panels);
    const file = join(repoRoot(), 'videos', 'build', 'plot-geometry.json');
    const json = JSON.stringify(geometry, null, 2) + '\n';
    if (args.dryRun) {
      console.log('\n--dry-run: nothing written. The file would be:\n');
      console.log(json);
    } else {
      if (!existsSync(dirname(file))) mkdirSync(dirname(file), { recursive: true });
      writeFileSync(file, json);
      console.log(`\n  wrote ${file}`);
      for (const composition of Object.keys(geometry.compositions)) {
        const g = geometry.compositions[composition];
        console.log(`  [${composition}]`);
        for (const [name, r] of Object.entries(g.regions)) {
          console.log(`    ${name.padEnd(7)} x ${r.x.toFixed(4)} y ${r.y.toFixed(4)} w ${r.w.toFixed(4)} h ${r.h.toFixed(4)}`);
        }
        console.log(`    timeAxis  ${g.timeAxis.left.toFixed(4)} to ${g.timeAxis.right.toFixed(4)}` +
                    ` = ${g.timeAxis.minMinutes} to ${g.timeAxis.maxMinutes} min`);
      }
    }
  } finally {
    if (browser) await browser.close().catch(() => {});
    app.kill();
  }
}

if (import.meta.url === `file://${process.argv[1].replace(/\\/g, '/')}` ||
    process.argv[1].endsWith('calibrate.mjs')) {
  main().catch(e => { console.error(String(e.message || e)); process.exitCode = 1; });
}
