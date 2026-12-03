// The pictures of the gas teaching scenarios: the Visualizer's 2D view, 3D
// view and machine screen of one run at one time, side by side
// (inst/www/help/scenario-<id>-visualizer.png).
//
// The runs come from data-raw/help-scenario-visualizers.R, which says how to
// run both steps.  Each view is the built Visualizer
// (inst/www/stanpumpR-viewer.html) loaded with the run and moved to the time,
// as a window stanpumpR opened would show it; the three captures are then set
// in one row on a plain page and captured again, and the picture is reduced
// to a palette with ImageMagick's convert where that is installed.
//
//   node data-raw/help-scenario-visualizers.mjs <directory of the runs> [id ...]

import { createRequire } from 'node:module';
import { readFileSync, mkdirSync } from 'node:fs';
import { execFileSync } from 'node:child_process';
import { createServer } from 'node:http';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = join(dirname(fileURLToPath(import.meta.url)), '..');
const require = createRequire(join(root, 'tools', 'viewer', 'build', 'package.json'));
const puppeteer = require('puppeteer-core');

const runs = process.argv[2];
if (!runs) { console.error('Give the directory of the runs.'); process.exit(2); }
const only = process.argv.slice(3);
const OUT = join(root, 'inst', 'www', 'help');
mkdirSync(OUT, { recursive: true });

// One view's window, in CSS pixels, and the scale of the capture.  The
// finished picture is three of these in a row at SCALE.
const W = 900, H = 640, SCALE = 1.5, GAP = 8;
const VIEWS = ['2d', '3d', 'machine'];

const html = readFileSync(join(root, 'inst', 'www', 'stanpumpR-viewer.html'));
const server = createServer((req, res) => { res.writeHead(200, { 'Content-Type': 'text/html' }); res.end(html); });
await new Promise(r => server.listen(0, '127.0.0.1', r));
const base = `http://127.0.0.1:${server.address().port}/viewer.html`;
const browser = await puppeteer.launch({
  executablePath: process.env.CHROME_PATH || '/usr/bin/google-chrome', headless: true,
  args: ['--enable-unsafe-swiftshader', '--use-angle=swiftshader']
});

async function capture(run, seconds, view) {
  const page = await browser.newPage();
  const errors = [];
  page.on('pageerror', e => errors.push(e.message));
  await page.setViewport({ width: W, height: H, deviceScaleFactor: SCALE });
  await page.goto(`${base}?t=1&view=${view}`, { waitUntil: 'load' });
  await page.evaluate((run, T) => {
    Player.load(run);
    Player.seek(T);
    // The machine screen's traces sweep in real time: run its clock on so
    // that the capture shows whole traces
    if (Player.view === 'machine') {
      let ts = 0;
      for (let i = 0; i < 60 * 21; i++) { Machine.frame(ts, true); ts += 1000 / 60; }
    }
  }, run, seconds);
  await new Promise(r => setTimeout(r, 400));
  const shown = await page.evaluate(() => Player.view);
  const png = await page.screenshot({ encoding: 'base64' });
  await page.close();
  if (errors.length) throw new Error(`${view}: ${errors.join('; ')}`);
  if (shown !== view) throw new Error(`asked for the ${view} view and was shown ${shown}`);
  return png;
}

const manifest = JSON.parse(readFileSync(join(runs, 'manifest.json'), 'utf8'));
for (const item of manifest) {
  if (only.length && !only.includes(item.id)) continue;
  const run = JSON.parse(readFileSync(join(runs, item.run), 'utf8'));
  const shots = [];
  for (const view of VIEWS) shots.push(await capture(run, item.seconds, view));
  const page = await browser.newPage();
  const width = VIEWS.length * W + (VIEWS.length - 1) * GAP;
  // The capture is at a scale of 1 of images already at SCALE
  await page.setViewport({ width: Math.round(width * SCALE), height: Math.round(H * SCALE), deviceScaleFactor: 1 });
  await page.setContent(
    `<body style="margin:0;background:#fff;display:flex;gap:${GAP * SCALE}px">` +
    shots.map(s => `<img src="data:image/png;base64,${s}" style="width:${W * SCALE}px;height:${H * SCALE}px;display:block">`).join('') +
    '</body>', { waitUntil: 'load' });
  const file = join(OUT, `scenario-${item.id}-visualizer.png`);
  await page.screenshot({ path: file });
  await page.close();
  // The views are flat colour, so a palette of 255 colours without dithering
  // is a third of the size and looks the same (ImageMagick's convert; without
  // it the picture is kept as captured, about 700 KB)
  try {
    execFileSync('convert', [file, '-strip', '+dither', '-colors', '255',
                             '-define', 'png:compression-level=9', file]);
  } catch (e) {
    console.warn(`convert did not run, so ${item.id} is not reduced: ${e.message}`);
  }
  console.log(file);
}
await browser.close();
server.close();
