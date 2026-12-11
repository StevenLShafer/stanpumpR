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
import { pathToFileURL } from 'node:url';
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
    // A cutaway to one of videos/diagrams/: its own page, filmed as itself,
    // with `stage` the beat of its animation (videos/diagrams/README.md).
    if (scene.diagram) {
      actions.push({
        do: 'diagram',
        show: scene.diagram.show ?? scene.diagram,
        stage: Number(scene.diagram.stage ?? 0)
      });
    }
    // The start screen (R/startup-drugs.R): every session begins at a modal
    // of drug categories with nothing ticked, and until a drug is chosen
    // there is no dose table.  An episode that opens on a finished plot
    // leaves its drug unexplained -- "it isn't clear how the propofol
    // appeared in the first place" (Shafer, 2026-12-10) -- so an episode can
    // film the choosing.  Two verbs, because the tick and the Start are two
    // pictures: every action of a scene fires at the START of that scene, so
    // a scene that ticked and started would never show the tick.
    if (scene.choose_drug) actions.push({ do: 'chooseDrug', drug: String(scene.choose_drug) });
    if (scene.press_start) actions.push({ do: 'pressStart' });
    if (scene.click?.label) actions.push({ do: 'click', label: scene.click.label });
    if (scene.add_dose) actions.push({ do: 'addDoseRow', row: scene.add_dose });
    if (scene.open_help?.drug) actions.push({ do: 'openHelp', drug: scene.open_help.drug });
    // `panels` goes before `focus`: it changes the shape of the page, and the
    // camera frames what is there afterwards.  It also changes which measured
    // set of plot fractions is in force, so a `focus` on a plot region before
    // it would be aimed with the other composition's numbers.
    if (scene.panels !== undefined) actions.push({ do: 'panels', panels: scene.panels });
    // `focus` goes BEFORE `hover`, and before anything that moves the page
    // under a resting pointer.  app.js draws the readout only while the
    // pointer is inside the plot and takes it down on mouseleave -- and a
    // camera move slides the plot out from under a pointer that has not
    // moved, so a hover filmed before the camera settled had its readout
    // wiped by the camera itself.  Settle the frame, then point at it, which
    // is the order a person would use.
    if (scene.focus) actions.push({ do: 'focus', ...(typeof scene.focus === 'string' ? { on: scene.focus } : scene.focus) });
    if (scene.hover) {
      // `minutes` is left undefined when the scene named no minute, rather
      // than falling to Number('') === 0, which is the left-hand edge of the
      // axis and a place no scene ever meant.  `at` is the coarse form
      // (start|middle|end), for a scene that says "rest the pointer on a
      // curve" without naming a time.
      const at_minutes = scene.hover.at_minutes;
      actions.push({
        do: 'hover',
        panel: scene.hover.panel,
        at: scene.hover.at,
        minutes: at_minutes === undefined || at_minutes === null || at_minutes === ''
          ? undefined
          : Number(interpolate(String(at_minutes), values))
      });
    }
    if (scene.highlight) actions.push({ do: 'highlight', ...scene.highlight });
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

export function startApp(port) {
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

export async function waitForApp(url, timeoutMs = 120000) {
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
export async function waitIdle(page, timeoutMs = 120000) {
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
      // The plot area says why there is nothing to draw -- an empty dose
      // table, an unreadable covariate, a time-unit violation -- through
      // validate(need(...)), which renders TEXT and no image at all
      // (output$PlotSimulation).  Waiting for a picture there is waiting for
      // something the app has decided not to draw: the start screen, whose
      // dose table is blank, hung the capture for the full two minutes and
      // then aborted the render.  A message is a settled state.
      // The classes land on the OUTPUT element itself when the output is the
      // thing that called validate() -- measured on the start screen:
      // `shiny-plot-output ... shiny-output-error shiny-output-error-validation`
      // with the message as its only content.  querySelector() alone looks at
      // descendants and found nothing, so the wait still timed out; matches()
      // is the half that was missing, and the descendant form is kept for a
      // message rendered inside a container.
      const ERR = '.shiny-output-error-validation, .shiny-output-error';
      if (out.matches(ERR) || out.querySelector(ERR)) return true;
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
export async function quietTheApp(page) {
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
export async function pinPlotSize(page) {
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

// Give the plot the frame: fold the two sidebars that flank it.
//
// The plot is a card between the options sidebar (300 px) and the dose table's
// (450 px), so in a 1280 px page it is 464 px -- under a third of the frame,
// measured -- and the curve is the thing a resident is meant to read.  Both
// sidebars carry bslib's own collapse arrow, so a scene can ask for the plot
// to be given the width:
//
//   panels: collapsed     both folded away; the plot fills the page
//   panels: open          back as the program opens
//
// It is a real click on the program's own arrow, not a style injected for the
// film: what the viewer is shown is a thing they can do themselves.
//
// Three consequences, all handled here rather than left to the storyboard.
// The plot RE-RENDERS at its new width, so the size pin has to come off and go
// back on.  The camera is cleared first, because the re-render measures the
// plot with getBoundingClientRect() and that reports the TRANSFORMED box
// (pinPlotSize() above says what that costs).  And every fraction in
// plot-geometry.json is a fraction of #PlotSimulation whose axis strips are
// laid out in POINTS, so they are NOT the same numbers at 1240 px as at 464:
// the y axis strip is 14% of the narrow plot and about 5% of the wide one.
// The file therefore holds one measured set per composition, and the capture
// reads the one in force.
export const COMPOSITIONS = ['open', 'collapsed'];

// The two sidebars that flank the plot, by the classes the app gives them
// (R/app_ui.R).  By their own classes and not `.bslib-sidebar-layout`, which
// also matches the Help tab's sidebar and the three nested ones inside the
// dialogs: a scene asking for the plot must not fold away the help contents.
export const FLANKING_SIDEBARS = ['.simulator-main + .sidebar', '.dose-sidebar'];

export function panelsWanted(value) {
  const want = String(value === true ? 'collapsed' : value || '').trim().toLowerCase();
  if (want === 'collapsed' || want === 'closed') return 'collapsed';
  if (want === 'open' || want === 'expanded') return 'open';
  return null;
}

// Take the pin off, so the next render measures the plot as it really is.
// `delete` restores the prototype's own method: the pin is an own property on
// that one element.
export async function unpinPlotSize(page) {
  await page.evaluate(() => {
    const el = document.querySelector('#PlotSimulation');
    if (!el || !el.__sizePinned) return;
    delete el.getBoundingClientRect;
    el.__sizePinned = false;
  }).catch(() => {});
}

// Which of the flanking sidebars are open, and the arrow that closes each.
// `:scope >` is load-bearing: the outer layout CONTAINS the inner one, and a
// plain querySelector('button.collapse-toggle') on it descends into `.main`
// and returns the DOSE table's arrow, so the options sidebar would never move
// and the dose table would be toggled twice. Measured in the page: every
// layout's children are div.main, aside.sidebar, button.collapse-toggle,
// div.bslib-sidebar-resize-handle, so each layout has exactly one arrow of its
// own.
// A layout's OWN arrow, and not a descendant's.  `:scope >` is load-bearing:
// the options layout CONTAINS the dose table's, and a plain
// querySelector('button.collapse-toggle') on it descends into `.main` and
// returns the DOSE table's arrow -- so the options sidebar would never move and
// the dose table would be toggled twice, which is a composition nobody asked
// for and no stage could notice. Measured in the page before this was written:
// every layout's children are div.main, aside.sidebar, button.collapse-toggle,
// div.bslib-sidebar-resize-handle, so each has exactly one arrow of its own.
export const OWN_ARROW = ':scope > button.collapse-toggle';

export async function panelState(page, selectors = FLANKING_SIDEBARS) {
  return await page.evaluate(({ sels, arrow }) => sels.map(sel => {
    const side = document.querySelector(sel);
    const layout = side && side.closest('.bslib-sidebar-layout');
    const own = layout && layout.querySelector(arrow);
    return {
      sel,
      found: !!side,
      open: own ? own.getAttribute('aria-expanded') === 'true' : null
    };
  }), { sels: selectors, arrow: OWN_ARROW });
}

// Which sidebars have to move, given what the page says and what the scene
// asked for.  Pure, because this is where the branching is: a sidebar already
// in the wanted state must not be clicked (that would fold the thing the scene
// asked to see), and one the page does not have is a storyboard that has
// drifted from the app rather than a reason to stop the film.
export function panelsToToggle(state, want) {
  const open = want === 'open';
  const click = [], missing = [];
  for (const { sel, found, open: isOpen } of state) {
    if (!found) missing.push(sel);
    else if (isOpen !== open) click.push(sel);
  }
  return { click, missing };
}

async function setPanels(page, action) {
  const want = panelsWanted(action.panels);
  if (!want) {
    console.warn(`  panels: "${action.panels}" is neither open nor collapsed; left alone`);
    return null;
  }

  await page.evaluate(() => {
    document.body.style.transition = 'none';
    document.body.style.transform = 'none';
  });
  await unpinPlotSize(page);

  const { click, missing } = panelsToToggle(await panelState(page), want);
  for (const sel of missing) {
    console.warn(`  panels: nothing matches "${sel}" on this page`);
  }
  for (const sel of click) {
    await page.locator(sel).first()
      .locator('xpath=ancestor::*[contains(@class,"bslib-sidebar-layout")][1]')
      .locator('> button.collapse-toggle')
      .first().click();
  }
  // bslib eases the fold, and then Shiny re-renders the plot at the new width.
  await page.waitForTimeout(600);
  await waitIdle(page);
  return want;
}

// One measured set per composition (see COMPOSITIONS).  A file that predates
// the compositions, or one whose composition has not been calibrated, returns
// nothing rather than the wrong numbers -- `focus`, `hover` and `highlight`
// then warn and leave the frame alone, which is the degradation they already
// have for a missing file.
export function geometryFor(file, composition = 'open') {
  if (!file) return null;
  if (file.compositions) return file.compositions[composition] || null;
  return composition === 'open' ? file : null;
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
    const container = document.querySelector('#PlotSimulation');
    const img = document.querySelector('#PlotSimulation img, #PlotSimulation canvas');
    if (!container || !img) return;

    // The region is in fractions of #PlotSimulation, but transformOrigin is a
    // percentage of the IMG -- and the two are not the same box: the image is
    // 464x250 at the top of a 464x408 container (Shiny sizes the container for
    // the tallest plot it might draw), so a y fraction of the container is
    // 408/250 of the same fraction of the image.  Treating one as the other
    // put the zoom's origin at 31% of the picture's height where the region's
    // middle is at 50%.  Measured rather than assumed, because the container's
    // spare height follows the panels the plot happens to have.
    const c = container.getBoundingClientRect();
    const i = img.getBoundingClientRect();
    if (!i.width || !i.height) return;
    const ox = (c.left + (x + w / 2) * c.width - i.left) / i.width;
    const oy = (c.top + (y + h / 2) * c.height - i.top) / i.height;

    const scale = Math.min(1 / w, 1 / h, 2.2);
    img.style.transition = 'transform 700ms ease-in-out';
    img.style.transformOrigin = `${ox * 100}% ${oy * 100}%`;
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

// A camera move never cuts a block of text in half.
//
// The plot is 464 CSS px wide in a 1280 px page, so at the 3.2x cap the frame
// is about 400 px however small the region asked for: a region that ends at
// the curves' right edge gets a frame whose edge lands in the middle of the
// legend, and the first full render of episode 2 filmed "prop...", "Plas...",
// "Effec..." for most of its length.  Widening that one region would have
// hidden it rather than fixed it -- `focus: xaxis` slices the same legend from
// the same cause.
//
// So the rule is here, where the framing is: given the frame and the text
// blocks (the legend and the two axis strips), shift the frame by the smallest
// amount that leaves no block half in it -- taking the block in whole, or
// leaving it out, whichever is the smaller move.  The zoom is untouched, so
// the scene still gets the magnification it asked for, and once the plot is
// given more of the frame the rule simply stops firing.
// A shift larger than this share of the frame would move the camera off the
// thing the scene asked to look at, which is worse than the slice it cures: a
// frame narrower than the legend can always "resolve" by leaving the plot
// altogether, and must not.
const MAX_FRAME_SHIFT = 0.5;
// A block cleared by exactly nothing sits flush against the frame's edge,
// which reads as nearly-cut. Give it a little air.
const ATOM_MARGIN = 8;

export function unsliced(frame, atoms, { maxShift = MAX_FRAME_SHIFT } = {}) {
  const overlaps = (a, lo, hi, loK, hiK) => a[loK] < hi && a[hiK] > lo;
  const sliced = (a, lo, hi, loK, hiK) =>
    (a[loK] < lo && lo < a[hiK]) || (a[loK] < hi && hi < a[hiK]);

  const solve = (lo, hi, loK, hiK, crossLo, crossHi, crossLoK, crossHiK) => {
    const live = atoms.filter(a => overlaps(a, crossLo, crossHi, crossLoK, crossHiK));
    if (!live.some(a => sliced(a, lo, hi, loK, hiK))) return 0;
    const candidates = [0];
    for (const a of live) {
      candidates.push(a[loK] - hi, a[hiK] - hi, a[loK] - lo, a[hiK] - lo);
    }
    const limit = Math.abs(hi - lo) * maxShift;
    let best = null;
    for (const d of candidates.sort((p, q) => Math.abs(p) - Math.abs(q))) {
      if (Math.abs(d) > limit) break;          // sorted, so no later one fits
      const bad = live.some(a => sliced(a, lo + d, hi + d, loK, hiK));
      if (!bad) { best = d; break; }
    }
    return best === null ? 0 : best;
  };

  const dx = solve(frame.left, frame.right, 'left', 'right',
                   frame.top, frame.bottom, 'top', 'bottom');
  const dy = solve(frame.top, frame.bottom, 'top', 'bottom',
                   frame.left + dx, frame.right + dx, 'left', 'right');
  return { dx, dy };
}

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

  // The blocks a frame may not cut in half, in the same fractions as `region`.
  //
  // The legend, and only the legend.  Its entries are WORDS, so an edge
  // through it truncates them -- "prop...", "Plas...", "Effec..." -- and it is
  // narrow enough that a frame can always take it in or leave it out.  The
  // axis strips are not in this list on purpose: each runs the full width or
  // height of the plot, so any frame tighter than the whole drawing has to cut
  // one somewhere, and asking the rule to avoid that moved `focus: yaxis` 167
  // px off the labels it was pointed at.  A frame's edge through a row of axis
  // numbers shows fewer numbers; a frame's edge through the legend shows half
  // a word.
  const atoms = ['legend']
    .map(name => geometry?.regions?.[name])
    .filter(Boolean);

  // Measure in the page, decide here, apply in the page.
  //
  // The measurement has to happen with the camera's transform momentarily
  // cleared, because getBoundingClientRect() reports post-transform
  // coordinates: measuring while zoomed made each focus compound the last, and
  // the second one flew off the screen.  Clearing and restoring within one
  // evaluate() is invisible, since nothing paints until it returns.
  //
  // The DECIDING is here rather than in the page because `unsliced()` is
  // ordinary module code.  Sending it over as source, which the first version
  // did, left its default argument reading a constant that does not exist in
  // the page: every focus on a plot region threw, and in a real render that
  // would have abandoned the whole capture rather than spoiling one shot.
  // Numbers travel across that boundary; a module's scope does not.
  const measured = await page.evaluate(({ on, region }) => {
    const body = document.body;
    const previous = body.style.transform;
    body.style.transition = 'none';
    body.style.transform = 'none';

    // The plot is measured whatever the target, so that the no-slicing rule
    // applies to a selector focus as well: the legend is just as cuttable when
    // the camera was aimed at something beside it.
    const plot = document.querySelector('#PlotSimulation');
    const p = plot ? plot.getBoundingClientRect() : null;
    const plotBox = p ? { left: p.left, top: p.top, width: p.width, height: p.height } : null;

    let rect = null;
    let matched = 1;
    if (on === 'full' || on === 'screen') {
      rect = null;                                   // the whole screen
    } else if (on.startsWith('#') || on.startsWith('.')) {
      const all = document.querySelectorAll(on);
      matched = all.length;
      const el = all[0];
      if (el) {
        const b = el.getBoundingClientRect();
        rect = { x: b.left, y: b.top, width: b.width, height: b.height };
      }
    } else if (p) {
      rect = { x: p.left + region.x * p.width, y: p.top + region.y * p.height,
               width: region.w * p.width, height: region.h * p.height };
    }

    body.style.transform = previous;                 // put the camera back
    const doc = document.documentElement;
    return {
      rect, plotBox, matched,
      vw: window.innerWidth, vh: window.innerHeight,
      page: { width: doc.scrollWidth, height: doc.scrollHeight }
    };
  }, { on, region });

  const apply = async transform => {
    await page.evaluate(({ transform, seconds }) => {
      const body = document.body;
      void body.offsetWidth;                         // settle before easing
      body.style.transition = `transform ${seconds}s ease-in-out`;
      body.style.transformOrigin = '0 0';
      body.style.transform = transform;
    }, { transform, seconds });
  };

  if (on === 'full' || on === 'screen') {
    await apply('none');
    await page.waitForTimeout(seconds * 1000);
    return;
  }

  // A selector that matches more than one element silently took the first,
  // and `.sidebar` matches two: bslib emits <div class="main"> BEFORE
  // <aside class="sidebar">, so the dose table's nested sidebar comes first in
  // the document and every "focus the options" scene filmed the dose table.
  // Say which, rather than let the next one go unnoticed.
  if (measured.matched > 1) {
    console.warn(`  focus: "${on}" matches ${measured.matched} elements; the first was framed`);
  }
  const { rect, plotBox, vw, vh } = measured;
  if (!rect || !rect.width || !rect.height) {
    console.warn(`  focus: nothing to focus on for "${on}"; the camera stays put`);
    await page.waitForTimeout(seconds * 1000);
    return;
  }

  const pad = 0.06;
  const w = rect.width * (1 + pad * 2), h = rect.height * (1 + pad * 2);
  const scale = Math.min(vw / w, vh / h, FOCUS_MAX_SCALE);
  let cx = rect.x + rect.width / 2;
  let cy = rect.y + rect.height / 2;

  if (plotBox && atoms.length) {
    const boxes = atoms.map(a => ({
      left: plotBox.left + a.x * plotBox.width - ATOM_MARGIN,
      right: plotBox.left + (a.x + a.w) * plotBox.width + ATOM_MARGIN,
      top: plotBox.top + a.y * plotBox.height - ATOM_MARGIN,
      bottom: plotBox.top + (a.y + a.h) * plotBox.height + ATOM_MARGIN
    }));
    const frame = {
      left: cx - vw / (2 * scale), right: cx + vw / (2 * scale),
      top: cy - vh / (2 * scale), bottom: cy + vh / (2 * scale)
    };
    const { dx, dy } = unsliced(frame, boxes);
    cx += dx; cy += dy;
  }

  // The camera does not frame the void.
  //
  // A tall narrow target -- the options sidebar is 300 px wide and most of the
  // page high -- has its scale set by its HEIGHT, and centring on it then puts
  // several hundred pixels of off-page white in the frame beside it. Slide the
  // frame back onto the page where it fits, and centre the page in the frame
  // where it does not. The subject stays in shot either way, because the frame
  // is larger than it in the dimension being moved.
  const bounds = measured.page;
  if (bounds && bounds.width && bounds.height) {
    const halfW = vw / (2 * scale), halfH = vh / (2 * scale);
    cx = (halfW * 2 >= bounds.width)
      ? bounds.width / 2
      : Math.min(Math.max(cx, halfW), bounds.width - halfW);
    cy = (halfH * 2 >= bounds.height)
      ? bounds.height / 2
      : Math.min(Math.max(cy, halfH), bounds.height - halfH);
  }

  await apply(`translate(${vw / 2 - cx * scale}px, ${vh / 2 - cy * scale}px) scale(${scale})`);
  await page.waitForTimeout(seconds * 1000);
}

// Exported so a calibration run can verify the camera by screenshot without
// recording a whole episode.
export const __focusForTest = focusOn;
export const __hoverForTest = hoverPlot;
// The calibration run folds the sidebars with the SAME function the capture
// uses, so the fractions it writes are the fractions a film is shot at.  A
// second implementation there is how a calibration file comes to describe a
// composition no episode is ever in.
export const __setPanelsForTest = setPanels;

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
  const measured = existsSync(geometryFile)
    ? JSON.parse(await import('node:fs/promises').then(fs => fs.readFile(geometryFile, 'utf8')))
    : null;
  // The program opens with both sidebars out, so that is the composition a
  // film starts in; `panels:` moves it, and a navigation puts it back, because
  // a fresh page is a fresh program.
  let composition = 'open';
  let geometry = geometryFor(measured, composition);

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
        try {
        if (action.do === 'open') {
          await page.goto(`${base}/${String(action.url).replace(/^\/+/, '')}`);
          await quietTheApp(page);
          await waitIdle(page);
          // A reload is the program as it opens, sidebars and all.
          composition = 'open';
          geometry = geometryFor(measured, composition);
        } else if (action.do === 'panels') {
          const now = await setPanels(page, action);
          if (now) {
            composition = now;
            geometry = geometryFor(measured, composition);
            if (!geometry) {
              console.warn(
                `  panels: plot-geometry.json has no "${composition}" composition; ` +
                'run calibrate.mjs. The camera will leave plot regions alone.'
              );
            }
          }
        } else if (action.do === 'diagram') {
          await showDiagram(page, action, base);
        } else if (action.do === 'waitIdle') {
          await waitIdle(page);
        } else if (action.do === 'click') {
          await clickLabel(page, action.label);
        } else if (action.do === 'chooseDrug') {
          await chooseStartupDrug(page, action.drug);
        } else if (action.do === 'pressStart') {
          await pressStart(page);
        } else if (action.do === 'addDoseRow') {
          await addDoseRow(page, action.row);
        } else if (action.do === 'openHelp') {
          await page.goto(`${base}/?help=drugs/${encodeURIComponent(action.drug)}`);
          await quietTheApp(page);
          await waitIdle(page);
          composition = 'open';
          geometry = geometryFor(measured, composition);
        } else if (action.do === 'hover') {
          await hoverPlot(page, action, geometry);
        } else if (action.do === 'highlight') {
          await highlight(page, action, geometry);
        } else if (action.do === 'focus') {
          await focusOn(page, action, geometry);
        }
        } catch (e) {
          // A Playwright call log does not say WHERE in a fourteen-minute
          // film it gave up, and the scene names scroll past in the log.
          // Say it in the error, because the render has produced nothing and
          // this message is all there is to go on.
          e.message = `scene "${step.scene}" (${(step.atMs / 1000).toFixed(1)}s), ` +
                      `${action.do}: ${e.message}`;
          throw e;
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
// The start screen: tick one drug, in the open.
//
// The menu is a modal of collapsed <details> sections, one per Category, each
// holding a checkboxGroupInput whose VALUES are the drug names and whose
// LABELS are helpDrugTitle()'s prose (R/startup-drugs.R).  Find the box by
// its value: the label is display text and may be re-worded, and the value is
// the name the dose table will carry.
//
// The section is opened first, because a checkbox inside a closed <details>
// has no box on screen -- Playwright would scroll to a zero-sized element and
// click nothing.  Opening it is also the picture the scene wants: the
// category, its count, and the one tick.
export async function chooseStartupDrug(page, drug) {
  const box = page.locator(
    `.startup-drug-group input[type="checkbox"][value="${cssValue(drug)}"]`
  );
  if (!(await box.count())) {
    throw new Error(
      `choose_drug: the start screen offers no "${drug}" ` +
      '(it must be a drug with a Category in drugDefaults_global.csv)'
    );
  }
  // Open its category, and only its category, so the frame holds one open
  // section rather than the whole library.
  await box.first().evaluate(el => {
    const group = el.closest('details');
    if (group && !group.open) group.open = true;
  });
  await box.first().scrollIntoViewIfNeeded();
  // check() over click(): it is a no-op if the box is already ticked, and it
  // waits for the element to be stable and enabled, which a <details> that
  // has just opened is not for a frame or two.
  await box.first().check();
  // app.js counts the ticks into the section's summary when Shiny reports the
  // input; without this the frame can hold a ticked box above a summary that
  // still says nothing is chosen.
  await page.waitForTimeout(SETTLE_MS);
}

// CSS attribute selectors need their quotes and backslashes escaped.  No drug
// name holds either today, and a name that one day does should not silently
// select nothing.
export function cssValue(value) {
  return String(value).replace(/["\\]/g, m => `\\${m}`);
}

// Click a thing the viewer would click, by the words on it.
//
// The sidebar's panels are accordion headers, and a header is what a `click:`
// scene almost always means -- so look there first, because a panel's name
// also turns up in ANOTHER panel's help text.  "Physiology" does: it is in the
// tip on one of the Graph Options, in a tooltip div that is earlier in the DOM
// and never visible, and `getByText().first()` picked it and spent thirty
// seconds trying to click something with no box, ten minutes into a capture
// that then had nothing to show (2026-12-10).
//
// Hence: visible, always.  An invisible element is not one a viewer could
// click, so it is never what a storyboard meant.
export async function firstVisible(locator) {
  const n = await locator.count();
  for (let i = 0; i < n; i++) {
    const nth = locator.nth(i);
    if (await nth.isVisible()) return nth;
  }
  return null;
}

export async function clickLabel(page, label) {
  const header = await firstVisible(
    page.locator('.accordion-button').filter({ hasText: label })
  );
  if (header) {
    await header.click();
    return 'accordion';
  }
  const text = await firstVisible(page.getByText(label, { exact: false }));
  if (text) {
    await text.click();
    return 'text';
  }
  const said = await page.getByText(label, { exact: false }).count();
  throw new Error(
    `click: nothing VISIBLE on the page says "${label}"` +
    (said ? ` (${said} hidden element${said === 1 ? '' : 's'} do)` : '')
  );
}

// Press Start, which is how the start screen closes (it has no close button
// and ignores Escape).  By id, not by label: "Start" alone also matches
// "Procedure start" in the sidebar behind the modal, and getByText().first()
// would have pressed the wrong thing.
export async function pressStart(page) {
  const start = page.locator('#startup_ok');
  await start.waitFor({ state: 'visible' });
  await start.click();
  // The modal is removed and the dose table is written in one flush; wait for
  // the modal to go rather than for a timeout, so the next scene cannot open
  // on a dissolving dialog.
  await page.locator('#startup_ok').waitFor({ state: 'detached', timeout: 30000 });
  await quietTheApp(page);
  await waitIdle(page);
}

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

// Where along the axis, as a fraction of the data area.  A scene either names
// a minute (`at_minutes`, usually a {{value}} resolved from the package) or
// says roughly where (`at: start|middle|end`).  The ends are held a little
// inside the panel, because the pointer exactly on the edge is on the axis
// line and the app shows no readout there.
const HOVER_AT = { start: 0.04, middle: 0.5, end: 0.96 };
// The debounce is 500 ms, and then a round trip to the server.
const HOVER_READOUT_TIMEOUT_MS = 5000;

export function hoverFraction(action, axis) {
  if (Number.isFinite(action.minutes) && axis &&
      Number.isFinite(axis.minMinutes) && Number.isFinite(axis.maxMinutes) &&
      axis.maxMinutes > axis.minMinutes) {
    const frac = (action.minutes - axis.minMinutes) / (axis.maxMinutes - axis.minMinutes);
    // A minute off the end of the plot is a storyboard that has drifted from
    // the app -- say so, and hover the edge rather than a point off-screen.
    if (frac < 0 || frac > 1) {
      console.warn(`  hover: ${action.minutes} min is outside the plot ` +
                   `(${axis.minMinutes}-${axis.maxMinutes}); hovering its edge`);
      return Math.min(1, Math.max(0, frac));
    }
    return frac;
  }
  if (action.at && action.at in HOVER_AT) return HOVER_AT[action.at];
  return null;
}

// Cut away to a diagram, or move the one on screen to its next beat.
//
// A diagram is a page of its own under videos/diagrams/, so it is filmed as
// itself and nothing is injected into the program being demonstrated.
// Returning to the app is an ordinary `open:`, which reloads the scenario --
// deterministic, and the scene's hold covers it.
const DIAGRAM_NAME = /^[a-z0-9][a-z0-9-]*$/;

async function showDiagram(page, action, base) {
  const name = String(action.show || '').trim();
  if (!DIAGRAM_NAME.test(name)) {
    throw new Error(`diagram: "${name}" is not a diagram name (lower case, digits and hyphens)`);
  }
  const file = join(repoRoot(), 'videos', 'diagrams', `${name}.html`);
  if (!existsSync(file)) throw new Error(`diagram: ${file} does not exist`);

  const url = pathToFileURL(file).href;
  if (page.url() !== url) {
    await page.goto(url);
    // The page defines setStage() in a plain script; wait for it rather than
    // assume, so a diagram that fails to parse is reported here and not as a
    // silently unchanging picture.
    await page.waitForFunction(() => typeof window.setStage === 'function', { timeout: 15000 });
  }
  await page.evaluate(stage => window.setStage(stage), action.stage);
}

async function hoverPlot(page, action, geometry) {
  const box = await page.locator('#PlotSimulation').boundingBox();
  if (!box) return;
  // A scene that names no panel gets the data area, which for a one-panel plot
  // is the panel: enough for "rest the pointer on a curve".
  const panel = geometry?.panels?.[action.panel]
    || (action.panel ? null : geometry?.regions?.curves);
  // The axis is read from the page, not from the file: the fractions are the
  // panel's edges and do not change, but Min and Max time are the sliders',
  // and an episode that lengthens the plot would otherwise hover at a minute
  // the file remembers from calibration. The file's own numbers are the
  // fallback for a page that does not answer.
  const live = await page.evaluate(() => {
    const read = id => {
      const el = document.querySelector('#' + id);
      if (!el) return null;
      const v = Number(el.value);
      return Number.isFinite(v) ? v : null;
    };
    return { min: read('minimum'), max: read('maximum') };
  }).catch(() => ({ min: null, max: null }));
  const axis = geometry?.timeAxis && {
    ...geometry.timeAxis,
    minMinutes: live.min ?? geometry.timeAxis.minMinutes,
    maxMinutes: live.max ?? geometry.timeAxis.maxMinutes
  };

  const frac = axis ? hoverFraction(action, axis) : null;
  if (!panel || !axis || frac === null) {
    const why = !axis ? 'no timeAxis in plot-geometry.json'
      : !panel ? `no panel called "${action.panel}"`
      : 'the scene named neither at_minutes nor at';
    console.warn(`  hover: ${why}; hovering the plot's centre`);
    await page.mouse.move(box.x + box.width / 2, box.y + box.height / 2);
    return;
  }
  const x = box.x + (axis.left + frac * (axis.right - axis.left)) * box.width;
  const y = box.y + (panel.y + panel.h / 2) * box.height;
  // The pointer arrives in motion, and asks twice if it has to.
  //
  // app.js draws the tip only while `pointerInPlot`, which it sets on
  // mouseenter, so a single jump to the target can land without the app ever
  // believing the pointer came in -- the FIRST hover of a session did exactly
  // that, in every verification run, while the second and third were fine.
  // stanpumpR then answers through the server: hoverOpts debounces by 500 ms
  // and the tip is drawn when the reply lands, so this waits for the tip
  // rather than trusting the scene's hold to be long enough. A hover whose
  // readout never arrives films a pointer resting on an unchanged picture,
  // which is worth a warning and not a silent shot.
  const settled = async () => {
    try {
      await page.waitForFunction(() => {
        const tip = document.querySelector('#hover_info_box');
        return !!tip && tip.style.display !== 'none' && tip.getBoundingClientRect().height > 0;
      }, { timeout: HOVER_READOUT_TIMEOUT_MS });
      return true;
    } catch {
      return false;
    }
  };

  await page.mouse.move(x - 12, y - 12);
  await page.mouse.move(x, y);
  if (await settled()) return;

  await page.mouse.move(x + 9, y + 9);
  await page.mouse.move(x, y);
  if (await settled()) return;

  console.warn('  hover: the readout did not appear; the pointer is in place but nothing is shown');
}
