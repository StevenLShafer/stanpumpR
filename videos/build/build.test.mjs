// The pipeline's arithmetic, held without an encoder, a browser or a voice key.
//
//   node --test videos/build/
//
// Every test here is a defect Devin's review of PR #1250 found in the first
// version of this pipeline: the narration ran ahead of the picture because the
// audio was concatenated without the pauses the capture held, and the film was
// cut to whichever track was shorter.  The arithmetic is the part that cannot
// be checked by watching the output, so it is checked here.

import { test } from 'node:test';
import { rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import assert from 'node:assert/strict';
import { buildTimeline, cssValue, hoverFraction, measuredTimeline, staleNarration, unsliced } from './capture.mjs';
import {
  COMPOSITIONS, FLANKING_SIDEBARS, geometryFor, OWN_ARROW, panelsToToggle, panelsWanted
} from './capture.mjs';
import { axisBands, geometryFile, geometryFrom, panelsFromScan } from './calibrate.mjs';
import { sameVoice, sceneLabel, spoken, voiceWanted } from './script.mjs';
import { unresolvedValues, valuesFromOutput } from './values.mjs';
import { outputDir, READ_YAML_AS_JSON } from './manifest.mjs';
import { readStoryboard } from './storyboard.mjs';
import {
  isDraft, outputFrame,
  encodeCrf, encodePreset, narrationLayout, stripHeight, stripLines, subtitles,
  INTENDED_USE
} from './assemble.mjs';
import {
  draftMarker, episodeVoices, estimatedMinutes, hasSayAs, releaseProblems, sceneSeconds,
  sceneSpeaker, speakerLabel, spokenText, uiStrings, words, writtenText, WORDS_PER_MINUTE
} from './manifest.mjs';
import {
  approvalProblem, breathFor, cacheKey, modelTakesTags, narrate, promptFor,
  settingsForModel, TURN_BREATH, voiceConfig, voiceIdFor, voiceModel, voiceSettings
} from './voice.mjs';
import { clickLabel } from './capture.mjs';
import { envFilePath, loadEnvFile, parseEnvFile } from './env.mjs';
import { readFileSync } from 'node:fs';
import { repoRoot } from './manifest.mjs';
import { frameHeader, id3Size, mp3DurationMs } from './mp3.mjs';
import { ffmpegCanAssemble, parseFfmpegDuration, playwrightFfmpeg } from './voice.mjs';

const manifest = {
  episode: 99,
  scenes: [
    { id: 'one', narration: 'First sentence. Second sentence.', pause_after: 2 },
    { id: 'two', narration: 'Third sentence.', pause_after: 3 },
    { id: 'three', narration: 'Fourth sentence.', pause_after: 0 }
  ]
};
const clips = [
  { scene: 'one', text: 'First sentence. Second sentence.', file: '/tmp/one.mp3', durationMs: 10000 },
  { scene: 'two', text: 'Third sentence.', file: '/tmp/two.mp3', durationMs: 10000 },
  { scene: 'three', text: 'Fourth sentence.', file: '/tmp/three.mp3', durationMs: 5000 }
];

// x64 Windows Rscript crashes on an -e that opens with a newline and drops
// every line after the first otherwise (manifest.mjs).  Windows on ARM does
// neither, so only this test catches it there.
test('the R handed to Rscript -e is one line', () => {
  assert.ok(!/[\r\n]/.test(READ_YAML_AS_JSON), 'READ_YAML_AS_JSON spans lines');
  assert.match(READ_YAML_AS_JSON, /^x <- yaml::read_yaml/);
  assert.match(READ_YAML_AS_JSON, /jsonlite::toJSON/);
});

test('a scene starts after the previous scene\'s narration AND its pause', () => {
  const timeline = buildTimeline(manifest, clips, {});
  assert.deepEqual(timeline.steps.map(s => s.atMs), [0, 12000, 25000]);
  assert.equal(timeline.totalMs, 30000);
});

test('the narration track is laid out on the timeline, not concatenated', () => {
  const timeline = buildTimeline(manifest, clips, {});
  const { inputs, filter, seconds } = narrationLayout(timeline, clips);

  // One input per clip, in scene order.
  assert.deepEqual(inputs, [
    '-i', '/tmp/one.mp3', '-i', '/tmp/two.mp3', '-i', '/tmp/three.mp3'
  ]);

  // Each clip is delayed to its own scene's start, so the gaps between
  // scenes are silence of exactly the length the frame was held.
  assert.match(filter, /\[0:a\]adelay=0\|0\[a0\]/);
  assert.match(filter, /\[1:a\]adelay=12000\|12000\[a1\]/);
  assert.match(filter, /\[2:a\]adelay=25000\|25000\[a2\]/);

  // Laid out, never mixed down: normalizing would quieten every scene.
  assert.match(filter, /amix=inputs=3:normalize=0/);

  // The track is as long as the film the capture produced.
  assert.equal(seconds, '30.000');
});

test('captions start where their scene starts', () => {
  const timeline = buildTimeline(manifest, clips, {});
  const srt = subtitles(timeline, clips);
  // Scene two's single sentence begins at 12 s, not at 10 s.
  assert.match(srt, /00:00:12,000 --> /);
  // Scene three's at 25 s.
  assert.match(srt, /00:00:25,000 --> /);
  // One cue per sentence: two in scene one, one each in two and three.
  assert.equal(srt.trim().split(/\n\n/).length, 4);
});

test('a scene with no clip is skipped rather than throwing', () => {
  const timeline = buildTimeline(manifest, clips, {});
  const partial = clips.filter(c => c.scene !== 'two');
  const { filter } = narrationLayout(timeline, partial);
  assert.match(filter, /amix=inputs=2:/);
});

test('watch_seconds holds the picture and the narration waits', () => {
  const m = {
    episode: 98,
    scenes: [
      { id: 'talk', narration: 'A sentence.', pause_after: 1 },
      { id: 'watch', narration: 'Let us watch this run.', pause_after: 0, watch_seconds: 20 },
      { id: 'after', narration: 'And there it is.', pause_after: 0 }
    ]
  };
  const c = [
    { scene: 'talk', text: 'A sentence.', file: '/tmp/1.mp3', durationMs: 4000 },
    { scene: 'watch', text: 'Let us watch this run.', file: '/tmp/2.mp3', durationMs: 3000 },
    { scene: 'after', text: 'And there it is.', file: '/tmp/3.mp3', durationMs: 3000 }
  ];
  const t = buildTimeline(m, c, {});
  // The watch scene is held for its 20 s, not for its 3 s of narration.
  assert.equal(t.steps[1].holdMs, 20000);
  // So the scene after it starts at 5 + 20 s, and the narration is silent
  // for the 17 s in between.
  assert.deepEqual(t.steps.map(s => s.atMs), [0, 5000, 25000]);
  assert.equal(t.totalMs, 28000);
});

test('a scene that overruns moves the later scenes, it does not desync them', () => {
  const planned = buildTimeline(manifest, clips, {});
  // Scene one took 18 s instead of its planned 12.
  const measured = measuredTimeline(planned, new Map([['one', 18000]]));
  assert.deepEqual(measured.steps.map(s => s.atMs), [0, 18000, 31000]);
  assert.equal(measured.totalMs, 36000);
  // The narration still starts each scene with its own picture.
  const srt = subtitles(measured, clips);
  assert.match(srt, /00:00:18,000 --> /);
});

test('a measured hold is never shorter than its narration', () => {
  const planned = buildTimeline(manifest, clips, {});
  const measured = measuredTimeline(planned, new Map([['two', 1]]));
  assert.equal(measured.steps[1].holdMs, 10000);
});

test('a scene is measured to include releasing its highlight', () => {
  // The hold recorded for a scene is never less than what was planned, and
  // the measured timeline is what the audio follows, so a few hundred
  // milliseconds a scene cannot accumulate into a trailing picture.
  const planned = buildTimeline(manifest, clips, {});
  const measured = measuredTimeline(planned, new Map([
    ['one', 12200], ['two', 13200], ['three', 5200]
  ]));
  assert.deepEqual(measured.steps.map(s => s.atMs), [0, 12200, 25400]);
  assert.equal(measured.totalMs, 30600);
});

test('a recording is stale when the narration was reworded, not only re-timed', () => {
  const shot = {
    at: '2026-12-09T00:00:00Z',
    clips: [
      { scene: 'one', key: 'aaa', durationMs: 10000 },
      { scene: 'two', key: 'bbb', durationMs: 10000 }
    ]
  };
  // Same durations, different text: the key moves, so the take is stale.
  const reworded = [
    { scene: 'one', key: 'aaa', durationMs: 10000 },
    { scene: 'two', key: 'ccc', durationMs: 10000 }
  ];
  assert.deepEqual(staleNarration(shot, reworded), [
    { scene: 'two', why: 'the narration was reworded' }
  ]);

  // ffprobe appearing between the stages: same key, different measurement.
  const remeasured = [
    { scene: 'one', key: 'aaa', durationMs: 10000 },
    { scene: 'two', key: 'bbb', durationMs: 11300 }
  ];
  assert.deepEqual(staleNarration(shot, remeasured), [
    { scene: 'two', why: 'the clip is a different length' }
  ]);

  // A scene added or removed since the take.
  assert.deepEqual(staleNarration(shot, [shot.clips[0]]), [
    { scene: 'two', why: 'the scene is gone' }
  ]);
  assert.deepEqual(
    staleNarration(shot, [...shot.clips, { scene: 'three', key: 'ddd', durationMs: 4000 }]),
    [{ scene: 'three', why: 'the scene is new' }]
  );

  // Unchanged: the take stands.
  assert.deepEqual(staleNarration(shot, shot.clips), []);
});

// The key reaches the environment, or the render fails at the first scene.
//
// An env file is only a file.  The ElevenLabs CLI writes the key into a
// gitignored .env and says plainly that nothing reads it unless something
// loads it; env.mjs is that something, and these are its two rules.
test('an env file fills only what is unset, and never reports a value', () => {
  // The format, in full: comments, a tolerated "export", either quote.
  assert.deepEqual(
    [...parseEnvFile([
      '# a comment',
      'PLAIN=one',
      'export EXPORTED="two"',
      "SINGLE='three'",
      'EMPTY=',
      'not a name=four',
      '=five'
    ].join('\n'))],
    [['PLAIN', 'one'], ['EXPORTED', 'two'], ['SINGLE', 'three'], ['EMPTY', '']]
  );

  const file = join(tmpdir(), `stanpumpr-env-${process.pid}`);
  writeFileSync(file, 'VIDEO_TEST_SET=from_file\nVIDEO_TEST_UNSET=from_file\n');
  const previous = process.env.VIDEO_ENV_FILE;
  process.env.VIDEO_ENV_FILE = file;
  process.env.VIDEO_TEST_SET = 'from_environment';
  delete process.env.VIDEO_TEST_UNSET;
  try {
    assert.equal(envFilePath(), resolve(file));
    const filled = loadEnvFile({ force: true });

    // An exported variable always wins: CI and a render box export the key.
    assert.equal(process.env.VIDEO_TEST_SET, 'from_environment');
    assert.equal(process.env.VIDEO_TEST_UNSET, 'from_file');

    // Names, never values, so a log of what loaded cannot leak the key.
    assert.deepEqual(filled, ['VIDEO_TEST_UNSET']);
  } finally {
    if (previous === undefined) delete process.env.VIDEO_ENV_FILE;
    else process.env.VIDEO_ENV_FILE = previous;
    delete process.env.VIDEO_TEST_SET;
    delete process.env.VIDEO_TEST_UNSET;
    rmSync(file, { force: true });
  }
});

// A clip is measured, or the timeline is a guess wearing the word "measured".
//
// This pipeline shelled out to ffprobe, falling back to ffmpeg, falling back to
// the assumed speaking rate.  On the machine it was written on, all three
// fell through: there is no ffprobe, Playwright's bundled ffmpeg carries no
// audio decoder, and the duration was read out of a thrown error that a sound
// file never throws.  Every clip came back at exactly the assumed rate, which
// is the one failure that cannot be seen by looking at the output.
//
// So the length now comes out of the file's own frame headers, and these hold
// that arithmetic.  128 kbps, 44.1 kHz, MPEG-1 Layer III is what ElevenLabs
// returns.
function mp3Frames(count, { padding = 0 } = {}) {
  const LENGTH = 417;                       // floor(1152/8 * 128000/44100)
  const frame = Buffer.alloc(LENGTH + padding);
  frame[0] = 0xff;                          // sync
  frame[1] = 0xfb;                          // MPEG-1, Layer III, no CRC
  frame[2] = 0x90 | (padding ? 0x02 : 0);   // 128 kbps, 44.1 kHz
  frame[3] = 0x00;
  return Buffer.concat(Array.from({ length: count }, () => frame));
}

test('a clip is measured from its own frame headers, not assumed', () => {
  const header = frameHeader(mp3Frames(1), 0);
  assert.deepEqual(header,
    { version: 1, bitrate: 128000, rate: 44100, samples: 1152, length: 417, padding: 0 });

  // Ten frames of 1152 samples at 44.1 kHz.
  assert.equal(mp3DurationMs(mp3Frames(10)), Math.round((10 * 1152 / 44100) * 1000));
  assert.equal(mp3DurationMs(mp3Frames(10)), 261);

  // An ID3v2 tag in front is skipped, and does not become duration.  Its size
  // is four 7-bit bytes: 2 x 128 + 1 = 257 bytes of tag after the header.
  const tag = Buffer.alloc(10 + 257);
  tag.write('ID3', 0, 'ascii');
  tag[3] = 4;
  tag[6] = 0x00; tag[7] = 0x00; tag[8] = 0x02; tag[9] = 0x01;
  assert.equal(id3Size(tag), 10 + 257);
  assert.equal(mp3DurationMs(Buffer.concat([tag, mp3Frames(10)])), 261);

  // Padding is a byte of frame, not of time.
  assert.equal(mp3DurationMs(mp3Frames(10, { padding: 1 })), 261);

  // Not an MP3: null, which a caller must not read as a duration of zero.
  assert.equal(mp3DurationMs(Buffer.from('not audio at all, by any reading')), null);
  assert.equal(id3Size(Buffer.from('xx')), 0);

  // And the ffmpeg fallback reads the duration off output, whatever the exit
  // status: ffmpeg prints this to stderr and a sound file exits 0.
  assert.equal(parseFfmpegDuration('  Duration: 00:01:02.34, start: 0.025057, bitrate: 128 kb/s'),
               62.34);
  assert.equal(parseFfmpegDuration('Duration: 01:00:00.00,'), 3600);
  assert.equal(parseFfmpegDuration('Error opening input: Invalid data found'), null);
  assert.equal(parseFfmpegDuration('Duration: 00:00:00.00,'), null);
});

test('a draft renders fast only when asked, and a bad setting is refused here', () => {
  // The published render must not quietly become a draft, so the default is
  // the slow, high-quality one whatever the environment happens to hold.
  assert.equal(encodePreset({}), 'slow');
  assert.equal(encodeCrf({}), '20');
  assert.equal(encodePreset({ VIDEO_PRESET: '' }), 'slow');
  assert.equal(encodeCrf({ VIDEO_CRF: '' }), '20');

  assert.equal(encodePreset({ VIDEO_PRESET: 'veryfast' }), 'veryfast');
  assert.equal(encodeCrf({ VIDEO_CRF: '23' }), '23');

  // Refused before the render, not by ffmpeg after the capture is spent.
  assert.throws(() => encodePreset({ VIDEO_PRESET: 'quick' }), /not an x264 preset/);
  assert.throws(() => encodeCrf({ VIDEO_CRF: '52' }), /0 to 51/);
  assert.throws(() => encodeCrf({ VIDEO_CRF: '20.5' }), /0 to 51/);
  assert.throws(() => encodeCrf({ VIDEO_CRF: 'low' }), /0 to 51/);
});

test('the intended-use statement is wrapped to the frame, never clipped', () => {
  const words = INTENDED_USE.split(/\s+/).filter(Boolean);

  for (const width of [1920, 1280, 960, 640]) {
    const lines = stripLines(INTENDED_USE, width);

    // Nothing may be lost: a statement cut off mid-sentence is worse than
    // none, which is exactly what a single unwrapped line produced.
    assert.deepEqual(lines.join(' ').split(/\s+/), words,
      `width ${width} changed the statement`);

    // Every line fits, measured at a WIDER character than the wrap assumes,
    // so the estimate has to be conservative to pass.
    const longest = Math.max(...lines.map(l => l.length));
    assert.ok(longest * 16 * 0.52 < width - 48,
      `width ${width}: longest line ${longest} ch does not fit`);

    // And the strip is tall enough to hold what was produced.
    const band = stripHeight(lines.length);
    assert.ok(band >= lines.length * 16 + (lines.length - 1) * 4,
      `width ${width}: band ${band} too short for ${lines.length} lines`);
  }

  // A narrower frame needs more lines, never fewer.
  assert.ok(stripLines(INTENDED_USE, 640).length
            > stripLines(INTENDED_USE, 1920).length);

  // A single word longer than a line is kept whole rather than dropped.
  const long = 'x'.repeat(400);
  assert.deepEqual(stripLines(`a ${long} b`, 640), ['a', long, 'b']);
});

// --- the plot's geometry, and hovering where the narration says -------------

// A synthetic measurement, with round numbers so that every derived region is
// read off the page rather than recomputed here: one panel whose data area is
// x 0.2-0.8 and y 0.05-0.45, inside ink that runs x 0.02-0.98, y 0.03-0.58.
function measurement(panels = [{ x: 0.2, y: 0.05, w: 0.6, h: 0.4 }]) {
  return {
    container: { width: 464, height: 408 },
    image: { cssWidth: 464, cssHeight: 250, naturalWidth: 696, naturalHeight: 375 },
    ink: { left: 7, top: 11, right: 682, bottom: 217 },
    panelsPx: panels.map((_, i) => ({ top: i, bottom: i + 1, left: 0, right: 1, width: 2, height: 2 })),
    panels,
    inkFrac: { x: 0.02, y: 0.03, w: 0.96, h: 0.55 },
    minutes: { min: 0, max: 60 }
  };
}

test('the regions are derived from the measured panel and the measured ink', () => {
  const g = geometryFrom(measurement(), ['propofol']);

  assert.deepEqual(g.panels.propofol, { x: 0.2, y: 0.05, w: 0.6, h: 0.4 });
  assert.deepEqual(g.regions.curves, { x: 0.2, y: 0.05, w: 0.6, h: 0.4 });

  // The y axis is the gap to the left of the data, the x axis the gap below
  // it, the legend the gap to its right: each measured, none assumed.
  assert.deepEqual(g.regions.yaxis, { x: 0.02, y: 0.05, w: 0.18, h: 0.4 });
  assert.deepEqual(g.regions.xaxis, { x: 0.2, y: 0.45, w: 0.6, h: 0.13 });
  assert.deepEqual(g.regions.legend, { x: 0.8, y: 0.05, w: 0.18, h: 0.4 });
  assert.deepEqual(g.regions.plot, { x: 0.02, y: 0.03, w: 0.96, h: 0.55 });

  // The axis is the panel's own edges, because the plot is drawn with
  // expand = c(0, 0): minute 0 IS the left edge.
  assert.equal(g.timeAxis.left, 0.2);
  assert.equal(g.timeAxis.right, 0.8);
  assert.equal(g.timeAxis.maxMinutes, 60);
});

test('the regions abut: nothing is widened to flatter the camera', () => {
  const g = geometryFrom(measurement(), ['propofol']);
  const r = g.regions;
  // The y axis ends where the data begins, the legend begins where it ends,
  // and the x axis sits directly beneath it: a region that overlapped another
  // would be one measured to suit the framing rather than the plot.
  // The file stores four decimals, so these meet to within a rounding.
  const meets = (a, b, what) =>
    assert.ok(Math.abs(a - b) < 1e-4, `${what}: ${a} against ${b}`);
  meets(r.yaxis.x + r.yaxis.w, r.curves.x, 'the y axis ends where the data begins');
  meets(r.curves.x + r.curves.w, r.legend.x, 'the legend begins where the data ends');
  meets(r.curves.y + r.curves.h, r.xaxis.y, 'the x axis sits beneath the data');
  meets(r.legend.x + r.legend.w, r.plot.x + r.plot.w, 'the legend reaches the ink');
});

test('two panels give one data region spanning both', () => {
  const g = geometryFrom(measurement([
    { x: 0.2, y: 0.05, w: 0.6, h: 0.2 },
    { x: 0.2, y: 0.3, w: 0.6, h: 0.15 }
  ]), ['propofol', 'events']);
  assert.deepEqual(g.regions.curves, { x: 0.2, y: 0.05, w: 0.6, h: 0.4 });
  assert.deepEqual(g.panels.events, { x: 0.2, y: 0.3, w: 0.6, h: 0.15 });
});

test('a panel count that does not match the names given is refused', () => {
  assert.throws(
    () => geometryFrom(measurement(), ['propofol', 'remifentanil']),
    /found 1 panel in the plot but was given 2 names/
  );
});

test('the plot is given the frame by folding the sidebars the program itself folds', () => {
  // `panels:` is a real click on bslib's own arrow, so what the viewer is
  // shown is a thing they can do themselves.
  assert.equal(panelsWanted('collapsed'), 'collapsed');
  assert.equal(panelsWanted('Closed'), 'collapsed');
  assert.equal(panelsWanted(true), 'collapsed');
  assert.equal(panelsWanted('open'), 'open');
  assert.equal(panelsWanted('expanded'), 'open');
  // Anything else is a storyboard with a typo in it, and the capture says so
  // rather than guessing which of the two was meant.
  assert.equal(panelsWanted('halfway'), null);
  assert.equal(panelsWanted(''), null);
  assert.equal(panelsWanted(undefined), null);

  // The arrow is looked for among a layout's OWN children. Without `:scope >`
  // the options layout returns the dose table's arrow, because it contains
  // that layout: the options sidebar would never move and the dose table would
  // be toggled twice.
  assert.match(OWN_ARROW, /^:scope >/);
  // Each sidebar is named by its own class, not by `.bslib-sidebar-layout`,
  // which also matches the Help tab's sidebar and the dialogs' nested ones.
  for (const sel of FLANKING_SIDEBARS) assert.doesNotMatch(sel, /bslib-sidebar-layout/);
});

test('a sidebar already as the scene wants it is not clicked', () => {
  const state = [
    { sel: '.a', found: true, open: true },
    { sel: '.b', found: true, open: false },
    { sel: '.c', found: false, open: null }
  ];
  // Clicking a sidebar that is already folded would UNFOLD it: the plot scene
  // would film the furniture it asked to be rid of.
  assert.deepEqual(panelsToToggle(state, 'collapsed'), { click: ['.a'], missing: ['.c'] });
  assert.deepEqual(panelsToToggle(state, 'open'), { click: ['.b'], missing: ['.c'] });
  // A page without the sidebar is reported, not fatal: a diagram cutaway and
  // a help page have no dose table to fold.
  assert.deepEqual(panelsToToggle([{ sel: '.x', found: false, open: null }], 'open'),
                   { click: [], missing: ['.x'] });
});

test('the composition changes the picture, so it changes the fractions', () => {
  // The fractions are fractions of #PlotSimulation, whose axis strips are laid
  // out in POINTS: the y axis strip is about 14% of the 464 px plot and about
  // 5% of the full-width one. One set for both compositions would aim the
  // camera at the wrong rectangle in one of them.
  const narrow = measurement([{ x: 0.2, y: 0.05, w: 0.6, h: 0.4 }]);
  const wide = measurement([{ x: 0.06, y: 0.05, w: 0.88, h: 0.4 }]);
  const file = geometryFile({ open: narrow, collapsed: wide }, ['propofol']);

  assert.deepEqual(Object.keys(file.compositions), COMPOSITIONS);
  assert.equal(geometryFor(file, 'open').regions.curves.x, 0.2);
  assert.equal(geometryFor(file, 'collapsed').regions.curves.x, 0.06);
  // The y axis strip really is the smaller share of the wider plot, which is
  // the whole reason the file is keyed.
  assert.ok(geometryFor(file, 'collapsed').regions.yaxis.w
            < geometryFor(file, 'open').regions.yaxis.w);

  // A composition nobody has measured returns nothing, so `focus`, `hover` and
  // `highlight` warn and leave the frame alone -- the degradation they already
  // have for a missing file. Returning the other composition's numbers would
  // be a silently wrong frame, which is worse than an unmoved camera.
  assert.equal(geometryFor(file, 'letterbox'), null);
  assert.equal(geometryFor(null, 'open'), null);
});

test('`panels:` moves before the camera, and a navigation puts the program back', () => {
  const manifest = {
    scenes: [
      // A scene that navigates AND folds ends folded: the page opens with its
      // sidebars out and the fold is what the scene then asked for.
      { id: 'a', open: '?scenario=propofol-bolus', panels: 'collapsed', focus: 'propofol' },
      { id: 'b', panels: 'open', focus: '.sidebar' }
    ]
  };
  const clips = [{ scene: 'a', durationMs: 1000 }, { scene: 'b', durationMs: 1000 }];
  const { steps } = buildTimeline(manifest, clips, {});

  const order = steps[0].actions.map(a => a.do);
  assert.deepEqual(order, ['open', 'panels', 'focus']);
  assert.equal(steps[0].actions[1].panels, 'collapsed');
  assert.deepEqual(steps[1].actions.map(a => a.do), ['panels', 'focus']);
});

test('a hover lands at the minute it names, or where `at` says, or nowhere', () => {
  const axis = { left: 0.2, right: 0.8, minMinutes: 0, maxMinutes: 60 };

  assert.equal(hoverFraction({ minutes: 30 }, axis), 0.5);
  assert.equal(hoverFraction({ minutes: 0 }, axis), 0);
  assert.equal(hoverFraction({ minutes: 1.6 }, axis), 1.6 / 60);

  // Min time is not always 0: the fraction is of the window drawn.
  assert.equal(hoverFraction({ minutes: 30 }, { ...axis, minMinutes: 20, maxMinutes: 40 }), 0.5);

  // A minute off the end is a storyboard that has drifted: clamped, not
  // off-screen.
  assert.equal(hoverFraction({ minutes: 600 }, axis), 1);
  assert.equal(hoverFraction({ minutes: -5 }, axis), 0);

  // The coarse form, for a scene that says "rest the pointer on a curve".
  assert.equal(hoverFraction({ at: 'middle' }, axis), 0.5);
  assert.ok(hoverFraction({ at: 'start' }, axis) > 0, 'held inside the panel');
  assert.ok(hoverFraction({ at: 'end' }, axis) < 1, 'held inside the panel');

  // Naming neither is the caller's mistake, and must not quietly become
  // minute 0 -- the left-hand edge, where no scene ever meant to point.
  assert.equal(hoverFraction({}, axis), null);
  assert.equal(hoverFraction({ at: 'somewhere' }, axis), null);
  assert.equal(hoverFraction({ minutes: 30 }, { ...axis, maxMinutes: 0 }), null);
});

// --- finding the panels by their axis lines ---------------------------------

// R/app_run.R:33 gives every panel a black axis.line of linewidth 1 on a white
// panel.background, so a panel is bounded by two black lines as long as itself.
// These fixtures are what scanPlot() returns: the longest CONTINUOUS black run
// in each row and each column.
function lines(key, length, spans) {
  return Array.from({ length }, (_, i) => {
    const span = spans[i];
    return span
      ? { [key]: i, run: span[1] - span[0] + 1, from: span[0], to: span[1] }
      : { [key]: i, run: 0, from: -1, to: -2 };
  });
}

function scanOf(panels) {
  const rowSpans = {};
  const colRuns = [];
  for (const p of panels) {
    // The horizontal axis line, two rows thick, as a sub-pixel line renders.
    for (let y = p.bottom - 1; y <= p.bottom; y++) rowSpans[y] = [p.left, p.right];
    // The vertical one. Stacked panels put one run EACH in the same columns,
    // which is the case that "longest run per column" could not describe.
    for (let x = p.left; x <= p.left + 1; x++) {
      colRuns.push({ x, from: p.top, to: p.bottom, run: p.bottom - p.top + 1 });
    }
  }
  // A dashed threshold line: black, horizontal, and nowhere near long enough.
  rowSpans[Math.round((panels[0].top + panels[0].bottom) / 2)] = [120, 131];
  return {
    container: { width: 464, height: 408 },
    imageBox: { left: 0, top: 79, width: 464, height: 250 },
    image: { cssWidth: 464, cssHeight: 250, naturalWidth: 696, naturalHeight: 375 },
    ink: { left: 17, top: 16, right: 679, bottom: 358 },
    rows: lines('y', 375, rowSpans),
    cols: lines('x', 696, {}),
    colRuns,
    palette: []
  };
}

test('an axis line two pixels thick is one band, and a dashed line is none', () => {
  const scan = scanOf([{ left: 50, right: 400, top: 20, bottom: 300 }]);
  const bands = axisBands(scan.rows, { key: 'y' });
  assert.equal(bands.length, 1, 'the two rows of one axis line are one band');
  assert.equal(bands[0].first, 299);
  assert.equal(bands[0].last, 300);
  assert.equal(bands[0].from, 50);
  assert.equal(bands[0].to, 400);
});

test('a panel is read off its own two axis lines', () => {
  const found = panelsFromScan(scanOf([{ left: 50, right: 400, top: 20, bottom: 300 }]));
  assert.equal(found.panels.length, 1);
  assert.deepEqual(found.panels[0], {
    top: 20, bottom: 300, left: 50, right: 400, width: 351, height: 281
  });
});

test('stacked panels each take the y axis line that spans them', () => {
  const found = panelsFromScan(scanOf([
    { left: 50, right: 400, top: 20, bottom: 150 },
    { left: 50, right: 400, top: 180, bottom: 300 }
  ]));
  assert.equal(found.panels.length, 2);
  assert.equal(found.panels[0].top, 20);
  assert.equal(found.panels[0].bottom, 150);
  assert.equal(found.panels[1].top, 180);
  assert.equal(found.panels[1].bottom, 300);
});

test('a plot with no axis line is reported, not guessed at', () => {
  const scan = scanOf([{ left: 50, right: 400, top: 20, bottom: 300 }]);
  const blank = { ...scan, rows: lines('y', 375, {}) };
  assert.match(panelsFromScan(blank).error, /no horizontal axis line/);
  const noY = { ...scan, colRuns: [] };
  assert.match(panelsFromScan(noY).error, /no vertical axis line/);
  // A horizontal line with no vertical one beneath its left edge is named, so
  // that a plot this cannot read says which panel it failed on.
  const orphan = { ...scan, colRuns: [{ x: 600, from: 20, to: 300, run: 281 }] };
  assert.match(panelsFromScan(orphan).error, /has no y axis line at x 50/);
});

// --- the camera never cuts a block of text in half --------------------------

// The real numbers, in CSS pixels of the capture viewport: the plot is 464 px
// wide, the legend runs x 359-453, and at the 3.2x cap a frame is 400 px wide
// however small the region asked for.
const LEGEND = { left: 359, right: 453, top: 11, bottom: 200 };
const XAXIS = { left: 78, right: 359, top: 200, bottom: 239 };

test('a frame whose edge lands in the legend is shifted off it', () => {
  // `focus: curves` as measured: 400 px wide, centred on the data area, so its
  // right edge falls at 418 -- inside the legend. This is what filmed
  // "prop...", "Plas...", "Effec...".
  const frame = { left: 18.6, right: 418.6, top: 107, bottom: 332 };
  const { dx } = unsliced(frame, [LEGEND]);
  const right = frame.right + dx;
  assert.ok(right >= LEGEND.right || right <= LEGEND.left,
    `the frame's right edge is still inside the legend at ${right}`);
  // Taking it in whole is the smaller move here (34.7 px against 59.6), so
  // the legend ends up in frame rather than pushed out of it.
  assert.ok(dx > 0 && dx < 40, `expected a small shift right, got ${dx}`);
});

test('the smaller move wins, even when that leaves the block out', () => {
  // An edge only just inside the block: leaving it out is the shorter way.
  const frame = { left: 0, right: 364, top: 11, bottom: 200 };
  const { dx } = unsliced(frame, [LEGEND]);
  assert.equal(frame.right + dx, LEGEND.left, 'pushed out, not taken in');
});

test('a block the frame does not reach is left alone', () => {
  // Vertically clear of the legend: there is nothing to avoid.
  const frame = { left: 18.6, right: 418.6, top: 220, bottom: 445 };
  assert.deepEqual(unsliced(frame, [LEGEND]), { dx: 0, dy: 0 });

  // And a frame that already contains the block whole.
  const whole = { left: 0, right: 464, top: 0, bottom: 300 };
  assert.deepEqual(unsliced(whole, [LEGEND]), { dx: 0, dy: 0 });
});

test('both axes of the frame are resolved, not just the horizontal', () => {
  // An edge through the legend from above halves its first entry, as an edge
  // from the right truncates its words.
  const frame = { left: 18.6, right: 418.6, top: 100, bottom: 325 };
  const { dx, dy } = unsliced(frame, [LEGEND]);
  const right = frame.right + dx, top = frame.top + dy;
  assert.ok(right >= LEGEND.right || right <= LEGEND.left, 'legend whole across');
  assert.ok(top <= LEGEND.top || top >= LEGEND.bottom, 'legend whole down');
});

test('an axis strip is not a block to be avoided', () => {
  // The x axis strip runs the full width of the plot, so a frame tighter than
  // the drawing must cut it: treating it as a block shifted `focus: yaxis`
  // 167 px off the labels it was aimed at. capture.mjs passes the legend only,
  // and this records why -- the rule itself stays general.
  const frame = { left: -155, right: 245, top: -7, bottom: 218 };
  assert.deepEqual(unsliced(frame, [LEGEND]), { dx: 0, dy: 0 },
    'the legend is not in this frame, so nothing moves');
  assert.notEqual(unsliced(frame, [LEGEND, XAXIS]).dx, 0,
    'and with the strip in the list, it would have moved');
});

test('a shift that would leave the subject behind is declined', () => {
  // A 40 px frame inside the legend COULD escape it, by moving 61 px to the
  // left -- off the thing the scene asked to look at, and a worse picture than
  // the slice. Past half the frame's own width the rule leaves it alone.
  const frame = { left: 380, right: 420, top: 11, bottom: 200 };
  assert.deepEqual(unsliced(frame, [LEGEND]), { dx: 0, dy: 0 });
  // Lift the bound and it does find the escape, which is what makes the
  // refusal above a judgement and not an inability.
  assert.equal(unsliced(frame, [LEGEND], { maxShift: 10 }).dx, LEGEND.left - frame.right);
});

test('the camera settles before the pointer arrives', () => {
  // app.js takes the readout down on mouseleave, and a camera move slides the
  // plot out from under a pointer that has not moved: a scene that hovered
  // first had its own readout wiped by its own camera, at every zoom
  // including none.
  const manifest = { scenes: [{ id: 'a', focus: 'full', hover: { panel: 'propofol', at: 'middle' } }] };
  const timeline = buildTimeline(manifest, [], {});
  const order = timeline.steps[0].actions.map(a => a.do);
  assert.deepEqual(order, ['focus', 'hover']);
});

test('a hover names a minute only when the scene did', () => {
  const manifest = {
    scenes: [
      { id: 'named', hover: { panel: 'propofol', at_minutes: '{{tpeak}}' } },
      { id: 'coarse', hover: { panel: 'propofol', at: 'middle' } }
    ]
  };
  const steps = buildTimeline(manifest, [], { tpeak: '1.6' }).steps;
  assert.equal(steps[0].actions[0].minutes, 1.6);
  // Not 0: an empty at_minutes once became Number('') === 0, the axis's left
  // edge, which is a place no scene ever meant to point at.
  assert.equal(steps[1].actions[0].minutes, undefined);
  assert.equal(steps[1].actions[0].at, 'middle');
});

// --- a draft renders at the size it was captured ----------------------------

test('a draft is the capture\'s own size, encoded fast; the real thing is not', () => {
  const manifest = { viewport: { width: 1920, height: 1080, zoom: 1.5 } };

  assert.deepEqual(outputFrame(manifest, {}), { width: 1920, height: 1080 });
  assert.equal(encodePreset({}), 'slow');
  assert.equal(encodeCrf({}), '20');

  // 1920x1080 at zoom 1.5 is captured at 1280x720, so a draft scales nothing.
  const draft = { VIDEO_DRAFT: '1' };
  assert.ok(isDraft(draft));
  assert.deepEqual(outputFrame(manifest, draft), { width: 1280, height: 720 });
  assert.equal(encodePreset(draft), 'veryfast');
  assert.equal(encodeCrf(draft), '26');

  // An explicit setting still wins over the draft's defaults.
  assert.equal(encodePreset({ ...draft, VIDEO_PRESET: 'medium' }), 'medium');
  assert.equal(encodeCrf({ ...draft, VIDEO_CRF: '18' }), '18');

  // H.264 wants even numbers: an awkward zoom must not produce an odd one.
  const odd = outputFrame({ viewport: { width: 1920, height: 1080, zoom: 1.4 } }, draft);
  assert.equal(odd.width % 2, 0);
  assert.equal(odd.height % 2, 0);

  // And the intended-use strip wraps to the frame the draft actually renders,
  // not to 1920: a line fitted to the wider frame would be cut off a draft.
  const wide = stripLines(INTENDED_USE, 1920);
  const narrow = stripLines(INTENDED_USE, 1280);
  assert.ok(narrow.length > wide.length, 'a narrower frame takes more lines');
});

test("Playwright's own ffmpeg is refused for an assembly", () => {
  // It is built --disable-everything with pad, crop and scale: right for
  // turning its own recording into a webm, and unable to mix narration. It
  // used to be PREFERRED over an ffmpeg on the PATH, so a render spent the
  // whole thirteen-minute capture before failing on a missing `adelay`.
  const exe = playwrightFfmpeg();
  if (!exe) return;                       // not installed here; nothing to assert
  assert.equal(ffmpegCanAssemble(exe), false);
});

test('an ffmpeg that is not there cannot assemble', () => {
  assert.equal(ffmpegCanAssemble('no-such-ffmpeg-at-all'), false);
});

// --- what is said and what is written ---------------------------------------

test('a respelling reaches the voice and never the caption', () => {
  const line = 'No. The brain is on its own [schedule|shed-yool].';

  // The caption is the English the episode is written in. Before this
  // existed, the .srt of episode 2 read "shejule" twice: a misspelling on
  // screen bought in exchange for a correct sound.
  assert.equal(writtenText(line), 'No. The brain is on its own schedule.');
  assert.equal(spokenText(line), 'No. The brain is on its own shed-yool.');
  assert.ok(hasSayAs(line));

  // The runtime estimate counts the written English, so a respelling cannot
  // quietly change an episode's length against its ceiling.
  assert.equal(words(line), words('No. The brain is on its own schedule.'));

  // Ordinary narration passes through untouched, which is nearly all of it.
  const plain = 'The blood is merely the delivery van.';
  assert.equal(writtenText(plain), plain);
  assert.equal(spokenText(plain), plain);
  assert.equal(hasSayAs(plain), false);
});

test('the notation survives several words and leaves brackets alone', () => {
  const many = '[schedule|shed-yool] and [laboratory|la-BOR-a-try] both.';
  assert.equal(writtenText(many), 'schedule and laboratory both.');
  assert.equal(spokenText(many), 'shed-yool and la-BOR-a-try both.');

  // A bare bracket is not the notation and must not be eaten.
  const bare = 'See [the help page] for more.';
  assert.equal(writtenText(bare), bare);
  assert.equal(spokenText(bare), bare);
});


// --- the start screen (Shafer, 2026-12-10) -----------------------------------

test('the tick and the Start are two pictures, so they are two scenes', () => {
  const manifest = {
    scenes: [
      { id: 'a', narration: 'one', choose_drug: 'propofol' },
      { id: 'b', narration: 'two', press_start: true }
    ]
  };
  const t = buildTimeline(manifest, [], {});
  assert.deepEqual(t.steps[0].actions, [{ do: 'chooseDrug', drug: 'propofol' }]);
  assert.deepEqual(t.steps[1].actions, [{ do: 'pressStart' }]);
});

test('a scene that does both ticks before it starts', () => {
  const manifest = {
    scenes: [{ id: 'a', narration: 'one', choose_drug: 'propofol', press_start: true }]
  };
  const [tick, start] = buildTimeline(manifest, [], {}).steps[0].actions;
  assert.equal(tick.do, 'chooseDrug');
  assert.equal(start.do, 'pressStart');
});

test('a drug chosen at the start screen is checked against the library', () => {
  const strings = uiStrings({ scenes: [{ id: 'a', choose_drug: 'propofol' }] });
  assert.deepEqual(strings, [{ scene: 'a', kind: 'drug', value: 'propofol' }]);
});

test('a drug name cannot break out of the selector it is put into', () => {
  assert.equal(cssValue('propofol'), 'propofol');
  assert.equal(cssValue('a"] , input[value="b'), 'a\\"] , input[value=\\"b');
});

// --- what the estimate is an estimate OF -------------------------------------

test('a scene that stops to watch is estimated at what it watches', () => {
  // Ten words is well under four seconds; the watch is what the capture holds.
  const scene = { narration: 'one two three four five six seven eight nine ten', watch_seconds: 20 };
  assert.equal(sceneSeconds(scene), 20);
  // ... and the narration wins when it is the longer of the two.
  assert.ok(sceneSeconds({ ...scene, watch_seconds: 1 }) < 6);
});

test('the pause is part of the scene, and of the estimate', () => {
  const words20 = new Array(20).fill('word').join(' ');
  const plain = sceneSeconds({ narration: words20 });
  assert.ok(Math.abs(sceneSeconds({ narration: words20, pause_after: 3 }) - (plain + 3)) < 1e-9);
});

test('the estimate is the sum of the scenes, not of the words', () => {
  const manifest = {
    scenes: [
      { narration: 'a b c', watch_seconds: 30 },
      { narration: new Array(140).fill('word').join(' ') }
    ]
  };
  // 30 s of watching plus one minute of narration.
  assert.ok(Math.abs(estimatedMinutes(manifest) - 1.5) < 0.01);
});

// The defect this test exists for: the JS gate said 130 words a minute and the
// R mirror said 140, each commented as the other's twin, and the stricter of
// the two refused an episode the voice delivers in 13.9 minutes.  They are the
// same contract and must be the same number.
test('the R mirror speaks at the same rate as the estimate', () => {
  const r = readFileSync(join(repoRoot(), 'tests', 'testthat', 'test-video-manifests.R'), 'utf8');
  const hit = r.match(/VIDEO_WORDS_PER_MINUTE\s*<-\s*(\d+)/);
  assert.ok(hit, 'the R suite declares VIDEO_WORDS_PER_MINUTE');
  assert.equal(Number(hit[1]), WORDS_PER_MINUTE);
});


// --- two narrators (Shafer, 2026-12-10) --------------------------------------

const TWO = {
  voices: {
    claude: { speaker: 'Claude Shafer', for: 'Steven L. Shafer', self: true, id: 'VOICE-A' },
    tom: { speaker: 'Claude Henthorn', for: 'Thomas K. Henthorn', approved: true, id: 'VOICE-B' }
  }
};

test('a scene that names nobody is spoken by the first voice declared', () => {
  assert.equal(sceneSpeaker(TWO, { id: 'a' }).key, 'claude');
});

test('a speaker is named by key, by first name, or by the name on screen', () => {
  for (const named of ['tom', 'Tom', 'TOM', 'Thomas K. Henthorn', 'Claude Henthorn', 'Henthorn']) {
    assert.equal(sceneSpeaker(TWO, { speaker: named })?.key, 'tom', named);
  }
});

test('a speaker nobody declared resolves to nobody, rather than to the narrator', () => {
  // The failure that matters: silently falling back would put Tom's words in
  // Claude Shafer's voice, which nobody would notice until it was watched.
  assert.equal(sceneSpeaker(TWO, { speaker: 'Charles' }), null);
});

test('one narrator needs no caption label; two do', () => {
  assert.equal(speakerLabel({ voice: { id: 'x' } }, {}), '');
  assert.equal(speakerLabel(TWO, { speaker: 'tom' }), 'THOMAS');
  assert.equal(speakerLabel(TWO, {}), 'STEVEN');
});

test('an episode with no `voices:` still has one', () => {
  const voices = episodeVoices({ voice: { id: 'x', register: 'y' } });
  assert.deepEqual(Object.keys(voices), ['']);
  assert.equal(voices[''].id, 'x');
});

test('a voice id may come from the environment, and never from another speaker', () => {
  const before = process.env.TEST_VIDEO_VOICE;
  try {
    process.env.TEST_VIDEO_VOICE = 'from-the-environment';
    assert.equal(voiceIdFor({ id: '${TEST_VIDEO_VOICE}' }), 'from-the-environment');
    delete process.env.TEST_VIDEO_VOICE;
    // Unset, for a voice that is not the episode's first: no id, so the build
    // stops rather than speaking one person's lines in another's voice.
    assert.equal(voiceIdFor({ id: '${TEST_VIDEO_VOICE}' }), '');
  } finally {
    if (before === undefined) delete process.env.TEST_VIDEO_VOICE;
    else process.env.TEST_VIDEO_VOICE = before;
  }
});

test('a caption names a speaker as the series names him', () => {
  const voices = {
    claude: { speaker: 'Claude Shafer', for: 'Steven L. Shafer', short: 'Shafer' },
    tom: { speaker: 'Claude Henthorn', for: 'Thomas K. Henthorn', short: 'Henthorn' }
  };
  assert.equal(speakerLabel({ voices }, {}), 'SHAFER');
  assert.equal(speakerLabel({ voices }, { speaker: 'Tom' }), 'HENTHORN');
  // Without `short:` the first word of `for:` is a guess, and for these two
  // it guesses a name the film never says. Kept, but every narrator the
  // series has says what it is called.
  const bare = { claude: { for: 'Steven L. Shafer' }, tom: { for: 'Thomas K. Henthorn' } };
  assert.equal(speakerLabel({ voices: bare }, { speaker: 'Tom' }), 'THOMAS');
});

test('a click goes to something a viewer could actually click', async () => {
  // A stub page, because the rule under test is about visibility and
  // precedence and needs no browser.
  const el = (visible, name) => ({
    visible, name,
    clicked: false,
    async isVisible() { return this.visible; },
    async click() { this.clicked = true; }
  });
  const list = items => ({
    items,
    async count() { return items.length; },
    nth(i) { return items[i]; },
    filter() { return list(items); },
    locator() { return list(items); }
  });

  // The failure of 2026-12-10: "Physiology" is in a hidden tooltip on one of
  // the Graph Options, earlier in the DOM than the sidebar header, and the
  // capture spent thirty seconds trying to click a thing with no box.
  const hidden = el(false, 'tooltip');
  const header = el(true, 'accordion header');
  const page = {
    locator: () => list([]),                 // no accordion match
    getByText: () => list([hidden, header])
  };
  assert.equal(await clickLabel(page, 'Physiology'), 'text');
  assert.equal(hidden.clicked, false, 'clicked a hidden element');
  assert.equal(header.clicked, true);

  // An accordion header wins over text elsewhere on the page, which is what a
  // `click:` scene means by a panel's name.
  const panel = el(true, 'accordion');
  const prose = el(true, 'some paragraph');
  const withPanel = {
    locator: () => list([panel]),
    getByText: () => list([prose])
  };
  assert.equal(await clickLabel(withPanel, 'Physiology'), 'accordion');
  assert.equal(panel.clicked, true);
  assert.equal(prose.clicked, false);

  // Nothing visible says it: stop, and say how many hidden things did, which
  // is the difference between a typo and a thing that is merely collapsed.
  const none = { locator: () => list([]), getByText: () => list([el(false, 'x')]) };
  await assert.rejects(() => clickLabel(none, 'Physiology'), /nothing VISIBLE.*1 hidden element/s);
});

test('a guest signs off twice: the script, then the cut', () => {
  const guest = extra => ({
    voices: {
      claude: { speaker: 'Claude Shafer', for: 'Steven L. Shafer', self: true },
      tom: { speaker: 'Claude Henthorn', for: 'Thomas K. Henthorn', ...extra }
    }
  });
  // Neither.
  assert.match(releaseProblems(guest({}))[0], /has not approved the script or the cut/);
  // The script read and approved, the cut not yet seen -- which is the state
  // an episode is in for most of its life, and the one a single flag could
  // not express.
  assert.match(releaseProblems(guest({ approved: true }))[0], /has not approved the cut$/);
  // Both.
  assert.deepEqual(releaseProblems(guest({ approved: true, film: true })), []);
  // The author of the series signs off on neither: he writes one and cuts
  // the other.
  assert.deepEqual(releaseProblems({ voices: { claude: { for: 'Steven L. Shafer', self: true } } }), []);
  // And the marker follows the gates, not the flag.
  assert.equal(draftMarker(guest({ approved: true })), 'DRAFT - NOT FOR RELEASE');
  assert.equal(draftMarker(guest({ approved: true, film: true })), null);
  // A one-narrator episode, declared the old way, is nobody's draft.
  assert.equal(draftMarker({ voice: {} }), null);
});

test('the film carries the draft marker burnt in, not as a filename', () => {
  const assembleSource = readFileSync(`${repoRoot()}/videos/build/assemble.mjs`, 'utf8');
  // drawtext, in the same filter chain as the intended-use strip: a marker
  // that lives in the file's name comes off with a rename.
  assert.match(assembleSource, /draftMarker\(manifest\)/);
  assert.match(assembleSource, /drawtext=text='\$\{draft\}'/);
});

test('each narrator has one id, in voice.json, keyed by the name a storyboard uses', () => {
  const registry = voiceConfig().voices || {};
  // The two the series has (Shafer, 2026-12-10). A key may only ever answer
  // for itself: that is what makes the registry a registry and not a fallback.
  for (const key of ['claude', 'tom']) {
    assert.ok(registry[key], `voice.json declares no narrator "${key}"`);
    assert.match(String(registry[key].voice), /^[A-Za-z0-9]{16,}$/,
                 `voice.json's ${key} has no voice id`);
    assert.equal(voiceIdFor({ key }), registry[key].voice);
  }
  assert.notEqual(registry.claude.voice, registry.tom.voice);
  // An unnamed variable falls through to the registry; a narrator the registry
  // does not hold still resolves to nothing rather than to somebody else.
  assert.equal(voiceIdFor({ key: 'tom', id: '${VIDEO_TEST_UNSET_VOICE}' }), registry.tom.voice);
  assert.equal(voiceIdFor({ key: 'nobody', id: '${VIDEO_TEST_UNSET_VOICE}' }), '');
  // Written out in the storyboard, it wins over the registry.
  assert.equal(voiceIdFor({ key: 'tom', id: 'written-out' }), 'written-out');
});

test('the draft flag is the only way past the approval gate, and it is asked for by name', () => {
  const build = readFileSync(`${repoRoot()}/videos/build/build.mjs`, 'utf8');
  assert.match(build, /--allow-unapproved/);
  // It is a flag, never a default: nothing may set allowUnapproved true on
  // its own, and the only `true` is the one the argument sets.
  assert.match(build, /allowUnapproved: args\.allowUnapproved === true/);
  const voice = readFileSync(`${repoRoot()}/videos/build/voice.mjs`, 'utf8');
  assert.match(voice, /if \(!options\.allowUnapproved\) \{/);
  // And the gate itself is unchanged: giving somebody a voice is not their
  // approval, so Tom's lines are still refused by an ordinary render.
  assert.ok(approvalProblem({ key: 'tom', for: 'Thomas K. Henthorn', approved: false }));
});

test("a real person's lines are not spoken until they have approved them", () => {
  assert.ok(approvalProblem({ key: 'tom', speaker: 'Claude Henthorn', for: 'Thomas K. Henthorn' }));
  assert.equal(approvalProblem({ for: 'Thomas K. Henthorn', approved: true }), null);
  // The author of the series is not asked to approve himself ...
  assert.equal(approvalProblem({ for: 'Steven L. Shafer', self: true }), null);
  // ... and a voice that speaks for nobody in particular needs no approval.
  assert.equal(approvalProblem({ speaker: 'Narrator' }), null);
});

test('the reading copy finds a voice by every name a person would use for it', () => {
  const voices = {
    claude: { key: 'claude', speaker: 'Claude Shafer', for: 'Steven L. Shafer', short: 'Shafer' },
    tom: { key: 'tom', speaker: 'Claude Henthorn', for: 'Thomas K. Henthorn', short: 'Henthorn' }
  };
  for (const name of ['tom', 'Tom', 'Claude Henthorn', 'Thomas K. Henthorn', 'Henthorn', 'Thomas']) {
    assert.equal(voiceWanted(voices, name)?.key, 'tom', `"${name}" should find Tom`);
  }
  assert.equal(voiceWanted(voices, 'Nobody'), null);
  assert.equal(voiceWanted(voices, null), null);
  // The pronunciation note is for the synthesiser; a reader sees the word.
  assert.equal(spoken('the brain keeps its own [schedule|shed-yool], slower'),
               'the brain keeps its own schedule, slower');
});

test('a voice is matched by key, because episodeVoices() rebuilds its objects', () => {
  // Episode 1 writes `Speaker. Tom` and episode 2 `Speaker. Claude Henthorn`,
  // and both mean one voice.  The first cut of the reading copy compared the
  // voice sceneSpeaker() returned with one found in a list, by identity, and
  // reported that Henthorn speaks 0 words in an episode he narrates -- a
  // silence that reads exactly like an answer.
  const file = resolve(repoRoot(), 'videos/episodes/01-ui-tour.md');
  const m = readStoryboard(file);
  const wanted = voiceWanted(episodeVoices(m), 'Claude Henthorn');
  assert.ok(wanted, 'episode 1 declares a voice for Henthorn');

  // The two calls really do hand back different objects ...
  assert.notStrictEqual(episodeVoices(m).tom, episodeVoices(m).tom);
  // ... so identity is the wrong test and the key is the right one.
  assert.ok(sameVoice(episodeVoices(m).tom, wanted));
  assert.ok(!sameVoice(episodeVoices(m).claude, wanted));
  assert.ok(!sameVoice(null, wanted));

  const his = m.scenes.filter(sc => sameVoice(sceneSpeaker(m, sc), wanted));
  assert.ok(his.length > 0, 'Henthorn speaks in the episode that introduces him');
  assert.ok(his.some(sc => (sc.narration || '').trim().length > 0));
});

test('a promise that wraps is read whole', () => {
  // The checks only ask whether a promise is there, so a blockquote read as
  // its first line alone went unnoticed until it was printed to a reader.
  for (const name of ['01-ui-tour.md', '02-population-pk.md', '03-first-simulation.md']) {
    const m = readStoryboard(resolve(repoRoot(), 'videos/episodes', name));
    assert.ok(m.promise, `${name} has a promise`);
    assert.doesNotMatch(m.promise, /\s$/);
    // A sentence, not a clause: every one of these ends in a full stop.
    assert.match(m.promise, /\.$/, `${name}'s promise is cut short: "${m.promise}"`);
  }
});

test('the reading copy prints a scene number once', () => {
  // `## 1b. choosing-propofol` keeps its letter in the parsed id, because the
  // id is what an audio clip is keyed by and renaming one costs a
  // resynthesis.  The reading copy therefore strips it for display, or the
  // line reads "2. 1b. choosing-propofol".
  assert.equal(sceneLabel('1b. choosing-propofol'), 'choosing-propofol');
  assert.equal(sceneLabel('12. the-panel'), 'the-panel');
  assert.equal(sceneLabel('3) the-plot'), 'the-plot');
  assert.equal(sceneLabel('cold-open'), 'cold-open');
  // Episode 3 is where this bites, so hold the real file to it.
  const m = readStoryboard(resolve(repoRoot(), 'videos/episodes/03-first-simulation.md'));
  assert.ok(m.scenes.some(sc => /^\d/.test(sc.id)), 'an id still carries its number');
  for (const sc of m.scenes) assert.doesNotMatch(sceneLabel(sc.id), /^\d/);
});

test('a single-narrator episode has a voice that is itself', () => {
  // `voice:` at the top level becomes one voice under the key '', and a
  // truthiness test on that key said a voice was not the same voice as
  // itself.
  const m = readStoryboard(resolve(repoRoot(), 'videos/episodes/03-first-simulation.md'));
  const only = episodeVoices(m)[''];
  assert.ok(only, 'episode 3 declares one narrator the old way');
  assert.ok(sameVoice(only, episodeVoices(m)['']));
  assert.ok(m.scenes.every(sc => sameVoice(sceneSpeaker(m, sc), only)));
});

test('the words are American, whatever the mouth is', () => {
  // videos/README.md, "An American script in a British voice": the narrator
  // is British and the vocabulary is not, because the audience is American
  // residents and `anaesthetist` means a nurse to them.  The scripts had
  // drifted -- five `anaesthetic`, four `litre`, two `colour`, a `vaporiser`
  // and a `modelling` that contradicted the NONMEM card on screen beside it.
  const BRITISH = /\b(anaesthe\w*|litres?|millilitres?|centimetres?|colours?|theatres?|vaporiser|licence|modelling|analysed|labelled|normalis\w+|recognis\w+)\b/i;

  // Two stay, and both for the same reason: they match what is on the screen.
  // `judgement` quotes INTENDED_USE, which is burnt into every frame, and
  // `haemoglobin` names the slider the viewer is looking at (the UI spells it
  // so; AGENTS.md leaves existing identifiers alone).
  // A journal's name is its name: the BJA is not renamed for an American
  // audience, and neither is any other proper noun that happens to be
  // spelled the British way.
  const ALLOWED = /British Journal of Anaesthesia|\b(judgement|haemoglobin)\b/gi;

  for (const name of ['01-ui-tour.md', '02-population-pk.md', '03-first-simulation.md']) {
    const m = readStoryboard(resolve(repoRoot(), 'videos/episodes', name));
    for (const sc of m.scenes) {
      for (const text of [sc.narration || '', sc.onScreen || '']) {
        const hit = text.replace(ALLOWED, '').match(BRITISH);
        assert.equal(hit, null,
          `${name}, scene "${sc.id}": "${hit && hit[0]}" is British; the script is American`);
      }
    }
  }
});

test('an episode that resolves no values still renders', () => {
  // Episode 2 is about the papers, so it declares no `values:` -- every number
  // in it is a paper's, not the package's.  R's lapply over nothing returns an
  // unnamed empty list, which jsonlite writes as `[]`, and the build looked
  // only for a line beginning with `{`: the render died at its first stage
  // with "values.R printed no JSON" after the queue had already waited out
  // episode 1.  values.R now names the empty list, and this reads both shapes.
  assert.deepEqual(valuesFromOutput('{}'), {});
  assert.deepEqual(valuesFromOutput('[]'), {});
  assert.deepEqual(valuesFromOutput('  []  \n'), {});
  // pkgload::load_all() writes its own chatter, so the object is picked out.
  assert.deepEqual(valuesFromOutput('Loading stanpumpR\n{"weight":"70"}'), { weight: '70' });
  assert.deepEqual(valuesFromOutput('{"a":"1"}\n{"b":"2"}'), { b: '2' });
  // Nothing usable is still nothing usable, and the caller reports it.
  assert.equal(valuesFromOutput('Error in loadNamespace'), null);
  assert.equal(valuesFromOutput(''), null);
});

test('a value that resolved to nothing is refused', () => {
  assert.deepEqual(unresolvedValues({ weight: '70' }), []);
  assert.deepEqual(unresolvedValues({}), []);
  // `<<...>>` is values.R saying why it could not resolve one.
  assert.equal(unresolvedValues({ tpeak: '<<no such drug>>' }).length, 1);
  assert.equal(unresolvedValues({ a: '', b: null, c: {} }).length, 3);
});

test('a finished film can be written outside the worktree', () => {
  // A worktree is a disposable copy, and videos/out is gitignored, so for a
  // while the only copy of two rendered films was inside one.  VIDEO_OUT
  // moves the finished work to a synced folder; unset, nothing changes.
  outputDir();               // let the .env load happen before we meddle
  const was = process.env.VIDEO_OUT;
  try {
    process.env.VIDEO_OUT = 'D:/somewhere/else';
    assert.equal(outputDir(), 'D:/somewhere/else');
    // Unset, and set to nothing but spaces, both mean "where it always went".
    process.env.VIDEO_OUT = '';
    assert.equal(outputDir(), join(repoRoot(), 'videos', 'out'));
    process.env.VIDEO_OUT = '   ';
    assert.equal(outputDir(), join(repoRoot(), 'videos', 'out'));
  } finally {
    if (was === undefined) delete process.env.VIDEO_OUT;
    else process.env.VIDEO_OUT = was;
  }
});

// A voice is not only its id.  Two renders of the same sentence differ if the
// settings differ or if the voice itself was re-designed, and a cache keyed on
// id-and-text alone serves the first recording for ever -- so a film rendered
// after a voice change comes back part in the new voice (the lines that were
// edited) and part in the old (every line that was not), reporting a cache hit
// and costing nothing, which is exactly what a correct render looks like from
// the outside.  Shafer re-designed the narrator on 2026-12-13 between two
// renders; these are the tests that make that a visible re-synthesis.
test('a changed voice setting changes the cache key', () => {
  const a = cacheKey('the same sentence', 'VOICE', { stability: 0.55 }, 'p');
  const b = cacheKey('the same sentence', 'VOICE', { stability: 0.30 }, 'p');
  assert.notEqual(a, b, 'lowering stability must re-synthesize, not reuse');
});

test('a re-designed voice changes the cache key, id unchanged', () => {
  const was = cacheKey('the same sentence', 'VOICE', { stability: 0.55 }, 'a warm Australian');
  const now = cacheKey('the same sentence', 'VOICE', { stability: 0.55 }, 'an elderly Englishman');
  assert.notEqual(was, now, 'the id is not the voice: the prompt decides the sound');
});

test('settings in a different order are the same cache key', () => {
  // voice.json is hand-edited.  Re-synthesizing a whole series because two
  // lines swapped places would be a bill for no change in sound at all.
  const a = cacheKey('x', 'V', { stability: 0.55, style: 0.1 }, '');
  const b = cacheKey('x', 'V', { style: 0.1, stability: 0.55 }, '');
  assert.equal(a, b);
});

test('a voice with no recorded prompt keys as the empty string', () => {
  assert.equal(cacheKey('x', 'V', { s: 1 }, ''), cacheKey('x', 'V', { s: 1 }, undefined));
});

test('the narrator prompt is recorded, and is the one the cache keys on', () => {
  // The repository must hold the prompt, because ElevenLabs keeps it
  // server-side and a key computed here can only cover what is written down.
  const claude = (voiceConfig().voices || {}).claude;
  assert.ok(claude && claude.voice, 'the narrator is registered');
  assert.ok(claude.prompt && claude.prompt.length > 40,
    'videos/build/voice.json records the prompt the narrator was designed from');
  assert.equal(promptFor(claude.voice), claude.prompt,
    'promptFor() finds it by voice id, which is how cacheKey reaches it');
});

test('the settings that key the cache are the settings that are sent', () => {
  // One reading, used for both.  Two readings drifted apart is the same
  // silent-corruption bug wearing a different hat.
  const s = voiceSettings();
  assert.ok(s && typeof s === 'object');
  const keyed = cacheKey('x', 'V', s, 'p');
  assert.equal(keyed, cacheKey('x', 'V', voiceSettings(), 'p'));
});

// --- the model the series is synthesized with --------------------------------
//
// Eleven v4 (Shafer, 2026-12-13) reads square brackets as audio tags, which is
// how a breath gets into the narration at all, and takes two of the four voice
// settings v2 took.  A setting the model does not take is ignored at best and
// a 422 at worst, and -- worse than either -- it would sit in the cache key
// describing audio nothing can produce.

test('v4 is sent only the settings it takes', () => {
  const register = { stability: 0.55, similarity_boost: 0.75, style: 0.1, use_speaker_boost: true };

  // style is v2 and v3's; use_speaker_boost is eleven_multilingual_v2's alone.
  assert.deepEqual(settingsForModel(register, 'eleven_v4'),
    { stability: 0.55, similarity_boost: 0.75 });
  assert.deepEqual(settingsForModel(register, 'eleven_v4_turbo'),
    { stability: 0.55, similarity_boost: 0.75 });

  // A v4 fine-tuned professional clone keeps clone_strength.
  assert.deepEqual(settingsForModel({ ...register, clone_strength: 0.8 }, 'eleven_v4'),
    { stability: 0.55, similarity_boost: 0.75, clone_strength: 0.8 });
});

test('every other model keeps the whole register', () => {
  const register = { stability: 0.55, similarity_boost: 0.75, style: 0.1, use_speaker_boost: true };

  // Going back to v2 must restore the register §7.2 specifies, which is why
  // voice.json keeps all four whatever the model is.
  assert.deepEqual(settingsForModel(register, 'eleven_multilingual_v2'), register);
  assert.deepEqual(settingsForModel(register, 'eleven_v3'), register);

  // An unknown model is passed through whole, as every model was before v4.
  assert.deepEqual(settingsForModel(register, 'eleven_something_v9'), register);
});

test('a tag model is recognised, because a bare bracket is silent on one', () => {
  // v3 and v4 perform tags; on them an unperformable bracket is DROPPED, so
  // check.mjs refuses one in narration.
  assert.equal(modelTakesTags('eleven_v4'), true);
  assert.equal(modelTakesTags('eleven_v4_turbo'), true);
  assert.equal(modelTakesTags('eleven_v3'), true);

  // These speak what is inside the brackets instead, which is why
  // spokenText() may leave a bare one alone.
  assert.equal(modelTakesTags('eleven_multilingual_v2'), false);
  assert.equal(modelTakesTags('eleven_flash_v2_5'), false);
  assert.equal(modelTakesTags('eleven_turbo_v2_5'), false);
});

test('the repository records the model, and it is the one being sent', () => {
  const cfg = voiceConfig();
  assert.equal(cfg.model, 'eleven_v4');
  assert.equal(voiceModel(), 'eleven_v4');

  // The settings actually sent are the filtered ones, and they are also what
  // keys the cache: one reading of them, so the two cannot disagree.
  assert.deepEqual(voiceSettings(), { stability: 0.55, similarity_boost: 0.75 });
  assert.ok(!('style' in voiceSettings()));
  assert.ok(!('use_speaker_boost' in voiceSettings()));

  // voice.json still carries the whole register for a return to v2.
  assert.equal(cfg.settings.style, 0.1);
  assert.equal(cfg.settings.use_speaker_boost, true);
});

test('the key moves with the settings the model actually takes', () => {
  const id = 'casSekC9D0wPoQKOX3ct';
  const four = { stability: 0.55, similarity_boost: 0.75, style: 0.1, use_speaker_boost: true };

  // Dropping a setting v4 ignores changes no audio, but it MUST change the key
  // against the v2 recording, which was made with it in force.
  assert.notEqual(cacheKey('x', id, four, ''), cacheKey('x', id, settingsForModel(four, 'eleven_v4'), ''));
});

// --- a breath at the turn ----------------------------------------------------
//
// Shafer chose it on 2026-12-13 after hearing five versions of one exchange.
// It is an IN-breath at the head of the INCOMING line: that is what reads as a
// turn rather than as a sigh.

test('the breath goes on the line that opens a turn, and nowhere else', () => {
  assert.equal(breathFor('I am.', { opensTurn: true }), '[inhales] I am.');
  assert.equal(breathFor('I am.', { opensTurn: false }), 'I am.');

  // Default is no breath: a caller that says nothing gets the line untouched.
  assert.equal(breathFor('I am.'), 'I am.');
});

test('no breath on a model that speaks brackets as words', () => {
  // On eleven_multilingual_v2 the tag would be READ ALOUD in the film, which
  // is the whole reason the series moved to v4.
  assert.equal(breathFor('I am.', { opensTurn: true, model: 'eleven_multilingual_v2' }), 'I am.');
  assert.equal(breathFor('I am.', { opensTurn: true, model: 'eleven_flash_v2_5' }), 'I am.');

  // And it IS added on the tag models.
  assert.equal(breathFor('I am.', { opensTurn: true, model: 'eleven_v4' }), '[inhales] I am.');
  assert.equal(breathFor('I am.', { opensTurn: true, model: 'eleven_v3' }), '[inhales] I am.');
});

test('the tag is the inhale, not the documented exhale', () => {
  // [exhales] is what ElevenLabs documents and it measured as 0.85 s of
  // decaying sound before the line -- a sigh.  [inhales] is undocumented and
  // gives a 0.4 s breath, a beat, then speech.  Measured, not assumed.
  assert.equal(TURN_BREATH, '[inhales]');
  assert.ok(!TURN_BREATH.includes('exhale'));
});

test('narrate breathes at each speaker change and not at the first line', async () => {
  const man = {
    episode: 99,
    voices: {
      a: { speaker: 'A', id: 'VOICE_A', approved: true, film: true },
      b: { speaker: 'B', id: 'VOICE_B', approved: true, film: true }
    },
    scenes: [
      { id: 's1', narration: 'One.', speaker: 'A' },
      { id: 's2', narration: 'Two.', speaker: 'A' },
      { id: 's3', narration: 'Three.', speaker: 'B' },
      { id: 's4', narration: 'Four.', speaker: 'A' }
    ]
  };
  const clips = await narrate(man, {}, { dryRun: true });
  const got = clips.map(c => [c.scene, c.opensTurn, c.spoken]);

  // The film's FIRST line opens nothing: there is no turn to take.
  assert.deepEqual(got[0], ['s1', false, 'One.']);
  assert.deepEqual(got[1], ['s2', false, 'Two.']);
  assert.deepEqual(got[2], ['s3', true, '[inhales] Three.']);
  assert.deepEqual(got[3], ['s4', true, '[inhales] Four.']);

  // The CAPTION never shows the tag, and the written form is what it uses.
  assert.equal(clips[2].text, 'Three.');
});
