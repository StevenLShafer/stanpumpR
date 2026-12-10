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
import { buildTimeline, measuredTimeline, staleNarration } from './capture.mjs';
import {
  encodeCrf, encodePreset, narrationLayout, stripHeight, stripLines, subtitles,
  INTENDED_USE
} from './assemble.mjs';
import { envFilePath, loadEnvFile, parseEnvFile } from './env.mjs';
import { frameHeader, id3Size, mp3DurationMs } from './mp3.mjs';
import { parseFfmpegDuration } from './voice.mjs';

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
