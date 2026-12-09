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
import assert from 'node:assert/strict';
import { buildTimeline, measuredTimeline, staleNarration } from './capture.mjs';
import { narrationLayout, subtitles } from './assemble.mjs';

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
