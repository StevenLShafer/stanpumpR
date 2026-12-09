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
import { buildTimeline } from './capture.mjs';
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
