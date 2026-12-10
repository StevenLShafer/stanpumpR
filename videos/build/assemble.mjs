// Assembly: the narration, the capture, the captions and the stamp.
//
// Captions are generated from the manifest, never transcribed, so they cannot
// disagree with what was said — and for this audience they are not optional
// (docs/video-series.md §11).

import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { repoRoot } from './manifest.mjs';
import { ffmpegPath } from './voice.mjs';

export const INTENDED_USE =
  'stanpumpR is an advisory simulator intended to facilitate perioperative ' +
  'patient care, teaching and research. It does not control drug delivery and ' +
  'has not been reviewed or cleared by any regulatory agency. How its ' +
  'predictions apply to a patient is a matter of clinical judgement.';

function srtTime(ms) {
  const h = String(Math.floor(ms / 3600000)).padStart(2, '0');
  const m = String(Math.floor(ms / 60000) % 60).padStart(2, '0');
  const s = String(Math.floor(ms / 1000) % 60).padStart(2, '0');
  const f = String(ms % 1000).padStart(3, '0');
  return `${h}:${m}:${s},${f}`;
}

// One cue per sentence, so a phone-sized caption is readable; the cue is
// spread across the scene's clip in proportion to its length in words.
export function subtitles(timeline, clips) {
  const byScene = new Map(clips.map(c => [c.scene, c]));
  const cues = [];
  for (const step of timeline.steps) {
    const clip = byScene.get(step.scene);
    if (!clip) continue;
    const sentences = String(clip.text)
      .split(/(?<=[.!?—])\s+/)
      .map(s => s.trim())
      .filter(Boolean);
    const total = sentences.reduce((n, s) => n + s.split(/\s+/).length, 0) || 1;
    let at = step.atMs;
    for (const sentence of sentences) {
      const share = sentence.split(/\s+/).length / total;
      const ms = Math.max(900, Math.round(step.narrationMs * share));
      cues.push({ start: at, end: at + ms, text: sentence });
      at += ms;
    }
  }
  return cues.map((c, i) =>
    `${i + 1}\n${srtTime(c.start)} --> ${srtTime(c.end)}\n${c.text}\n`
  ).join('\n');
}

export function writeSubtitles(manifest, timeline, clips) {
  const dir = join(repoRoot(), 'videos', 'out');
  mkdirSync(dir, { recursive: true });
  const file = join(dir, `Episode_${String(manifest.episode).padStart(2, '0')}.srt`);
  writeFileSync(file, subtitles(timeline, clips), 'utf8');
  return file;
}

// drawtext needs a font. On Linux and macOS ffmpeg usually finds one through
// fontconfig; many Windows builds have no fontconfig at all and fail with
// "Cannot find a valid font for the relevant character ranges", which would
// stop the first render of every episode. So name a file when we can find one.
function fontArgument() {
  if (process.env.VIDEO_FONT_FILE) return process.env.VIDEO_FONT_FILE;
  const candidates = [
    'C:/Windows/Fonts/segoeui.ttf',
    'C:/Windows/Fonts/arial.ttf',
    '/System/Library/Fonts/Helvetica.ttc',
    '/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf',
    '/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf'
  ];
  return candidates.find(f => existsSync(f)) || null;
}

// ffmpeg takes the path inside a filter expression, where ':' separates
// options and '\' is an escape: C:/Windows/... must be written C\:/Windows/...
function fontOption() {
  const font = fontArgument();
  return font ? `:fontfile='${font.replace(/\\/g, '/').replace(/:/g, '\\:')}'` : '';
}

function ffmpeg(args) {
  try {
    execFileSync(ffmpegPath(), args, { stdio: 'inherit' });
  } catch (e) {
    throw new Error(
      'ffmpeg failed or is not installed. It is an external prerequisite ' +
      `(videos/README.md).\n${e.message}`
    );
  }
}

// The narration track, laid out on the SAME timeline the capture was driven
// on: each clip is delayed to its scene's start, so the pauses between scenes
// are silence of exactly the length buildTimeline() held the frame for.
//
// Concatenating the clips back to back instead (as this did until Devin's
// review of PR #1250) drops every pause from the audio while the capture keeps
// it, so the narration runs progressively ahead of the picture it describes
// and of the captions: two ten-second scenes with two-second pauses give a
// 24-second film and 20 seconds of audio, with the second sentence arriving
// two seconds early.  Never build this track with `concat`.
// Pure, so the arithmetic is testable without an encoder: videos/build/build.test.mjs.
export function narrationLayout(timeline, clips) {
  const byScene = new Map(clips.map(c => [c.scene, c]));
  const steps = timeline.steps.filter(s => byScene.has(s.scene));
  if (!steps.length) throw new Error('no narration clips to assemble');

  const inputs = [];
  const delays = [];
  const labels = [];
  steps.forEach((step, i) => {
    inputs.push('-i', byScene.get(step.scene).file);
    delays.push(`[${i}:a]adelay=${step.atMs}|${step.atMs}[a${i}]`);
    labels.push(`[a${i}]`);
  });
  // normalize=0: the clips do not overlap, so this is a layout, not a mix,
  // and normalizing would quieten every scene by a factor of the scene count.
  const filter = `${delays.join(';')};${labels.join('')}` +
    `amix=inputs=${steps.length}:normalize=0:dropout_transition=0[a]`;

  return { inputs, filter, seconds: (timeline.totalMs / 1000).toFixed(3) };
}

export function narrationTrack(timeline, clips, out) {
  const { inputs, filter, seconds } = narrationLayout(timeline, clips);
  ffmpeg([
    '-y', ...inputs,
    '-filter_complex', filter,
    '-map', '[a]',
    '-t', seconds,
    '-c:a', 'libmp3lame', '-q:a', '2',
    out
  ]);
  return out;
}

// The capture records at the page's own CSS size (capture.mjs says why), so
// the assembly is what reaches the declared frame.
function scaleFilter(manifest) {
  const w = Number(manifest.viewport?.width || 1920);
  const h = Number(manifest.viewport?.height || 1080);
  return `scale=${w}:${h}:flags=lanczos,setsar=1,`;
}

export function assemble(manifest, timeline, clips, videoPath, { commit = 'unknown' } = {}) {
  const dir = join(repoRoot(), 'videos', 'out');
  const cache = join(repoRoot(), 'videos', 'cache');
  mkdirSync(dir, { recursive: true });
  mkdirSync(cache, { recursive: true });
  const nn = String(manifest.episode).padStart(2, '0');
  const out = join(dir, `Episode_${nn}.mp4`);

  const audio = narrationTrack(timeline, clips, join(cache, `narration-${nn}.mp3`));

  const stamp = `stanpumpR ${commit.slice(0, 7)}`;
  const strip = INTENDED_USE.replace(/[:']/g, '').replace(/,/g, '\\,');
  const font = fontOption();
  // drawbox takes iw/ih; drawtext does NOT -- its input size is w/h (W/H),
  // and iw/ih make it fail the whole render (Devin, PR #1250).
  ffmpeg([
    '-y', '-i', videoPath, '-i', audio,
    '-filter_complex',
    `[0:v]${scaleFilter(manifest)}drawbox=y=ih-72:w=iw:h=72:color=black@0.72:t=fill,` +
    `drawtext=text='${strip}':x=24:y=h-62:fontsize=16:fontcolor=white@0.92:line_spacing=4${font},` +
    `drawtext=text='${stamp}':x=w-220:y=24:fontsize=16:fontcolor=white@0.6${font}[v]`,
    '-map', '[v]', '-map', '1:a',
    // The film is the length the timeline planned, whichever track is shorter:
    // -shortest would cut the picture to the audio (Devin, PR #1250).
    '-t', (timeline.totalMs / 1000).toFixed(3),
    '-c:v', 'libx264', '-preset', 'slow', '-crf', '20', '-pix_fmt', 'yuv420p',
    '-c:a', 'aac', '-b:a', '160k', out
  ]);

  return out;
}
