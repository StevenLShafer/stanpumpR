// Assembly: the narration, the capture, the captions and the stamp.
//
// Captions are generated from the manifest, never transcribed, so they cannot
// disagree with what was said — and for this audience they are not optional
// (docs/video-series.md §11).

import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { draftMarker, repoRoot } from './manifest.mjs';
import { ffmpegPath } from './voice.mjs';

export const INTENDED_USE =
  'stanpumpR is an advisory simulator intended to facilitate perioperative ' +
  'patient care, teaching and research. It does not control drug delivery and ' +
  'has not been reviewed or cleared by any regulatory agency. How its ' +
  'predictions apply to a patient is a matter of clinical judgement.';

// The intended-use statement is 260-odd characters and drawtext does not wrap:
// drawn as one line at 16 px it ran about 2,100 px into a 1,920 px frame, so
// the first render of episode 1 carried it clipped at "a matter of clinical
// judg" for twelve minutes. A statement that is cut off is worse than no
// statement, so it is wrapped on word boundaries to fit the frame, and the
// strip is drawn tall enough to hold the lines it actually produced.
//
// The width per character is an approximation of the sans-serif average
// (~0.5 em); erring narrow leaves a margin, which is what we want.
export const STRIP_FONT_SIZE = 16;
export const STRIP_LINE_SPACING = 4;

export function stripLines(text, frameWidth = 1920, fontSize = STRIP_FONT_SIZE) {
  // 0.55 em per character, not the 0.5 em a sans-serif averages, and a margin
  // of twice the inset: the clipped first render measured about 0.49 em, so
  // estimating tightly would put the last line back on the edge it fell off.
  const usable = Math.max(1, frameWidth - 96);
  const perLine = Math.max(16, Math.floor(usable / (fontSize * 0.55)));
  const lines = [];
  let line = '';
  for (const word of String(text).split(/\s+/).filter(Boolean)) {
    if (!line) line = word;
    else if (line.length + 1 + word.length <= perLine) line += ' ' + word;
    else { lines.push(line); line = word; }
  }
  if (line) lines.push(line);
  return lines;
}

export function stripHeight(lineCount, fontSize = STRIP_FONT_SIZE,
                            spacing = STRIP_LINE_SPACING) {
  const text = lineCount * fontSize + Math.max(0, lineCount - 1) * spacing;
  return text + 2 * fontSize;                               // padding above and below
}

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
    // In an episode with two narrators the caption says who is speaking, on
    // the first line of each scene -- the convention a screenplay uses, and
    // the only way a deaf viewer can follow a conversation.  narrate() puts
    // the label on the clip; one narrator sets none and nothing changes.
    let label = clip.label || '';
    for (const sentence of sentences) {
      const share = sentence.split(/\s+/).length / total;
      const ms = Math.max(900, Math.round(step.narrationMs * share));
      cues.push({ start: at, end: at + ms, text: label ? `${label}: ${sentence}` : sentence });
      label = '';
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

// A draft renders at the size the capture was recorded at -- 720p for the
// usual 1920x1080 at zoom 1.5 -- and skips the upscale altogether.
//
// Shafer, 2026-12-10: "the renderings should first be at a lower resolution,
// perhaps 720p ... for debugging videos help turn them around more quickly."
// It is the right size for the job twice over: nothing is scaled, so a draft
// shows exactly the pixels the browser drew and a layout fault cannot hide in
// a resample; and there are 2.25 times fewer of them to encode.
export function isDraft(env = process.env) {
  return env.VIDEO_DRAFT === '1' || env.VIDEO_DRAFT === 'true';
}

// What the finished file measures. The capture's own size is the declared
// frame divided by the browser zoom, which is what capture.mjs records at.
export function outputFrame(manifest, env = process.env) {
  const width = Number(manifest.viewport?.width || 1920);
  const height = Number(manifest.viewport?.height || 1080);
  if (!isDraft(env)) return { width, height };
  const zoom = Number(manifest.viewport?.zoom || 1) || 1;
  // Even numbers: H.264 wants an even width and height for yuv420p.
  const even = n => Math.max(2, Math.round(n / 2) * 2);
  return { width: even(width / zoom), height: even(height / zoom) };
}

// The capture records at the page's own CSS size (capture.mjs says why), so
// the assembly is what reaches the declared frame.
function scaleFilter(manifest, env = process.env) {
  const { width, height } = outputFrame(manifest, env);
  return `scale=${width}:${height}:flags=lanczos,setsar=1,`;
}

// The final render is slow and high quality, which is right for something
// published once and watched many times.  A draft is the opposite: it is
// watched once, to check the choreography, the pace and whether the narration
// lands on the frame it describes, and then thrown away.  On a laptop a
// twelve-minute 1080p encode at preset slow costs more than the capture it is
// checking, so both are settable -- VIDEO_PRESET=veryfast VIDEO_CRF=23 for a
// draft, nothing at all for the real thing.  A bad value is refused here
// rather than by ffmpeg a long way into a render.
const X264_PRESETS = [
  'ultrafast', 'superfast', 'veryfast', 'faster', 'fast',
  'medium', 'slow', 'slower', 'veryslow', 'placebo'
];

export function encodePreset(env = process.env) {
  const asked = env.VIDEO_PRESET;
  if (!asked) return isDraft(env) ? 'veryfast' : 'slow';
  if (!X264_PRESETS.includes(asked)) {
    throw new Error(
      `VIDEO_PRESET=${asked} is not an x264 preset (${X264_PRESETS.join(', ')})`
    );
  }
  return asked;
}

export function encodeCrf(env = process.env) {
  const asked = env.VIDEO_CRF;
  if (asked === undefined || asked === '') return isDraft(env) ? '26' : '20';
  const n = Number(asked);
  if (!Number.isInteger(n) || n < 0 || n > 51) {
    throw new Error(`VIDEO_CRF=${asked} is not an integer from 0 to 51`);
  }
  return String(n);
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
  const draft = draftMarker(manifest);
  const frameWidth = outputFrame(manifest).width;
  const lines = stripLines(INTENDED_USE, frameWidth);
  const strip = lines.join('\n').replace(/[:']/g, '').replace(/,/g, '\\,');
  const band = stripHeight(lines.length);
  const textTop = band - STRIP_FONT_SIZE;   // from the bottom, up to the first line
  const font = fontOption();
  // drawbox takes iw/ih; drawtext does NOT -- its input size is w/h (W/H),
  // and iw/ih make it fail the whole render (Devin, PR #1250).
  ffmpeg([
    '-y', '-i', videoPath, '-i', audio,
    '-filter_complex',
    `[0:v]${scaleFilter(manifest)}drawbox=y=ih-${band}:w=iw:h=${band}:color=black@0.72:t=fill,` +
    `drawtext=text='${strip}':x=24:y=h-${textTop}:fontsize=${STRIP_FONT_SIZE}:` +
    `fontcolor=white@0.92:line_spacing=${STRIP_LINE_SPACING}${font},` +
    `drawtext=text='${stamp}':x=w-220:y=24:fontsize=16:fontcolor=white@0.6${font}` +
    // In the strip's own band, at its right-hand end.
    //
    // The marker is a fact about the FILM, like the statement and the build
    // stamp, so it goes in the space the film has already taken rather than
    // over the program: the statement's longest line stops around 1,470 px
    // and the band is full width, so the right-hand 440 px are free at every
    // frame size and nothing of the app is ever covered.  Two earlier cuts
    // sat it across "stanpumpR v1.1" and then across the Help tab, which
    // this very episode tours.
    //
    // White on Cardinal: on the title card, Cardinal on black was dark red on
    // dark grey and all but unreadable, and a warning nobody can read is not
    // a warning.  `iw` in drawbox and `w` in drawtext, which are not the same
    // variable -- inside drawbox `w` is the BOX, so an (iw-460)/2 written as
    // (w-460)/2 pinned it hard left while the text centred on the frame:
    // white on white, an empty red rectangle.
    (draft
      ? `,drawbox=x=iw-440:y=ih-${band}:w=440:h=${band}:color=0x8C1515@0.95:t=fill,` +
        `drawtext=text='${draft}':x=w-220-text_w/2:y=h-${band - Math.round((band - 24) / 2)}:` +
        `fontsize=24:fontcolor=white${font}`
      : '') +
    '[v]',
    '-map', '[v]', '-map', '1:a',
    // The film is the length the timeline planned, whichever track is shorter:
    // -shortest would cut the picture to the audio (Devin, PR #1250).
    '-t', (timeline.totalMs / 1000).toFixed(3),
    '-c:v', 'libx264', '-preset', encodePreset(), '-crf', encodeCrf(),
    '-pix_fmt', 'yuv420p',
    '-c:a', 'aac', '-b:a', '160k', out
  ]);

  return out;
}
