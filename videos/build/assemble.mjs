// Assembly: the narration, the capture, the captions and the stamp.
//
// Captions are generated from the manifest, never transcribed, so they cannot
// disagree with what was said — and for this audience they are not optional
// (docs/video-series.md §11).

import { execFileSync } from 'node:child_process';
import { mkdirSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { repoRoot } from './manifest.mjs';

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

function ffmpeg(args) {
  try {
    execFileSync('ffmpeg', args, { stdio: 'inherit' });
  } catch (e) {
    throw new Error(
      'ffmpeg failed or is not installed. It is an external prerequisite ' +
      `(videos/README.md).\n${e.message}`
    );
  }
}

export function assemble(manifest, timeline, clips, videoPath, { commit = 'unknown' } = {}) {
  const dir = join(repoRoot(), 'videos', 'out');
  const cache = join(repoRoot(), 'videos', 'cache');
  mkdirSync(dir, { recursive: true });
  const nn = String(manifest.episode).padStart(2, '0');
  const out = join(dir, `Episode_${nn}.mp4`);

  const list = join(cache, `audio-${nn}.txt`);
  writeFileSync(list, clips.map(c => `file '${c.file.replace(/'/g, "'\\''")}'`).join('\n'), 'utf8');
  const audio = join(cache, `narration-${nn}.mp3`);
  ffmpeg(['-y', '-f', 'concat', '-safe', '0', '-i', list, '-c', 'copy', audio]);

  const stamp = `stanpumpR ${commit.slice(0, 7)}`;
  const strip = INTENDED_USE.replace(/[:']/g, '').replace(/,/g, '\\,');
  ffmpeg([
    '-y', '-i', videoPath, '-i', audio,
    '-filter_complex',
    `[0:v]drawbox=y=ih-72:w=iw:h=72:color=black@0.72:t=fill,` +
    `drawtext=text='${strip}':x=24:y=ih-62:fontsize=16:fontcolor=white@0.92:line_spacing=4,` +
    `drawtext=text='${stamp}':x=iw-220:y=24:fontsize=16:fontcolor=white@0.6[v]`,
    '-map', '[v]', '-map', '1:a',
    '-c:v', 'libx264', '-preset', 'slow', '-crf', '20', '-pix_fmt', 'yuv420p',
    '-c:a', 'aac', '-b:a', '160k', '-shortest', out
  ]);

  return out;
}
