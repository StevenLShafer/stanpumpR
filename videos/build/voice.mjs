// Narration, synthesized once and cached.
//
// The cache key is sha256(text + voice + model), so an edit to one sentence
// re-synthesizes one scene and the other twenty-nine cost nothing.  A full
// thirty-episode re-render is otherwise the one genuinely expensive thing in
// this pipeline (docs/video-series.md §5.4).

import { createHash } from 'node:crypto';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { interpolate, repoRoot, words, WORDS_PER_MINUTE } from './manifest.mjs';
import { loadEnvFile } from './env.mjs';
import { mp3DurationMs } from './mp3.mjs';

// The narrator, committed: videos/build/voice.json holds the voice id, which
// is an identifier and not a credential.  The API key is never in the source:
// it comes from the environment (env.mjs).
export function voiceConfig() {
  try {
    return JSON.parse(readFileSync(join(import.meta.dirname, 'voice.json'), 'utf8'));
  } catch {
    return {};
  }
}

// The key has to be in the environment before anything below reads it.  The
// ElevenLabs CLI writes it to a gitignored .env; env.mjs is what loads that
// file, and an exported variable always wins over it (videos/README.md).
loadEnvFile();

const MODEL = process.env.ELEVENLABS_MODEL || voiceConfig().model || 'eleven_multilingual_v2';
const ENDPOINT = 'https://api.elevenlabs.io/v1/text-to-speech';

function cacheDir() {
  const dir = join(repoRoot(), 'videos', 'cache', 'audio');
  mkdirSync(dir, { recursive: true });
  return dir;
}

export function cacheKey(text, voiceId) {
  return createHash('sha256').update(`${MODEL}\u0000${voiceId}\u0000${text}`).digest('hex');
}

// An ffmpeg to measure and mux with.  Playwright bundles one for its video
// recorder, and on a machine whose browser-asset CDN is unreachable that is
// the only one there is -- so look for it before giving up.  VIDEO_FFMPEG
// overrides.
export function ffmpegPath() {
  if (process.env.VIDEO_FFMPEG) return process.env.VIDEO_FFMPEG;
  const cache = join(homedir(), 'AppData', 'Local', 'ms-playwright');
  try {
    for (const dir of readdirSync(cache).filter(n => n.startsWith('ffmpeg-')).sort().reverse()) {
      for (const name of ['ffmpeg-win64.exe', 'ffmpeg-linux', 'ffmpeg-mac']) {
        const exe = join(cache, dir, name);
        if (existsSync(exe)) return exe;
      }
    }
  } catch {}
  return 'ffmpeg';
}

// Can this ffmpeg read an mp3 at all?
//
// Playwright bundles an ffmpeg, and ffmpegPath() will hand it back on a
// machine with no other one.  That build is minimal: it demuxes webm and
// matroska, muxes webm and image2, and carries NO audio decoder, because all
// it exists for is turning Playwright's own recording into a .webm.  It can
// record the silent cut and it cannot measure a clip or assemble an episode.
// So ask before trusting it, and say so rather than quietly going on.
let audioCapable = null;

export function ffmpegHasAudio(exe) {
  if (exe === undefined && audioCapable !== null) return audioCapable;
  const r = spawnSync(exe || ffmpegPath(), ['-hide_banner', '-decoders'], { encoding: 'utf8' });
  const yes = /\bmp3\b/.test(String(r.stdout || '') + String(r.stderr || ''));
  if (exe === undefined) audioCapable = yes;
  return yes;
}

// The clip's real length, which is what the timeline is built on.  ffprobe
// where there is one, else ffmpeg, which prints the duration while refusing to
// write anything.
//
// Both are read with spawnSync: ffmpeg writes the duration to stderr and the
// exit status is no guide, so reading stderr only out of a thrown error (which
// is what this did until 2026-12-10) returned the ESTIMATE for clips that
// measure perfectly well.  That is the worst way for this to fail, because a
// timeline built on the estimate still calls itself measured, and the
// narration then drifts out of the picture with nothing to show why.  Hence
// `measured`: a caller that promises sync has to be able to tell.
export function clipDuration(file, text) {
  if (existsSync(file) && statSync(file).size > 0) {
    // The file says how long it is, and reading it needs nothing installed.
    const own = mp3DurationMs(readFileSync(file));
    if (own !== null && own > 0) return { ms: own, measured: true };

    // Kept for a clip that is not an MP3 this can read.
    const probe = spawnSync('ffprobe', [
      '-v', 'error', '-show_entries', 'format=duration',
      '-of', 'default=noprint_wrappers=1:nokey=1', file
    ], { encoding: 'utf8' });
    const probed = Number(String(probe.stdout || '').trim());
    if (Number.isFinite(probed) && probed > 0) {
      return { ms: Math.round(probed * 1000), measured: true };
    }

    const ff = spawnSync(ffmpegPath(), ['-hide_banner', '-i', file, '-f', 'null', '-'],
                         { encoding: 'utf8' });
    const seconds = parseFfmpegDuration(String(ff.stderr || '') + String(ff.stdout || ''));
    if (seconds !== null) return { ms: Math.round(seconds * 1000), measured: true };
  }
  return {
    ms: Math.round((words(text) / WORDS_PER_MINUTE) * 60 * 1000),
    measured: false
  };
}

// "Duration: 00:00:12.34, start: ..." - the one line wanted out of ffmpeg's
// banner.  Separate so it can be tested without an encoder.
export function parseFfmpegDuration(output) {
  const m = String(output).match(/Duration:\s*(\d+):(\d+):(\d+(?:\.\d+)?)/);
  if (!m) return null;
  const seconds = Number(m[1]) * 3600 + Number(m[2]) * 60 + Number(m[3]);
  return seconds > 0 ? seconds : null;
}

export function durationMs(file, text) {
  return clipDuration(file, text).ms;
}

export async function synthesize(text, voiceId, { dryRun = false } = {}) {
  const key = cacheKey(text, voiceId);
  const file = join(cacheDir(), `${key}.mp3`);
  if (existsSync(file) && statSync(file).size > 0) {
    const d = clipDuration(file, text);
    return { file, key, cached: true, durationMs: d.ms, measured: d.measured };
  }
  if (dryRun) {
    // Planned, not recorded: the estimate is the honest answer here.
    return { file, key, cached: false, planned: true, durationMs: durationMs(file, text), measured: false };
  }

  const apiKey = process.env.ELEVENLABS_API_KEY;
  if (!apiKey) throw new Error('ELEVENLABS_API_KEY is not set');
  if (!voiceId) throw new Error('CLAUDE_SHAFER_VOICE_ID is not set (videos/README.md)');

  const response = await fetch(`${ENDPOINT}/${encodeURIComponent(voiceId)}`, {
    method: 'POST',
    headers: {
      'xi-api-key': apiKey,
      'content-type': 'application/json',
      accept: 'audio/mpeg'
    },
    body: JSON.stringify({
      text,
      model_id: MODEL,
      // The register wants evenness and a little dryness, not performance:
      // high stability, low style exaggeration (docs/video-series.md §7.2).
      voice_settings: voiceConfig().settings ||
        { stability: 0.55, similarity_boost: 0.75, style: 0.1, use_speaker_boost: true }
    })
  });
  if (!response.ok) {
    throw new Error(`ElevenLabs ${response.status}: ${(await response.text()).slice(0, 300)}`);
  }
  writeFileSync(file, Buffer.from(await response.arrayBuffer()));
  const d = clipDuration(file, text);
  return { file, key, cached: false, durationMs: d.ms, measured: d.measured };
}

export async function narrate(manifest, values, options = {}) {
  const voiceId = process.env.CLAUDE_SHAFER_VOICE_ID ||
    (manifest.voice?.id && !String(manifest.voice.id).includes('${') ? manifest.voice.id : '') ||
    voiceConfig().voice || '';
  const clips = [];
  for (const scene of manifest.scenes || []) {
    const text = interpolate(scene.narration || '', values);
    const clip = await synthesize(text, voiceId, options);
    clips.push({ scene: scene.id, text, ...clip });
  }
  // A take whose clips were only estimated cannot carry the sync promise.
  // Say so once, here, rather than letting the timeline claim it measured.
  const guessed = clips.filter(c => c.measured === false && !c.planned);
  if (guessed.length) {
    const why = ffmpegHasAudio()
      ? 'no ffprobe, and ffmpeg did not report a duration'
      : `this ffmpeg has no mp3 decoder (${ffmpegPath()})`;
    console.warn(`  ! ${guessed.length} of ${clips.length} clips were ESTIMATED, not measured: ${why}.`);
    console.warn('    The timeline would be built on the assumed rate. Install a full ffmpeg (videos/README.md).');
  }
  return clips;
}
