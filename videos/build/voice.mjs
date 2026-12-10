// Narration, synthesized once and cached.
//
// The cache key is sha256(text + voice + model), so an edit to one sentence
// re-synthesizes one scene and the other twenty-nine cost nothing.  A full
// thirty-episode re-render is otherwise the one genuinely expensive thing in
// this pipeline (docs/video-series.md §5.4).

import { createHash } from 'node:crypto';
import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { interpolate, repoRoot, words, WORDS_PER_MINUTE } from './manifest.mjs';

// The narrator, committed: videos/build/voice.json holds the voice id, which
// is an identifier and not a credential.  The API key is never written down.
export function voiceConfig() {
  try {
    return JSON.parse(readFileSync(join(import.meta.dirname, 'voice.json'), 'utf8'));
  } catch {
    return {};
  }
}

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

// The clip's real length, which is what the timeline is built on.  ffprobe
// where there is one; else ffmpeg itself, which prints the duration while
// refusing to write anything; else the register's estimated rate, which is
// only ever a plan.
export function durationMs(file, text) {
  try {
    const out = execFileSync('ffprobe', [
      '-v', 'error', '-show_entries', 'format=duration',
      '-of', 'default=noprint_wrappers=1:nokey=1', file
    ], { encoding: 'utf8' });
    const seconds = Number(String(out).trim());
    if (Number.isFinite(seconds) && seconds > 0) return Math.round(seconds * 1000);
  } catch {}
  try {
    // ffmpeg writes "Duration: 00:00:12.34, ..." to stderr and exits non-zero
    // with -f null; both are expected.
    let text2 = '';
    try {
      execFileSync(ffmpegPath(), ['-hide_banner', '-i', file, '-f', 'null', '-'],
                   { encoding: 'utf8', stdio: ['ignore', 'pipe', 'pipe'] });
    } catch (e) {
      text2 = String(e.stderr || '');
    }
    const m = text2.match(/Duration:\s*(\d+):(\d+):(\d+(?:\.\d+)?)/);
    if (m) {
      const seconds = Number(m[1]) * 3600 + Number(m[2]) * 60 + Number(m[3]);
      if (seconds > 0) return Math.round(seconds * 1000);
    }
  } catch {}
  return Math.round((words(text) / WORDS_PER_MINUTE) * 60 * 1000);
}

export async function synthesize(text, voiceId, { dryRun = false } = {}) {
  const key = cacheKey(text, voiceId);
  const file = join(cacheDir(), `${key}.mp3`);
  if (existsSync(file) && statSync(file).size > 0) {
    return { file, key, cached: true, durationMs: durationMs(file, text) };
  }
  if (dryRun) {
    return { file, key, cached: false, planned: true, durationMs: durationMs(file, text) };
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
  return { file, key, cached: false, durationMs: durationMs(file, text) };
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
  return clips;
}
