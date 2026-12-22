// Narration, synthesized once and cached.
//
// The cache key is sha256 of everything that decides what the recording
// sounds like -- the model, the voice id, the voice SETTINGS, the voice's
// design PROMPT and the text -- so an edit to one sentence re-synthesizes one
// scene and the other twenty-nine cost nothing.  A full thirty-episode
// re-render is otherwise the one genuinely expensive thing in this pipeline
// (docs/video-series.md §5.4).
//
// The settings and the prompt are in the key because leaving them out is
// silent corruption rather than mere staleness: a voice re-designed under the
// same id, or a stability dialled down, changes every recording the series
// would make from now on, while the cache goes on serving the old voice for
// every line whose TEXT happens not to have changed.  The render succeeds,
// reports a near-total cache hit, and mixes two different voices in one film
// -- the scenes that were edited in the new voice, the rest in the old.  That
// is what nearly happened on 2026-12-13, when Shafer re-designed the narrator
// between two renders.  A key that covers the prompt turns that into an
// ordinary, visible, paid-for re-synthesis.
//
// It follows that voice.json must RECORD the prompt each voice was designed
// from.  ElevenLabs keeps the prompt server-side, so a key computed here can
// only cover a prompt the repository holds; an unrecorded prompt is a voice
// this cache cannot tell from any other.

import { createHash } from 'node:crypto';
import { spawnSync } from 'node:child_process';
import { existsSync, mkdirSync, readdirSync, readFileSync, statSync, writeFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import {
  episodeVoices, interpolate, repoRoot, sceneSpeaker, speakerLabel, spokenText, words,
  WORDS_PER_MINUTE, writtenText
} from './manifest.mjs';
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

// The register wants evenness and a little dryness, not performance: high
// stability, low style exaggeration (docs/video-series.md §7.2).  Two of these
// are v2's alone; see settingsForModel().
export const DEFAULT_VOICE_SETTINGS = Object.freeze({
  stability: 0.55, similarity_boost: 0.75, style: 0.1, use_speaker_boost: true
});

// Eleven v4 takes `stability` and `similarity_boost` only: `style` and `speed`
// are the v2 and v3 models', and `use_speaker_boost` exists on
// eleven_multilingual_v2 alone.  A setting the model does not take is ignored
// at best and a 422 at worst, so voice.json keeps the whole register -- it is
// the record of what the series sounds like, and going back to v2 must not
// lose it -- and the unsupported ones are dropped HERE, at the one reading of
// them, so the cache key and the request still describe the same audio.
//
// Only the v4 family is filtered.  An unknown model is passed through whole,
// which is what every model did before v4 arrived.
const V4_SETTINGS = ['stability', 'similarity_boost', 'clone_strength'];

export function settingsForModel(settings, model = MODEL) {
  if (!/^eleven_v4($|_)/.test(String(model))) return settings;
  const out = {};
  for (const key of V4_SETTINGS) {
    if (settings[key] !== undefined) out[key] = settings[key];
  }
  return out;
}

// Whether the model reads square brackets as audio tags (v3 and v4) rather
// than speaking what is inside them (v2, Flash, Turbo).  check.mjs refuses a
// bare bracket while this is true: on a tag model an unperformable tag is
// silently DROPPED, so the narration would go missing from the film with no
// error anywhere -- the same failure the build refuses elsewhere.
export function modelTakesTags(model = MODEL) {
  return /^eleven_v[34]($|_)/.test(String(model));
}

export function voiceModel() {
  return MODEL;
}

// A breath at a speaker change (Shafer, 2026-12-13, having heard it).  It is
// an IN-breath, and it belongs to the person about to speak rather than the
// one who has just stopped: that is what makes it read as a turn rather than
// as a sigh, and it is why the tag goes at the HEAD of the incoming line.
//
// `[inhales]` is not in ElevenLabs' documented vocabulary and `[exhales]` is,
// but tags are free-form and the two measure quite differently on this voice:
// [inhales] gives 0.4 s at -22 to -28 dB, a clean 0.1 s beat, then speech,
// while [exhales] gives 0.85 s of decaying sound before the line -- a sigh,
// which delays the answer and reads as weariness.  Do not "correct" this to
// the documented tag without listening to both again.
//
// It is added to the SPOKEN text only, never the written: the caption must not
// say [inhales], the runtime estimate must not count it as a word, and
// --check must go on refusing a bracket somebody types into the narration
// itself.  On a model that speaks brackets as words it is not added at all,
// because there it would be read aloud.
export const TURN_BREATH = '[inhales]';

export function breathFor(spoken, { opensTurn = false, model = MODEL } = {}) {
  if (!opensTurn || !modelTakesTags(model)) return spoken;
  return `${TURN_BREATH} ${spoken}`;
}

// One reading of the settings, used BOTH to key the cache and to make the
// request, so the two can never describe different audio.
export function voiceSettings() {
  return settingsForModel(voiceConfig().settings || DEFAULT_VOICE_SETTINGS);
}

// Canonical and order-independent: voice.json is hand-edited, and a key that
// moved when two settings swapped lines would re-synthesize the whole series
// for a change that alters no sound at all.
function fingerprint(settings, prompt) {
  const s = settings || DEFAULT_VOICE_SETTINGS;
  const pairs = Object.keys(s).sort().map(k => `${k}=${String(s[k])}`).join(',');
  return `${pairs}\u0000${String(prompt || '')}`;
}

// `prompt` is the voice's design prompt as voice.json records it; a voice
// with none contributes the empty string, which is honest (the repository
// cannot tell that voice apart) rather than wrong.
export function cacheKey(text, voiceId, settings, prompt) {
  return createHash('sha256')
    .update(`${MODEL}\u0000${voiceId}\u0000${fingerprint(settings ?? voiceSettings(), prompt ?? promptFor(voiceId))}\u0000${text}`)
    .digest('hex');
}

// The prompt recorded for a voice id, from either the `voices` registry or
// the single-narrator fields at the top level of voice.json.
export function promptFor(voiceId) {
  const cfg = voiceConfig();
  for (const v of Object.values(cfg.voices || {})) {
    if (v && v.voice === voiceId) return v.prompt || '';
  }
  return cfg.voice === voiceId ? (cfg.prompt || '') : '';
}

// An ffmpeg to measure and mux with.  Playwright bundles one for its video
// recorder, and on a machine whose browser-asset CDN is unreachable that is
// the only one there is -- so look for it before giving up.  VIDEO_FFMPEG
// overrides.
// Playwright's bundled ffmpeg is the LAST resort, not the first.
//
// It used to be the first, and an ffmpeg installed on the PATH was therefore
// ignored: a whole render went to the capture, took thirteen minutes of
// real-time playback, and only then failed in the assembly, because
// Playwright builds its copy `--disable-everything` with pad, crop and scale
// and no audio of any kind. It is exactly right for turning its own recording
// into a webm and cannot assemble an episode.
export function playwrightFfmpeg() {
  const cache = join(homedir(), 'AppData', 'Local', 'ms-playwright');
  try {
    for (const dir of readdirSync(cache).filter(n => n.startsWith('ffmpeg-')).sort().reverse()) {
      for (const name of ['ffmpeg-win64.exe', 'ffmpeg-linux', 'ffmpeg-mac']) {
        const exe = join(cache, dir, name);
        if (existsSync(exe)) return exe;
      }
    }
  } catch {}
  return null;
}

export function ffmpegPath() {
  if (process.env.VIDEO_FFMPEG) return process.env.VIDEO_FFMPEG;
  // A real one on the PATH, if it is there and can do the work.
  if (ffmpegCanAssemble('ffmpeg')) return 'ffmpeg';
  return playwrightFfmpeg() || 'ffmpeg';
}

// Everything the assembly actually asks of ffmpeg, asked of it up front.
//
// `ffmpegHasAudio()` below tests for an mp3 decoder, which was not enough:
// the build that failed got as far as parsing the filter graph and fell over
// on `adelay`, a filter it does not carry. So check the filters the narration
// mix is built from, and the encoders the file is written with, not just the
// ability to read a clip.
const assembleCache = new Map();

export function ffmpegCanAssemble(exe) {
  const key = String(exe);
  if (assembleCache.has(key)) return assembleCache.get(key);
  const ask = args => {
    const r = spawnSync(exe, ['-hide_banner', ...args], { encoding: 'utf8' });
    if (r.error) return '';
    return String(r.stdout || '') + String(r.stderr || '');
  };
  const filters = ask(['-filters']);
  const decoders = ask(['-decoders']);
  const encoders = ask(['-encoders']);
  const ok = Boolean(filters) &&
    /\badelay\b/.test(filters) && /\bamix\b/.test(filters) &&
    /\bdrawtext\b/.test(filters) && /\bscale\b/.test(filters) &&
    /\bmp3\b/.test(decoders) &&
    /\blibx264\b/.test(encoders) && /\b(aac|libmp3lame)\b/.test(encoders);
  assembleCache.set(key, ok);
  return ok;
}

// What to tell somebody whose ffmpeg cannot do it.
export function ffmpegAdvice(exe) {
  const playwright = playwrightFfmpeg();
  const isPlaywright = playwright && String(exe) === playwright;
  return [
    `ffmpeg at ${exe} cannot assemble an episode.`,
    isPlaywright
      ? "That is Playwright's own build, which carries no audio and almost no filters."
      : 'It is missing the audio filters or encoders the assembly needs.',
    'Install a full ffmpeg (videos/README.md) and put it on the PATH, or point',
    'VIDEO_FFMPEG at one.'
  ].join('\n  ');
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
      voice_settings: voiceSettings()
    })
  });
  if (!response.ok) {
    throw new Error(`ElevenLabs ${response.status}: ${(await response.text()).slice(0, 300)}`);
  }
  writeFileSync(file, Buffer.from(await response.arrayBuffer()));
  const d = clipDuration(file, text);
  return { file, key, cached: false, durationMs: d.ms, measured: d.measured };
}

// The voice a declaration resolves to, in this order: an id written out in
// the storyboard; an environment variable it names (`${TOM_HENTHORN_VOICE_ID}`),
// which is how a voice that is not made yet stays out of the source without
// becoming a silent default; this narrator's entry in voice.json, keyed by the
// same key the storyboard uses, so thirty episodes need not retype it; and for
// the episode's FIRST voice only, the series narrator.
//
// There is deliberately NO fallback from one speaker to ANOTHER: a Tom line
// spoken in Claude Shafer's voice is a worse failure than a build that stops,
// because it is one nobody would notice until the film was watched.  Looking a
// key up under its own name is a registry, not a fallback -- `voices.tom` can
// only ever answer for tom.
export function voiceIdFor(voice, { primary = false } = {}) {
  const named = String(voice?.id || '').trim();
  const fromEnv = named.match(/^\$\{([A-Z0-9_]+)\}$/);
  if (fromEnv) {
    const value = process.env[fromEnv[1]];
    if (value) return value.trim();
  } else if (named) {
    return named;
  }
  const key = String(voice?.key || '').trim();
  const registered = key ? (voiceConfig().voices || {})[key] : null;
  if (registered && registered.voice) return String(registered.voice).trim();
  if (primary && process.env.CLAUDE_SHAFER_VOICE_ID) return process.env.CLAUDE_SHAFER_VOICE_ID.trim();
  if (primary) return voiceConfig().voice || '';
  return '';
}

// A voice that speaks for a real person, in that person's name, may not be
// synthesized until that person has approved the words.  `approved: true` in
// the declaration is the record of it, and the episode's own author is not
// asked to approve himself (`for:` matching the series' author).
export function approvalProblem(voice) {
  const person = String(voice?.for || '').trim();
  if (!person) return null;
  if (voice.approved === true) return null;
  if (voice.self === true) return null;
  return `${voice.speaker || voice.key} speaks for ${person}, whose lines are not marked ` +
         'approved: no line attributed to a real person is spoken until they have read it ' +
         '(set `approved: true` in `voices:` once they have)';
}

export async function narrate(manifest, values, options = {}) {
  const voices = episodeVoices(manifest);
  const first = Object.keys(voices)[0];
  const ids = new Map();
  for (const [key, voice] of Object.entries(voices)) {
    ids.set(key, voiceIdFor(voice, { primary: key === first }));
  }
  const clips = [];
  const warned = new Set();
  let previous = null;
  for (const scene of manifest.scenes || []) {
    const voice = sceneSpeaker(manifest, scene);
    if (!voice) {
      throw new Error(
        `scene "${scene.id}" is spoken by "${scene.speaker}", who is not declared in \`voices:\``
      );
    }
    const voiceId = ids.get(voice.key);
    if (!voiceId) {
      throw new Error(
        `scene "${scene.id}" is spoken by ${voice.speaker || voice.key}, whose voice id is not set ` +
        `(\`voices.${voice.key}.id\` is "${voice.id || ''}")`
      );
    }
    // Nobody's words are spoken in their own name until they have read them.
    // --allow-unapproved is the one way past it, and it says whose leave is
    // missing, once per speaker, so a draft cannot be mistaken for the film.
    const refused = approvalProblem(voice);
    if (refused && !options.dryRun) {
      if (!options.allowUnapproved) {
        throw new Error(
          `scene "${scene.id}": ${refused}.\n  ` +
          'To record a private draft for them to read, add --allow-unapproved.'
        );
      }
      if (!warned.has(voice.key)) {
        warned.add(voice.key);
        console.warn(`  ! UNAPPROVED: ${refused}.`);
        console.warn('    Recorded as a private draft for them to read. Do not publish it.');
      }
    }
    // `text` is what the caption shows; `spoken` is what the voice is given,
    // and they differ only where a scene writes [written|spoken]. The audio
    // cache is keyed on the SPOKEN form, which is what the recording depends
    // on: changing only the caption must not cost a new clip.
    const written = writtenText(interpolate(scene.narration || '', values));
    const opensTurn = previous !== null && voice.key !== previous;
    const spoken = breathFor(
      spokenText(interpolate(scene.narration || '', values)),
      { opensTurn }
    );
    previous = voice.key;
    const clip = await synthesize(spoken, voiceId, options);
    clips.push({
      scene: scene.id, text: written, spoken, opensTurn,
      speaker: voice.key, label: speakerLabel(manifest, scene), ...clip
    });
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
