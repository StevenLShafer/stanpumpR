// Loading and validating an episode manifest.
//
// The manifest is YAML, and the parser is R's: `yaml` is already a pinned
// dependency (renv.lock) and the build needs Rscript anyway to resolve
// `values:` and to start the app, so there is no JS YAML dependency to install
// or to keep in step.  See videos/README.md.
//
// Rscript is run WITHOUT --vanilla throughout: the project's .Rprofile is what
// activates renv, and without it the package's imports are not on the library
// path (mirai, shiny, httr2).  This cost one debugging round; leave it alone.

import { execFileSync } from 'node:child_process';
import { existsSync, readdirSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import { loadEnvFile } from './env.mjs';
import { readStoryboard } from './storyboard.mjs';

// The narration is not to be rushed (Shafer, 2026-12-09): the register is
// measured, curious and a little bemused, which is slower than ordinary
// speech.  Fifteen minutes is a HARD limit, so the estimate errs long.  It is
// only an estimate: once a scene has been synthesized the clip's own duration
// is what counts, everywhere, and the film's length is the film's length.
//
// MEASURED, 2026-12-10, in casSekC9D0wPoQKOX3ct at the committed settings,
// over both episodes that have been spoken -- 65 scenes, 3,474 words, 1,412.2
// seconds of narration:
//
//   episode 1   1,667 words   677.2 s   147.7 words a minute
//   episode 2   1,807 words   735.0 s   147.5 words a minute
//
// Two independent episodes agreeing to 0.2% is a rate, not a coincidence, so
// this figure is the measurement less a margin, not a guess.  140 leaves 5%.
//
// It was 130 here and 140 in the R mirror, each commented as the other's
// twin, which is a defect however it is resolved: one of the two gates was
// 13% pessimistic and refused an episode the voice delivers in 13.9 minutes.
// The rule that replaces "never tighten this" is sharper and survives being
// inconvenient: NEVER SET IT ABOVE THE MEASURED RATE, and if an episode ever
// estimates within 5% of its ceiling, measure that episode (its clips are
// cached with their durations) rather than argue with this constant.  The
// per-scene rate is not constant anyway -- from 112 to 168 words a minute,
// the slowest being a closing card that reads out an email address, one word
// by count and several seconds aloud.
export const WORDS_PER_MINUTE = 140;

// Rscript is not on PATH on the maintainer's Windows machine; the grids suite
// takes the same environment variable.
export function rscript() {
  if (process.env.RSCRIPT) return process.env.RSCRIPT;
  const windows = 'C:/Program Files (x86)/R/R-4.6.1/bin/x64/Rscript.exe';
  return existsSync(windows) ? windows : 'Rscript';
}

// R code for `Rscript -e`, which must stay ONE line.  On x64 Windows (R 4.5.1
// and 4.6.1 alike) Rscript crashes with an access violation, exit 0xC0000005
// and nothing on stderr, when the -e text begins with a newline, and silently
// runs only the first line when one comes later (`cat(1)\ncat(2)` prints 1).
// Windows on ARM does neither, which is how a template literal indented across
// three lines passed every check on the machine the series was started on and
// failed the first --check on an x64 desktop.  build.test.mjs holds this to one
// line.  Writes the YAML file named as the trailing argument out as JSON.
export const READ_YAML_AS_JSON =
  'x <- yaml::read_yaml(commandArgs(trailingOnly = TRUE)[1]); ' +
  'cat(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA))';

// Where a finished film, its subtitles and a reading copy are written.
//
// `VIDEO_OUT` moves them off the worktree, and it exists because of what a
// worktree IS: a disposable copy that gets archived or cleaned up.  The
// storyboards are in git and a reading copy regenerates in a second, but a
// film costs a quarter of an hour and the credits to synthesize its
// narration, and for a while the only copy of two of them was inside one
// worktree, in a directory git is told to ignore.  Set it in .env, which is
// gitignored and is searched up to the main checkout, so one setting serves
// every worktree.  Unset, nothing changes: videos/out as before.
export function outputDir() {
  loadEnvFile();
  const named = String(process.env.VIDEO_OUT || '').trim();
  return named || join(repoRoot(), 'videos', 'out');
}

export function repoRoot() {
  return join(import.meta.dirname, '..', '..');
}

export function episodeFiles(only) {
  const dir = join(repoRoot(), 'videos', 'episodes');
  const files = readdirSync(dir).filter(f => f.endsWith('.md')).sort();
  if (only === undefined || only === null) return files.map(f => join(dir, f));
  const n = String(only).padStart(2, '0');
  const hit = files.filter(f => f.startsWith(`${n}-`));
  if (!hit.length) throw new Error(`no manifest for episode ${only} in ${dir}`);
  return hit.map(f => join(dir, f));
}

// An episode is a storyboard (videos/build/storyboard.mjs): a Markdown
// document holding the written audio track and the shot list, which is what
// gets maintained and edited.  This reads it; nothing else in the pipeline
// needs to know the format.
export function readManifest(file) {
  if (file.endsWith('.md')) return readStoryboard(file);
  return readYamlManifest(file);
}

// Kept for the frontmatter and for any plain-YAML manifest.
export function readYamlManifest(file) {
  let out;
  try {
    out = execFileSync(rscript(), ['-e', READ_YAML_AS_JSON, file], {
      encoding: 'utf8', maxBuffer: 32 * 1024 * 1024
    });
  } catch (e) {
    const msg = (e.stderr || e.message || '').toString().trim();
    throw new Error(`could not read ${file} with ${rscript()}:\n${msg}`);
  }
  const manifest = JSON.parse(out);
  manifest.__file = file;
  return manifest;
}

export function expandEnv(value) {
  if (typeof value !== 'string') return value;
  return value.replace(/\$\{([A-Z0-9_]+)\}/g, (_, name) => process.env[name] ?? '');
}

// Every {{token}} a scene's narration asks for.
export function tokensIn(text) {
  return [...String(text).matchAll(/\{\{\s*([A-Za-z0-9_]+)\s*\}\}/g)].map(m => m[1]);
}

export function interpolate(text, values) {
  return String(text).replace(/\{\{\s*([A-Za-z0-9_]+)\s*\}\}/g, (whole, name) => {
    if (!(name in values)) throw new Error(`unresolved value {{${name}}}`);
    return values[name];
  });
}

// What is SAID and what is WRITTEN are not always the same word.
//
// The narrator is British, and the only pronunciation control this model
// responds to is the spelling: "shed-yool" is how it says "schedule"
// (Shafer, 2026-12-10, settled by ear against three candidates). But the
// subtitles are generated from the same text, so the respelling went straight
// into the .srt and a viewer with captions on read "shejule" twice in one
// episode -- a misspelling on screen in exchange for a correct sound.
//
// So a narration may carry `[written|spoken]`, and the two readings diverge
// exactly there: the voice is given the spoken form, the caption the written
// one. Everything else -- the word count, the runtime estimate, the checks --
// reads the written form, which is the English the episode is in.
//
//   the brain is on its own [schedule|shed-yool]
//
// Anything without the notation is both, which is nearly every word.
const SAY_AS = /\[([^\[\]|]*)\|([^\[\]|]*)\]/g;

export function writtenText(text) {
  return String(text).replace(SAY_AS, (_, written) => written);
}

export function spokenText(text) {
  return String(text).replace(SAY_AS, (_, written, spoken) => spoken);
}

export function hasSayAs(text) {
  SAY_AS.lastIndex = 0;
  return SAY_AS.test(String(text));
}

export function words(text) {
  return writtenText(text).trim().split(/\s+/).filter(Boolean).length;
}

// --- who is speaking ---------------------------------------------------------
//
// An episode may have more than one narrator (Shafer, 2026-12-10: two voices,
// his and Tom Henthorn's, talking to each other and to the viewer).  Each is
// declared once in `voices:`; a scene names one with `**Speaker.** Tom`, and a
// scene that names nobody is the episode's first-declared voice.
//
// A voice that speaks FOR A REAL PERSON other than the author is the whole
// reason this is a declaration and not a convention.  Putting words into a
// living colleague's mouth, in a voice built to sound like him, is something
// only he can authorise, so the declaration carries `approved:` and the voice
// stage refuses to synthesize an unapproved person's lines (voice.mjs).  The
// gate is cheap and the alternative is not.
export function episodeVoices(manifest) {
  const declared = manifest.voices || {};
  const keys = Object.keys(declared);
  if (!keys.length) {
    // One narrator, declared the old way: `voice:` at the top level.
    return { '': { key: '', ...(manifest.voice || {}) } };
  }
  const out = {};
  for (const key of keys) out[key] = { key, ...(declared[key] || {}) };
  return out;
}

// The speaker a scene is in, resolved against the declarations.  Matching is
// case-insensitive and accepts either the key (`tom`) or the name the viewer
// hears (`Claude Henthorn`), because a storyboard is prose first.
export function sceneSpeaker(manifest, scene) {
  const voices = episodeVoices(manifest);
  const keys = Object.keys(voices);
  const named = String(scene?.speaker || '').trim();
  if (!named) return voices[keys[0]];
  const want = named.toLowerCase();
  for (const key of keys) {
    const v = voices[key];
    if (key.toLowerCase() === want) return v;
    if (String(v.speaker || '').toLowerCase() === want) return v;
    if (String(v.for || '').toLowerCase() === want) return v;
    // "Tom" for "Tom Henthorn", which is how a script refers to a person.
    if (String(v.for || '').toLowerCase().split(/\s+/)[0] === want) return v;
    if (String(v.speaker || '').toLowerCase().split(/\s+/).slice(-1)[0] === want) return v;
  }
  return null;
}

// The short name a caption puts in front of a line, in an episode where more
// than one person speaks.  One narrator needs none.
//
// `short:` is the name the caption uses, and it is a decision rather than
// something to derive: SHAFER and HENTHORN (Shafer, 2026-12-10), the register
// the literature names them in, and the one that still reads correctly when a
// third and fourth person join.  Falling back to the first word of `for:` is
// a guess, and it guessed STEVEN and THOMAS -- names the film never says.
export function speakerLabel(manifest, scene) {
  if (Object.keys(episodeVoices(manifest)).length < 2) return '';
  const voice = sceneSpeaker(manifest, scene);
  const short = String(voice?.short || '').trim();
  if (short) return short.toUpperCase();
  const name = String(voice?.for || voice?.speaker || voice?.key || '').trim();
  return name ? name.split(/\s+/)[0].toUpperCase() : '';
}

// Two gates, because a guest signs off twice (Shafer, 2026-12-10): they read,
// edit and approve the SCRIPT, and then view, edit and approve the FILM.
//
//   approved: true   the words -- what the voice stage will not speak without
//   film: true       the cut -- what the DRAFT marker comes off for
//
// They are separate because approving a script is not approving what the cut
// made of it: the camera, the pacing and the edit all happen afterwards, and
// a guest who is vested enough to be worth asking is vested enough to want to
// see them.  The author of the series signs off on neither (`self: true`): he
// writes the one and cuts the other.
export function releaseProblems(manifest) {
  const out = [];
  for (const voice of Object.values(episodeVoices(manifest))) {
    const person = String(voice.for || '').trim();
    if (!person || voice.self === true) continue;
    const missing = [];
    if (voice.approved !== true) missing.push('the script');
    if (voice.film !== true) missing.push('the cut');
    if (missing.length) out.push(`${person} has not approved ${missing.join(' or ')}`);
  }
  return out;
}

// What a frame says while anybody's sign-off is outstanding.  The film carries
// it burnt in, so a copy that reaches a third person cannot be taken for the
// finished episode -- which is the whole risk of circulating drafts.
export function draftMarker(manifest) {
  return releaseProblems(manifest).length ? 'DRAFT - NOT FOR RELEASE' : null;
}

export function narrationWords(manifest) {
  return (manifest.scenes || []).reduce((n, s) => n + words(s.narration || ''), 0);
}

// A scene is held for its narration and its pause, or for `watch_seconds`,
// whichever is longer -- the same rule the capture applies (buildTimeline()),
// so the estimate is of the film and not of the reading.  Summing narration
// and pauses alone ignored every `watch_seconds`, which would have
// under-estimated an episode that stops to let the picture run.
export function sceneSeconds(scene) {
  const spoken = words(scene.narration || '') / (WORDS_PER_MINUTE / 60);
  const pause = Number(scene.pause_after || 0);
  return Math.max(spoken + pause, Number(scene.watch_seconds || 0));
}

export function estimatedMinutes(manifest) {
  return (manifest.scenes || []).reduce((n, s) => n + sceneSeconds(s), 0) / 60;
}

// The strings a scene asserts exist in the program.  Collected here so the
// checks and the capture driver agree on what a scene is allowed to name.
export function uiStrings(manifest) {
  const out = [];
  for (const scene of manifest.scenes || []) {
    if (scene.click?.label) out.push({ scene: scene.id, kind: 'click', value: scene.click.label });
    // A drug chosen at the start screen is a drug the menu has to offer, and
    // the menu lists only drugs with a Category -- which is what the `drug`
    // kind is checked for.
    if (scene.choose_drug) out.push({ scene: scene.id, kind: 'drug', value: String(scene.choose_drug) });
    const dose = scene.add_dose;
    if (dose?.drug) out.push({ scene: scene.id, kind: 'drug', value: dose.drug });
    if (dose?.units) out.push({ scene: scene.id, kind: 'units', value: dose.units });
    if (scene.field?.label) out.push({ scene: scene.id, kind: 'field', value: scene.field.label });
    for (const key of ['highlight', 'hover', 'open_help']) {
      const drug = scene[key]?.panel || scene[key]?.drug;
      if (drug) out.push({ scene: scene.id, kind: 'drug', value: drug });
    }
    const added = scene.edit_dose_table?.add_row;
    if (added?.drug) out.push({ scene: scene.id, kind: 'drug', value: added.drug });
    if (added?.units) out.push({ scene: scene.id, kind: 'units', value: added.units });
  }
  return out;
}

export function sourceHaystack() {
  const root = repoRoot();
  const files = [];
  for (const dir of [join(root, 'R'), join(root, 'inst', 'www')]) {
    if (!existsSync(dir)) continue;
    for (const f of readdirSync(dir)) {
      if (/\.(R|js)$/i.test(f)) files.push(join(dir, f));
    }
  }
  return files.map(f => readFileSync(f, 'utf8')).join('\n');
}
