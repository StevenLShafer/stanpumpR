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
import { readStoryboard } from './storyboard.mjs';

// The narration is not to be rushed (Shafer, 2026-12-09): the register is
// measured, curious and a little bemused, which is slower than ordinary
// speech.  130 words a minute is a documentary narrator's pace with the
// pauses that register needs; 140 was optimistic, and since fifteen minutes
// is a HARD limit the estimate has to err long rather than short.  It is only
// an estimate: once a scene has been synthesized the clip's own duration is
// what counts, everywhere.
//
// MEASURED, 2026-12-10, on all 31 scenes of episode 1 in casSekC9D0wPoQKOX3ct
// at the committed settings: 1,667 words in 677.2 s of narration, 147.7 words
// a minute, per scene from 112 to 168.  So 130 over-estimates a storyboard's
// length by about 13%, and that is kept deliberately -- it is the margin that
// makes the fifteen-minute check safe, and the words-per-minute of a scene is
// not constant anyway: the slowest scene in the episode is the closing card,
// which reads out an email address, one word by count and several seconds
// aloud.  Never tighten this towards the measurement to fit more script in.
export const WORDS_PER_MINUTE = 130;

// Rscript is not on PATH on the maintainer's Windows machine; the grids suite
// takes the same environment variable.
export function rscript() {
  if (process.env.RSCRIPT) return process.env.RSCRIPT;
  const windows = 'C:/Program Files (x86)/R/R-4.6.1/bin/x64/Rscript.exe';
  return existsSync(windows) ? windows : 'Rscript';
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
  const code = `
    x <- yaml::read_yaml(commandArgs(trailingOnly = TRUE)[1])
    cat(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA))
  `;
  let out;
  try {
    out = execFileSync(rscript(), ['-e', code, file], {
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

export function narrationWords(manifest) {
  return (manifest.scenes || []).reduce((n, s) => n + words(s.narration || ''), 0);
}

export function estimatedMinutes(manifest) {
  const spoken = narrationWords(manifest) / WORDS_PER_MINUTE;
  const pauses = (manifest.scenes || [])
    .reduce((n, s) => n + Number(s.pause_after || 0), 0) / 60;
  return spoken + pauses;
}

// The strings a scene asserts exist in the program.  Collected here so the
// checks and the capture driver agree on what a scene is allowed to name.
export function uiStrings(manifest) {
  const out = [];
  for (const scene of manifest.scenes || []) {
    if (scene.click?.label) out.push({ scene: scene.id, kind: 'click', value: scene.click.label });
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
