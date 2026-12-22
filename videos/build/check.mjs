// The checks that keep the series true to the program (docs/video-series.md
// §5.4).  They run without a browser, a voice key or ffmpeg, and they are
// mirrored in R (tests/testthat/test-video-manifests.R) so that the ordinary
// suite goes red when the program moves under an episode.

import { existsSync, readFileSync } from 'node:fs';
import { join } from 'node:path';
import {
  episodeVoices, estimatedMinutes, narrationWords, readManifest, repoRoot,
  sceneSpeaker, sourceHaystack, spokenText, tokensIn, uiStrings, words, WORDS_PER_MINUTE
} from './manifest.mjs';
import { approvalProblem, modelTakesTags, voiceModel } from './voice.mjs';
import { COMPOSITIONS, geometryFor, panelsWanted } from './capture.mjs';

const VALUE_SOURCES = ['drug', 'library', 'dose', 'scenario', 'engine'];

// Every video opens with a conflict-of-interest disclosure and closes with
// thanks and an address for comments (Shafer, 2026-12-09).  He has no
// conflicts; the disclosure says so, rather than being left out.
const COI_PATTERN = /conflicts? of interest/i;
const THANKS_PATTERN = /thank you/i;
const CONTACT_ADDRESS = 'steven.shafer@stanford.edu';
const SCENARIO_FIELDS = ['weight', 'height', 'age', 'sex', 'creatinine', 'albumin', 'ast'];

// Digit-bearing names a clinician reads as a word, not as a quantity.
const DIGIT_WORDS = [
  'CYP2D6', 'CYP2C19', 'CYP2C9', 'CYP2B6', 'CYP4F2', 'VKORC1',
  'SpO2', 'PaO2', 'PaCO2', 'FiO2', 'EtO2', 'CO2', 'O2', 'N2O',
  'k-e-zero', 'V1', 'V2', 'V3', '1:1', '1:1.5', '1:2', '1:3', '1:4'
];

// Narration that makes another episode a prerequisite.  Cross-references are
// invitations; every episode is somebody's first (§1).
const PREREQUISITE_PHRASES = [
  'as we saw', 'as we discussed', 'in the previous episode', 'in the last episode',
  'if you watched', 'earlier in this series', 'as you will remember from',
  'in episode'
];

function scenarioIds() {
  const file = join(repoRoot(), 'R', 'help-scenarios.R');
  const src = readFileSync(file, 'utf8');
  return new Set([...src.matchAll(/helpScenario\(\s*\n?\s*"([^"]+)"/g)].map(m => m[1]));
}

function drugLibrary() {
  const file = join(repoRoot(), 'inst', 'extdata', 'drugDefaults_global.csv');
  const lines = readFileSync(file, 'utf8').split(/\r?\n/).filter(Boolean);
  const head = splitCsv(lines[0]).map(h => h.replace(/^﻿/, ''));
  const rows = lines.slice(1).map(line => {
    const cells = splitCsv(line);
    return Object.fromEntries(head.map((h, i) => [h, cells[i] ?? '']));
  });
  return new Map(rows.filter(r => r.Drug).map(r => [r.Drug, r]));
}

function splitCsv(line) {
  const out = [];
  let cur = '', quoted = false;
  for (const ch of line) {
    if (ch === '"') { quoted = !quoted; continue; }
    if (ch === ',' && !quoted) { out.push(cur); cur = ''; continue; }
    cur += ch;
  }
  out.push(cur);
  return out;
}

export function checkManifest(manifest, context) {
  const errors = [], warnings = [];
  const file = manifest.__file;
  const where = m => `${file.split(/[\\/]/).pop()}: ${m}`;

  const scenes = manifest.scenes || [];
  if (!scenes.length) errors.push(where('no scenes'));

  // --- the episode's own shape -------------------------------------------
  for (const key of ['episode', 'slug', 'title', 'track']) {
    if (manifest[key] === undefined) errors.push(where(`missing \`${key}:\``));
  }

  const ids = new Set();
  for (const scene of scenes) {
    if (!scene.id) { errors.push(where('a scene has no id')); continue; }
    if (ids.has(scene.id)) errors.push(where(`two scenes share the id "${scene.id}"`));
    ids.add(scene.id);
    if (!scene.narration) errors.push(where(`scene "${scene.id}" has no narration`));

    // A cutaway names a page under videos/diagrams/. Catch a misspelt one
    // here, where it costs nothing, rather than part way through a render.
    if (scene.diagram) {
      const name = String(scene.diagram.show ?? scene.diagram).trim();
      if (!/^[a-z0-9][a-z0-9-]*$/.test(name)) {
        errors.push(where(`scene "${scene.id}" names the diagram "${name}", which is not a diagram name`));
      } else if (!existsSync(join(repoRoot(), 'videos', 'diagrams', `${name}.html`))) {
        errors.push(where(`scene "${scene.id}" names the diagram "${name}", and videos/diagrams/${name}.html does not exist`));
      }
      const stage = Number(scene.diagram.stage ?? 0);
      if (!Number.isInteger(stage) || stage < 0) {
        errors.push(where(`scene "${scene.id}" asks the diagram for stage "${scene.diagram.stage}", which is not a beat`));
      }
    }
    if (words(scene.narration || '') > 190) {
      warnings.push(where(`scene "${scene.id}" is ${words(scene.narration)} words; split it (§3.3: short sentences)`));
    }

    // On a tag model (v3, v4) a square bracket is an audio tag, and one the
    // model cannot perform is DROPPED rather than refused -- so a bare bracket
    // would take its words out of the film with no error anywhere.  On v2 the
    // same bracket is spoken, which is why spokenText() leaves it alone.  The
    // [written|spoken] notation is resolved before this and never reaches here.
    if (modelTakesTags()) {
      const bare = spokenText(scene.narration || '').match(/\[[^\]]*\]?|\]/);
      if (bare) {
        errors.push(where(`scene "${scene.id}" narration contains "${bare[0].slice(0, 40)}": on ${voiceModel()} a square bracket is an audio tag and its words are not spoken`));
      }
    }
  }

  // --- the fifteen-minute contract (§1) ----------------------------------
  // Fifteen minutes is a CEILING, not a target (Shafer, 2026-12-09: "Videos
  // can be shorter than 15 minutes, but not longer than 15 minutes").  A short
  // episode is a virtue for this audience, so there is no lower bound and
  // nothing to warn about: an episode is as long as its one idea needs.
  const limit = Number(manifest.runtime_max_minutes || manifest.runtime_target_minutes || 15);
  const estimate = estimatedMinutes(manifest);
  if (estimate > limit) {
    errors.push(where(`runs about ${estimate.toFixed(1)} min against a ${limit} min ceiling (${narrationWords(manifest)} words); split the episode rather than extend it`));
  }

  // --- who speaks (Shafer, 2026-12-10) -----------------------------------
  // An episode with two narrators has to say who they are and, where one of
  // them speaks for a real person, that the person has approved their lines.
  const voices = episodeVoices(manifest);
  const several = Object.keys(manifest.voices || {}).length > 1;
  for (const scene of scenes) {
    if (!scene.speaker) continue;
    if (!manifest.voices) {
      errors.push(where(`scene "${scene.id}" names the speaker "${scene.speaker}" and the episode declares no \`voices:\``));
    } else if (!sceneSpeaker(manifest, scene)) {
      errors.push(where(`scene "${scene.id}" is spoken by "${scene.speaker}", who is not one of ${Object.keys(voices).join(', ')}`));
    }
  }
  for (const voice of Object.values(manifest.voices ? voices : {})) {
    const refused = approvalProblem(voice);
    // A warning and not an error: a storyboard is drafted before it is
    // approved, and --check is what a draft is read with.  The voice stage
    // is where it becomes a refusal, because that is where the words would
    // be put into a real person's mouth.
    if (refused) warnings.push(where(refused));
    if (several && !voice.for && !voice.speaker) {
      warnings.push(where(`\`voices.${voice.key}\` says neither who speaks nor who they speak for`));
    }
  }
  // The second gate: approving a script is not approving the cut made of it.
  // approvalProblem() above has already said who has not read the words, so
  // this says only what it does not -- and the film says it for itself, DRAFT
  // burnt into every frame.
  for (const voice of Object.values(manifest.voices ? voices : {})) {
    const person = String(voice.for || '').trim();
    if (!person || voice.self === true || voice.film === true) continue;
    warnings.push(where(`${person} has not approved the cut: the film carries DRAFT until they have`));
  }

  // --- the documentation it must stay true to (Shafer, 2026-12-09) -------
  // A storyboard cites the help pages it describes, so that a pull request
  // which changes one of those pages is a pull request that has to look at
  // the storyboard too, the way the orientation documents are held to the
  // code.  A page that no longer exists is an episode describing something
  // the program no longer says.
  const documents = manifest.documents || [];
  if (!documents.length) {
    warnings.push(where('cites no `documents:`; an episode should name the help pages it must stay true to'));
  }
  for (const doc of documents) {
    // "page" or "page#segment": each video links to a segment of the help
    // where it can (Shafer, 2026-12-09).  The anchor is checked by the R
    // suite, which has helpPageHeadings() and so the renderer's own slug rule.
    const page = String(doc).split('#')[0];
    if (!existsSync(join(repoRoot(), 'inst', 'app-help', `${page}.md`))) {
      errors.push(where(`cites documentation "${page}", which is not a page in inst/app-help/`));
    }
  }

  // --- the disclosure and the close (Shafer, 2026-12-09) ------------------
  if (scenes.length) {
    const first = scenes[0];
    if (!COI_PATTERN.test(first.narration || '')) {
      errors.push(where(`scene "${first.id}" opens the episode and declares no conflict of interest`));
    }
    const last = scenes[scenes.length - 1];
    const closing = `${last.narration || ''} ${last.onScreen || ''}`;
    if (!THANKS_PATTERN.test(closing)) {
      errors.push(where(`scene "${last.id}" closes the episode without thanking the viewer`));
    }
    if (!closing.includes(CONTACT_ADDRESS)) {
      errors.push(where(`scene "${last.id}" closes the episode without ${CONTACT_ADDRESS} for comments`));
    }
  }

  // The promise: the one sentence the episode exists for (§3.1).
  if (!manifest.promise) {
    warnings.push(where('has no promise line (a `>` blockquote under the title)'));
  }

  // --- the scenario it loads ---------------------------------------------
  if (manifest.scenario) {
    if (!context.scenarios.has(manifest.scenario)) {
      errors.push(where(`scenario "${manifest.scenario}" is not in R/help-scenarios.R`));
    }
  }
  for (const scene of scenes) {
    const open = scene.open;
    if (typeof open === 'string') {
      const hit = open.match(/[?&]scenario=([^&]+)/);
      if (hit && !context.scenarios.has(hit[1])) {
        errors.push(where(`scene "${scene.id}" opens scenario "${hit[1]}", which is not in R/help-scenarios.R`));
      }
    }
  }

  // --- every string a scene names must exist in the program --------------
  for (const { scene, kind, value } of uiStrings(manifest)) {
    if (kind === 'drug') {
      const row = context.drugs.get(value);
      if (!row) {
        errors.push(where(`scene "${scene}" names drug "${value}", which is not in drugDefaults_global.csv`));
      } else if (!row.Category) {
        errors.push(where(`scene "${scene}" doses "${value}", which has no Category and so cannot be entered`));
      }
    } else if (kind === 'units') {
      // The drug of the row being added, not the first drug the scene names:
      // a scene that highlights propofol and adds fentanyl was checking
      // fentanyl's units against propofol's (CodeRabbit, PR #1250).
      const drug = scenes.find(s => s.id === scene)?.add_dose?.drug;
      const row = drug && context.drugs.get(drug);
      if (row && !String(row.Units).split(',').map(s => s.trim()).includes(value)) {
        errors.push(where(`scene "${scene}" gives ${drug} in "${value}", which is not among its Units`));
      }
    } else if (!context.source.includes(value)) {
      errors.push(where(`scene "${scene}" names "${value}", which appears nowhere in R/ or inst/www/`));
    }
  }

  // --- numbers come from the program, never from the narration -----------
  const declared = Object.keys(manifest.values || {});
  const used = new Set();
  for (const scene of scenes) {
    for (const token of tokensIn(scene.narration || '')) {
      used.add(token);
      if (!declared.includes(token)) {
        errors.push(where(`scene "${scene.id}" uses {{${token}}}, which is not declared in \`values:\``));
      }
    }
    for (const key of ['hover', 'highlight']) {
      for (const token of tokensIn(JSON.stringify(scene[key] ?? ''))) {
        used.add(token);
        if (!declared.includes(token)) {
          errors.push(where(`scene "${scene.id}" uses {{${token}}} in \`${key}\`, which is not declared`));
        }
      }
    }
  }
  for (const name of declared) {
    if (!used.has(name)) warnings.push(where(`\`values.${name}\` is declared and never used`));
    const spec = manifest.values[name] || {};
    const source = spec.from;
    if (!VALUE_SOURCES.includes(source)) {
      errors.push(where(`\`values.${name}.from\` is "${source}"; expected one of ${VALUE_SOURCES.join(', ')}`));
      continue;
    }
    // What the spec points AT, not merely that its source is spelled right: a
    // stale column or field would otherwise pass --check and fail only at the
    // render, after the audio had been paid for (CodeRabbit, PR #1250).
    if (source === 'library' || source === 'drug' || source === 'dose') {
      const row = context.drugs.get(spec.drug);
      if (!row) {
        errors.push(where(`\`values.${name}.drug\` is "${spec.drug}", which is not in the library`));
        continue;
      }
      if (source === 'library' && !(spec.column in row)) {
        errors.push(where(`\`values.${name}.column\` is "${spec.column}", which is not a column of drugDefaults_global.csv`));
      }
      if (source === 'drug' && !spec.field) {
        errors.push(where(`\`values.${name}\` reads a PK field and names none`));
      }
      if (source === 'dose' && !Number.isFinite(Number(spec.per_kg))) {
        errors.push(where(`\`values.${name}.per_kg\` is "${spec.per_kg}", which is not a number`));
      }
    }
    if (source === 'scenario') {
      if (!manifest.scenario) {
        errors.push(where(`\`values.${name}\` reads the scenario's patient, but the episode loads no scenario`));
      }
      if (!SCENARIO_FIELDS.includes(spec.field)) {
        errors.push(where(`\`values.${name}.field\` is "${spec.field}"; expected one of ${SCENARIO_FIELDS.join(', ')}`));
      }
    }
  }

  for (const scene of scenes) {
    const bare = String(scene.narration || '')
      .replace(/\{\{[^}]*\}\}/g, ' ')
      .replace(new RegExp(DIGIT_WORDS.map(w => w.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')).join('|'), 'g'), ' ');
    const digits = bare.match(/\d[\d.,:]*/g);
    if (digits) {
      warnings.push(where(`scene "${scene.id}" speaks the bare number${digits.length > 1 ? 's' : ''} ${digits.join(', ')}; spell it in words if it is prose, or resolve it through \`values:\` if it comes from the program`));
    }
  }

  // --- pacing: how long the picture may sit still (§3.3) -----------------
  // A scene with no action is a frozen frame for the length of its narration.
  // Past about half a minute the viewer is listening to a podcast with a
  // screenshot attached, which is not what fifteen of their minutes were for.
  const STATIC_SECONDS = 25;
  for (const scene of scenes) {
    const acts = ['open', 'click', 'hover', 'highlight', 'add_dose', 'open_help', 'focus',
                  'diagram', 'choose_drug', 'press_start', 'panels']
      .some(k => scene[k] !== undefined);
    const seconds = words(scene.narration || '') / (WORDS_PER_MINUTE / 60)
      + Number(scene.pause_after || 0);
    if (!acts && seconds > STATIC_SECONDS) {
      warnings.push(where(`scene "${scene.id}" holds a still frame for about ${Math.round(seconds)}s with no action; give it something to look at or split it (§3.3)`));
    }
  }

  // --- the composition (videos/README.md, "Giving the plot the frame") ---
  // `panels: collapsed` folds the sidebars away so the plot fills the page,
  // and every fraction in plot-geometry.json is a fraction of a plot of that
  // width -- so a scene cannot ask for a composition nobody has measured and
  // then point the camera at a plot region, which would silently frame the
  // wrong rectangle. Reported here, where it costs nothing, rather than as a
  // warning fourteen minutes into a render.
  const geometryFile = join(repoRoot(), 'videos', 'build', 'plot-geometry.json');
  const measured = existsSync(geometryFile)
    ? JSON.parse(readFileSync(geometryFile, 'utf8'))
    : null;
  const PLOT_AIMED = ['hover', 'highlight'];
  let composition = 'open';
  for (const scene of scenes) {
    // In the order buildTimeline() performs them: a navigation is the program
    // as it opens, and a `panels:` on the same scene then folds it.
    if (scene.open !== undefined || scene.open_help !== undefined) composition = 'open';
    if (scene.panels !== undefined) {
      const want = panelsWanted(scene.panels);
      if (!want) {
        errors.push(where(
          `scene "${scene.id}" asks for \`panels: ${scene.panels}\`; ` +
          `it is one of ${COMPOSITIONS.join(', ')}`));
      } else {
        composition = want;
      }
    }
    const aims = PLOT_AIMED.some(k => scene[k] !== undefined)
      || (scene.focus !== undefined && !String(scene.focus?.on ?? scene.focus)
            .match(/^(full|screen|[#.])/));
    if (aims && measured && !geometryFor(measured, composition)) {
      errors.push(where(
        `scene "${scene.id}" aims the camera at the plot in the "${composition}" ` +
        'composition, which plot-geometry.json does not hold; run ' +
        'videos/build/calibrate.mjs'));
    }
  }

  // --- standalone (§1) ---------------------------------------------------
  if (manifest.standalone !== false) {
    for (const scene of scenes) {
      const text = String(scene.narration || '').toLowerCase();
      for (const phrase of PREREQUISITE_PHRASES) {
        if (text.includes(phrase)) {
          errors.push(where(`scene "${scene.id}" says "${phrase}"; a standalone episode may invite the viewer to another, never require one`));
        }
      }
    }
  }

  return { errors, warnings, estimate };
}

export function checkAll(files) {
  const context = {
    scenarios: scenarioIds(),
    drugs: drugLibrary(),
    source: sourceHaystack()
  };
  if (!context.scenarios.size) throw new Error('read no scenarios from R/help-scenarios.R');

  let errors = 0, warnings = 0;
  for (const file of files) {
    if (!existsSync(file)) { console.error(`missing ${file}`); errors++; continue; }
    const manifest = readManifest(file);
    const result = checkManifest(manifest, context);
    const name = file.split(/[\\/]/).pop();
    console.log(`\n${name} — episode ${manifest.episode}, ${narrationWords(manifest)} words, about ${result.estimate.toFixed(1)} min`);
    for (const w of result.warnings) { console.log(`  warning  ${w}`); warnings++; }
    for (const e of result.errors) { console.log(`  ERROR    ${e}`); errors++; }
    if (!result.errors.length && !result.warnings.length) console.log('  clean');
  }
  console.log(`\n${errors} error${errors === 1 ? '' : 's'}, ${warnings} warning${warnings === 1 ? '' : 's'}`);
  return errors === 0;
}
