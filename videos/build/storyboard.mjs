// Reading an episode's storyboard.
//
// The storyboard IS the episode (Shafer, 2026-12-09): a document in the
// repository, publicly visible, holding the written audio track and the shot
// list together, so that it can be maintained as the program grows and edited
// by hand — including to add a wisecrack the narrator can get away with. It
// serves the purpose the digest cards serve for the papers: the durable,
// readable record, from which the machine-readable thing is derived rather
// than the other way round.
//
// The format, which is Markdown so that GitHub renders it:
//
//   ---
//   episode: 1
//   ... YAML frontmatter: see videos/README.md ...
//   ---
//
//   # Episode 1 — Title
//
//   > The promise: one line on what the viewer will know by the end.
//
//   ## 1. scene-id
//
//   **On screen.** What the viewer sees. Prose, for the human; the build does
//   not read it, and a reviewer does.
//   **Action.** `open: "?scenario=propofol-bolus"` `wait: idle`
//   **Hold.** `pause_after: 2`
//
//   The narration. Every paragraph that is not a directive is spoken, in
//   order, exactly as written.
//
// Directives are bold-labelled lines; their operands are inline code spans
// holding YAML flow mappings, so the file stays readable and the actions stay
// machine-readable. Narration is everything else, which is what makes the
// file editable without touching the machinery.

import { execFileSync } from 'node:child_process';
import { mkdtempSync, readFileSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { rscript } from './manifest.mjs';

const DIRECTIVES = new Map([
  ['on screen', 'onScreen'],
  ['camera', 'actions'],     // `focus:` — where the camera is (§3.4)
  ['action', 'actions'],
  ['hold', 'hold'],
  // Who is speaking, in an episode with more than one narrator.  Plain prose
  // rather than an operand, because a two-handed episode writes it on nearly
  // every scene and `**Speaker.** Tom` reads as a script should.
  ['speaker', 'speaker']
]);

// The frontmatter is YAML, and R's `yaml` is the one YAML parser this pipeline
// has (manifest.mjs says why there is no JS one). Hand it just the
// frontmatter; the body is parsed here.
function parseFrontmatter(text, forFile) {
  const dir = mkdtempSync(join(tmpdir(), 'stanpumpr-storyboard-'));
  const file = join(dir, 'frontmatter.yaml');
  writeFileSync(file, `${text.replace(/\s*$/, '')}\n`, 'utf8');
  const code = `
    x <- yaml::read_yaml(commandArgs(trailingOnly = TRUE)[1])
    cat(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", digits = NA))
  `;
  try {
    return JSON.parse(execFileSync(rscript(), ['-e', code, file], {
      encoding: 'utf8', maxBuffer: 32 * 1024 * 1024
    }));
  } catch (e) {
    const msg = (e.stderr || e.message || '').toString().trim();
    throw new Error(`could not read the frontmatter of ${forFile}:\n${msg}`);
  }
}

// `key: value` pairs from the inline code spans of a directive line.
function parseOperands(line, forFile, sceneId) {
  const spans = [...line.matchAll(/`([^`]+)`/g)].map(m => m[1].trim());
  const out = [];
  for (const span of spans) {
    const at = span.indexOf(':');
    if (at < 0) {
      throw new Error(`${forFile}, scene "${sceneId}": \`${span}\` is not a key: value directive`);
    }
    out.push({ key: span.slice(0, at).trim(), value: span.slice(at + 1).trim() });
  }
  return out;
}

// A directive's value is a YAML scalar or flow mapping; parse the small
// subset the storyboards use rather than reach for a parser: a bare scalar,
// or { a: 1, b: "two" }.
function parseValue(raw) {
  const text = String(raw).trim();
  if (!text.startsWith('{')) return scalar(text);
  const inner = text.replace(/^\{/, '').replace(/\}$/, '');
  const out = {};
  // Split on commas that are not inside quotes or brackets.
  let depth = 0, quote = null, cur = '';
  const parts = [];
  for (const ch of inner) {
    if (quote) { if (ch === quote) quote = null; cur += ch; continue; }
    if (ch === '"' || ch === "'") { quote = ch; cur += ch; continue; }
    if (ch === '[' || ch === '{') depth++;
    if (ch === ']' || ch === '}') depth--;
    if (ch === ',' && depth === 0) { parts.push(cur); cur = ''; continue; }
    cur += ch;
  }
  if (cur.trim()) parts.push(cur);
  for (const part of parts) {
    const at = part.indexOf(':');
    if (at < 0) continue;
    out[part.slice(0, at).trim()] = scalar(part.slice(at + 1).trim());
  }
  return out;
}

function scalar(text) {
  let v = String(text).trim();
  if ((v.startsWith('"') && v.endsWith('"')) || (v.startsWith("'") && v.endsWith("'"))) {
    return v.slice(1, -1);
  }
  if (v.startsWith('[') && v.endsWith(']')) {
    return v.slice(1, -1).split(',').map(s => scalar(s)).filter(s => s !== '');
  }
  if (/^-?\d+(\.\d+)?$/.test(v)) return Number(v);
  if (v === 'true') return true;
  if (v === 'false') return false;
  return v;
}

export function readStoryboard(file) {
  const text = readFileSync(file, 'utf8').replace(/\r\n/g, '\n');
  const match = text.match(/^---\n([\s\S]*?)\n---\n([\s\S]*)$/);
  if (!match) throw new Error(`${file} has no YAML frontmatter`);

  const manifest = parseFrontmatter(match[1], file);
  const body = match[2];
  manifest.__file = file;
  manifest.scenes = [];

  // The promise line, a blockquote before the first scene: the one sentence
  // the episode is for. Read so the checks can insist on it.
  // The WHOLE blockquote, not its first line: a promise that wraps was being
  // read as its opening clause, which the checks never noticed (they only ask
  // whether one is there) and the reading copy printed mid-sentence.
  const quoted = body.split(/^## /m)[0].split('\n')
    .filter(l => /^\s*>/.test(l))
    .map(l => l.replace(/^\s*>\s?/, '').trim());
  if (quoted.length) manifest.promise = quoted.join(' ').replace(/\s+/g, ' ').trim();

  const blocks = body.split(/^##\s+/m).slice(1);
  for (const block of blocks) {
    const lines = block.split('\n');
    const heading = lines.shift().trim();
    // "1. cold-open" or just "cold-open"
    const id = heading.replace(/^\d+[.)]\s*/, '').trim();
    const scene = { id, narration: '', onScreen: '' };
    const narration = [];

    for (const line of lines) {
      const directive = line.match(/^\*\*([^*]+)\.?\*\*\s*(.*)$/);
      const name = directive && DIRECTIVES.get(directive[1].replace(/\.$/, '').trim().toLowerCase());
      if (!name) { narration.push(line); continue; }

      const rest = directive[2].trim();
      if (name === 'speaker') {
        scene.speaker = rest.replace(/[`*]/g, '').replace(/\.$/, '').trim();
        continue;
      }
      if (name === 'onScreen') {
        scene.onScreen = `${scene.onScreen} ${rest}`.trim();
        continue;
      }
      for (const { key, value } of parseOperands(rest, file, id)) {
        if (name === 'hold' || key === 'pause_after' || key === 'watch_seconds') {
          scene[key] = parseValue(value);
        } else {
          scene[key] = parseValue(value);
        }
      }
    }

    scene.narration = narration.join('\n').replace(/\n{2,}/g, '\n\n').trim()
      .split(/\n{2,}/).map(p => p.replace(/\s*\n\s*/g, ' ').trim()).join(' ');
    manifest.scenes.push(scene);
  }

  return manifest;
}

// `node videos/build/storyboard.mjs --json <file>` so that the R tests read
// the storyboard through this one parser rather than reimplementing it.
if (process.argv[2] === '--json') {
  const manifest = readStoryboard(process.argv[3]);
  process.stdout.write(JSON.stringify(manifest, null, 2));
}
