#!/usr/bin/env node
// The reading copy: a storyboard with the camera taken out of it.
//
//   node videos/build/script.mjs 2
//   node videos/build/script.mjs 2 --only "Claude Henthorn"
//
// What a guest is asked to approve is their LINES, not the build's
// instructions, and `approved:` in an episode's `voices:` is the record that
// they have read them (videos/README.md, "What a guest is asked to do").
// Reading that off the storyboard means reading past a camera move between
// every paragraph, so this writes the same words as prose: who speaks, what
// is on the screen behind them, and what they say.
//
// It computes nothing and decides nothing. The storyboard is the source; if
// the two ever disagree, the storyboard is right and this is a bug.

import { readStoryboard } from './storyboard.mjs';
import { sceneSpeaker, episodeVoices } from './manifest.mjs';
import { readdirSync, writeFileSync, mkdirSync } from 'node:fs';
import { join, dirname } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const root = join(dirname(fileURLToPath(import.meta.url)), '..', '..');

function episodeFile(which) {
  const dir = join(root, 'videos', 'episodes');
  const files = readdirSync(dir).filter(f => f.endsWith('.md'));
  const hit = files.find(f => f === which || f.startsWith(String(which).padStart(2, '0') + '-')
                           || f.includes(String(which)));
  if (!hit) throw new Error(`no episode matches "${which}" in videos/episodes/`);
  return join(dir, hit);
}

// A scene heading may carry a letter -- `## 1b. choosing-propofol` -- and the
// parser keeps that in the id, so a counter printed in front of it reads
// "2. 1b. choosing-propofol".  Display only: the id itself is what the audio
// clips are keyed by, and renaming one would cost its narration a resynthesis.
export const sceneLabel = id => String(id).replace(/^\d+[a-z]?[.)]\s*/, '').trim();

// `[schedule|shed-yool]` is a note to the synthesiser, not to the reader.
export const spoken = t => String(t).replace(/\[([^\]|]+)\|[^\]]*\]/g, '$1');

// Two voices are the same voice when they have the same key.  NOT when they
// are the same object: episodeVoices() builds its objects afresh on every
// call, so the voice sceneSpeaker() hands back is never identical to one
// found by searching a list, and an identity test silently matched nothing --
// `--only "Claude Henthorn"` reported that he says 0 words in an episode he
// is a narrator of.
export const sameVoice = (a, b) => Boolean(a && b && a.key === b.key);

// `--only` names a voice however a person would: the key, the speaker, the
// person spoken for, or either of their first names.
export function voiceWanted(voices, only) {
  if (!only) return null;
  const want = String(only).toLowerCase();
  return Object.values(voices || {}).find(v => [v.key, v.speaker, v.for, v.short]
    .filter(Boolean)
    .some(n => String(n).toLowerCase() === want
            || String(n).toLowerCase().split(/\s+/)[0] === want)) || null;
}

// Everything below runs only when this file is the program.
const RUN = process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href;
if (RUN) main();

function main() {

const args = process.argv.slice(2);
const which = args.find(a => !a.startsWith('--')) ?? '1';
const onlyAt = args.indexOf('--only');
const only = onlyAt >= 0 ? args[onlyAt + 1] : null;

const file = episodeFile(which);
const m = readStoryboard(file);

const out = [];
out.push(`# Episode ${m.episode} — ${m.title}`, '');
if (m.promise) out.push(`*${spoken(m.promise)}*`, '');
const voices = Object.values(episodeVoices(m) || {});

const wanted = voiceWanted(episodeVoices(m), only);
if (only && !wanted) {
  const names = voices.map(v => v.speaker || v.for || v.key).join(', ');
  throw new Error(`--only "${only}" is not a voice of this episode (${names})`);
}
if (voices.length) {
  out.push('**Voices.** ' + voices.map(v =>
    `${v.speaker}${v.for ? ` (for ${v.for})` : ''}`).join(' · '), '');
}
if (only) out.push(`**This copy shows only the lines spoken by ${only}.** Everything`
  + ' else is summarised in one line, so the lines read in context.', '');
out.push('Read for the words. The camera moves, the cases the program loads and'
  + ' the pictures behind each line are in the storyboard this is written from,'
  + ` \`${file.slice(root.length + 1).replace(/\\/g, '/')}\`, which is where edits go.`, '', '---', '');

let n = 0;
for (const scene of m.scenes) {
  n += 1;
  const voice = sceneSpeaker(m, scene);
  const who = (voice && (voice.speaker || voice.for || voice.key))
    || scene.speaker || 'narration';
  const mine = !wanted || sameVoice(voice, wanted);
  if (!mine) {
    // Enough of the other voice to place the line, not enough to read past:
    // the first sentence alone can be "Hello.", which places nothing.
    if (scene.narration) {
      const w = spoken(scene.narration).split(/\s+/);
      out.push(`${n}. *(${who}: `
        + `${w.slice(0, 14).join(' ')}${w.length > 14 ? ' …' : ''})*`, '');
    }
    continue;
  }
  out.push(`### ${n}. ${sceneLabel(scene.id)}`, '');
  if (voices.length > 1) out.push(`**${who}**`, '');
  if (scene.onScreen) out.push(`*On screen: ${scene.onScreen.replace(/\*\*/g, '')}*`, '');
  if (scene.narration) out.push(spoken(scene.narration), '');
}

// On a filtered copy this counts the lines shown, not the whole episode: the
// number a guest wants is how much THEY have to say.
const counted = m.scenes.filter(s => !wanted || sameVoice(sceneSpeaker(m, s), wanted));
const words = counted.reduce((a, s) => a + (s.narration || '').split(/\s+/).filter(Boolean).length, 0);
out.push('---', '', `${words} words${only ? ` for ${only}` : ''}. Corrections, rewrites`
  + ' and better jokes are all wanted: a guest may rewrite their own lines, which is'
  + ' rather the point of asking them.');

mkdirSync(join(root, 'videos', 'out'), { recursive: true });
const name = `Episode_${String(m.episode).padStart(2, '0')}_script`
  + (only ? `_${only.replace(/\s+/g, '-')}` : '') + '.md';
const target = join(root, 'videos', 'out', name);
writeFileSync(target, out.join('\n') + '\n', 'utf8');
console.log(`wrote videos/out/${name} (${words} words)`);
}
