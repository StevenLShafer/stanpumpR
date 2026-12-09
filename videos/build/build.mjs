#!/usr/bin/env node
// The episode build.  See videos/README.md.
//
//   node videos/build/build.mjs --check
//   node videos/build/build.mjs --episode 1 --plan
//   node videos/build/build.mjs --episode 1 --all

import { execFileSync } from 'node:child_process';
import { mkdirSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { episodeFiles, expandEnv, interpolate, narrationWords, readManifest, repoRoot, rscript } from './manifest.mjs';
import { checkAll } from './check.mjs';
import { narrate } from './voice.mjs';
import { buildTimeline, capture } from './capture.mjs';
import { assemble, writeSubtitles } from './assemble.mjs';

function parseArgs(argv) {
  const args = { stages: new Set() };
  for (let i = 0; i < argv.length; i++) {
    const a = argv[i];
    if (a === '--episode') args.episode = argv[++i];
    else if (a === '--check') args.stages.add('check');
    else if (a === '--plan') args.stages.add('plan');
    else if (a === '--values') args.stages.add('values');
    else if (a === '--audio') args.stages.add('audio');
    else if (a === '--capture') args.stages.add('capture');
    else if (a === '--assemble') args.stages.add('assemble');
    else if (a === '--all') ['values', 'audio', 'capture', 'assemble'].forEach(s => args.stages.add(s));
    else if (a === '--help' || a === '-h') args.help = true;
    else throw new Error(`unknown argument ${a}`);
  }
  if (!args.stages.size) args.stages.add('check');
  return args;
}

function resolveValues(file) {
  const script = join(repoRoot(), 'videos', 'build', 'values.R');
  // An Rscript that has run pkgload::load_all() exits 127 on the maintainer's
  // Windows R 4.6.1, after correct output and with an empty stderr, even with
  // an explicit q(status = 0): something in the package's own teardown
  // (nanonext/mirai finalizers) sets the status after R has finished. So the
  // exit code is not the success signal here — the JSON on stdout is.
  let out = '';
  try {
    out = execFileSync(rscript(), [script, file], {
      encoding: 'utf8', maxBuffer: 16 * 1024 * 1024
    });
  } catch (e) {
    out = (e.stdout || '').toString();
    if (!out.trim()) {
      throw new Error(`values.R produced nothing:\n${(e.stderr || e.message || '').toString().trim()}`);
    }
  }
  const line = out.trim().split(/\r?\n/).filter(l => l.trim().startsWith('{')).pop();
  if (!line) throw new Error(`values.R printed no JSON:\n${out.trim().slice(-500)}`);
  const values = JSON.parse(line);
  const bad = Object.entries(values).filter(([, v]) => String(v).startsWith('<<'));
  if (bad.length) {
    throw new Error(`values did not resolve:\n${bad.map(([k, v]) => `  ${k}: ${v}`).join('\n')}`);
  }
  return values;
}

function buildCommit() {
  try {
    return execFileSync('git', ['rev-parse', 'HEAD'], { cwd: repoRoot(), encoding: 'utf8' }).trim();
  } catch {
    return 'unknown';
  }
}

async function main() {
  const args = parseArgs(process.argv.slice(2));
  if (args.help) {
    console.log('usage: build.mjs [--episode N] [--check] [--plan] [--values] [--audio] [--capture] [--assemble] [--all]');
    return;
  }

  const files = episodeFiles(args.episode);

  if (args.stages.has('check')) {
    const ok = checkAll(files);
    if (!ok) process.exitCode = 1;
    if (args.stages.size === 1) return;
    if (!ok) return;
  }

  for (const file of files) {
    const manifest = readManifest(file);
    if (manifest.voice) manifest.voice.id = expandEnv(manifest.voice.id);
    const nn = String(manifest.episode).padStart(2, '0');
    console.log(`\nepisode ${nn}: ${manifest.title}`);

    const planOnly = args.stages.has('plan') && !args.stages.has('capture');

    let values = Object.fromEntries(
      Object.keys(manifest.values || {}).map(k => [k, `{{${k}}}`])
    );
    if (args.stages.has('values') || args.stages.has('audio') || args.stages.has('capture')) {
      console.log('  values: resolving from the package');
      values = resolveValues(file);
      const cache = join(repoRoot(), 'videos', 'cache');
      mkdirSync(cache, { recursive: true });
      writeFileSync(join(cache, `values-${nn}.json`), JSON.stringify(values, null, 2));
      for (const [k, v] of Object.entries(values)) console.log(`    ${k} = ${v}`);
    }

    const clips = await narrate(manifest, values, { dryRun: planOnly || !args.stages.has('audio') });
    const timeline = buildTimeline(manifest, clips, values);

    if (args.stages.has('plan') || planOnly) {
      console.log(`  ${narrationWords(manifest)} words, ${(timeline.totalMs / 60000).toFixed(1)} min`);
      for (const step of timeline.steps) {
        const actions = step.actions.map(a => a.do).join(', ') || '—';
        console.log(
          `    ${String((step.atMs / 1000).toFixed(1)).padStart(7)}s  ${step.scene.padEnd(18)} ` +
          `${String((step.narrationMs / 1000).toFixed(1)).padStart(5)}s narration  +${(step.pauseMs / 1000).toFixed(1)}s  [${actions}]`
        );
      }
      const missing = clips.filter(c => !c.cached).length;
      if (missing) console.log(`  ${missing} of ${clips.length} scenes would be synthesized; the rest are cached`);
      if (planOnly) continue;
    }

    let videoPath = null;
    if (args.stages.has('capture')) {
      console.log('  capture: starting the app from this working tree');
      videoPath = await capture(manifest, timeline, values);
      console.log(`  capture: ${videoPath}`);
    }

    if (args.stages.has('assemble')) {
      const srt = writeSubtitles(manifest, timeline, clips);
      console.log(`  captions: ${srt}`);
      if (!videoPath) throw new Error('nothing to assemble: run --capture first');
      const out = assemble(manifest, timeline, clips, videoPath, { commit: buildCommit() });
      console.log(`  film: ${out}`);
    }
  }
}

main().catch(e => {
  console.error(`\n${e.message}`);
  process.exitCode = 1;
});
