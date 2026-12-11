#!/usr/bin/env node
// The episode build.  See videos/README.md.
//
//   node videos/build/build.mjs --check
//   node videos/build/build.mjs --episode 1 --plan
//   node videos/build/build.mjs --episode 1 --all

import { execFileSync } from 'node:child_process';
import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { episodeFiles, expandEnv, interpolate, narrationWords, readManifest, repoRoot, rscript } from './manifest.mjs';
import { checkAll } from './check.mjs';
import { ffmpegAdvice, ffmpegCanAssemble, ffmpegPath, narrate } from './voice.mjs';
import { buildTimeline, capture, staleNarration } from './capture.mjs';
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
    // A draft: the capture's own 720p, encoded fast, for checking the
    // choreography and the pace rather than for publishing.
    else if (a === '--draft') process.env.VIDEO_DRAFT = '1';
    // A private draft of an episode whose lines a real person has not yet
    // approved -- which is how that person gets the draft to read in the first
    // place.  It has to be asked for by name, every time, and the voice stage
    // says whose words are being spoken without their leave.  It is NOT the
    // approval: `approved: true` in the storyboard's `voices:` block is.
    else if (a === '--allow-unapproved') args.allowUnapproved = true;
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
  // `<<...>>` is values.R reporting why one could not be resolved; an empty or
  // non-scalar value is one that resolved to nothing, which would leave the
  // sentence with a silent gap where its number belongs (CodeRabbit, PR #1250).
  const bad = Object.entries(values).filter(([, v]) =>
    v === null || v === undefined || typeof v === 'object' ||
    String(v).trim() === '' || String(v).startsWith('<<'));
  if (bad.length) {
    throw new Error(`values did not resolve:\n${bad.map(([k, v]) => `  ${k}: ${v}`).join('\n')}`);
  }
  return values;
}

// Each stage leaves its result in videos/cache so that the stages the README
// documents as separately runnable actually are: before Devin's review of
// PR #1250, `--assemble` on its own always threw (the capture path started
// null) and would have keyed its audio off unresolved {{placeholders}}.
function artifact(nn, name) {
  return join(repoRoot(), 'videos', 'cache', `${name}-${nn}.json`);
}

function writeArtifact(nn, name, data) {
  mkdirSync(join(repoRoot(), 'videos', 'cache'), { recursive: true });
  writeFileSync(artifact(nn, name), JSON.stringify(data, null, 2));
}

function readArtifact(nn, name) {
  const file = artifact(nn, name);
  return existsSync(file) ? JSON.parse(readFileSync(file, 'utf8')) : null;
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
    console.log('usage: build.mjs [--episode N] [--check] [--plan] [--values] [--audio] [--capture] [--assemble] [--all] [--draft] [--allow-unapproved]');
    return;
  }

  const files = episodeFiles(args.episode);

  if (args.stages.has('check')) {
    const ok = checkAll(files);
    // The manifest checks cannot tell whether a PK field still exists without
    // building the drug, so --check resolves the values as well: one gate, and
    // a renamed field fails here rather than at the render (CodeRabbit,
    // PR #1250).  R is needed either way, since the manifest is read with it;
    // what degrades to a warning here is the package failing to LOAD (no renv
    // library, say), so the manifest checks still run on their own.
    let resolved = true;
    for (const file of files) {
      try {
        resolveValues(file);
      } catch (e) {
        const message = String(e.message || e);
        const first = message.split('\n')[0];
        if (/did not resolve/.test(message)) {
          console.log(`\n${file.split(/[\\/]/).pop()}: ${message}`);
          resolved = false;
        } else {
          console.log(`\n  warning  could not resolve values (${first})`);
        }
      }
    }
    if (!ok || !resolved) process.exitCode = 1;
    if (args.stages.size === 1) return;
    if (!ok || !resolved) return;
  }

  for (const file of files) {
    const manifest = readManifest(file);
    if (manifest.voice) manifest.voice.id = expandEnv(manifest.voice.id);
    const nn = String(manifest.episode).padStart(2, '0');
    console.log(`\nepisode ${nn}: ${manifest.title}`);

    const planOnly = args.stages.has('plan') && !args.stages.has('capture');

    // Anything past --check needs the real values: the narration, the audio
    // cache keys and the captions all depend on them.
    const needsValues = ['values', 'audio', 'capture', 'assemble', 'plan']
      .some(s => args.stages.has(s));
    let values = Object.fromEntries(
      Object.keys(manifest.values || {}).map(k => [k, `{{${k}}}`])
    );
    if (needsValues) {
      const cached = args.stages.has('values') ? null : readArtifact(nn, 'values');
      if (cached) {
        values = cached;
        console.log('  values: reusing videos/cache/values-' + nn + '.json');
      } else {
        console.log('  values: resolving from the package');
        values = resolveValues(file);
        writeArtifact(nn, 'values', values);
      }
      for (const [k, v] of Object.entries(values)) console.log(`    ${k} = ${v}`);
    }

    // Ask ffmpeg whether it can finish the job BEFORE spending the capture on
    // it. The capture plays the episode in real time -- thirteen minutes for
    // this one -- and a render that falls over in the assembly afterwards has
    // burnt all of it to discover something knowable at the start.
    if (args.stages.has('assemble')) {
      const exe = ffmpegPath();
      if (!ffmpegCanAssemble(exe)) throw new Error(ffmpegAdvice(exe));
      console.log(`  ffmpeg: ${exe}`);
    }

    const clips = await narrate(manifest, values, {
      dryRun: planOnly || !args.stages.has('audio'),
      allowUnapproved: args.allowUnapproved === true
    });

    // A capture must never run on PLANNED durations.
    //
    // Without --audio, narrate() runs dry: it returns the cached clip where
    // there is one and an ESTIMATE where there is not. An estimate is fine for
    // --plan and ruinous for a capture, because the timeline every scene is
    // driven from would be built on a guess -- and the assembly then fails on
    // the missing file anyway, after the capture has played the whole episode
    // in real time. That is exactly what happened on 2026-12-10, when two
    // lines had been reworded and the build was run without --audio.
    if (!planOnly && (args.stages.has('capture') || args.stages.has('assemble'))) {
      const missing = clips.filter(c => c.planned).map(c => c.scene);
      if (missing.length) {
        throw new Error(
          `${missing.length} scene${missing.length === 1 ? ' has' : 's have'} no recorded narration: ` +
          `${missing.slice(0, 6).join(', ')}${missing.length > 6 ? ', ...' : ''}\n  ` +
          'Add --audio to record them. A capture driven by estimated clip lengths ' +
          'would be out of sync from the first scene that was guessed.'
        );
      }
    }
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
    let shot = timeline;        // the timeline the film was actually shot on
    if (args.stages.has('capture')) {
      console.log('  capture: starting the app from this working tree');
      const result = await capture(manifest, timeline, values);
      videoPath = result.video;
      shot = result.timeline;
      writeArtifact(nn, 'capture', {
        video: videoPath,
        at: new Date().toISOString(),
        timeline: shot,
        // The recording cannot be re-timed, so it is only valid for the clip
        // durations it was shot against: an assemble-only run checks these
        // before it lays the narration on it (CodeRabbit, PR #1250).  ffprobe
        // appearing between the two stages was enough to change them.
        clips: clips.map(c => ({ scene: c.scene, key: c.key, durationMs: c.durationMs }))
      });
      const drift = (shot.totalMs - timeline.totalMs) / 1000;
      if (Math.abs(drift) > 1) {
        console.log(`  capture: ran ${drift.toFixed(1)}s longer than planned; the narration follows the picture`);
      }
      console.log(`  capture: ${videoPath}`);
    }

    if (args.stages.has('assemble')) {
      // Load the recording FIRST, so that `shot` is the timeline the film was
      // actually shot on before anything is laid out on it. Writing the
      // captions before this put them on the planned timeline while the audio
      // used the measured one, so an overrunning capture left the captions
      // early in exactly the separate-stages run the cache exists to support
      // (CodeRabbit, PR #1250).
      if (!videoPath) {
        const captured = readArtifact(nn, 'capture');
        if (captured?.video && existsSync(captured.video)) {
          const stale = staleNarration(captured, clips);
          if (stale.length) {
            throw new Error(
              'the recording was shot against different narration:\n' +
              stale.map(s => `  ${s.scene}: ${s.why}`).join('\n') +
              `\n(recorded ${captured.at}). Re-run --capture: a recording cannot be re-timed.`
            );
          }
          videoPath = captured.video;
          if (captured.timeline) shot = captured.timeline;
          console.log(`  capture: reusing ${videoPath} (${captured.at})`);
        }
      }
      if (!videoPath) throw new Error('nothing to assemble: run --capture first');

      const srt = writeSubtitles(manifest, shot, clips);
      console.log(`  captions: ${srt}`);
      const out = assemble(manifest, shot, clips, videoPath, { commit: buildCommit() });
      console.log(`  film: ${out}`);
      // Fifteen minutes is a hard limit, set by what a resident will watch
      // (Shafer, 2026-12-09), so a film that exceeds it fails rather than
      // warns.  The narration is not the thing to shorten: split the episode.
      const limit = Number(manifest.runtime_max_minutes || manifest.runtime_target_minutes || 15);
      if (shot.totalMs / 60000 > limit) {
        throw new Error(
          `the film runs ${(shot.totalMs / 60000).toFixed(1)} min against a ${limit} min limit. ` +
          'Split the episode; do not speed the narration up.'
        );
      }
    }
  }
}

main().catch(e => {
  console.error(`\n${e.message}`);
  process.exitCode = 1;
});
