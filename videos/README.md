# The stanpumpR video series

One manifest per episode. The build renders audio, drives the app, and
assembles the film. **Nothing here is recorded by hand**, so when the program
changes the videos are rebuilt rather than re-recorded
(`docs/video-series.md` is the production guide, the curriculum and the
decisions behind this).

```
videos/
  episodes/<nn>-<slug>.yaml    the episode: scenes, narration, interactions
  build/                       the pipeline
  cache/audio/<sha256>.mp3     synthesized narration, keyed by text + voice
  out/Episode_<nn>.mp4         the film, and its .srt
```

`cache/` and `out/` are not committed.

## The checks come first

```bash
node videos/build/build.mjs --check
```

This is the part that keeps the series true, and it runs without a browser, a
voice key or ffmpeg. It does need R: the manifest is read with R's `yaml`, and
the values are resolved against the package, so a check takes about twenty
seconds. It holds every manifest to the program as it is now:

- every `scenario:` is a live scenario in `R/help-scenarios.R`;
- every UI string a scene quotes (`click`, `panel`, `field`) exists in `R/` or
  `inst/www/`;
- every `{{value}}` in narration is declared in `values:` and actually resolves
  against the package — a renamed column or PK field fails here, not at the
  render;
- the episode fits its runtime contract (§1 of the guide: fifteen minutes);
- each episode is self-contained: no scene refers the viewer to another episode
  as a prerequisite.

The pipeline's own arithmetic — the scene timeline, the narration layout, the
caption offsets — is held separately, and needs nothing installed either:

```bash
node --test videos/build/
```

The same checks run in R, in the ordinary suite
(`tests/testthat/test-video-manifests.R`), so renaming a checkbox turns the
suite red and names the episode to re-render. That is the point of the whole
arrangement: **a stale video becomes a failing test.**

## Rendering

```bash
node videos/build/build.mjs --episode 1 --all
```

Stages, each runnable alone (`--values --audio --capture --assemble`):

| Stage | Needs | Notes |
|---|---|---|
| `--values` | Rscript | Resolves `values:` from the package. Writes `cache/values-<nn>.json`. |
| `--audio` | `ELEVENLABS_API_KEY`, `CLAUDE_SHAFER_VOICE_ID` | Caches by sha256 of (text + voice), so only changed scenes cost money. Records each clip's exact duration. |
| `--capture` | `require('playwright')`, Rscript | Starts the app from this working tree and records the scenes timed to the audio. |
| `--assemble` | `ffmpeg` | Lays the clips on the timeline (never concat: the pauses are silence), muxes, writes `.srt` from the manifest, burns the intended-use strip and the build stamp. |

Playwright and ffmpeg are external prerequisites, as they are for
`tests/playwright/` and the Visualizer's own test suite. `--check` never needs
them.

Each stage leaves what the next one needs in `cache/` (`values-<nn>.json`,
`capture-<nn>.json`), so the stages really are separately runnable: resolve the
values today, record tomorrow, assemble on a machine that has ffmpeg. `--values`
always re-resolves; the other stages reuse what is cached.

A recording cannot be re-timed, so it is only valid for the narration it was
shot against. The capture artifact carries the clip durations and the measured
timeline, and `--assemble` refuses a recording whose narration has changed
since, naming the scenes — re-capture instead.

Visualizer episodes (track 7) do not use `--capture`: the Visualizer encodes its
own MP4 in the browser. See `docs/video-series.md` §5.6.

## Writing an episode

1. Copy `episodes/01-first-simulation.yaml`.
2. Pick the scenario it loads. There are 75; `?scenario=<id>` opens one
   directly, which is both how the episode avoids typing on camera and how the
   capture stays reproducible.
3. Write the narration in the register `docs/video-series.md` §7.2–7.3 sets out:
   British, warm, a little bemused; short sentences; understate the surprise.
4. Put every number in `values:`. If a number cannot be resolved from the
   program, do not say it.
5. `--check` until clean, then `--all`.
