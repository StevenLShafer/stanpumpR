# The stanpumpR video series

One manifest per episode. The build renders audio, drives the app, and
assembles the film. **Nothing here is recorded by hand**, so when the program
changes the videos are rebuilt rather than re-recorded
(`docs/video-series.md` is the production guide, the curriculum and the
decisions behind this).

```
videos/
  episodes/<nn>-<slug>.md      the storyboard: the episode itself
  build/                       the pipeline
  cache/audio/<sha256>.mp3     synthesized narration, keyed by text + voice
  out/Episode_<nn>.mp4         the film, and its .srt
```

## The storyboard is the episode

An episode is a document, not a data file: Markdown so GitHub renders it, YAML
frontmatter for what the build needs, one `##` section per scene. Edit the
narration freely — including to add a wisecrack; the directives are the
bold-labelled lines, so prose edits cannot break the machinery.

```markdown
## 16. apply

**On screen.** Apply Changes is clicked. The plot redraws.
**Action.** `click: { label: "Apply Changes" }` `wait: idle`
**Hold.** `pause_after: 2.5`

And nothing happens. Which is not a fault; it is the program being careful.
Edits to the dose table are a draft until you click Apply Changes.
```

Everything that is not a directive is spoken, in order, as written. The
frontmatter carries the episode's identity, the scenario it loads, the
`documents:` it must stay true to, and the `values:` resolved from the package.
`videos/build/storyboard.mjs` is the only parser; the R tests read the
storyboards through it rather than reimplementing the format.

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
- every page named in `documents:` exists in `inst/app-help/`, and every
  `page#segment` names a heading that page really has, so an episode cannot
  outlive the documentation it describes;
- the first scene declares a conflict of interest and the last thanks the
  viewer and gives steven.shafer@stanford.edu for comments;
- every UI string a scene quotes (`click`, `panel`, `field`) exists in `R/` or
  `inst/www/`;
- every `{{value}}` in narration is declared in `values:` and actually resolves
  against the package — a renamed column or PK field fails here, not at the
  render;
- the episode is within the fifteen-minute ceiling (shorter is fine);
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
| `--audio` | `ELEVENLABS_API_KEY` | The voice is `videos/build/voice.json` (an id, not a credential). Caches by sha256 of (text + voice), so only changed scenes cost money. Records each clip's exact duration. |
| `--capture` | `require('playwright')`, Rscript | Starts the app from this working tree and records the scenes timed to the audio. |
| `--assemble` | `ffmpeg` | Lays the clips on the timeline (never concat: the pauses are silence), muxes, writes `.srt` from the manifest, burns the intended-use strip and the build stamp. |

Playwright and ffmpeg are external prerequisites, as they are for
`tests/playwright/` and the Visualizer's own test suite. `--check` never needs
them. Playwright bundles an ffmpeg for its video recorder, and the build will
use that one where the system has none — which is what makes this work on a
machine whose browser-asset CDN is unreachable. `VIDEO_FFMPEG` and
`VIDEO_CHROMIUM` name others.

**The API key is never written down.** Set `ELEVENLABS_API_KEY` in the
environment; it is not committed, not logged and not echoed, and `.env` is
ignored by git.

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

1. Copy `episodes/01-first-simulation.md`.
2. Pick the scenario it loads. There are 75; `?scenario=<id>` opens one
   directly, which is both how the episode avoids typing on camera and how the
   capture stays reproducible.
3. Name in `documents:` the help pages — or `page#segment` anchors — the
   episode must stay true to.
4. Write the narration in the register `docs/video-series.md` §7.2–7.3 sets out:
   British, warm, a little bemused; short sentences; understate the surprise.
5. Put every number in `values:`. If a number cannot be resolved from the
   program, do not say it.
6. `--check` until clean, then `--all`.
