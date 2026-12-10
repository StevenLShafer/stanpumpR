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
them, and neither does measuring a narration clip: an MP3 states its own length
in its frame headers, so `videos/build/mp3.mjs` reads it with nothing
installed. That matters more than it sounds — see below.

Both have to be installed once, and a machine that runs the rest of this
repository's browser tests still will not have what `--capture` wants:

```
cd videos/build && npm install && npx playwright install chromium
```

`npx playwright install` is not optional and not covered by `npm install`.
Browsers live in one cache per machine (`~/AppData/Local/ms-playwright`) keyed
by Playwright's own build number, not by the npm version, so a cache another
tool populated can hold every browser and still not hold this one: on
2026-12-10 the first capture of episode 1 died on `chromium_headless_shell-1255`
with 1248 sitting beside it. Install only `chromium`; firefox and webkit are
another 400 MB of nothing this uses.

For ffmpeg, any full build will do, and on Windows the curated manifests are
the easiest way to a verified one:

```
winget install --id BtbN.FFmpeg.GPL.9.0 --exact
```

That is a portable package — a hash-checked zip and a PATH alias, removable
with `winget uninstall` — and on Windows on ARM winget resolves it to a native
`winarm64` build rather than something that runs under emulation, which on a
twelve-minute 1080p render is the difference between minutes and an afternoon.
It needs libx264, libmp3lame, aac, and `drawtext` (so freetype), which the GPL
static builds have; `ffmpeg -encoders` and `-filters` will say.

`VIDEO_FFMPEG` and `VIDEO_CHROMIUM` name particular binaries. Playwright
bundles an ffmpeg and `ffmpegPath()` will fall back to it, which is what lets
`--capture` record on a machine whose browser-asset CDN is unreachable. **But
that build is minimal**: it demuxes only webm and matroska, muxes only webm and
image2, and carries no audio decoder whatever, because all it exists for is
turning Playwright's own recording into a `.webm`. It can record the silent
cut. It cannot measure a clip and it cannot assemble an episode. `--assemble`
therefore needs a real ffmpeg, and `ffmpegHasAudio()` is how the build can tell
the difference rather than producing something quietly wrong.

`VIDEO_PRESET` and `VIDEO_CRF` set the x264 preset and quality, and default to
`slow` and `20`: a film published once and watched many times should be encoded
slowly. A draft is the opposite — watched once, to see whether the choreography
works and whether the narration lands on the frame it describes, then thrown
away — so `VIDEO_PRESET=veryfast VIDEO_CRF=23` is the setting for that, and
neither applies unless it is asked for. Both are validated in `assemble.mjs`
rather than by ffmpeg, so a typo fails before a render and not during one.

That last point is the lesson of this file. Measuring used to shell out to
ffprobe, fall back to ffmpeg, and fall back to the assumed speaking rate — and
on the laptop this was written on all three fell through silently, so every
clip came back at exactly the assumed rate and the timeline went on calling
itself measured. A build that guesses and says it measured cannot be caught by
watching the output, which is why `clipDuration()` returns `measured` and
`narrate()` says out loud how many clips were only estimated.

**The API key never reaches the repository.** `voice.mjs` reads
`ELEVENLABS_API_KEY` from the environment and nothing else: it is never in the
source, never logged, never echoed, and never passed on a command line. Set it
one of two ways.

Export it, which is what CI and a render box should do, since an exported
variable always wins; or keep it in a `.env` file, which is what
`npx @elevenlabs/cli@latest onboard init` writes. `.env` is ignored by git
(`.gitignore`), and `videos/build/env.mjs` is what loads it — an env file is
only a file, and nothing reads it unless something does, which is the one way
this setup fails silently. The loader looks for `.env` at the repository root
and then up to three parents, so one file in the main checkout serves every
worktree under it; `VIDEO_ENV_FILE` names another. It fills only variables that
are unset, and returns the names it filled, never the values.

To check a key without opening the file: `elevenlabs onboard check --env-path
.env`. On Windows on ARM that CLI has no published build — its npm package
ships every platform but `win32-arm64` — so fetch the `win32-x64` tarball and
run the `.exe` under emulation, which works.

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

### The camera must not change what the app measures

The camera is a CSS transform on `<body>` (`docs/video-series.md` §3.4), and
Shiny sizes a plot from `getBoundingClientRect()`, which reports the
**transformed** box. So while the camera is zoomed the app believes its plot
has grown by the zoom factor, and the next thing that reaches the server
re-renders the plot at that size: the new image overflows its container by the
zoom, and the camera is left looking at white margin until something re-renders
it unzoomed.

That is how the first full render of episode 1 came out **21% pure white** —
130 seconds of it in one stretch, beginning at the first `hover` — with every
stage of the build reporting success. `pinPlotSize()` in `capture.mjs` fixes
the plot's reported size for the length of the capture, so a camera move can no
longer provoke a re-render; `focusOn()` measures with the transform cleared, so
it sees the same number and the fractions in `plot-geometry.json` stay valid.

The general rule, for anything added to the camera: **a camera move may change
what is on screen and must never change what the page reports about itself.**
If a zoom has to be bigger than the 3.2x cap, raise the cap — do not reach for
anything that alters layout.

## Writing an episode

1. Copy `episodes/02-first-simulation.md`.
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
