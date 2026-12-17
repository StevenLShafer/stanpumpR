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

### Beginning where a session begins

An episode that opens on a finished plot leaves its drug unexplained — "it
isn't clear how the propofol appeared in the first place" (Shafer,
2026-12-10). So an episode can film the start screen, which is where every
session really begins: `open: "/"` gives the drug menu with nothing ticked,
`choose_drug: propofol` opens that drug's category and ticks it, and
`press_start: true` presses Start and waits for the simulator.

They are two verbs rather than one because every action of a scene fires at
the START of that scene and the frame is then held: a scene that ticked and
started in one go would never show the tick. The drug is named by the value
the dose table will carry (`propofol`), not by the menu's prose label, and
`--check` holds it to a drug that has a Category — which is exactly the set
the menu offers.

The plot area on the start screen shows a message, not a picture, because the
dose table is empty; `waitIdle()` treats a `validate(need(...))` message as a
settled state, since no image is coming. Without that, the first scene waited
two minutes and then aborted the render.

### Two narrators

An episode may have more than one voice (Shafer, 2026-12-10: his narrator and
Tom Henthorn's, talking to each other and to the viewer). Each is declared
once in the frontmatter and a scene names one in prose:

```yaml
voices:
  claude:
    speaker: Claude Shafer
    for: Steven L. Shafer
    self: true
  tom:
    speaker: Claude Henthorn
    for: Thomas K. Henthorn
    short: Henthorn      # what the captions call him
    approved: false
    # id: ${TOM_HENTHORN_VOICE_ID}   # only for a voice voice.json lacks
```

```markdown
**Speaker.** Tom
```

**How they introduce themselves, and where the joke stops.** Episode 1 opens
on a Bond riff -- *"Hello, I'm Shafer. Claude Shafer. I go by Steve"* -- and
that is the ONLY episode it appears in (Shafer, 2026-12-11: *"the Bond riff is
only funny the first time. After that, it will be annoying"*). Every episode
after it opens formally: **"Hello, I'm Professor Claude Shafer"**, and where
there is a guest, **"Professor Claude Henthorn"**. The names themselves do
repeat, deliberately: by then *Claude Shafer* and *Claude Henthorn* are an
inside joke with the regular viewer, and a joke of that kind improves with
use where a catchphrase does not.

The first names still have to be established, because every episode is
somebody's first and the dialogue runs on them -- *"Steve, I have
anaesthetised a great many people"*. One short clause does it (*"We answer to
Steve and Tom"*); the gag is what is retired, not the information.

A scene that names nobody is the first voice declared, so a one-narrator
episode needs neither block. The name may be the key (`tom`), the first name,
or the name on screen. A speaker nobody declared is an error and never a
fallback: a Tom line spoken in Claude Shafer's voice is a worse failure than
a build that stops, because nobody would notice until the film was watched.
In an episode with two voices the captions name the speaker on the first line
of each scene, which is the only way a deaf viewer can follow a conversation.
They use `short:`, which is a decision and not something to derive: SHAFER and
HENTHORN (Shafer, 2026-12-10), the register the literature names them in, and
the one that still reads correctly when a third and fourth person join. The
fallback — the first word of `for:` — guessed STEVEN and THOMAS.

**Where the voice ids live.** `videos/build/voice.json` holds one entry per
narrator under the same key the storyboard uses — `claude` is
`casSekC9D0wPoQKOX3ct` (chosen by Shafer on 2026-12-10) and `tom` is
`aCHwGH5M3VmfObwm1s2k` (chosen by Shafer on 2026-12-16, replacing
`FAgXYC9Jc2uAtq0Q9QtY`) — so thirty-one episodes need not retype them, and a
voice id is an identifier rather than a credential, which is why it is in the
repository and the API key never is. An `id:` written out in the storyboard
wins, then a `${VARIABLE}` it names *if that variable is set*, then the
registry. That order is what lets a voice which has not been made yet stay
out of the source: the storyboard names the variable, and until somebody
exports it or the registry gains the key, the build says whose voice is
missing and stops. Looking a key up under its own name is a registry and not
a fallback — `voices.tom` can only ever answer for Tom.

**`approved:` is not paperwork.** A voice with a `for:` speaks in a real
person's name, in a voice built to sound like them, and those words are put
in their mouth in public. `--check` warns while a storyboard is a draft; the
voice stage *refuses to synthesize* an unapproved person's lines. Set
`approved: true` when that person has read the script — not when you are
confident they would agree with it, and not because somebody handed you their
voice. The author of the series does not approve himself (`self: true`).

**The reading copy is what you send them.** `approved:` asks whether a person
has read their lines, and nobody should have to read them past a camera move:

```
node videos/build/script.mjs 2                        # the whole episode, as prose
node videos/build/script.mjs 2 --only "Claude Henthorn"  # their lines, in context
```

It writes `videos/out/Episode_NN_script.md`: who speaks, what is behind them,
and what they say, with the pronunciation notes (`[schedule|shed-yool]`)
resolved to the word a reader sees. `--only` keeps one voice's scenes whole
and reduces every other scene to a line of context, so the lines still read in
sequence, and it reports the word count for **that voice** rather than for the
episode -- what a guest wants to know is how much they have to say. It
computes nothing: the storyboard is the source, edits go there, and if the two
ever disagree the storyboard is right.

**`--allow-unapproved`** records the draft anyway, which is how the person
gets something to read in the first place. It has to be asked for by name on
every run, it names whose leave is missing, and it says that what it has made
is not to be published. It is not the approval and does not become one.

Everything that is not a directive is spoken, in order, as written. The
frontmatter carries the episode's identity, the scenario it loads, the
`documents:` it must stay true to, and the `values:` resolved from the package.
`videos/build/storyboard.mjs` is the only parser; the R tests read the
storyboards through it rather than reimplementing the format.

`cache/` and `out/` are not committed.

**Where a finished film goes: `VIDEO_OUT`.** By default `videos/out/`, which
is gitignored and sits inside a **worktree** -- a disposable copy that gets
archived or cleaned up. The storyboards are in git and a reading copy
regenerates in a second, but a film costs a quarter of an hour and the credits
to synthesize its narration, and for a while the only copy of two rendered
episodes was in exactly that place. Set `VIDEO_OUT` in `.env` to a synced
folder and the films, their subtitles and the reading copies are written there
instead:

```
VIDEO_OUT=D:/My Drive/stanpumpR Videos
```

`.env` is gitignored and is searched from the repository root up to the main
checkout, so one setting can serve every worktree -- but a worktree with an
`.env` of its own shadows the parent entirely, because the first file found
wins. Unset, or set to nothing, and the output goes where it always did.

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

Where a spoken number comes from — `values.<name>.from`, resolved by
`videos/build/values.R` against the episode's own patient, which is the one its
`scenario:` opens with and not the library's reference man:

| `from` | Reads |
|---|---|
| `library` | a `column` of the drug's `drugDefaults_global.csv` row |
| `drug` | a `field` of the drug's PK set, built for this episode's patient |
| `dose` | `per_kg` × this patient's weight |
| `scenario` | a `field` of the covariates the scenario opens with |
| `engine` | a `field` (column) of a simulation of the episode's own scenario |

`engine` exists because episode 4 is about a number the program computes rather
than one it stores: *Time until threshold* is a column of the simulation, not a
library value. Give it the `drug`, the `field` (a column of the run's `$wide`:
`Plasma`, `Effect Site`, `Recovery`), and either `at:` a time in minutes or
`reduce: max` / `reduce: at_max`. The scenario is simulated once per episode and
reused, with `plotRecovery = TRUE`.

A value read `at:` a time must land on a point of the simulation's own time
line; it is never interpolated between two of them, and asking for a time that
is not on the line is an error rather than a guess. That is not fussiness. This
episode's plot draws no point at all between 33.55 and 40.89 minutes, and the
threshold crossing is at 38.69 — so a number interpolated there would be wrong
by minutes while looking entirely plausible, which is the exact error the
feature being filmed exists to avoid.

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

`VIDEO_FFMPEG` and `VIDEO_CHROMIUM` name particular binaries. Playwright also
bundles an ffmpeg, and `ffmpegPath()` falls back to it, which is what lets
`--capture` record on a machine whose browser-asset CDN is unreachable. **But
that build is minimal**: it is configured `--disable-everything` with `pad`,
`crop` and `scale`, muxes webm and image2, and carries no audio at all, because
all it exists for is turning Playwright's own recording into a `.webm`. It can
record the silent cut. It cannot measure a clip and it cannot assemble an
episode.

It is the **last** resort, and for a while it was the first: `ffmpegPath()`
looked in Playwright's cache before the PATH, so installing a full ffmpeg
changed nothing and the build quietly kept using the one that cannot finish.
A whole render went to the capture — thirteen minutes of real-time playback —
and fell over in the assembly on a missing `adelay`. Two things stop that
happening again. `ffmpegPath()` prefers an ffmpeg on the PATH that can
actually do the work, and `--assemble` asks `ffmpegCanAssemble()` **before the
capture starts**, so a build that cannot finish says so in a second rather
than at the end. That check tests what the assembly uses — the `adelay`,
`amix`, `drawtext` and `scale` filters, an mp3 decoder, libx264, and aac or
libmp3lame — not merely whether a clip can be read, which is what the older
`ffmpegHasAudio()` tested and was not enough to catch this.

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

### Moving to another machine

Everything that defines an episode is in git: the storyboards, `voice.json`,
`plot-geometry.json`, the build and its tests. Four things are not, and only
one of them is worth carrying.

| Not in git | On the new machine |
|---|---|
| `videos/cache/audio/` | **Copy it.** 208 clips, 68 MB as an uncompressed `tar`. |
| `.env` | Recreate it — `npx @elevenlabs/cli@latest onboard init`, then add `VIDEO_OUT`. Never copy it across anything that logs. |
| `videos/build/node_modules/` | `npm install && npx playwright install chromium`. |
| R, and the package's own library | Install R, then `renv::restore()`. `--values` is the only stage that needs them, but every spoken number comes from it. |
| the rest of `videos/cache/`, and `videos/out/` | Nothing. Scratch, logs and renders, all rebuilt; the finished films are on Drive already. |

The audio cache transplants exactly, and by construction rather than by luck:
its key is the sha256 of the model, the voice id, the voice settings, the design
prompt and the text (`cacheKey()` in `videos/build/voice.mjs`), with no
machine-specific part anywhere in it. The same storyboard on another computer
therefore hashes to the same filenames and re-synthesizes nothing. Without the
copy, the first render there re-speaks all 208 clips: twenty minutes of API
calls, and real credits, for audio that was already right.

Do not copy a worktree folder across. A worktree's `.git` is a pointer back to
the checkout that made it, so it arrives broken — clone the repository on the
new machine and add a worktree there, or simply check the branch out.

### An American script in a British voice

The narrator is British. **The words are American**, and that is a decision,
not an oversight (Shafer, 2026-12-10):

- **anesthesiologist**, never "anaesthetist". In Britain the two mean the same
  thing; in the United States an anaesthetist is a *nurse*, not a physician,
  and the audience for these films is American residents. The word has to be
  right for the room it is played in.
- **mathematics**, never "maths".

So: American vocabulary, British mouth. Which leaves the words that are spelled
the same in both and said differently — and for those, the only lever this
model responds to is the spelling.

**Spell for the mouth with `[written|spoken]`.** The voice is given the second
form, the caption the first, and nothing else in the build can tell the
difference:

```
the brain is on its own [schedule|shed-yool]
```

The respelling used to go straight into the narration, which meant straight
into the `.srt` as well: episode 2's subtitles read "shejule" twice — a
misspelling on screen bought in exchange for a correct sound. The notation is
what separates the two readings, and `words()` counts the written form, so a
respelling cannot quietly move an episode against its fifteen-minute ceiling.

Which respelling works can only be settled by **listening**. `synthesize()` in
`voice.mjs` takes a bare string, so a test line costs one short clip; record
the candidates and compare. `shed-yool` was chosen that way, from `shejule`,
`shedjule`, `shed-yool` and `SHED-yool`.

Two things that did **not** work, so they are not worth trying again: telling
the voice in its ElevenLabs description to use British pronunciation (no
measurable change), and relying on the model to infer it from the accent. If
spelling ever stops being enough, the next lever is a pronunciation dictionary
with phoneme rules, which needs one of the Turbo or Flash English models rather
than `eleven_multilingual_v2`.

The words in these two scripts whose pronunciations diverge: **laboratory**,
**route**, **research**, **either**, and the **anaesthetic/anesthetic** vowel.
Of the twenty-two in the list at angmohdan.com that Shafer pointed at, only
*either* appears here — that list is about scones and tomatoes. It does
corroborate `SHED-jool` for the British *schedule*, and it is a blog rather
than a reference: it gives American *neither* a British final vowel.

### The model, and what moving to v4 changed

The series is synthesized with `eleven_v4` (Shafer, 2026-12-13), named in
`voice.json` and overridable for one run with `ELEVENLABS_MODEL`. It replaced
`eleven_multilingual_v2`, and three things follow from the move.

**Square brackets are audio tags now.** On v2 the model spoke what was inside
them; on v4 and v3 a bracket is an instruction — `[exhales]`, `[sighs]`,
`[softly]`, `[pause]` — placed immediately before the words it colors and
holding until the next one. That is the only way a breath gets into the
narration at all, which is why the move was made. The cost is that a tag the
model cannot perform is **dropped rather than refused**: a bare `[like this]`
would take its words out of the film with no error anywhere. `--check` refuses
one while the model takes tags; the `[written|spoken]` notation is resolved
before the check sees it and is unaffected.

**Pronunciation can be IPA between slashes** — `/ʃɪˈvɔːn/` — rather than a
respelling. The respellings above still work and are still what the episodes
use; IPA is the lever to reach for when one of them will not sit.

**Two of the four voice settings are gone.** v4 takes `stability` and
`similarity_boost` only: `style` is v2 and v3's, and `use_speaker_boost` exists
on `eleven_multilingual_v2` alone. `voice.json` deliberately keeps all four, so
that going back to v2 restores the register §7.2 specifies, and `voice.mjs`
drops the two v4 does not take at the single point where the settings are read
— the same reading that keys the cache, so the key cannot come to describe
audio the model would not produce. v4 also drops SSML, so `<break time="1.0s"/>`
is no longer available; use `[pause]` or an ellipsis.

One thing v2 was better at: it is the more stable model on very long-form
generations. That matters less here than it sounds, because the build
synthesizes one clip per scene — the longest is well under a minute — rather
than a film in one request.

### The breath at a turn

A speaker change carries an in-breath (Shafer, 2026-12-13, having heard five
versions of one exchange). `breathFor()` prepends `[inhales]` to the SPOKEN
text of any scene whose speaker differs from the scene before it, and
`pause_after` on the scene before is **0**, so the breath is what fills the gap
rather than being added on top of it.

Three things about that, each of which cost a measurement to learn:

**It is the incoming speaker's breath, not the outgoing one's.** The audible
breath in conversation is the inhale taken before the first word, which is
exactly why it works as a turn cue — a listener hears it and knows a turn is
coming before it arrives. An exhale after the previous line reads as a sigh.
So the tag goes at the head of the incoming line.

**`[inhales]` is undocumented and `[exhales]` is, and the undocumented one is
right.** On this voice `[exhales]` gives about 0.85 s of decaying sound before
the line — a sigh, which delays the answer. `[inhales]` gives 0.4 s at −22 to
−28 dB, a clean 0.1 s beat, then speech at −6 dB. Measured in 0.1 s windows,
not assumed. Do not "correct" it to the documented tag without listening to
both again.

**It is added to the spoken form only.** The caption must not read
`[inhales]`, the runtime estimate must not count it as a word, and `--check`
must go on refusing a bracket somebody writes into the narration itself. The
`written`/`spoken` split that `[written|spoken]` already needed is what makes
that free.

What this does **not** fix: the pauses that are not at a turn, which are most
of them. Episode 1 carried 69.5 s of `pause_after`, of which 16.0 s was at a
speaker change; episode 2, 59.5 s of which 16.5 s. Episode 3 has one narrator
and so has no turns at all, and none of its 60 s is touched. The remaining
silence sits between one person's own sentences and is a separate decision.

### Draft first, at 720p

```
node videos/build/build.mjs --episode 2 --all --draft
```

`--draft` renders at the size the capture was recorded at — 720p, for the
usual 1920×1080 at zoom 1.5 — and encodes it fast (`veryfast`, CRF 26).
Shafer, 2026-12-10: *"the renderings should first be at a lower resolution,
perhaps 720p ... for debugging videos help turn them around more quickly."*

It is the right size for the job twice over. Nothing is scaled, so a draft
shows exactly the pixels the browser drew and a layout fault cannot hide in a
resample; and there are 2.25 times fewer of them to encode. `VIDEO_PRESET` and
`VIDEO_CRF` still win over the draft's defaults if you want to pin either.

### Cutting away to a diagram

Some things are better drawn than demonstrated. `videos/diagrams/` holds one
self-contained HTML page per cutaway, and a scene cuts to a beat of one:

```
**Action.** `diagram: { show: effect-site, stage: 2 }`
```

Coming back is an ordinary `open:`. See `videos/diagrams/README.md` for the
contract a diagram page keeps and the rules for drawing one.

### Where the plot's parts are: `plot-geometry.json`

The plot is a PNG the server renders, so a panel, an axis strip or the legend
is a rectangle of that image and not a DOM node anything can query. Those
rectangles live in `videos/build/plot-geometry.json`, as fractions of
`#PlotSimulation`, and they are **measured, never typed**:

```
node videos/build/calibrate.mjs --scenario propofol-bolus --panels propofol
node videos/build/calibrate.mjs --verify --minutes 1.6     # look at the result
node videos/build/calibrate.mjs --verify --composition collapsed
node videos/build/calibrate.mjs --diagnose                 # what the image is made of
```

`calibrate.mjs` opens the app at the capture's own viewport, reads the plot
image's pixels, and finds each panel by its **axis lines**: `R/app_run.R` calls
`ggplot2::theme_update()` with a white `panel.background` and a black
`axis.line`, so every panel is bounded left and below by a black line as long
as itself, and nothing else in the plot draws a continuous black line of that
length. The time axis is then exact rather than fitted, because
`R/simulationPlot.R` draws `coord_cartesian(xlim = c(minimum, maximum))` with
`scale_x_continuous(expand = c(0, 0))`: the panel's left edge **is** Min time
and its right edge **is** Max time, so a `hover` at a named minute is an
interpolation and not a guess. `hoverPlot()` reads Min and Max off the live
sliders, so an episode that lengthens its plot still hovers where it says.

The file holds **one measured set per composition** (below), because the
fractions depend on the device size the plot is drawn at: ggplot's layout is in
points, so the axis strips take a different share of a different plot. Measured
here, the y axis strip is 14.4% of the 464 px plot and 5.8% of the full-width
one. A single set would aim the camera at the wrong rectangle in one of the
two, so `geometryFor()` returns the set in force and **nothing** for a
composition nobody has calibrated — `focus`, `hover` and `highlight` then warn
and leave the frame alone, which is visibly wrong rather than quietly wrong,
and `--check` refuses the episode before a render rather than after one.

Two reasons it is a script and not a hand-measured file. The fractions are
valid only for one viewport: **change it and run this again.**
And the file rots silently. The first version of this script looked for
ggplot's default grey panel background and found none, because the theme is set
in `R/app_run.R`, two thousand lines from the plotting code, with nothing
connecting the two. That is what `--diagnose` is for: it prints the commonest
colours and the longest black runs, so the next time the theme moves the answer
is one run away instead of a guess.

The file that this replaced had been measured by hand, and it was wrong in a
way no reader could have seen: its panel box was the whole drawing, and its
right edge sat about ten pixels inside the real one.

### Looking at the finished film

Playwright's bundled ffmpeg is what `assemble.mjs` runs, and it is a stripped
build: it can MUX mp4 (libx264 and aac are in it) but it cannot DEMUX one.
`ffprobe` or `ffmpeg -i` on the finished film through that binary reports
`Invalid data found when processing input`, which looks exactly like a corrupt
render and is not. Use a full ffmpeg for probing and for pulling frames; the
film's own bytes are the check that settles it (`ftypisom\x00\x00\x02\x00isomiso2avc1mp41`
at the head, and an `ilst` metadata atom at the tail, which ffmpeg writes only
once the moov is in).

The audio comes out of the assembly at 160 kb/s, which on a fourteen-minute
film is 16 MB of a 36 MB file. For a copy to watch on a phone, re-encode the
narration and copy the picture:

```
ffmpeg -i Episode_01.mp4 -c:v copy -c:a aac -b:a 64k -ac 1 -movflags +faststart out.mp4
```

36.4 MB to 25.8, at 1920x1080 with the picture untouched.

### Giving the plot the frame: `panels:`

The plot is a card between two sidebars — the options at 300 px and the dose
table at 450 px (`R/app_ui.R`) — so in the capture's 1280 px page its drawing
area is 281 CSS px, **22% of the frame**, and the curve is the thing a resident
is meant to read. Both sidebars carry bslib's own collapse arrow, so a scene
can ask for the plot to be given the width:

```
**Action.** `panels: collapsed`     both folded away; the plot fills the page
**Action.** `panels: open`          back as the program opens
```

Measured: the data area goes from 281 to 967 CSS px, **3.4x wider**, 76% of the
frame. It is a real click on the program's own arrow and not a style injected
for the film, so what the viewer is shown is a thing they can do themselves —
and episode 1 says so as it happens, because an arrow nobody mentions is an
arrow nobody finds.

A navigation puts the composition back to `open`: a fresh page is a fresh
program. `panels:` runs **after** an `open:` on the same scene and **before**
the camera, since it changes the shape of the page the camera is about to
frame, and changes which measured set of fractions is in force.

Three things the verb has to get right, all of them in `capture.mjs` rather
than in the storyboard:

- **The arrow is a layout's own.** `:scope > button.collapse-toggle`, because
  the options layout *contains* the dose table's layout: a plain
  `querySelector` on it descends into `.main` and returns the dose table's
  arrow, so the options sidebar would never move and the dose table would be
  toggled twice.
- **The size pin comes off.** `pinPlotSize()` makes Shiny believe the plot is
  a fixed size so a camera move cannot trigger a re-render; a composition
  change is the one time a re-render is wanted, so the pin is lifted, the
  camera cleared, the fold performed, and the pin put back at the new size.
- **A sidebar already as the scene wants it is not clicked**, or the scene
  would unfold the furniture it asked to be rid of (`panelsToToggle()`).

**`focus: <panel>` is the wrong camera in the collapsed composition.** It
frames a panel's *data area*, and the axis strips are outside it: at this width
the panel is nearly the whole drawing, so a frame on it ends inside the y axis
numbers — the very axis the narration is usually naming. Use `focus: plot`,
which is the whole drawing, strip and axes and legend and all. (In the narrow
composition this did not show, because the 3.2x cap put the frame well inside
the panel either way.)

### The camera never cuts a block of text in half

The plot is 464 CSS px wide in a 1280 px page, so at the camera's 3.2x cap the
frame is about 400 px whatever region a scene asks for. A frame centred on the
curves therefore ends in the middle of the legend, and the first full render of
episode 2 filmed `prop...`, `Plas...`, `Effec...` for most of its length.

Widening that one region would have hidden the fault rather than fixed it:
`focus: xaxis` slices the same legend from the same cause. So the rule lives
where the framing does — `unsliced()` in `capture.mjs` shifts the frame by the
smallest amount that leaves no text block half in it, taking the block in whole
or leaving it out, whichever is the shorter move, and declining altogether when
the move would be more than half the frame and so would carry the camera off
its subject. The zoom is untouched; once the plot is given more of the frame the
rule stops firing by itself — which is what `panels: collapsed` above does, and
why the collapsed composition needs no shifting at all. **The regions in `plot-geometry.json` describe the
plot, and nothing in them is widened to suit the camera.**

### The hover readout, and why hover scenes are filmed unzoomed

`hover` moves the pointer onto a curve and stanpumpR answers with a tip beside
it — `Time: 1.3 minutes`, `propofol Ce: 8 mcg/ml`. Two things about it decide
how a hover scene can be shot.

The camera must settle first. `app.js` draws the tip only while the pointer is
inside the plot and takes it down on `mouseleave` — and a camera move slides
the plot out from under a pointer that has not moved. `buildTimeline()`
therefore emits `focus` **before** `hover`, which is the order a person would
use anyway. Until it did, every hover scene had its readout wiped by its own
camera, at every zoom including none, and the shot was a pointer resting on an
unchanged picture.

It arrives late. `hoverOpts` debounces by 500 ms and then the answer comes from
the server, so a hover filmed with a 600 ms hold shows a pointer resting on a
picture that never changes — which is what the first verification runs did.
`hoverPlot()` waits for the tip before the scene goes on, and says so when it
never comes. The pointer also arrives in motion and asks twice: `app.js` draws
the tip only while the pointer is inside the plot and sets that on
`mouseenter`, so a single jump to the target can land without the app ever
believing the pointer came in — which is what the **first** hover of a session
did in every verification run, while the second and third were fine.

And it cannot be zoomed. `#hover_info_box` is `position: fixed`, which resolves
against the nearest transformed ancestor — and the camera is a transform on
`<body>`. `app.js` places the tip at the pointer's **viewport** coordinates, so
under a camera at scale *s* and offset *t* it lands at `t + (pointer + 10) * s`
instead of beside the pointer: at a 3.2x zoom that is some 300 px to the right
and below the bottom of the frame. **A scene with a `hover` is filmed at
`focus: full`**, where the tip is exactly where a user would see it. Do not
"fix" this by moving the tip from the capture: a camera move may change what is
on screen and must never change what the page does.

### What the composition costs the camera

The plot is 464 CSS px wide in a 1280 px page — about a sixth of the frame —
and its whole drawing, axis labels and legend included, is 442 px. At the
camera's 3.2x cap a frame is 400 px. **So no zoomed frame can hold the whole
plot**: aim at the curves and the legend is cut, shift off the legend and the
y-axis numbers lose their first digit — `20` films as `0`, which is worse than
either.

Until the plot is given more of the frame, a scene that wants the graph asks
for `focus: plot`, the whole drawing at 2.59x, with everything whole. The
storyboards say `focus: plot` for that reason and not from preference;
`focus: curves` and the panel regions are still measured and still right, and
become useful the moment the composition changes. Collapsing the sidebar and
the dose panel during capture would roughly double the plot's width and make
every tighter framing legible — that is a decision about how the films should
look, not a defect, and it is still open.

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
