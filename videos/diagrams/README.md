# Diagrams

Cutaways. Each is one self-contained HTML page, filmed as itself: the capture
navigates to it, the camera works on it exactly as it does on the app, and
nothing is injected into the program being demonstrated.

A storyboard cuts to one with an action:

```
**Action.** `diagram: { show: effect-site, stage: 2 }`
```

and comes back with an ordinary `open:`, which reloads the scenario. That
reload is deterministic, and the scene's hold covers it.

## The contract

A diagram page must define **`window.setStage(n)`**, and must do nothing on its
own. The capture calls `setStage` and nothing else, so every frame is the beat
the build asked for — never a moment caught mid-animation by accident.

The convention these pages follow: `setStage` writes `data-stage` on `<body>`,
and the CSS does the rest. Appearances and fills are transitions keyed off that
attribute, so the drawing animates itself and the storyboard only has to name
the beat. Stages are cumulative — stage 3 shows what stages 1 and 2 brought in —
because a storyboard reads better as a list of beats than as a list of diffs.

`build.mjs --check` verifies that every `diagram:` names a page that exists and
asks for a whole-numbered stage, so a misspelt name costs a second rather than
half a render.

## Drawing them

- Design at **1280×720**, the capture's own CSS viewport. The frame is
  1920×1080 at a browser zoom of 1.5.
- **Keep every mark above y=620.** The intended-use statement is burnt into
  the bottom of every frame, and it is proportionally *taller* in a 720p draft
  (three wrapped lines, 88 px) than at 1080p (two lines, 68 px). The first cut
  of `effect-site.html` ran its `ke0` arrow to y=690, and the film put the
  strip straight through the one label that beat is named after.
- Type no smaller than about 19 px at that size. These are watched on a laptop
  in a break room.
- **Label a gauge above it, not inside it.** The first version of
  `effect-site.html` put each compartment's name inside its box, and a full
  central compartment then put white lettering on gold — the one pairing this
  palette cannot read.
- They are stanpumpR's own drawings. Use a published figure as a reference for
  what to show, never as something to reproduce.
- **The Fisher/Shafer NONMEM workshop is the exception**, and a large one
  (Shafer, 2026-12-11: *"the files from the NONMEM course will have a lot of
  illustrations that you can tap for the videos"*). Those two documents are
  his own work with Dennis Fisher, and their copyright notice permits free
  distribution with acknowledgment, so a figure from them may be used **as it
  is**, credited on screen, rather than redrawn. Redrawing is still the better
  choice where the drawing has to animate in beats -- `two-sources.html` is
  their Example 1 redrawn for exactly that reason, and it gains a `setStage`
  the original cannot have -- but a figure that only has to be looked at should
  be used, not re-made. He supplied the documents from
  `G:\NONMEMCourse\Documents`; they are not archive papers and have no PMID
  (`docs/video-series.md`, Track 0).

## The pages

| Page | Beats | Used by |
|---|---|---|
| `wordmark.html` | 0 **stanpumpR** &middot; 1 the address, **https://stanpumpR.io** | Episode 1, the conversation |
| `effect-site.html` | 0 the three compartments · 1 the injection · 2 the plasma is not where drugs act · 3 the effect site grows · 4 `ke0`, and the lag | Episode 3, "the effect site" |
| `paper-propofol.html` | 0 the title · 1 the authors · 2 the journal line · 3 the size of the study | Episode 2, the propofol paper |
| `paper-remifentanil.html` | 0 Minto 1997 · 1 what it measured · 2 Eleveld 2017 below it · 3 the lineage arrow | Episode 2, two papers for one drug |
| `parameter-table.html` | 0 the parameters · 1 the `Value` column · 2 the `%CV` column · 3 the tightest and widest rows lit | Episode 2, the two columns |
| `two-sources.html` | 0 the axes · 1 ten true weights · 2 all hundred readings · 3 between people · 4 within one person | Episode 2, the two variabilities |
| `nonmem.html` | 0 the name · 1 the three estimates · 2 UCSF, Sheiner and Beal · 3 the other programs | Episode 2, where the columns come from |

`wordmark.html` is the card the screen holds while the narrators are talking
(Shafer, 2026-12-10: "plain, elegant, but hammers home the name"). The R is
Stanford Cardinal, `#8C1515`, and a fifth larger than its neighbours. Stage 1
grows the address out of the name rather than replacing it, so the name stays
centred while `https://` and `.io` appear on either side of it; the line is
measured after that transition and scaled down if the machine's font resolved
wider than the frame allows. There is deliberately no web font: these pages
are opened from `file://` during a capture, and a font arriving late would
change the card in the middle of a scene.

The five paper and concept pages of episode 2 are a set: a light ground, a
serif for anything that stands for print and the sans for anything that is
stanpumpR speaking, and Stanford Cardinal reserved for the one thing each beat
is about. Two lessons from drawing them, both found by rendering rather than by
reasoning:

- **Give a card no fixed height.** The first cut of `paper-propofol.html` and
  `paper-remifentanil.html` fixed both the height and the position of what
  followed, and a title that wrapped to one more line than expected put the
  study's numbers straight through the journal line. Let the content set the
  height, position what follows below it, and measure the result.
- **Measure the bottom, do not estimate it.** Three of the five pages breached
  the y = 620 line on their first render, one of them by two pixels. A short
  script that opens each page at its last beat, reads every element's
  `getBoundingClientRect().bottom` and reports anything past 620 costs seconds;
  finding it in a finished film costs a quarter of an hour.
