---
# The storyboard IS the episode: edit the narration here (wisecracks welcome),
# and the build follows. videos/README.md explains the format.
episode: 4
slug: time-until-threshold
title: Time until threshold
track: Reading the plot
kind: app
standalone: true
runtime_max_minutes: 15
scenario: rocuronium-recovery

# The written documentation this episode must stay true to. A pull request
# that changes one of these pages is a pull request that has to look here
# (videos/README.md, "Checked against the documentation").
documents:
  - models/recovery
  - graph-options
  - reading-the-plot
  - drugs/rocuronium
  - scenarios/rocuronium-recovery

voice:
  id: ${CLAUDE_SHAFER_VOICE_ID}
  register: >
    British, aristocratic, warm, faintly bemused. Received Pronunciation.
    Unhurried. Amused by the pharmacology, never at the viewer.

viewport:
  width: 1920
  height: 1080
  zoom: 1.5

# Every number spoken is resolved from the package at build time; none is
# typed here. The three engine values are read off a simulation of this
# episode's own scenario, which is why `from: engine` exists at all.
values:
  dose_mg:
    from: dose
    drug: rocuronium
    per_kg: 0.6
    format: "%.0f"
  weight:
    from: scenario
    field: weight
    format: "%.0f"
  age:
    from: scenario
    field: age
    format: "%.0f"
  threshold:
    from: library
    drug: rocuronium
    column: endCe
    format: "%.0f"
  band_low:
    from: library
    drug: rocuronium
    column: Lower
    format: "%.0f"
  band_high:
    from: library
    drug: rocuronium
    column: Upper
    format: "%.1f"
  units:
    from: library
    drug: rocuronium
    column: Concentration.Units
    transform: concentration
  tpeak:
    from: drug
    drug: rocuronium
    field: tPeak
    format: "%.1f"
  recovery_minutes:
    from: engine
    drug: rocuronium
    field: Recovery
    at: 0
    format: "%.0f"
  peak_ce:
    from: engine
    drug: rocuronium
    field: Effect Site
    reduce: max
    format: "%.1f"
---

# Episode 4 — Time until threshold

> The program will tell you when the concentration comes back down. It will
> not tell you when the patient twitches, and the difference is the episode.

## 1. cold-open

**On screen.** The simulator with the rocuronium case already loaded: one dose row, the two curves, and a thin black line already drawn across the panel.

**Camera.** `focus: full`

**Action.** `open: "?scenario=rocuronium-recovery"` `wait: idle`

**Hold.** `pause_after: 2`

Hello, I'm Professor Claude Shafer. The voice is synthetic; I speak for Steve
Shafer, who wrote stanpumpR. Before we begin, a word of disclosure: he has no
conflicts of interest to declare, and nor, being a computer, have I. Now.
You gave rocuronium at the start of the case, and the surgeon has just said
the words every anesthesiologist distrusts: twenty more minutes. Can you give
another dose, or is this patient about to move? You have, I suspect, answered
that question from the clock on the wall and a feeling in your bones. There
is a number underneath it, and in the next quarter of an hour I shall show
you where the program draws it, what it actually means, and — rather more
important — what it does not.

## 2. the-case

**On screen.** Zoom to the dose table: rocuronium, time zero, the dose in milligrams.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 1.5`

Here is the whole case, which is deliberately dull. One row. Rocuronium, at
time zero, {{dose_mg}} milligrams — six-tenths of a milligram per kilogram in
a {{weight}}-kilogram, {{age}}-year-old man, which is to say an ordinary
intubating dose given to an ordinary patient. Nothing else happens for two
hours. If a program cannot be useful about this case, it cannot be useful
about anything.

## 3. the-two-curves

**On screen.** The rocuronium panel: the plasma spike, and the effect site rising behind it to its own later peak.

**Camera.** `focus: { on: curves }`

**Hold.** `pause_after: 2`

And here are the two curves you met last time. Plasma leaps and begins falling
almost at once. The effect site — the brain, or here the neuromuscular
junction — climbs behind it and peaks later, at {{tpeak}} minutes, at
{{peak_ce}} {{units}}. The shaded band is {{band_low}} to {{band_high}}, the
concentrations at which this drug is usually doing its work. Everything that
follows is about the moment the effect site comes back down through the bottom
of that band, because that is the moment your patient's diaphragm takes an
interest in the proceedings.

## 4. where-the-switch-is

**On screen.** Graph Options opens in the sidebar, with **Time until threshold** already ticked.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `click: { label: "Graph Options" }` `wait: idle`

**Hold.** `pause_after: 1.5`

That black line did not arrive by accident. Open Graph Options, and there it
is: Time until threshold, already ticked, because the link I followed asked
for it. Untick it and the line goes; tick it again and it returns. It is not a
concentration at all. It is measured in minutes, and it is the only line on
this plot that answers a question about the future rather than reporting the
present.

## 5. the-right-hand-edge

**On screen.** The right-hand edge of the panel, where the minute labels sit, against the concentration labels on the left.

**Camera.** `focus: plot`

**Hold.** `pause_after: 2`

Which is why it has an axis of its own. Concentration is labeled down the
left-hand edge, as always. The black line is read against the labels at the
panel's right-hand edge, in minutes — or in hours, days or weeks, whichever
suits that panel's longest time. Two scales, one panel. The right-hand edge is
rather valuable real estate, so the program lets only one tenant occupy it: if
you later tick percent of MEAC on the opioid panels, this line politely
unticks itself.

## 6. what-it-answers

**On screen.** The black line with the cursor following it, early in the case.

**Camera.** `focus: { on: curves }`

**Hold.** `pause_after: 2`

Now, what is it? At every moment of the case, the line answers one question:
if you gave nothing more from this moment onward, how long would it take for
the concentration to fall to this drug's threshold? Read that again, because
the conditional is the whole of it. It is not when the drug will be gone. It
is not a duration of action. It is a hypothetical, recomputed at every point
on the plot: stop now, and wait this long.

## 7. the-number

**On screen.** The black line at time zero, read against the right-hand edge.

**Camera.** `focus: plot`

**Hold.** `pause_after: 2`

So at time zero, with the dose just given, the line reads about
{{recovery_minutes}} minutes. That is the program's answer to the question we
started with. Give this dose to this man, give nothing further, and the effect
site will come back down through the threshold about {{recovery_minutes}}
minutes later. Your bones, I suspect, said something in the same
neighborhood, which is rather the point: the program is not here to overrule
clinical experience, but to make it legible, and to be right about the
patients whose kinetics are not average.

## 8. one-minute-per-minute

**On screen.** The black line descending steadily across the case toward zero.

**Camera.** `focus: { on: curves }`

**Hold.** `pause_after: 2`

Watch what it does next. After a single dose, with nothing more given, the
line falls one minute per minute — of course it does; the future arrives at
exactly that rate — and it reaches zero where the concentration crosses the
threshold for the last time. That is the dullest possible shape, and it is
worth seeing once so that the interesting shapes mean something. A horizontal
line means a steady state: stopping now or in an hour makes no difference. A
line that climbs steadily through a case is the signature of a drug filling
its slow compartments, and it is telling you, in the politest way the program
has, to stop it earlier than you think.

## 9. opening-settings

**On screen.** The Settings menu opens.

**Camera.** `focus: full`

**Action.** `click: { label: "Settings" }` `wait: idle`

**Hold.** `pause_after: 1`

Which threshold? Let us go and look at it. The thresholds are not buried in
the model; they are a setting, and you may have them.

## 9b. the-threshold-is-a-choice

**On screen.** The Drug Thresholds dialog, with rocuronium's threshold among the rows.

**Camera.** `focus: full`

**Action.** `click: { label: "Drug Thresholds" }` `wait: idle`

**Hold.** `pause_after: 2`

Under Settings, Drug Thresholds, there is a row for
every drug, and rocuronium's reads {{threshold}} {{units}} — the bottom of
that shaded band. It is a number somebody chose, and you may choose
differently: edit it here, and your value travels with the link, so the case
you send a colleague carries the threshold you meant. A threshold of zero
always means no threshold at all, which is why a good many drugs in the
library have no black line. A concentration that decays never actually reaches
zero, so there would be nothing to time.

## 10. what-it-is-not

**On screen.** The rocuronium panel, held still, with the band and the threshold line.

**Camera.** `focus: { on: curves }`

**Hold.** `pause_after: 2.5`

And now the paragraph I would rather you remembered than any other. Here,
effect is a concentration — not a twitch height. This model does not contain
the sigmoid relationship between concentration and block, so the plot cannot
show you a train-of-four count, and it will never tell you that the second
twitch has returned. {{threshold}} {{units}} is roughly where recovery of
neuromuscular function begins. So the line gives the time to the start of
recovery, not the time to full reversal, and certainly not permission to
extubate. What crossing a threshold means is specific to the drug and to the
number you chose: for an opioid or a volatile agent it can reasonably be read
as the end of clinical effect; for amiodarone it means falling out of the
bottom of a therapeutic window, with no return of anything.

## 11. the-last-crossing

**On screen.** The effect-site curve early in the case, below the threshold on its way up.

**Camera.** `focus: { on: curves }`

**Hold.** `pause_after: 2`

There is a subtlety in the word threshold that the program takes seriously.
The time it reports is the time until the concentration comes down through the
threshold for the last time. Not the first. In the opening seconds after a
bolus the effect site is still below the threshold, climbing toward it —
exactly the lag of the last episode — and if the program timed the first
crossing it would cheerfully report a few seconds and be catastrophically
wrong. It is the coming back down that concerns you.

## 12. not-read-off-the-curve

**On screen.** The curve between about thirty and forty minutes, where the plotted points are sparse.

**Camera.** `focus: { on: curves }`

**Hold.** `pause_after: 2.5`

One last thing, for those of you who like to check. You cannot obtain that
number by looking at the picture. Between thirty and forty-five minutes this
plot draws exactly two points — one a little above the threshold, one a little
below — and the crossing is somewhere between them. Had the program read the
crossing off the plotted curve it would have been more than two minutes late.
It does not. It solves for the crossing directly, finding every peak and
trough of the curve ahead and locating the crossing between them to within a
millionth of a minute. This is not fastidiousness for its own sake. An audit found a propofol bolus that carried the effect site five
ten-thousandths of a percent above its threshold for six-tenths of a second,
between two sampled times — and the old code, which sampled, reported zero
where the truth was a minute and a half.

## 13. next-time

**On screen.** The rocuronium panel, then the context-sensitive opioid scenario as a glimpse.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

A single bolus gives this line its dullest shape. Next time we give infusions,
and the line stops being dull: the time until threshold after an infusion
depends on how long the infusion ran, which is the context-sensitive
half-time, and it is the reason fentanyl and remifentanil part company so
spectacularly.

## 14. closing-card

**On screen.** The closing card: the wordmark, the intended-use statement, and the address for comments.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

stanpumpR is an advisory simulator, intended to facilitate perioperative
patient care, teaching and research. It has not been reviewed or cleared by
any regulatory agency, and how its predictions apply to the patient in front
of you is a matter of your clinical judgment. Thank you for watching. Steve
reads his own mail, and would genuinely like to hear where this is wrong:
steven.shafer@stanford.edu.
