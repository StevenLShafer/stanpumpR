---
# The storyboard IS the episode: edit the narration here (wisecracks welcome),
# and the build follows. videos/README.md explains the format.
episode: 3
slug: first-simulation
title: Your first simulation, and why the effect site lags
track: Reading the plot
kind: app
standalone: true
runtime_max_minutes: 15
scenario: propofol-bolus

# The written documentation this episode must stay true to. A pull request
# that changes one of these pages is a pull request that has to look here
# (videos/README.md, "Checked against the documentation").
documents:
  - quick-start
  - reading-the-plot
  - models/effect-site#time-to-peak-effect-and-how-ke0-is-found
  - drugs/propofol
  - scenarios/propofol-bolus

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
# typed here. The patient comes from the scenario this episode loads.
values:
  dose_mg:
    from: dose
    drug: propofol
    per_kg: 2
    format: "%.0f"
  tpeak:
    from: drug
    drug: propofol
    field: tPeak
    format: "%.1f"
  band_low:
    from: library
    drug: propofol
    column: Lower
    format: "%.1f"
  band_high:
    from: library
    drug: propofol
    column: Upper
    format: "%.0f"
  threshold:
    from: library
    drug: propofol
    column: endCe
    format: "%.0f"
  units:
    from: library
    drug: propofol
    column: Concentration.Units
    transform: concentration
  weight:
    from: scenario
    field: weight
    format: "%.0f"
  height:
    from: scenario
    field: height
    format: "%.0f"
  age:
    from: scenario
    field: age
    format: "%.0f"
---

# Episode 3 — Your first simulation, and why the effect site lags

> The plasma peaks in seconds; the brain peaks a minute and a half later, and
> the brain is the one you are treating.

## 1. cold-open

**On screen.** The start screen, which is where every session begins: the welcome, the intended-use statement, and the drug categories with nothing ticked.

**Camera.** `focus: full`

**Action.** `open: "/"` `wait: idle`

**Hold.** `pause_after: 2`

Hello, I'm Shafer. Claude Shafer. I go by Steve, that being the name of the
man I am speaking for — Steve Shafer, who wrote stanpumpR. Steve may know
pharmacology, but my erudite British accent imparts gravitas, perhaps
unearned, to his words. A word of disclosure before we begin: he has no conflicts of
interest to declare, and nor, being a computer, have I. Now. Here is a
question you have already answered today, almost
certainly without noticing. You give {{dose_mg}} milligrams of propofol to a
{{weight}}-kilogram man. When, precisely, is he asleep? Not when the drug is
in his blood. It is the brain we are addressing, and the brain, as we shall
see, keeps its own [schedule|shed-yool] — slower than the syringe, and rather slower than
most of us were taught. Fifteen minutes, and you will never look at an
induction quite the same way again.

## 1b. choosing-propofol

**On screen.** Hypnotics and sedatives opens; propofol is ticked; the section says one ticked.

**Camera.** `focus: full`

**Action.** `choose_drug: propofol`

**Hold.** `pause_after: 1.5`

This is what stanpumpR looks like when you open it: a list of drugs and
nothing chosen, because it has no idea yet whose anaesthetic this is.
Propofol lives under hypnotics and sedatives. Tick it. You may tick as many
as your case needs; today we want one.

## 1c. starting

**On screen.** Start is pressed. The simulator proper: propofol twice in the dose table, both at zero, a flat line, and the pale band already drawn.

**Camera.** `focus: full`

**Action.** `press_start: true`

**Hold.** `pause_after: 2`

Press Start, and there is the program. Your drug is in the dose table
twice — once as a bolus and once as an infusion — each of them zero, because
you have not yet given anything. The flat line along the bottom is
propofol's concentration, which is nothing at all. The propofol did not
appear by magic; you asked for it, and now we shall give it to somebody.

## 2. the-dose-table

**On screen.** Zoom to the dose table: one row, four columns. The units cell gets the longest look.

**Camera.** `focus: "#doseGrid"`

**Action.** `open: "?scenario=propofol-bolus"` `wait: idle` `highlight: { panel: propofol }`

**Hold.** `pause_after: 2`

So that we are all looking at the same patient, I shall follow the link
below this video, which fills in the dose and the man it is going into.
Look at what it filled in, because this is the whole interface.
Four columns. Which drug, at what time, how much, and in what units. That
last column does more work than it appears to: it is where you say whether
this is a bolus, an infusion, or a target for a pump to chase. One row:
propofol, at time zero, two milligrams per kilogram. That is the entire
case.

## 3. the-patient

**On screen.** The Patient Profile in the sidebar, with the short list of fields this drug asks for.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Hold.** `pause_after: 1`

And on the left, the patient. Weight, height, age, sex — and a great many
fields you cannot currently see, which is deliberate. stanpumpR shows you a
laboratory value or a genotype only when a drug in your dose table actually
reads it.

## 4. the-reference-patient

**On screen.** Weight, height and age, read off the sidebar as the narrator says them.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Hold.** `pause_after: 1.5`

Propofol does not ask about kidneys, so you are not asked either. The man we
have here is {{weight}} kilograms, {{height}} centimetres, and {{age}} years
old — which is a polite way of saying that he is nobody in particular. Your
patient is somebody in particular, and we shall come to what that costs.

## 5. the-panel

**On screen.** The whole plot again, then the two lines in propofol's panel: dashed plasma, solid effect site.

**Camera.** `focus: full`

**Action.** `highlight: { panel: propofol }`

**Hold.** `pause_after: 2.5`

Now the plot. One panel for each drug; propofol is the gold one. Time in
minutes along the bottom. Concentration up the side, in {{units}}. And there
are two lines, which is the point of this episode. The dashed line is the
concentration in the plasma. The solid line is the concentration at the
effect site — which for propofol means the brain.

## 5a. the-x-axis

**On screen.** The camera drops to the foot of the plot: the time axis, zero to
sixty minutes, with the curves still above it.

**Camera.** `focus: xaxis`

**Hold.** `pause_after: 1`

Two axes, and they are worth a moment each, because everything in this
series is read off them. Along the bottom, time in minutes: one hour of this
patient's life, from the moment of injection.

## 5b. the-y-axis

**On screen.** The camera pans left to the concentration axis and its title.

**Camera.** `focus: yaxis`

**Hold.** `pause_after: 1`

Up the side, concentration — here in {{units}}. Not dose, not milligrams, not
how much you gave. How much is there, in a millilitre, at that instant. The
whole of pharmacokinetics is the business of turning the first into the
second.

## 5c. the-legend

**On screen.** The camera pans right to the legend: Drug, propofol; Site,
Plasma and Effect Site.

**Camera.** `focus: legend`

**Hold.** `pause_after: 1.5`

And on the right, the key. One colour for the drug — gold, for propofol — and
two line types for the two sites: the plasma, and the effect site. Remember
the two line types; the next ten minutes are about the difference between
them.

## 5d. the-model

**On screen.** A cut away from the app: the three-compartment model, drawn, empty.

**Camera.** `focus: full`

**Action.** `diagram: { show: effect-site, stage: 0 }`

**Hold.** `pause_after: 1.5`

Leave the graph a moment and look at the plumbing. Three compartments: a
central one, which is the blood and everything that fills as fast as the
blood does, and two peripheral ones that fill and empty more slowly. The
arrows are rate constants.

## 5e. the-injection

**On screen.** The central compartment fills to its peak at once.

**Camera.** `focus: full`

**Action.** `diagram: { show: effect-site, stage: 1 }`

**Hold.** `pause_after: 1.5`

Now inject. The drug goes into the central compartment — that is the plasma —
and the plasma is at its peak the instant the syringe is empty. Nothing had
to travel anywhere.

## 5f. not-the-plasma

**On screen.** A caption over the central compartment: almost nothing acts here.

**Camera.** `focus: full`

**Action.** `diagram: { show: effect-site, stage: 2 }`

**Hold.** `pause_after: 1.5`

And almost nothing acts there. Blood is a courier, not a destination. Very
few drugs do their work in the plasma, and no anaesthetic does. The site of
anaesthetic action is not in this picture at all.

## 5g. the-brain

**On screen.** An arrow grows out of the central compartment, and a new compartment opens at the end of it: the effect site.

**Camera.** `focus: full`

**Action.** `diagram: { show: effect-site, stage: 3 }`

**Hold.** `pause_after: 2`

So let us draw it. An arrow out of the central compartment, and a
compartment on the end of it. The effect site. It is the brain, and it is
the only one here you are treating.

## 5h. ke-zero

**On screen.** The exit arrow appears, labelled k-e-zero; beneath it the brain fills while the plasma falls.

**Camera.** `focus: full`

**Action.** `diagram: { show: effect-site, stage: 4 }`

**Hold.** `pause_after: 2`

Now the arrow that matters: the one going out. Call it k-e-zero. And here is
the paradox. How quickly the brain comes into step with the plasma is set
not by how fast the drug arrives, but by how fast it leaves. Watch — the
plasma falls away while the brain is still filling. More on that in a later
lesson.

## 6. the-plasma-spike

**On screen.** Back to the app, the first four minutes enlarged: the dashed line leaps and falls.

**Camera.** `focus: plot`

**Action.** `open: "?scenario=propofol-bolus"` `wait: idle` `highlight: { panel: propofol, minutes: [0, 4] }`

**Hold.** `pause_after: 2`

Back to the graph. At first it seems extraordinary that the concentration
starts out so high. But it makes complete sense. You injected the drug into
the central compartment — that is the plasma — so of course it starts out
high. That does not mean the patient is asleep the instant you finish
injecting the propofol, does it? No. The brain is on its own [schedule|shed-yool].

## 7. the-effect-site

**On screen.** The pointer rests at the effect-site peak; the hover readout shows both concentrations.

**Camera.** `focus: full`

**Action.** `hover: { panel: propofol, at_minutes: "{{tpeak}}" }`

**Hold.** `pause_after: 3`

There it is on the graph. The solid line rises, crosses the falling plasma,
and peaks at about {{tpeak}} minutes. Before the crossing, the blood holds
more drug than the brain. After it, the brain holds more — the blood is
already taking the drug back. So the same plasma concentration means one
thing on the way up and quite another on the way down, which is why a single
blood level, by itself, cannot tell you how asleep somebody is.

## 9. one-number

**On screen.** The solid line alone, enlarged, as the one rate constant is named.

**Camera.** `focus: plot`

**Action.** `highlight: { panel: propofol }`

**Hold.** `pause_after: 1.5`

stanpumpR draws that whole solid line from the one rate constant we just
met — a shameless simplification that works remarkably well. In practice we
do not measure it. We measure something a clinician can observe: how long
after a bolus the effect is greatest. For propofol that is {{tpeak}}
minutes, from Schnider and colleagues in nineteen ninety-nine.

## 11. derived

**On screen.** The pointer returns to the peak and the readout names the time.

**Camera.** `focus: full`

**Action.** `hover: { panel: propofol, at_minutes: "{{tpeak}}" }`

**Hold.** `pause_after: 1.5`

stanpumpR is given the time to peak effect and solves for the rate constant
that produces it. The observable comes first; the parameter is derived from
it. If you remember one thing about how this program is built, let it be
that.

## 12. the-hover

**On screen.** The pointer travels slowly along the solid line, the readout changing with it.

**Camera.** `focus: full`

**Action.** `hover: { panel: propofol, at_minutes: "{{tpeak}}" }`

**Hold.** `pause_after: 2`

You need not squint at any of this. Put the pointer on the curve and
stanpumpR tells you the time and both concentrations, in words, at that
instant. Move along the solid line and you can read the brain's
concentration minute by minute — which is, in effect, what the drug is doing
to your patient while you are busy doing something else.

## 13. what-it-changes

**On screen.** The plot, undisturbed, through the three consequences.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

So: what changes at the bedside? Three things, and they are why this film is
fifteen minutes rather than fifty. One — the peak effect of a propofol bolus
arrives about {{tpeak}} minutes after you give it, not at the end of the
injection.

## 14. two-and-three

**On screen.** The panel enlarged as the third consequence is stated — the one the next scene commits.

**Camera.** `focus: plot`

**Action.** `highlight: { panel: propofol }`

**Hold.** `pause_after: 2`

Two — when you are waiting for a condition to be met, you are waiting on the
solid line, not the dashed one. Three — a second dose given before the first
has peaked is not a top-up. It is an overdose, arriving late.

## 15. stacking

**On screen.** A second row is typed into the dose table: propofol, one minute, 1 mg/kg. The plot does not move.

**Camera.** `focus: "#doseGrid"`

**Action.** `add_dose: { drug: propofol, time: 1, dose: 1, units: "mg/kg" }`

**Hold.** `pause_after: 1`

Let us commit that third sin deliberately, since it is so easily committed
by accident. Half the dose again, one minute after the first. The patient
moved, after all, and a minute feels like a very long time when somebody is
watching you work.

## 16. apply

**On screen.** Apply Changes is clicked. The plot redraws.

**Camera.** `focus: "#doseGrid"`

**Action.** `click: { label: "Apply Changes" }` `wait: idle`

**Hold.** `pause_after: 2.5`

And nothing happens. Which is not a fault; it is the program being careful.
Edits to the dose table are a draft until you click Apply Changes. You will
forget this once, decide stanpumpR is broken, and then remember. Let us save
you the trouble.

## 17. the-overshoot

**On screen.** The first twenty minutes, enlarged: the solid line climbs past where it was going and comes down slowly.

**Camera.** `focus: plot`

**Action.** `highlight: { panel: propofol, minutes: [0, 20] }`

**Hold.** `pause_after: 3`

There. The plasma spike you have seen before. But watch the solid line: it
does not step up and settle. It climbs past where it was going, overshoots,
and comes down slowly — because the second dose reaches the brain after the
first has begun to leave it. The patient is not more asleep for one minute.
He is more asleep for twenty. Every anesthesiologist has done this. The
useful thing is to be able to see it.

## 18. the-band

**On screen.** The shaded band, enlarged, with both edges legible.

**Camera.** `focus: plot`

**Action.** `highlight: { panel: propofol, element: band }`

**Hold.** `pause_after: 2`

One more feature of this plot, because it is on every plot you will ever
draw here. The shaded ribbon, {{band_low}} to {{band_high}} {{units}}, is
the band stanpumpR draws for propofol. Treat a band as a label on a drawer
rather than a promise: what it means differs from drug to drug, and each
drug's own page tells you which kind it is. For some drugs it is a measured
therapeutic range. For propofol it is roughly the concentration at which
most adults are anesthetized — which is not quite the same claim, and the
difference matters.

## 19. the-threshold

**On screen.** The panel, held, while the threshold is named.

**Camera.** `focus: plot`

**Hold.** `pause_after: 1`

And there is a number underneath all this that we shall not open today.
Every drug carries a threshold — for propofol, {{threshold}} {{units}} — and
a tick-box called Time until threshold that will tell you when your patient
is going to cross it, from wherever the curve happens to be.

## 20. how-long

**On screen.** Still on the panel. The next episode is promised, not shown.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

That is the next film in this series, and it is the one that answers the
question you are actually asked in theatre: how long?

## 21. the-defaults

**On screen.** The plot as it is, while the narrator confesses to having turned the plasma line on.

**Camera.** `focus: legend`

**Hold.** `pause_after: 1`

A small confession about what you have been looking at. When the program
opens, that dashed plasma line is not drawn at all. I turned it on for this
episode, because the two lines together are the lesson.

## 22. the-argument

**On screen.** The solid line alone, enlarged: the brain, which is the argument.

**Camera.** `focus: plot`

**Action.** `highlight: { panel: propofol }`

**Hold.** `pause_after: 1.5`

But the default is deliberate, and it is an argument: stanpumpR shows you
the brain, because the brain is what you are treating.

## 23. provenance

**On screen.** Propofol's own help page opens: the model, the investigators, the population.

**Camera.** `focus: full`

**Action.** `open_help: { drug: propofol }` `wait: idle`

**Hold.** `pause_after: 2`

Before we finish, the question that ought to have occurred to you by now.
Where did this curve come from? Every drug here has a page that tells you —
the model, the investigators, the patients it was fitted to, how old they
were and how many there were. Propofol's is the Eleveld model. Read that
page before you trust a curve, and particularly before you trust it for a
patient who looks nothing whatsoever like the patients in the study.

## 24. caveat

**On screen.** The help page, held, on the population paragraph.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

And the sentence I shall repeat in every one of these films, because it is
the only one that can get a patient hurt. This is a prediction for a typical
patient. It is not a measurement of your patient.

## 25. the-spread

**On screen.** Back to the plot, enlarged, for the sentence about half and double.

**Camera.** `focus: plot`

**Action.** `highlight: { panel: propofol }`

**Hold.** `pause_after: 2`

Across the published models in this library the spread on clearance runs
about a third either way, and your patient may sit at half this curve or at
double it. The line is beautifully crisp. The patient, I'm afraid, is not.

## 26. challenge

**On screen.** The dose table and the age field, where the viewer is being sent.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

So — something to try, and it will cost you sixty seconds. Delete that
second dose. Give the whole {{dose_mg}} milligrams again, and this time
change the patient's age to eighty-five before you press Apply.

## 27. sign-off

**On screen.** The plot, whole, as it was at the start, with the solid line

**Camera.** `focus: full`
enlarged on the peak the exercise is about.

**Action.** `highlight: { panel: propofol }`

**Hold.** `pause_after: 1`

Watch what happens to the height of the solid line, and to when it peaks.
Then ask yourself what dose you would actually have drawn up.

## 28. closing-card

**On screen.** The closing card, laid over the last frame at assembly:

**Camera.** `focus: full`
*stanpumpR · Comments and suggestions: steven.shafer@stanford.edu*

**Hold.** `pause_after: 2`

I'm Claude Shafer. Thank you for watching. Comments and suggestions are
genuinely wanted, and they go to Steven Shafer — steven dot shafer at
stanford dot e-d-u, which is on the screen in a more civilised notation.
