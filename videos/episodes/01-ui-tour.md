---
# The storyboard IS the episode: edit the narration here (wisecracks welcome),
# and the build follows. videos/README.md explains the format.
episode: 1
slug: ui-tour
title: Why stanpumpR exists, and a tour of where everything is
track: Orientation
kind: app
standalone: true
runtime_max_minutes: 15
scenario: propofol-bolus

# The written documentation this episode must stay true to. A pull request
# that changes one of these pages is a pull request that has to look here
# (videos/README.md, "Checked against the documentation").
documents:
  - quick-start
  - dose-table
  - patient-profile
  - graph-options
  - reading-the-plot
  - sharing
  - export
  - models/physiology
  - cautions

# Two narrators (Shafer, 2026-12-10). Both voices are synthetic and the
# episode says so in its first minute; each speaks for a real person, and
# `approved:` is the record that the person has read their own lines. The
# voice stage refuses to speak an unapproved person's words. The voice ids
# are in videos/build/voice.json, under these same keys.
voices:
  claude:
    speaker: Claude Shafer
    for: Steven L. Shafer
    short: Shafer
    self: true
    register: >
      British, aristocratic, warm, faintly bemused. Received Pronunciation.
      Unhurried. Amused by the pharmacology, never at the viewer.
  tom:
    speaker: Claude Henthorn
    for: Thomas K. Henthorn
    short: Henthorn
    approved: false   # has he read and approved the script?
    film: false       # has he viewed and approved the cut?
    register: >
      Australian, warm, dry, a colleague of forty years rather than an
      interviewer. Asks the question the viewer is already thinking, and is
      not satisfied with half an answer.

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
  weight:
    from: scenario
    field: weight
    format: "%.0f"
---

# Episode 1 — Why stanpumpR exists, and a tour of where everything is

> Pharmacokinetics at the bedside rather than in a journal: why it was
> written, and where everything on the page lives.

## 1. cold-open

**Speaker.** Claude Shafer

**On screen.** The wordmark, alone on white: **stanpump** in black, **R** in Stanford cardinal.

**Camera.** `focus: full`

**Action.** `diagram: { show: wordmark, stage: 0 }`

**Hold.** `pause_after: 2`

Hello. I'm Claude. Claude Shafer. The voice is synthetic, but I am speaking
on behalf of Steve Shafer, author of stanpumpR. Steve may know pharmacology,
but my erudite British accent imparts gravitas, perhaps unearned, to his
words. A word of disclosure before we begin: he has no conflicts of interest
to declare, and nor, being a computer, have I. What you are looking at is an
advisory simulator — how any of it applies to a patient remains a matter of
clinical judgement. Fifteen minutes from now you will know where everything
in it lives, and why half of it appears to be missing.

## 2. introducing-tom

**Speaker.** Claude Shafer

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

And I am not doing this alone. I'm here with my dear friend, Doctor Tom
Henthorn — or rather with Claude Henthorn, who stands in the same synthetic
relation to Tom as I do to Steve. Tom, tell us a few words about yourself.

## 3. tom-introduces-himself

**Speaker.** Tom

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

Thank you, Claude. I'm an anaesthesiologist and a clinical pharmacologist. I
trained at Northwestern, in medicine, in anaesthesiology and then in
clinical pharmacology, and I have spent a career since on one question: what
happens to a drug between the syringe and the patient. Where it goes, how
fast, what carries it, what breaks it down. I chaired the Department of
Anaesthesiology at the University of Colorado for sixteen years, which
taught me a great deal about pharmacokinetics, mostly by keeping me away
from it.

## 4. the-accent

**Speaker.** Claude Shafer

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 0.5`

Tom, you sound Australian. I thought you were from Chicago.

## 5. the-pizza-order

**Speaker.** Tom

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

I am. But if I speak with a Chicago accent our listeners will think I'm
taking an order for pizza.

## 6. the-swat-team

**Speaker.** Tom

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

Steve, you and I go back decades. You're the one who called our research
team at Northwestern the Swat Team. The name stuck.

## 7. the-name-stuck

**Speaker.** Claude Shafer

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

Yes, I remember that well. I think it got a pretty good laugh at the time. I
didn't expect it would eventually embody the first half of your academic
career.

## 8. what-we-built

**Speaker.** Tom

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

Nor did I. And some of it is inside this program. The methadone here is our
model, both enantiomers fitted together. The toxic metabolite behind a
ropivacaine infusion in a child is ours. And the way every drug in this
library carries its onset of effect — the time to peak effect, rather than a
rate constant nobody can observe — comes from a paper the two of us wrote
with Charles Minto, Thomas Schnider and Keith Gregg, in two thousand and
three.

## 9. why-did-you-write-it

**Speaker.** Tom

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

Which brings me to the question I actually came to ask. Steve, why did you
write stanpumpR?

## 10. at-the-point-of-care

**Speaker.** Claude Shafer

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

Three reasons, and the first is the one that matters. Pharmacokinetics has
lived in journals for fifty years. It belongs at the point of care — in the
operating room, in the intensive care unit, at the bedside, in the office.
The models exist, and they are good. Almost nobody can reach them at the
moment they would change a decision, because that has meant finding the
paper, then the equations, then somebody who can solve them. An absurd state
of affairs, and entirely fixable.

## 11. teaching

**Speaker.** Claude Shafer

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

The second is teaching. Clinical pharmacology is taught as arithmetic and
remembered as rules of thumb. Watch a curve move while you change the dose
and you learn in an afternoon what a decade of rules of thumb never quite
delivers. Every drug in here is a lesson somebody can give a resident.

## 12. new-concepts

**Speaker.** Claude Shafer

**On screen.** The wordmark, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

And the third is the ambitious one. Once simulation sits beside the patient
rather than in a library, you can ask things clinical pharmacology has never
had to answer, because nobody could compute them in time. New ideas need new
instruments. This is meant to be one.

## 13. the-address

**Speaker.** Claude Shafer

**On screen.** The wordmark grows its address: **https://** before it, **.io** after it.

**Camera.** `focus: full`

**Action.** `diagram: { show: wordmark, stage: 1 }`

**Hold.** `pause_after: 2`

So let me show you the thing itself. It lives there — no licence, no
installation, no account. Open that address on anything with a browser,
including the telephone in your pocket.

## 14. the-start-screen

**Speaker.** Claude Shafer

**On screen.** The start screen, which is where every session begins: the welcome, the intended-use statement, and the drug categories with nothing ticked.

**Camera.** `focus: full`

**Action.** `open: "/"` `wait: idle`

**Hold.** `pause_after: 1.5`

And this is how it greets you. A list of drugs, nothing chosen, because the
program has no idea yet whose anaesthetic this is.

## 15. launching

**Speaker.** Claude Shafer

**On screen.** Hypnotics and sedatives opens; propofol is ticked.

**Camera.** `focus: full`

**Action.** `choose_drug: propofol`

**Hold.** `pause_after: 1.5`

Propofol lives under hypnotics and sedatives. Tick it — as many as your case
needs, and today we want one.

## 16. pressing-start

**Speaker.** Claude Shafer

**On screen.** Start is pressed. The simulator: propofol in the dose table, a flat line, the band already drawn.

**Camera.** `focus: full`

**Action.** `press_start: true`

**Hold.** `pause_after: 2`

Press Start, and there is the program — your drug in the table, at a dose of
nothing at all, because you have not yet given it. Let me put a real case in
and walk you round the page.

## 17. three-regions

**Speaker.** Claude Shafer

**On screen.** The propofol case, loaded: the sidebar on the left, the dose table across the top, the plot filling the rest.

**Camera.** `focus: full`

**Action.** `open: "?scenario=propofol-bolus"` `wait: idle`

**Hold.** `pause_after: 1.5`

Three regions, and only three. On the left, a stack of panels: the patient,
and everything you might ask the program to do. Across the top, a table of
doses. Filling the rest, the plot — which is both the answer and one of the
places you type.

## 18. the-tabs

**Speaker.** Claude Shafer

**On screen.** The tab strip at the top of the window: Simulator, Single Paper Review, Help.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

Above all three, the tabs. Simulator, where we are and where you will spend
your life. Single Paper Review, which reads a manuscript and checks its
pharmacokinetics. And Help, which is better than most help.

## 19. the-dose-table

**Speaker.** Claude Shafer

**On screen.** Zoom to the dose table: one row, four columns, propofol in it.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 1.5`

The dose table. Four columns, and they are the whole of the input. Which
drug. At what time. How much. In what units. One row here: propofol, at time
zero, {{dose_mg}} milligrams for this {{weight}}-kilogram man.

## 20. the-units-cell

**Speaker.** Claude Shafer

**On screen.** The units cell of the dose row, held long enough to read it.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 2`

The fourth column is quietly the cleverest thing on the page, because the
units cell is not a unit. It is the route and the mode together. Milligrams
is a bolus. Milligrams per hour is an infusion. Micrograms per millilitre is
a target concentration, and the program works out the pump rates to chase
it.

## 21. tom-on-apply

**Speaker.** Tom

**On screen.** The dose table, held.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 0.5`

I typed a dose into this once and nothing happened. I assumed I had broken
it.

## 22. apply-changes

**Speaker.** Claude Shafer

**On screen.** The Apply Changes button below the dose table.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 1.5`

You had found the commonest first confusion with this program. Nothing you
type reaches the simulation until you press Apply Changes. That is
deliberate — a half-typed infusion rate should redraw nothing — and until
you press it you are editing a draft, which control-Z walks back through.
The answer is always that button.

## 23. the-plot-area

**Speaker.** Claude Shafer

**On screen.** Both sidebars fold away on their own arrows; the plot fills the window, one panel per drug, stacked.

**Camera.** `focus: full`

**Action.** `panels: collapsed`

**Hold.** `pause_after: 1.5`

Now the plot, and each sidebar has an arrow that folds it out of the way.
One panel per drug, stacked down the page. Two drugs, two panels. Ask for
the peripheral compartments and each drug grows panels for its own. An
inhaled agent brings the gases in at the top. The page gets longer; it never
gets busier.

## 24. the-panel

**Speaker.** Claude Shafer

**On screen.** The drawing itself: the strip down the left side, both axes, the shaded band, the legend.

**Camera.** `focus: plot`

**Hold.** `pause_after: 2`

Here is one panel. The strip on the left names the drug; time along the
bottom, concentration up the side, each panel scaled to itself. The shaded
band is the range you are usually aiming at — a therapeutic range for some
drugs, an effect-site target for an anaesthetic — and every drug's help page
says which, with a source.

## 25. the-plot-is-an-input

**Speaker.** Claude Shafer

**On screen.** A click on the plot opening the dose dialogue for that drug at that time; then the pointer resting on the curves, the readout beside it.

**Camera.** `focus: plot`

**Action.** `hover: { panel: propofol, at: middle }`

**Hold.** `pause_after: 2`

And here is the part people miss for months. The plot is not a picture. It
is an input. Click anywhere in a drug's panel and you are offered a dose for
that drug at that time: add one, edit the one there, stop an infusion at the
moment you clicked. You can run a whole case without touching the table. And
resting the pointer on a curve tells you the time and the effect-site
concentration there, without counting squares on an axis.

## 26. under-the-plot

**Speaker.** Claude Shafer

**On screen.** The buttons under the plot: Visualizer, Add new drug.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

Under the plot, two buttons: Add new drug, which does what it says, and the
Visualizer, where you watch the compartments fill and empty.

## 27. the-sidebar

**Speaker.** Claude Shafer

**On screen.** The sidebars come back; the left one's stack of panel headings, closed, read top to bottom.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `panels: open`

**Hold.** `pause_after: 2`

Now the left-hand side, which is the half of this program nobody finds
without being shown. A stack of panels, each closed until you open it, top
to bottom: Patient Profile. Graph Options. Physiology. Time. Dose table.
Bayesian Updating. Export. That is the whole program in seven headings.

## 28. patient-profile

**Speaker.** Claude Shafer

**On screen.** The Patient Profile open: weight, height, age, sex, and the BSA and BMI readout.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `click: { label: "Patient Profile" }`

**Hold.** `pause_after: 2`

Click a heading and it opens; click it again and it closes, so the stack is
never longer than what you are using. The patient: weight, height, age, sex,
and underneath them the body surface area and the body mass index, because
the arithmetic is tedious.

## 29. only-what-applies

**Speaker.** Claude Shafer

**On screen.** The short Patient Profile for propofol, with the fields that are absent.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Hold.** `pause_after: 2.5`

And here is the promise I made at the beginning. Look at how short that list
is. No serum creatinine. No albumin. No genotype, no pregnancy. They
exist — there are a dozen more fields in this program — and you cannot see
one of them, because propofol's model does not read them. A field appears
only when a drug in your dose table uses it.

## 30. graph-options

**Speaker.** Claude Shafer

**On screen.** Graph Options open, its list of tick boxes.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `click: { label: "Graph Options" }`

**Hold.** `pause_after: 2.5`

Graph Options is where the plot learns new tricks. A logarithmic axis. Time
until threshold, which answers when rather than how much. Peripheral
compartments, which show where the drug has gone. Tolerance. Per cent
effect. The interactions. Same rule: a box you cannot see would change
nothing here.

## 31. physiology

**Speaker.** Claude Shafer

**On screen.** The Physiology panel open: its statement, the sliders behind the button, the Time field and Apply.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `click: { label: "Physiology" }`

**Hold.** `pause_after: 2.5`

Physiology opens on a sentence rather than a control, and the sentence
matters: these are not covariates. Anything a published model accounts for
belongs in the Patient Profile. These sliders explore physiology no model
describes — liver, kidney, cardiac output, gut, temperature — with a Time
field and an Apply button, because physiology changes at a moment.

## 32. time

**Speaker.** Claude Shafer

**On screen.** The Time panel: the Min and Max time sliders, the units, the Procedure start.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `click: { label: "Time" }`

**Hold.** `pause_after: 1.5`

Time: how long a plot to draw, and in what unit. Prescribe something twice a
day and it moves itself to days, because nobody wants an induction's axis
for a fortnight of tablets.

## 33. bayesian

**Speaker.** Claude Shafer

**On screen.** Bayesian Updating open: the measurements grid and the two variability sliders.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `click: { label: "Bayesian Updating" }`

**Hold.** `pause_after: 2.5`

Bayesian Updating is the panel I would most like clinicians to find. Type a
measured concentration with the time you drew it, and the program fits the
model to this patient and redraws, with the population's curve left beside
it.

## 34. export

**Speaker.** Claude Shafer

**On screen.** The Export panel: PowerPoint, spreadsheet, image, and the email form.

**Camera.** `focus: ".simulator-main + .sidebar"`

**Action.** `click: { label: "Export" }`

**Hold.** `pause_after: 1`

And Export: a PowerPoint deck with a slide for each panel, a spreadsheet
with every number behind the curves, the picture alone, or an electronic
mail with all three attached.

## 35. the-settings-menu

**Speaker.** Claude Shafer

**On screen.** The Settings menu open: Drug Library, Drug Thresholds.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

Two more things live in the Settings menu: Drug Thresholds, where you say
what counts as recovered, and the Drug Library, where you may change a
drug's units, colour and range. Both travel with the link — which brings me
to the best-kept secret here.

## 36. the-link-is-the-case

**Speaker.** Claude Shafer

**On screen.** The address bar, long and full of the case.

**Camera.** `focus: full`

**Hold.** `pause_after: 2.5`

The address bar. Every change you make writes the entire case into it: the
patient, the doses, the events, the options, your library edits. So there is
no save button and never needs to be. The link is the case — send it to a
colleague and they open your patient, not a picture of your patient.

## 37. the-page-changes

**Speaker.** Claude Shafer

**On screen.** A gas scenario loading: the ventilation row, the flowmeters, the gas panels, and a sidebar suddenly full of new controls.

**Camera.** `focus: full`

**Action.** `open: "?scenario=low-flow-anesthesia"` `wait: idle`

**Hold.** `pause_after: 3`

And now the other half of my promise. This is the same program. I have
changed nothing but the dose table: it now holds a ventilator and an inhaled
anaesthetic. Look what has appeared. Flowmeters and a vaporiser. Carbon
dioxide, inspired oxygen, saturation. And on the left — a shunt fraction, a
haemoglobin, an altitude. None of it existed thirty seconds ago; all of it
was always there. If you cannot find a control, the answer is usually that
nothing in your case would use it.

## 38. tom-asks-about-the-data

**Speaker.** Tom

**On screen.** The gas case, held.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

Steve, that is a very pretty interface. But I have spent forty years
watching people believe a smooth curve. Where did these numbers come from?
Which papers? And how would a resident watching this check any of it?

## 39. next-time

**Speaker.** Claude Shafer

**On screen.** The Help tab, opening on the quick start page.

**Camera.** `focus: full`

**Action.** `open: "?help=quick-start"` `wait: idle`

**Hold.** `pause_after: 2`

That is the right question, Tom, and it deserves its own quarter of an hour
rather than my last ninety seconds. The short answer is through that door:
the Help tab, where every feature has a page, every drug has a page
generated from the model that drew your curve, and every number carries the
paper it came from. The long answer is the next film.

## 40. tom-signs-off

**Speaker.** Tom

**On screen.** The closing card: thank you, and steven.shafer@stanford.edu for comments and corrections.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

Well, I'm convinced it is a pretty interface. I'm Claude Henthorn, and next
time Steve tells us where the numbers come from. I intend to be difficult
about it.

## 41. closing-card

**Speaker.** Claude Shafer

**On screen.** The closing card, over the propofol case.

**Camera.** `focus: full`

**Action.** `open: "?scenario=propofol-bolus"` `wait: idle`

**Hold.** `pause_after: 2`

You usually are. That is the page: three regions, seven panels, a plot you
can type into, and a link that is the case. Thank you for watching.
Corrections and better explanations are genuinely wanted, and they go to
Steven Shafer, at steven dot shafer at stanford dot edu — that is
steven.shafer@stanford.edu.
