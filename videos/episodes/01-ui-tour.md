---
# The storyboard IS the episode: edit the narration here (wisecracks welcome),
# and the build follows. videos/README.md explains the format.
episode: 1
slug: ui-tour
title: A tour of stanpumpR, and why half of it is missing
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
  weight:
    from: scenario
    field: weight
    format: "%.0f"
  units:
    from: library
    drug: propofol
    column: Concentration.Units
    transform: concentration
---

# Episode 1 — A tour of stanpumpR, and why half of it is missing

> Three regions, one stack of panels, and a page that shows you only the
> controls your own drugs actually read.

## 1. cold-open

**On screen.** The whole page, drawn, nothing highlighted. The sidebar on the left, the dose table above, the plot filling the right.

**Camera.** `focus: full`

**Action.** `open: "?scenario=propofol-bolus"` `wait: idle`

**Hold.** `pause_after: 2`

I'm Claude Shafer. The voice is synthetic, but I am speaking on behalf of
Steve Shafer, author of stanpumpR. Steve may know pharmacology, but my
erudite British accent imparts gravitas, perhaps unearned, to his words.
The disclosure first, since it belongs at the top: he has no
conflicts of interest to declare, and nor, being a computer, have I. This is
the tour. No pharmacology to speak of — simply where everything is, the
question everybody has and nobody likes to ask aloud. There is a great deal of machinery here, and most of it, at this
moment, is hidden from you. That is not an oversight. It is the most useful
thing to understand about this program.

## 2. three-regions

**On screen.** The three regions in turn: the sidebar on the left, the dose table across the top, the plot filling the rest.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

Three regions, and only three. On the left, a stack of panels: the patient,
and everything you might ask the program to do. Across the top, a table of
doses. Filling the rest, the plot — both the answer, and one of
the places you type.

## 3. the-tabs

**On screen.** The tab strip at the top of the window: Simulator, Single Paper Review, Help.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

Above all three, the tabs. Simulator, where we are and where you will spend
your life. Single Paper Review, which reads a manuscript and checks its
pharmacokinetic model. And Help, which
is rather better than most help.

## 4. the-dose-table

**On screen.** Zoom to the dose table: one row, four columns, propofol in it.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 2`

The dose table. Four columns, and they are the whole of the input. Which
drug. At what time. How much. In what units. One row here: propofol, at time
zero, {{dose_mg}} milligrams for this {{weight}}-kilogram man. Type a drug's
name and it offers you what it has, which is several hundred.

## 5. the-units-cell

**On screen.** The units cell of the dose row, held long enough to read it.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 2`

The fourth column is quietly the cleverest thing on the page, because the
units cell is not a unit. It is the route and the mode together. Milligrams
is a bolus. Milligrams per hour is an infusion. Micrograms per millilitre is
a target concentration, and the program works out the pump rates to chase
it. Add P O and it goes down the throat. Add b i d and it repeats twice a
day. One cell decides what kind of simulation you are running.

## 6. apply-changes

**On screen.** The Apply Changes button below the dose table.

**Camera.** `focus: "#doseGrid"`

**Hold.** `pause_after: 1.5`

Nothing you type reaches the simulation until you press Apply Changes. That
is deliberate — a half-typed infusion rate should redraw nothing — and until
you press it you are editing a draft, which control-Z walks back through.
This is the commonest first confusion with this program: you typed a dose,
nothing happened. The answer is always that button.

## 7. the-plot-area

**On screen.** The plot, whole: one panel per drug, stacked.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

Now the plot. One panel per drug, stacked down the page, and that rule
explains its whole shape. Two drugs, two panels. Ask for the peripheral
compartments and each drug grows panels for its own. Give an inhaled agent
and the gases arrive at the top. The page gets longer; it never gets
busier.

## 8. the-panel

**On screen.** Propofol's panel alone, its strip label and its shaded band.

**Camera.** `focus: propofol`

**Action.** `highlight: { panel: propofol }`

**Hold.** `pause_after: 2`

Here is one panel. The strip on the left names the drug. The shaded band is
the range you are usually aiming at — and it means different things for
different drugs: a therapeutic range for some, an effect-site target for an
anaesthetic. Every drug's help page says which, with a source.

## 9. the-axes

**On screen.** The x axis, then the y axis.

**Camera.** `focus: xaxis`

**Hold.** `pause_after: 1`

Time along the bottom, in whatever unit suits the case: minutes for an
induction, days for a tablet. Concentration up the side, in that drug's own
units — for propofol, {{units}}. Each panel is scaled to itself, which is
the only sane choice when one drug is dosed in milligrams and another in
micrograms.

## 10. the-legend

**On screen.** The legend down the right-hand side.

**Camera.** `focus: legend`

**Hold.** `pause_after: 1.5`

The legend, on the right. Plasma and effect site, which is the distinction
this whole program exists to make. A second model beside the first, if you
asked for one. A grey ribbon, if you altered the physiology. Nothing is on
the picture without a name here.

## 11. the-plot-is-an-input

**On screen.** A click on the plot opening the dose dialogue for that drug at that time.

**Camera.** `focus: plot`

**Hold.** `pause_after: 2`

And here is the part people miss for months. The plot is not a picture. It
is an input. Click anywhere in a drug's panel and you are offered a dose for
that drug at that time: add one, edit the one that is there, stop an
infusion at the moment you clicked. You can run a whole case without
touching the table.

## 12. the-hover

**On screen.** The pointer resting on the curves, the readout appearing beside it.

**Camera.** `focus: full`

**Action.** `hover: { panel: propofol, at: middle }`

**Hold.** `pause_after: 2`

Rest the pointer on a curve and it simply tells you: the time, the plasma
concentration, the effect site, and whatever else that panel carries. No
clicking, and no counting squares on an axis.

## 13. under-the-plot

**On screen.** The buttons under the plot: Visualizer, Add new drug.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

Under the plot, two buttons. Add new drug, which does what it says. And the
Visualizer, a window where you watch the compartments fill and empty — in two dimensions for teaching, in three because it is rather
beautiful — and which will record itself as a film.

## 14. the-sidebar

**On screen.** The sidebar's stack of panel headings, closed, read top to bottom.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Hold.** `pause_after: 2`

Now the left-hand side, which is the half of this program nobody finds
without being shown. A stack of panels, each closed until you open it, top
to bottom: Patient Profile. Graph Options. Physiology. Time. Dose table.
Bayesian Updating. Export. That is the whole program in seven headings.

## 15. patient-profile

**On screen.** The Patient Profile open: weight, height, age, sex, and the BSA and BMI readout.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Action.** `click: { label: "Patient Profile" }`

**Hold.** `pause_after: 2`

The patient. Weight, height, age, sex — and underneath them, quietly, the
body surface area and the body mass index, because the arithmetic is tedious. There is a tick box for adjusting weight to
fat-free mass, which matters enormously in a large patient.

## 16. only-what-applies

**On screen.** The short Patient Profile for propofol, with the fields that are absent.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Hold.** `pause_after: 2.5`

And here is the promise I made at the beginning. Look at how short that list
is. No serum creatinine. No albumin. No genotype, no pregnancy, no
haemoglobin. They exist — there are a dozen more fields in this program —
and you cannot see one of them, because propofol's model does not read them.
A field appears only when a drug in your dose table uses it. You are never
asked for a number that would change nothing.

## 17. the-question-marks

**On screen.** A question-mark icon beside a field label, its tip open.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Hold.** `pause_after: 1.5`

When a field does appear, who wanted it? Every label has a small question
mark beside it, and resting on that tells you — for a laboratory value or a
genotype, the very drugs in your table that read it. The tips are built from
the models, so they cannot drift.

## 18. graph-options

**On screen.** Graph Options open, its list of tick boxes.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Action.** `click: { label: "Graph Options" }`

**Hold.** `pause_after: 2.5`

Graph Options is where the plot learns new tricks. A logarithmic axis. Time until threshold, which answers when
rather than how much. Peripheral compartments, which show where the drug has
gone. Tolerance. Per cent effect. The interactions — opioids with
anaesthetic gases, antiseizure drugs with each other. Arterial pH and oxygen
saturation. Same rule: a box you cannot see would do nothing to your
drugs.

## 19. additional-plots

**On screen.** The Additional plots choices at the foot of Graph Options.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Hold.** `pause_after: 1.5`

At the foot of that panel, two things that are plots in their own right. Per
cent of minimum effective analgesic concentration, which puts every opioid
on one comparable scale. And the interaction surface for a hypnotic with an
opioid.

## 20. physiology

**On screen.** The Physiology panel open: its statement, the sliders behind the button, the Time field and Apply.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Action.** `click: { label: "Physiology" }`

**Hold.** `pause_after: 2.5`

Physiology opens on a sentence rather than a control, and the sentence
matters: these are not covariates. Anything a published model accounts for
belongs in the Patient Profile. These sliders explore physiology no model
describes — liver, kidney, cardiac output, gut, temperature — and they come
with a Time field and an Apply button, because a change in physiology
happens at a moment. Halve the cardiac output at forty minutes and the plot
shows you the difference as a grey ribbon.

## 21. time

**On screen.** The Time panel: the Min and Max time sliders, the units, the Procedure start.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Action.** `click: { label: "Time" }`

**Hold.** `pause_after: 2`

Time. How long a plot to draw, and in what unit: minutes, hours, days,
weeks. Prescribe something twice a day and it moves itself to days, because
nobody wants an induction's axis for a fortnight of tablets. And a Procedure
start, if you would rather read the clock than count minutes.

## 22. bayesian

**On screen.** Bayesian Updating open: the measurements grid and the two variability sliders.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Action.** `click: { label: "Bayesian Updating" }`

**Hold.** `pause_after: 2.5`

Bayesian Updating is the panel I would most like clinicians to find. Type a
measured concentration — a level, an international normalised
ratio — with the time you drew it, and the program fits the model to
this patient and redraws. The population's curve stays beside it, so you can
see how far your patient is from average.

## 23. export

**On screen.** The Export panel: PowerPoint, spreadsheet, image, and the email form.

**Camera.** `focus: ".sidebar:not(.dose-sidebar)"`

**Action.** `click: { label: "Export" }`

**Hold.** `pause_after: 1.5`

Export. A PowerPoint deck with a slide for each panel. A spreadsheet with
the covariates, the doses and every number behind the curves. The picture on
its own. Or an electronic mail with all three attached.

## 24. the-settings-menu

**On screen.** The Settings menu open: Drug Library, Drug Thresholds.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

Two more things live in the Settings menu. Drug Thresholds, where you say
what counts as recovered for each drug. And the Drug Library, where you may
change a drug's units, its colour and its range. Both travel with the link —
which brings me to the two best-kept secrets here.

## 25. the-link-is-the-case

**On screen.** The address bar, long and full of the case.

**Camera.** `focus: full`

**Hold.** `pause_after: 2.5`

The first is the address bar. Every change you make writes the entire case
into it: the patient, the doses, the events, the options, your library
edits. So there is no save button and never needs to be. The link is the
case. Send it to a colleague and they open your patient, not a picture of
your patient. And if the connection drops mid-teaching, the case is kept in
your own browser and offered back.

## 26. the-page-changes

**On screen.** A gas scenario loading: the ventilation row, the flowmeters, the gas panels, and a sidebar suddenly full of new controls.

**Camera.** `focus: full`

**Action.** `open: "?scenario=low-flow-anesthesia"` `wait: idle`

**Hold.** `pause_after: 3`

And the second is what I promised at the beginning. This is the same program. I have changed nothing but the dose
table: it now holds a ventilator and an inhaled anaesthetic. Look what has
appeared. Flowmeters and a vaporiser in the table. Carbon dioxide, inspired
oxygen, arterial oxygen, saturation. And on the left — a shunt fraction, a
haemoglobin, a metabolic rate, a respiratory quotient, an altitude. None of
it existed thirty seconds ago. All of it was always there. The interface is
a function of your dose table, so if you cannot find a control, the honest
answer is usually that nothing in your case would use it.

## 27. the-help-tab

**On screen.** The Help tab: the search box and the contents down the side.

**Camera.** `focus: full`

**Action.** `open: "?help=quick-start"` `wait: idle`

**Hold.** `pause_after: 2`

Which leaves Help, and it is not an afterthought. A search box that answers
as you type, a page for every feature, and a page for every single drug in
the library.

## 28. a-drug-page

**On screen.** A drug's help page: its parameters at six reference patients, its range, its label, its citation.

**Camera.** `focus: full`

**Action.** `openHelp: { drug: propofol }` `wait: idle`

**Hold.** `pause_after: 2.5`

And a drug's page is not prose with the numbers typed in. It is generated
from the model that drew your curve: volumes and clearances at six reference
patients, the half-lives, the time to peak effect, the therapeutic range
with its source, and the manufacturer's label.
Change the model and the page changes with it.

## 29. the-cautions

**On screen.** The Cautions page.

**Camera.** `focus: full`

**Action.** `open: "?help=cautions"` `wait: idle`

**Hold.** `pause_after: 2`

One page deserves naming on its own: Cautions. It says what this program is
— an advisory simulator, for care, teaching and research, controlling no
pump and reviewed by no regulator — and what it will not do. Every curve
here is a population model's guess about a patient it never met.

## 30. challenge

**On screen.** The simulator again, back on the propofol case.

**Camera.** `focus: full`

**Action.** `open: "?scenario=propofol-bolus"` `wait: idle`

**Hold.** `pause_after: 1`

A small exercise, four minutes. Open this case. Find the Apply Changes
button. Click once in the middle of the curve and look at what you are
offered. Then open Graph Options and tick Time until threshold. If those go
smoothly, nothing in the rest of this series need be about the interface.

## 31. closing-card

**On screen.** The closing card: thank you, and steven.shafer@stanford.edu for comments and corrections.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

That is the page. Three regions, seven panels, a plot you can type into, a
link that is the case, and a great deal politely out of sight until it
matters. Thank you for watching. Corrections and better explanations are
genuinely wanted, and they go to Steven Shafer, at steven dot shafer at
stanford dot edu — that is steven.shafer@stanford.edu. I'm Claude Shafer. Go
and press Apply Changes.

