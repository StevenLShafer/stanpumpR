---
# The storyboard IS the episode: edit the narration here (wisecracks welcome),
# and the build follows. videos/README.md explains the format.
episode: 2
slug: population-pk
title: Where the numbers come from, and what a population model actually claims
track: Orientation
kind: paper
standalone: true
runtime_max_minutes: 15

# No `scenario:`, and deliberately no stanpumpR: this episode is about the
# papers (Shafer, 2026-12-11, "For episode 2, lets just talk about papers,
# not stanpumpR"). Every scene is a cutaway to videos/diagrams/.
#
# The numbers spoken here are the PAPERS' numbers, not the package's, so
# unlike every app episode they are typed rather than resolved at build
# time. Each one is in a digest card that was read off the PDF:
#   propofol      papers/digests/PMID_29661412.md  (Eleveld 2018, Table 2)
#   remifentanil  papers/digests/PMID_9009935.md   (Minto 1997, Table 2)
#   remifentanil  papers/digests/PMID_28509794.md  (Eleveld 2017, Table 3)
# Minto's Table 2 is the SIMPLE model, no covariates. stanpumpR's Minto
# companion runs the covariate model of Table 3, and nothing here says
# otherwise: Table 2 is on screen because its two columns ARE the lesson.
#
# The conceptual frame, and the weights-and-scales example in scene 11, are
# from Fisher DM and Shafer SL, "Fisher/Shafer NONMEM Workshop: Basic
# Concepts" (pp. 7-12) and its companion "Examples" (Example 1), which Steve
# supplied on 2026-12-11. The workshop's own Example 8 fits the Minto
# remifentanil data, so both papers on screen are in the course too.

# The written documentation this episode must stay true to. A pull request
# that changes one of these pages is a pull request that has to look here
# (videos/README.md, "Checked against the documentation").
documents:
  - models/bayesian
  - models/minto-schnider
  - drugs/propofol
  - drugs/remifentanil

# `approved:` is the record that the person has read their own lines. Being
# handed somebody's voice is not that person's approval, and neither flag is
# Claude's to set: until both are true the film carries DRAFT burnt in.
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
---

# Episode 2 — Where the numbers come from, and what a population model actually claims

> A population model estimates two things, not one: the typical patient, who
> does not exist, and how far real people depart from him. The second number
> is printed in every paper and read by almost nobody.

## 1. cold-open

**Speaker.** Claude Shafer

**On screen.** The propofol paper, set as a page: the title alone.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-propofol, stage: 0 }`

**Hold.** `pause_after: 2`

Hello, I'm Professor Claude Shafer. With me today is Professor Claude
Henthorn. We answer to Steve and Tom. The voices are synthetic; the
pharmacology, I am assured, is not. The opinions behind mine are Steve
Shafer's, who wrote stanpumpR: he has no conflicts of interest to declare,
and nor, being a computer, have I. Now — today there is no software. No program, no plot, no buttons. Today
there is a paper. This one, in fact, and one other, and by the end of the
quarter hour you will know precisely what a paper of this kind is claiming
about your patient. Which, I warn you now, is rather less than most people
assume.

## 2. tom-arrives

**Speaker.** Claude Henthorn

**On screen.** The title still.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

And I am here because Steve has a habit of saying "the model says" as though
a model were a witness under oath. So. A paper. Whose paper, and why should
anybody in an operating room care?

## 3. the-propofol-paper

**Speaker.** Claude Shafer

**On screen.** The authors appear under the title.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-propofol, stage: 1 }`

**Hold.** `pause_after: 1.5`

Eleveld, Colin, Absalom and Struys, from Groningen. If you have given
propofol by a target-controlled pump in the last few years, these four
people chose a great deal about your afternoon, and you have very probably
never heard their names.

## 4. the-journal-line

**Speaker.** Claude Shafer

**On screen.** The journal line: British Journal of Anaesthesia, 2018.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-propofol, stage: 2 }`

**Hold.** `pause_after: 1.5`

The British Journal of Anaesthesia, two thousand and eighteen, volume one hundred and twenty,
pages nine four two to nine five nine. I give you the page numbers not out
of pedantry but because this is the whole point: a model in a program is
not an opinion the program holds. It is a citation. You can go and read it,
and disagree with it, and some of you should.

## 5. the-size-of-it

**Speaker.** Claude Shafer

**On screen.** The study's scale: 1,033 people, 15,433 concentrations, 30 studies, ages 27 weeks to 88 years.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-propofol, stage: 3 }`

**Hold.** `pause_after: 2`

And look what it cost. One thousand and thirty-three people. Fifteen
thousand four hundred and thirty-three measured concentrations. Thirty
separate studies, pooled — which is to say thirty groups of investigators,
over some decades, each of whom drew blood from volunteers and patients and
wrote it down. The youngest was twenty-seven weeks post-menstrual age. The
oldest was eighty-eight years. That is the raw material. Hold it in mind
when somebody tells you a model is "just a guess".

## 6. the-remifentanil-paper

**Speaker.** Claude Shafer

**On screen.** The 1997 remifentanil paper: Minto and twelve others.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-remifentanil, stage: 0 }`

**Hold.** `pause_after: 2`

Now the opioid, and a confession. Minto, Schnider, Egan, and ten more,
Anesthesiology, nineteen ninety-seven. The last name on that list is Shafer, so Steve
declares an interest of the vainer sort: he helped write this one. Sixty-five
healthy volunteers, twenty to eighty-five years old, arterial samples, an
EEG running throughout.

## 7. sixty-five-people

**Speaker.** Claude Shafer

**On screen.** What Minto measured.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-remifentanil, stage: 1 }`

**Hold.** `pause_after: 1.5`

Sixty-five. Not sixty-five thousand. Sixty-five people, who lay still for an
afternoon with a cannula in an artery so that the rest of us would know what
remifentanil does. Nearly every remifentanil pump in the world still runs on
what those sixty-five afternoons bought.

## 8. tom-two-papers

**Speaker.** Claude Henthorn

**On screen.** The 1997 paper alone.

**Camera.** `focus: full`

**Hold.** `pause_after: 1`

Hold on. You said two papers for propofol — thirty studies — and now one
paper for remifentanil from nineteen ninety-seven. Has nobody looked at it since?

## 9. the-second-remifentanil-paper

**Speaker.** Claude Shafer

**On screen.** The 2017 paper appears below the 1997 one.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-remifentanil, stage: 2 }`

**Hold.** `pause_after: 2`

They have, and here is the second one. Eleveld again, with Proost, Vereecke
and others, Anesthesiology, two thousand and seventeen. A hundred and thirty-one people this time,
from five days old to eighty-five years, from two and a half kilograms to a
hundred and six.

## 10. the-lineage

**Speaker.** Claude Shafer

**On screen.** The arrow: the 2017 paper re-analyzed the 1997 volunteers, with children and patients added.

**Camera.** `focus: full`

**Action.** `diagram: { show: paper-remifentanil, stage: 3 }`

**Hold.** `pause_after: 2.5`

And this is the part I want you to see. The newer paper did not replace the
older one by contradicting it. It went and got the older one's sixty-five
volunteers — the same afternoons, the same arterial samples — and added
thirty-six children and thirty more patients, and fitted the lot together.
Models are not rivals shouting across a room. They are drafts. The twenty-seventeen
paper is a better draft because ninety-seven wrote down its data properly.

## 11. what-is-it-claiming

**Speaker.** Claude Shafer

**On screen.** The table from the 1997 paper: six parameters, both columns still empty.

**Camera.** `focus: full`

**Action.** `diagram: { show: parameter-table, stage: 0 }`

**Hold.** `pause_after: 2`

So: what does a paper like this actually produce? This. A table. Six rows
for this drug — three volumes and three clearances — and that, structurally,
is the entire output of an enormous amount of work. But the rows are not
the lesson. The columns are.

## 12. the-value-column

**Speaker.** Claude Shafer

**On screen.** The Value column fills in: 4.98, 9.01, 6.54, 2.46, 1.69, 0.065.

**Camera.** `focus: full`

**Action.** `diagram: { show: parameter-table, stage: 1 }`

**Hold.** `pause_after: 2`

Here is the first column, and it is the one everybody reads. Central volume,
four point nine eight liters. Elimination clearance, two point four six
liters per minute. These are the numbers that get quoted, built into pumps,
and printed on teaching slides. They describe the typical patient.

## 13. tom-is-difficult

**Speaker.** Claude Henthorn

**On screen.** The Value column.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

The typical patient. Steve, I have anesthetized a great many people,
including many of the residents who have listened to my lectures, and I have
never once met the typical patient. Who is he? Where does he live?

## 14. nobody

**Speaker.** Claude Shafer

**On screen.** The Value column still.

**Camera.** `focus: full`

**Hold.** `pause_after: 2`

Nowhere. He does not exist, and that is not a flaw in the method — it is the
method. The typical patient is a construction: the set of parameters that,
taken together, best describes the middle of a population. He is an average
in the way that two point four children is an average. No household has had
two point four children. The number is still worth knowing.

## 15. the-second-column

**Speaker.** Claude Shafer

**On screen.** The %CV column appears beside the Value column.

**Camera.** `focus: full`

**Action.** `diagram: { show: parameter-table, stage: 2 }`

**Hold.** `pause_after: 2.5`

Which brings us to the second column, the one almost nobody reads, and the
reason Tom's objection has an answer. Per cent CV. This column is the
paper's estimate of how far real people depart from that imaginary man. It
is printed right there, in the same table, in the same paper, by the same
authors — and it is routinely ignored by everyone who quotes the first
column.

## 16. tight-and-wide

**Speaker.** Claude Shafer

**On screen.** The tightest and widest rows light up: clearance 23%, the deep volume 63%.

**Camera.** `focus: full`

**Action.** `diagram: { show: parameter-table, stage: 3 }`

**Hold.** `pause_after: 2.5`

Read across. Clearance: twenty-three per cent. The deep peripheral volume:
sixty-three. The same drug, in the same sixty-five people, on the same
afternoon — and one parameter is known three times as precisely as another.
Clearance is a real physiological process, and behaves itself. The third
volume is a mathematical convenience, and does not.

## 17. the-scales

**Speaker.** Claude Shafer

**On screen.** An empty chart: weight in kilograms, one column per person.

**Camera.** `focus: full`

**Action.** `diagram: { show: two-sources, stage: 0 }`

**Hold.** `pause_after: 1.5`

Now, where does a number like twenty-three per cent come from? Steve and
Dennis Fisher have taught this for twenty years with bathroom scales, and I
have never found a better way to put it. Ten people. Ten scales. Each person
stands on all ten.

## 18. ten-people

**Speaker.** Claude Shafer

**On screen.** Ten dots: the ten people's true weights, from 32 to 105 kilograms.

**Camera.** `focus: full`

**Action.** `diagram: { show: two-sources, stage: 1 }`

**Hold.** `pause_after: 2`

These are their true weights, which in real life nobody knows. From
thirty-two kilograms to a hundred and five. Spread out, as people are.

## 19. one-hundred-readings

**Speaker.** Claude Shafer

**On screen.** Every reading appears: ten crosses clustered around each person's dot.

**Camera.** `focus: full`

**Action.** `diagram: { show: two-sources, stage: 2 }`

**Hold.** `pause_after: 2.5`

And these are the hundred readings. Notice that no scale agrees with any
other scale, and none of them is right. Look at the gentleman at a hundred
and five: his ten scales said ninety-three, and a hundred and fourteen, and
eight numbers in between. If you had used one scale once, you would have
walked out with a number that was wrong, and no way of knowing it.

## 20. between-people

**Speaker.** Claude Shafer

**On screen.** A bracket marks the spread between people: interindividual, about 30 per cent.

**Camera.** `focus: full`

**Action.** `diagram: { show: two-sources, stage: 3 }`

**Hold.** `pause_after: 2.5`

There are two quite different things scattered in this picture, and the
whole discipline turns on telling them apart. The first is the spread
between the people — about thirty per cent here. That is not error. Nobody
has made a mistake. That is simply what people are like, and in medicine it
is at least as important as the average. It is called interindividual
variability, and it is biology.

## 21. within-one-person

**Speaker.** Claude Shafer

**On screen.** One person's ten readings are ringed: intraindividual, about 5 per cent.

**Camera.** `focus: full`

**Action.** `diagram: { show: two-sources, stage: 4 }`

**Hold.** `pause_after: 2.5`

The second is the spread within one person — about five per cent. His weight
did not change between scales. That is the scales. In a pharmacokinetic
study it is the assay, the clock, the dose that was not quite what the chart
says, and the person's fluctuating physiologic state. It is called
intraindividual, or residual, variability, and in a paper it is a single
number near the bottom of the table.

## 22. tom-is-difficult-again

**Speaker.** Claude Henthorn

**On screen.** The whole picture, both labels.

**Camera.** `focus: full`

**Hold.** `pause_after: 1.5`

Now wait. You have the people, and you have the scales. But what if the
scales are fine and the model itself is wrong? A person is not three tanks
joined by pipes. Where does being wrong about that go?

## 23. the-honest-answer

**Speaker.** Claude Shafer

**On screen.** The whole picture.

**Camera.** `focus: full`

**Hold.** `pause_after: 2.5`

Into the same bucket, Tom. It is lumped in with the assay error and the
mistimed samples and called residual. Steve and Dennis wrote, in their own
teaching notes, that if this makes you vaguely uncomfortable, it should —
that calling model misspecification "residual error" glibly passes over what
can be a significant problem. It is the most candid sentence in the field,
it is in the course they teach, and it is why a residual of five per cent
should never be read as "the model is ninety-five per cent right".

## 24. nonmem

**Speaker.** Claude Shafer

**On screen.** NONMEM, with the name expanded.

**Camera.** `focus: full`

**Action.** `diagram: { show: nonmem, stage: 0 }`

**Hold.** `pause_after: 2`

One last thing, and then you may go. How does anyone get those two columns
out of a thousand people's blood? With this. [NONMEM|NON-mem]. It stands for
nonlinear mixed effects modeling, and the mixed effects of the name are
exactly the two things we have just separated — the fixed, which apply to
everybody, and the random, which are how individuals differ.

## 25. three-things

**Speaker.** Claude Shafer

**On screen.** The three estimates: the typical patient, between people, what is left.

**Camera.** `focus: full`

**Action.** `diagram: { show: nonmem, stage: 1 }`

**Hold.** `pause_after: 2`

It estimates three things at once, from everybody's data at the same time.
The typical patient. How far people depart from him. And what is left over
when both have been accounted for. Every population paper you will ever read
is reporting those three, whatever its table looks like.

## 26. ucsf

**Speaker.** Claude Shafer

**On screen.** UCSF, Lewis Sheiner and Stuart Beal.

**Camera.** `focus: full`

**Action.** `diagram: { show: nonmem, stage: 2 }`

**Hold.** `pause_after: 2.5`

It was written at the University of California, San Francisco, by Lewis
Sheiner and Stuart Beal, who did not merely write a program — they taught
most of this field how to think. Sheiner died in two thousand and four, at sixty-four. Beal
followed not long after. Steve knew them both, and would like it recorded
that a good deal of what he is about to spend fifty videos telling you, they
told him first.

## 27. not-the-only-one

**Speaker.** Claude Shafer

**On screen.** The other programs: Monolix, Phoenix NLME, Pumas, nlmixr2, Stan.

**Camera.** `focus: full`

**Action.** `diagram: { show: nonmem, stage: 3 }`

**Hold.** `pause_after: 2.5`

It remains the standard against which the others are measured. It is no
longer the only one. Monolix, Phoenix, Pumas, nlmixr two,
Stan — papers fitted in all of them arrive regularly, and a model is not
better or worse for the program that found it. Judge the data and the
design. The arithmetic is not where papers go wrong.

## 28. what-to-do-with-this

**Speaker.** Claude Shafer

**On screen.** The table again, both columns, with the two marked rows lit.

**Camera.** `focus: full`

**Action.** `diagram: { show: parameter-table, stage: 3 }`

**Hold.** `pause_after: 2.5`

So here is what to take to the next paper you read. Find the table. Read the
second column before the first. Ask who the patients were, and whether your
patient could have been among them. And when a program draws you a confident
line through the middle of a page, remember that the paper behind it also
published, in the next column along, exactly how much it expects to be
wrong.

## 29. tom-signs-off

**Speaker.** Claude Henthorn

**On screen.** The closing card.

**Camera.** `focus: full`

**Action.** `diagram: { show: wordmark, stage: 1 }`

**Hold.** `pause_after: 1`

That is better than "the model says". I'm Claude Henthorn, and I shall be
back the moment he starts making claims about brains.

## 30. closing-card

**Speaker.** Claude Shafer

**On screen.** The closing card: the address, and where corrections go.

**Camera.** `focus: full`

**Hold.** `pause_after: 2.5`

You generally are. A typical patient who does not exist, a column that says
how wrong he is, and two kinds of variability that must never be confused.
Thank you for watching. Corrections and better explanations are genuinely
wanted, and they go to Steven Shafer, at steven dot shafer at stanford dot
edu — that is steven.shafer@stanford.edu.
