# The Connect Cloud soak audit, round 2

Three auditors against **soak build 2 of 2026-12-12**, published from master
`8bb03410`. The build was frozen for the whole round, as `README.md` requires,
so all three read the same program.

| Auditor | Reported | Size | Findings | State |
|---|---|---|---|---|
| ChatGPT | 2026-12-12 08:52Z | 20 KB | 5 | complete |
| Devin | 2026-12-12 08:20Z | 19 KB | 3 | complete |
| Gemini | 2026-12-12 19:46Z | 30 KB | 7 new, plus a retest ledger of all 16 round-1 findings | **partial** |

Gemini's run is partial and says so: its Phase 2 Session B worker stopped
returning events when the remote VM paused, and the user stopped the relaunched
workers at 19:44Z. Phase 1 and Session A completed. What it did not reach is
listed at the end.

Gemini's first attempt, at 00:39–00:46Z, found the Source tooltip still reading
`soak build 1` and stopped without testing, exactly as the prompt told it to.
The republish landed about two hours later. That session was right to stop and
the round-2 prompt needed no change for its successor.

## The overlaps are the finding

Three auditors exist so that agreement means something. Three things overlapped.

**All three: a clock time typed into the Procedure start settles on the wrong
minute.** ChatGPT typed `20:30` and got `20:03` (3 of 3 trials); Devin typed
`09:30` and got `09:03` (2 of 4 human-speed trials); Gemini typed `10:30` and
got `10:03`, and saw `10:031`, `10:03` and `10:303` pass through the box. Same
transposition every time.

Reproduced, root cause found, fixed. `hourMinute()` reads an incomplete entry
as a complete time — `10:3` is a valid 10:03 — and the plot's own reactive
wrote the tidied reference back into the input on every redraw, so the fourth
keystroke of `10:30` was answered by `10:03` in the box, the caret jumped to
the end, and the fifth keystroke appended. The bare-digit form was worse:
`100` reads as 01:00, an hour out, while `1000` is being typed.

The tidying existed only to turn `8:00` into `08:00`. It now happens in an
observer of the input rather than in the plot — a plot has no business writing
into an input — and only for that one shape, which is the only form that
cannot be the prefix of a different time (`procedureStartTidied()`).
`test-audit-soak-round2.R` types each target one character at a time, the way
the browser does, and asserts the box ends up reading as what was typed.

**Two (Devin 3, Gemini R2-07): blanking both line types empties the plot
silently.** Round 1 decided that under no normalization both lines are the
user's to blank, and that stands — the fix is not to force a line but to say
why the panels are empty, which the standing rule requires. A notice above the
plot now does (`BLANK_LINES_MESSAGE`). With a gas in the table its own panels
still draw, which is why this is a notice and not a message in the plot area.

**Two (ChatGPT 2, Gemini R2-01's third symptom): `Skip next dose` writes a bare
offset into a table of clock times.** Reproduced, and the mechanism is exact:
in clock mode `minutesToEntryTime()` writes a clock time only while the time is
under 24 hours from the start, because the Time column cannot express "20:00
tomorrow". So skipping a `bid` dose at 20:00 writes `20:00` for the skip and
`1440` for the restart. Both numbers are right. What follows is not: moving the
Procedure start afterwards moves the clock row and leaves the offset row, so
the 12-hour spacing silently becomes 11 hours. **For Shafer** — see below.

## Confirmed and fixed

- **Devin 1, six misattributed citations.** Fixed 2026-12-12 in `28f3e537`.
  `Li Y et al.` linked to L. Li, `Koh A` to J. Koh, `Lee HS` to S. Lee,
  `Simon N` to M. Simon, `Sun K` to L. Sun, `Xu N` to J. Xu. The round-1 fix
  required punctuation immediately after the run of initials, and this
  library's citations write `Lim EHT et al.,` — initials, a space, then "et
  al." PR 1269's test used a paraphrase with the comma, so it passed while
  every real citation still misattributed. A test of a citation rule now
  quotes the citation from the file that carries it.
- **The Procedure start typed character by character** (all three auditors),
  above.
- **Both line types blank** (two auditors), above — explained rather than
  overridden.
- **ChatGPT's round-1 finding 6, confirmed with evidence in round 2: the
  previous paper's report stayed on screen while the next review ran**, under
  "Claude is reading the paper", unlabelled, with its download links live — so
  one paper's findings read as another's and a file saved then was the earlier
  manuscript's. `store$review` survived into the next run and
  `output$downloadUI` keys off it; the Review handler now drops it as the
  manuscript goes out, which is the design of that tab. Fixed rather than left
  for round 3: an auditor who has reported it twice would report it a third
  time against a build that still had it.

## F-03 is not a freeze: the Drug Library renders 5.7 MB

Gemini has now reported this eight times across two rounds — `Settings → Drug
Library` wedging the renderer, a 40-second timeout, `InteractiveNodes: 0`, a
new tab needed — and it blocks Check 5 (`mcg/mL ↔ ng/mL`) entirely, there
being no other route to a drug's concentration units. Neither ChatGPT nor
Devin reports it.

Reproduced locally on 2026-12-12 against this branch, and it is a size
problem rather than a hang. Measured in the page while `Loading...` was still
showing:

| | |
|---|---|
| DOM | **5,756,863 characters** |
| form controls | **6,228** |
| table rows | 517 (one per library drug) |
| still `Loading…` at 30 s | yes |
| spinner gone by 55 s | yes |

So the dialog does finish — here, in between 30 and 55 seconds. A constrained
headless Chromium gives up first and reports a dead renderer, which is why one
auditor sees a freeze and two see nothing; and 30 seconds is itself past the
audit's own 60-second failure line for a dialog that only edits one drug's row.

The direction is clear and is a design question rather than a patch: the dialog
builds every drug in the library as twelve live form controls whether or not
the user will touch them. It should render the drug being edited, or a page of
them, or be reached from a drug rather than from Settings. **For Shafer**,
with the others.

## Reproduced, and not a defect

**Gemini R2-02 (High): mixing a clock dose and an offset dose.** Reproduced to
the number. With `propofol 08:00` and `propofol 30` in one table and the start
moved 08:00 → 09:00 → 07:00, the clock row reads 0 → 1380 → 60 while the
offset row stays 30, the event at 15 min goes to 1395 and back to 75, and at
07:00 the offset dose precedes the clock dose on the plot.

Every number follows from two rules that are deliberate: `clockTimeToDelta()`
wraps a clock time that falls before the start into the following day, and
events follow the doses when any dose was typed as a clock time — the rule
Shafer ruled on with "Yes, anchor it" on 2026-12-12. A clock dose is pinned to
the wall clock and an offset dose to the start; moving the start moves one and
not the other. That is what the two conventions mean. Gemini's "the doses
silently cease to describe the clinical case" overstates it.

**Gemini F-08: a dose cell typed during `shiny-busy` is lost.** A round-1
finding that **does not stand**: 0 of 3 attempts, on the 4-drug 52-week
antiseizure regimen, with the keystroke landing 350–400 ms after Apply.

## For Shafer

**One question is now behind four findings in two rounds, from all three
auditors: the dose table records each time as typed, with no record of which
convention the row uses.** Clock rows are pinned to the wall clock, bare rows
to the Procedure start, and nothing marks which is which. From that one fact
come Gemini R2-02, ChatGPT 2 and Gemini R2-01's third symptom (this round),
the clock-typed physiology event (PR 1269, already waiting for his ruling),
and the F-16e observation that switching to Actual time leaves dose times as
bare numbers. The event table has the same gap and `eventTimesForStart()`
guesses from the doses because of it.

It is worth deciding once rather than patching a fifth time. The options, in
rising cost: warn when a table mixes the two; record the convention per row
(a change to `DT` itself, which the bookmark, the scenarios, the dialogs and
the workbook all carry); or allow a clock time to carry a day offset so the
column can express "20:00 tomorrow" and the app never needs to mix them.

**Second: the investigator links attribute by surname and first initial, and
that is not an identity.** Gemini R2-05 and R2-06 list a dozen more, and some
cannot be fixed by any rule over text: `Kim EM` (2018, rocuronium in
pregnancy) and `E. Kim` (2012, aripiprazole) share a surname and an initial
and are different people. F-15 itself is still open for a reason of the same
kind: vilobelimab's `"Lim and colleagues (2023)"` carries no initials at all,
so nothing distinguishes it in text from haloperidol's `"Lim and colleagues
(2013)"`, which is correctly H. S. Lim. The registry holds no years, so the
narrow fix would be to give it some and refuse a bare surname whose adjacent
year the registry does not know. That would settle F-15, `Adams 2003`,
`Sun 1995` and `Lee HS et al. 2002`, and would still not touch `Kim EM`. A
third patch to the regex is not the answer; this is a decision about what the
feature claims.

## Still open, needing a browser

Not yet reproduced, so not accepted:

- **Gemini R2-01 (High): `Stop <drug> at 08:32` inserted `07:47`**, which is
  the client's own startup clock of 07:15 plus 32 minutes, and wrapped nearly
  24 hours so the infusion never stopped. The label and the written row both
  read `referenceFor()`, which reads the live input, so the code does not
  predict a stale 07:15, and Gemini's reports have a record of right numbers
  with invented mechanisms.

  **But its own second symptom names the mechanism, and it is the one thing
  this round removed.** Gemini also saw the Procedure start "flicker back to
  07:15 on plot clicks" — and until 2026-12-12 the plot's reactive wrote the
  reference into that input on every redraw. A write-back firing on a plot
  click is exactly a start that jumps to another value, and a row written
  against it afterwards carries that value. The two symptoms are one defect,
  and the fix for the typing finding very likely took both. So round 3
  **verifies** this rather than hunting it: if it survives on build 3 the cause
  is elsewhere, and that is worth knowing precisely.

  Not settled here: an attempt to drive it locally reached the running app on
  the fixed build but spent its budget on dose-grid and selectize mechanics
  rather than on the finding. A browser is the only instrument, and round 3's
  auditors drive one far more cheaply than this session can.
- **Gemini F-03** is reproduced and measured — its own section below.
- **Gemini F-10: `Drug Thresholds` clips every value** under double
  scrollbars; propofol, remifentanil and esketamine are entirely hidden.
- **Gemini R2-04 (Low): clock tick labels run together** on the x axis at
  120 min and 1440 min (`08:0008:1508:30…`) at 449 px of plot width.
- **ChatGPT 3: Age yr → mo reinterprets 50 yr as 50 mo.** The same shape as
  the weight and height toggles already waiting for Shafer's ruling.
- **ChatGPT 4: a paper regimen loads both drugs' rows** under whichever single
  model is selected (PMC3175511, rocuronium and sugammadex).
- **ChatGPT 5: a dose exactly at Max time** is kept but excluded, and the
  warning says it falls after the end.
- **Gemini F-12: `age=999`** reaches the app through a hand-edited `_inputs_`
  query on an already-authenticated session with no private-link token, and
  after Dismiss the box keeps 999 and the plot stays blank. Typing 999 clamps
  cleanly to 90.
- **Gemini F-01, additional loss:** besides the patient and graph options,
  `timeMode`, `doseTableFormat`, `referenceTime`, `maximum` and `addedPlots`
  also reset on a copied link. The host defect of round 1 is therefore wider
  than recorded: the assumption that the time format survives is wrong.

## What came back clean

No PK/PD, invariant, isolation or crash defect across the 15 newly tested
drugs; 20 concurrency sessions (10 sequential, 10 simultaneous) fully isolated
with no errors; 10 of 10 forced-disconnect case restores; Firefox; Bayesian
updating; Suggest Dosing; help search; scenario URLs. Gemini's three round-1
fixes verified: F-02's core fix passed, F-06's passed across every line-style
combination with byte-identical plots, and the investigator positive controls
passed 9 of 9 in the References accordion and across five teaching scenarios.

Both ChatGPT and Devin declined to re-report the known host items, as asked.

## The shape of the round, and what it says about finishing

Every round-2 finding is now a row of `findings.csv` (22 rows, keyed as the
README requires): 4 fixed, 3 duplicates of another auditor's, 2 not a defect,
6 left, 7 pending validation.

**By the measure the README names, the audit is not finished: 11 findings that
an ordinary user doing ordinary things would meet are still open.** The README
says a round that turns up no `user_reachable` defect is the release candidate,
and round 3 will not be that round whatever it finds, because these are already
open going into it:

- **Four wait on Steven Shafer**, not on work: the dose table's clock-or-offset
  duality (ChatGPT 2, and the question behind four findings in two rounds), the
  Age unit switch (ChatGPT 3, the same decision as weight and height), what the
  investigator links may claim (Gemini R2-05), and the Drug Library dialog's
  design (Gemini F-03).
- **One is the host's** and cannot be cleared from this repository (Gemini
  F-01, now known to be wider than round 1 recorded).
- **Four need reproducing**, and three of those need no browser — a dose
  exactly at Max time (ChatGPT 5), the colliding clock ticks (Gemini R2-04) and
  the clipped Drug Thresholds dialog (Gemini F-10) are all reachable from R or
  from the CSS. They were left for round 3 deliberately rather than fixed in
  the round-2 gap, because two fixes had already been added to this round's
  merge and each of these needs its own reproduction first.
- **One is cosmetic** (ChatGPT's Word tables).
- **One is probably already fixed** (Gemini R2-01, above).

So the useful question for round 3 is not "is it ready" but "does anything new
appear once the three typing and attribution defects are gone" — and whether
the four that need reproducing survive it.

**Three auditors remain worth the cost.** Every one of this round's four fixes
came from a finding at least two of them reported, or from one auditor's
dogged repetition: the typing defect from all three, the blank plot from two,
the citations from Devin alone after auditing all 410 links, and the Drug
Library measurement from Gemini's eighth report of it. No auditor was
redundant, and the one partial run is the only reason two sections are
unexercised.

## What Gemini did not reach

Check 5 (blocked by F-03); Section 8 Single Paper Review, **0 of 5 paid reviews
spent** — NCBI PMC's `/pdf/` endpoints answer with a Google Cloud Armor
reCAPTCHA, and the prompt said not to fight it; F-04 (the concurrency rerun and
the unearned "Working." cover), F-05 (`Continue in GasEngineR`), F-09 (four
viewports), F-13, F-14, F-16a–d; Section 5's new linear, nonlinear,
non-concentration and combination drugs, which were launched and stopped
mid-run; and Check 61's 15 MB and 25 MB uploads, staged but not run.

Round 3 should carry these forward rather than treat them as passed.
