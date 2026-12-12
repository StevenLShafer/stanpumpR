# Round 1: what the three reports found, and what was done

**The build.** `stanpumpR 0.0.1.9002, commit not recorded, soak build 1 of
2026-12-11`, the Source tooltip all three auditors quoted, on the Connect
Cloud soak. The tooltip says *commit not recorded* because a host that
publishes from git runs neither deploy workflow, so nothing writes the commit
into `config.yml`; `README.md` maps the build to master as it stood that day.
That gap is itself a migration finding and is recorded in AGENTS.md.

**Who read it when.** Devin filed at 20:36 UTC, ChatGPT at 20:50, Gemini at
22:41, all on 2026-12-11. Each worked black box, each says it read no source
and no other auditor's folder, and the three sets of timings overlap, so some
of the slowness each reports is the other two.

**Volume.** Devin 7 findings, ChatGPT 7, Gemini 16: 30 rows, 26 distinct.
**Thirteen have been validated so far and seventeen have not**; `findings.csv`
carries the state of each, and this file will be wrong about the rest until
they are. Nothing was changed on the strength of a report alone.

**Everything below was reproduced before anything was touched**, in one of
three harnesses: the package loaded under `devtools::load_all()` and driven
directly (`eventTimesForStart()`, `snapMaximum()`, `helpLinkInvestigators()`,
`simulateGases()`); the app running locally on port 7654 and driven in a
browser; and `curl` against both the local app and the soak, which is what
settled the biggest finding. That is the standing rule in AGENTS.md,
*Adversarial review by another LLM*, and this round is the clearest case yet
for it: the headline finding is real, and the one auditor who named a cause
named the wrong one.

## Found independently by more than one auditor

Four findings were reached by two auditors who could not see each other. That
is the strongest evidence a round produces, and all four held up.

- **A case link does not reopen the same case** (Devin 1, Gemini F-01). The
  dose table returns; the patient and every graph option revert to the startup
  defaults, silently. For an mg/kg regimen that is a wrong number a clinician
  could act on.
- **The quiet hour** (Devin 3, ChatGPT 7). Nine or ten of ten sessions closed
  at about an hour.
- **Every .xlsx names a drawing part that is not in the file** (Devin 7,
  ChatGPT 4; 5 of 5 and 19 of 19).
- **A display-unit round trip silently lengthens the plot** (ChatGPT 2,
  Gemini F-07).

## What was wrong, most reachable first

**1. No Shiny input restores from a link on Connect Cloud** (Devin 1, Gemini
F-01). Proved to be the host, not stanpumpR, three ways: on a byte-identical
query the local app serves `value="85"` and the soak serves `value="60"`; a
link the app itself refuses with HTTP 400 locally comes back as the ordinary
200 page there; and every query returns the same 321,490-byte page with
`Cache-Control: no-cache` asked for and `X-Cache: MISS`. Connect Cloud does
not give the page build its query string, so the Patient Profile, every Graph
Option, the time settings and the genotypes are lost. What survives is what
`onRestored()` applies from the websocket's own restore context — `DT`, `ET`,
the format — which is exactly the split Gemini named. F5 looks like it works
because Chrome puts the form fields back. Gemini blamed the
`private_link_token`; locally, with that token in the query, weight 85
survives, so the token is not the mechanism. **This breaks shared links and
the Reload this case recovery on that host**, which is the whole point of the
session-restore work, and it is the single fact that should decide the
migration.

**2. A physiology event created at t=0 teleports when the Procedure start
moves** (Gemini F-02). All three of its numbers reproduce from
`eventTimesForStart()` to the minute: a start of 20:45 moved to 08:00 sends an
event at 0 to 765 minutes, 21:00 sends it to 780, 18:15 to 615, by
`times[clock] <- ((from + times) - to) %% 1440`. This is the documented design
from Carbon's fourth UI audit, built to fix a worse bug, and round 5 saw the
same lead and classified it *as designed*. What a third auditor's reproduction
makes plain is the flaw underneath: an event created while the display was
elapsed time never had a clock identity, and the rule gives it one
retroactively, so it parts company with the doses, which stay anchored to the
start. It is also the shape of Shafer's own report that events away from time
0 did not appear, which AGENTS.md still records as unexplained. **Reversing
the rule is his decision**, because he settled the present one.

**3. The patient unit toggles reinterpret the number** (ChatGPT 1). True by
construction: `weight <- input$weight * weightUnit()`, the radio's value being
the multiplier, so clicking `lb` reads 70 as 70 lb and BSA falls to the 1.22
ChatGPT measured. Whether it should convert instead is Shafer's; the app's own
precedent is that the Drug Library's unit switch converts.

**4. A display-unit round trip lengthens the plot** (ChatGPT 2, Gemini F-07).
`snapMaximum(120, "days")` is 1440 because a day is the smallest the day
slider can express, and the return to minutes keeps it. The app's own
180-minute default goes the same way. Confirmed, ours, and fixable by
remembering the maximum before the switch.

**5. A citation's surname links to the wrong person** (Gemini F-15).
`helpLinkInvestigators("Lim EHT, et al. …", context = "citation")` returns
`data-investigator="lim-h"` — H. S. Lim, the 2013 haloperidol investigator —
because the registry holds exactly one Lim and the bare-surname rule treats
that as unique. Uniqueness in the registry is not uniqueness in the world, so
this will recur for any common surname.

**6. Every .xlsx names a missing drawing part** (Devin 7, ChatGPT 4). Real,
and not ours: a bare three-row workbook written by `openxlsx` 4.2.9
`saveWorkbook()` emits `xl/worksheets/_rels/sheet1.xml.rels` pointing at
`../drawings/drawing1.xml` and `../drawings/vmlDrawing1.vml`, neither in the
archive. openpyxl refuses it; LibreOffice opens it. **Excel was not tested by
either auditor, nor by me**, so nobody yet knows whether a user sees a repair
prompt.

## What did not hold

**The given CO₂ values** (Devin 4, "about 3 mmHg high", Medium, needs a
ruling) — and the two auditors flatly contradicted each other, ChatGPT
measuring 35.13/40.0 where Devin measured 37.93/43.11 at the same stated
weight. Settled by arithmetic: a 70 kg patient at 5.1 L/min gives
37.93/43.11, Devin's figures to the digit, and 5.1 L/min is exactly
`defaultGasVentilation()` for his *starting* patient — 60 kg, 66 in, 50 y,
female — which he changed to 70 kg afterwards. The default is right for every
patient tested: 6.2 → PaCO₂ 39.94 for the reference man, 5.5 → 40.12 for a
70 kg woman, 5.1 → 39.85 for the 60 kg woman. **Not a defect.** The gap it
exposes is that the rules never recompute the ventilation row when the weight
changes, so a user who picks a gas and then enters the patient is ventilated
for the wrong one, above the CO₂ band, with nothing said. Against that stands
the standing difficulty that the rules cannot tell their own row from the
user's, which AGENTS.md already records for the oxygen floor. Shafer's ruling.

**The quiet hour** (Devin 3, ChatGPT 7) is configuration, not a defect. The
soak runs `session_idle_seconds` at 300 against a host limit of about 3600, so
the band warned 55 minutes early and then hid itself, which is deliberate
(`inst/www/app.js:1138`, `left <= 0`). `config.yml.sample` already says 3600
for Connect Cloud. Every case recovered, and ChatGPT watched the program's own
card do it.

**The copied link omits the private-link token** (Devin 2) is the host's:
`onBookmarked()` writes the app's own bookmark and has no reason to know
Posit's token. It goes away on a public deployment.

## Invented evidence

Less than in previous rounds, and of a different kind. No fabricated PMID, no
quoted code that does not exist. What there was: Gemini named a cause for
F-01 that is wrong (the private-link token), while describing the behaviour
correctly; and Devin's finding 4 is a true observation with a false
diagnosis. Both reports were otherwise anchored, with exact numbers that
reproduced. Devin's quoted figures reproduced to the digit, which is the
first time an external report has done that here.

## The shape of the round

- **26 distinct findings, 13 validated so far.**
- **0 were in code written to answer an earlier audit round.** This soak build
  is the first audited, so there is no prior round to have introduced one; the
  figure becomes meaningful at round 2.
- **Of the 13 validated, 10 are reachable by an ordinary user** and none
  needed a forged link or a value near a limit. That is a young surface being
  audited for the first time, not a converging one.
- **Three need Shafer's ruling** (the clock-time event rule, the unit toggles,
  the ventilation row after a weight change), and two of the three would
  reverse a decision he has already made.
- **All three auditors independently recommended not moving production yet.**

## Fixed

Three, each with tests that are red on soak build 1 (`test-audit-soak-round1.R`).

**The clock-time event rule** (Gemini F-02), on Shafer's ruling of 2026-12-12,
*"Yes, anchor it"*. The dose table's own Time strings now decide
(`eventTimesForStart(doses = )`, `anyClockDoseTimes()`): a dose typed as a
clock time keeps its wall clock when the start moves and the events keep
theirs with it, which is what Carbon's M2 asked for; where no dose was typed
as a clock time every dose is an offset from the start and stays, and so do
the events. The event table keeps no record of the format its times were
typed in, as the dose table does, which is why the doses answer for it, and
why this is not a schema change to `ET`. The three reproductions now return 0.

**The investigator misattribution** (Gemini F-15). `helpNamePatterns()`
refuses a bare surname followed by a run of capitals that ends the word,
which is how a citation writes somebody else's initials: "Lim EHT," no longer
links, "Lim HS," still does, and prose ("Lim showed", "Lim. Struys") is
untouched.

**The empty plot under normalization** (Gemini F-06), on Shafer's word of
2026-12-12, *"Fix the normalize blank plot too"*. `setLinetypes.drawn()` draws
the series a normalization is about whatever the user's own line type, for
"Peak effect site" and "MEAC" as well, since a user who blanks the
effect-site line would have met the same empty plot there. Not under "none",
where both lines are the user's to blank. On HEAD,
`setLinetypes("Peak plasma", "blank", "solid")` returned both blank.

## The review of the fixes

Devin reviewed the pull request that carried the three fixes and found three
things. **Two of them were in the code written to answer round 1**, which is
this program's documented pattern and the reason round 2 is told to exercise
the neighbours of every fix rather than the fix alone. Both were reproduced
before anything was changed, and both are fixed.

- **A surname before a scientific abbreviation lost its link.** `James LBM (kg)`
  and `Al-Sallami FFM (kg)` are the lean body mass scenario's column headings,
  and a run of capitals alone was enough to refuse the link. The run must now
  be followed by a comma or a full stop, which is what a citation does to its
  initials and an abbreviation does not — so the fix holds in prose and in
  citation alike, which matters because a drug page prints its model source as
  a citation while a narrative names the same paper in prose.
- **A drug with no effect site drew a flat zero curve under Peak effect site.**
  A regression of the normalization fix, and a latent defect it exposed:
  mepivacaine's effect site is NA at every point, but the two series
  normalized to its peak came back as real zeros, which the blank line had
  hidden. They are NA now, as the effect-site column itself is. An effect site
  that exists and is zero everywhere still reads 0, since there the zero is
  real.

The third is not a regression and is not fixed: **a physiology event typed as a
clock time loses it.** The Time field takes a clock time in clock mode and the
event stores only minutes, so a clock-typed event is indistinguishable from an
offset-typed one; where every dose is an offset the new rule anchors it, and it
then moves in clock terms. The heuristic is right while the entry style is
consistent and wrong where the user mixes the two. The complete fix is a record
of the entry format on each event row — a change to `ET`, which the bookmark,
the scenarios, the dialog and the workbook all carry — and it reopens the half
of the question Shafer has not ruled on, so it is his.

CodeRabbit reviewed the same pull request and found two more, both real and
both cheap:

- **A clock dose typed but not applied left the events anchored**, and Apply
  then parted them: the decision read the committed table, but the grid keeps
  an edit in the draft until Apply. The draft's times are read with the
  committed table's now, since the question is whether the user has expressed
  any dose as a wall-clock time. Red on the fix's own commit, by `testServer`.
- **The round-2 steps in this folder's README republished the soak before the
  build label was committed.** Not code, and the worst of the five in its
  consequences: the soak builds from the repository, so the tooltip would
  still have read `soak build 1`, and every round-2 prompt tells its auditor
  to stop there. It would have burned the round.

So of five findings against the fixes, **three were in the new code and one was
in the instructions written beside it.** That is the pattern this program keeps
producing, and it is the argument for round 2's second item.

Not fixed, and why: the link restore is the host's (1); the unit toggles and
the ventilation row after a weight change are rulings not yet given (3 and the
CO₂ section); the .xlsx is upstream `openxlsx` (6); the quiet hour is a
setting to change at the next republish.

## Left deliberately

- The keep-alive band hiding itself once the deadline passes
  (`inst/www/app.js:1138`). Deliberate: at `left <= 0` the warning is moot.
  Devin asked whether it was intended; it is. The 55-minute gap he saw is the
  soak's 300-second setting, not the band.
