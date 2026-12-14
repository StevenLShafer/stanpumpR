# Soak audit, round 3: what the three auditors found, and what it settles

All three reported against **soak build 3** (`8c23bf6c`, published
2026-12-13). Every finding below was reproduced before it was written down —
four of ChatGPT's five and three of Devin's five in the code itself, which is
faster and firmer than the screen.

**All three said independently not to move this build.** That is not news: the
round opened with eleven user-reachable findings already open and four of them
waiting on decisions rather than work, and each prompt said so. What the round
was for was settling the backlog and seeing whether anything new appeared once
the four round-2 fixes were in. Both happened.

## The round in one line each

| | |
|---|---|
| **Fixes verified** | All four round-2 fixes passed, by two auditors each. Gemini's own High-severity R2-01 is closed. |
| **Retired on evidence** | Two round-1 findings withdrawn by the auditor that raised them. |
| **Newly serious** | Two findings that put a **wrong number on screen**, neither of which had been seen as such. |
| **Settled with measurements** | Three findings carried as "pending validation" for two rounds. |
| **Still unreachable** | Check 5 (the mcg/mL ↔ ng/mL conversion) is unrun after three rounds. |

## The two that put a wrong number on screen

These are the findings of the round, and both had been carried as something
milder.

### A paper regimen naming two drugs loads every dose onto one model

ChatGPT, 4 of 4 loads, on the Kleijn sugammadex paper — whose regimen
legitimately gives **rocuronium 0.6 mg/kg and sugammadex 2 mg/kg**. Select
either model, load the regimen, and that model is given both doses.

Reading the code sharpened it past what was reported. The dose schema
(`R/paper-review-schema.R:306`) gives each dose `route`, `time`, `amount`,
`analyte_fraction`, `mass_unit`, `per_kg`, `per_time`, `duration`, `interval`
and `time_units` — **no drug or model field at all**. A regimen is a flat list
of doses with no drug identity; the handler then does `doseTable(d)` with the
whole list (`R/paper-review-app.R:1054`), and the inner grid has no Drug
column either.

So **filtering is impossible as the program stands** — the information was
never captured. The fix is one of two things, and ChatGPT named both: a drug
field on each dose, which means the schema, the prompt and
`paperReviewConform()`; or detecting a regimen whose doses belong to more than
one model and refusing to load it, with a word saying why. The second is far
cheaper and is the safe direction.

It is a wrong-drug curve in the tab built for the peer review of PK
manuscripts, whose readers are editors and reviewers. It had been reported in
round 2 (ChatGPT's finding 4) and nobody had reproduced it.

### The Drug Thresholds dialog displays a different number from the one it holds

Gemini, and **reproduced here with independent measurements** in the running
app at 1280×712: the threshold input runs x 684 to 773 (89 px), the scroll
container's client area ends at x 760, so a 15 px scrollbar covers the
rightmost 13 px. The inputs are `text-align: right` with 4 px of padding, so
that strip is exactly where the value's last characters sit.

| Drug | Stored | Shown |
|---|---|---|
| propofol | 1 | *(nothing)* |
| alfentanil | 39 | 3 |
| diazepam | 606 | 60 |
| vecuronium | 110 | 11 |

Every non-zero row of 504 is affected. This was carried through rounds 1 and 2
as "clipping" and treated as cosmetic — **including by me**, in the note I
wrote on Devin's round-3 finding earlier the same day.

**Why two auditors disagreed, and why both were right.** Devin checked the same
dialog in the same round and passed it: it compared *stored* against *rendered
`input.value`* and found them equal. They are equal. What is wrong is what is
**visible**. Devin's own finding in that dialog — two long drug *names* clipped
— is the cosmetic one it looks like. Gemini measured the geometry instead and
found the values. That is the clearest return the three-auditor arrangement has
produced, and it is an argument for keeping auditors with different methods
rather than three good ones with the same method.

## What the round retired, and what that costs

Two round-1 findings were **withdrawn by the auditor that raised them**, on
measurements designed to catch them:

- **The unearned "Working." cover in idle sessions** — 0 of 5 idle sessions
  across 148 read-only polls, 75 of them strictly overlapping a live 60.75 s
  four-drug 52-week run on another session. The queuing seen in round 1 is the
  shared worker, which is what the cover is for.
- **The blank GasEngineR page** — a ~5 second iframe load, not a blank page.

This is the first round in which the count went **down**, and it is worth
noting what made it possible: both were re-tested by an auditor that had its
own round-1 claim at stake, and both were retired against it. An auditor
willing to withdraw its own finding is worth more than one that is never wrong.

## Settled after two rounds of waiting

- **The dose at exactly Max time** now has **three independent confirmations**:
  Devin and ChatGPT by export (identical to the last digit — both used the app's
  default patient) and this session in R at the reference man (0.00083 against
  5.63 for the same dose at 1400). ChatGPT adds what the other two did not:
  **the warning text is wrong either way**, because the row *equals* the
  endpoint rather than falling after it.

  The two auditors contradicted each other here and the records carried both
  until CodeRabbit noticed (on this pull request). Devin reported no warning at
  1440; ChatGPT reported one that cleared at 1400. **The code settles it for
  ChatGPT**: `plotInfo()` counts doses with `Time >= plotMaximum`, and
  `lengthenedPlot()` caps `plotMaximum` at the minutes slider's top of 1440, so
  the count is 1 and the warning fires. That matters for the fix: the defect is
  not a missing warning but a dose silently dropped from the simulation *and*
  described by a warning that misstates where it is.
- **The clock-time axis collision**, measured from both ends: Gemini found
  clean separation from a 524 px plot, Devin found collision from 208 px. The
  mechanism is confirmed here: `axisTimeStep()` takes no plot width at all, so
  the tick count cannot adapt, and it does not know that `08:15` is wider than
  `15` either.
- **The threshold inputs**, above.

## Still out of reach, and not by another round

**Check 5 — the mcg/mL ↔ ng/mL conversion, especially on an already-typed TCI
target — is unrun after three rounds.** Gemini's sandbox dies on
`Settings → Drug Library` every time, past 140–170 s. The dialog is a 5.7 MB
render of 6,228 controls that finishes in 30–55 s in an ordinary browser, which
is why round 3's prompt told it to wait two minutes; its renderer does not get
that far. A fourth attempt by the same auditor will fail the same way. This
needs a different auditor or an unconstrained desktop browser, and it is the
one substantive area of the plan with no coverage at all.

## What is open, grouped by what it would take

Counting distinct defects rather than rows (two auditors often raise one
defect), and leaving out the host finding fixed in #1287:

**Wrong numbers on screen (2)** — the paper regimen, and the thresholds dialog.
Both are work, not decisions.

**Needs Steven Shafer's ruling (6, as this was written on 2026-12-13)** — the
dose at exactly Max time (which convention, and the warning's wording);
whether to enforce the `heparin` / `heparinCPB` pair, which `AGENTS.md` states
in prose and nothing enforces; whether the GasEngineR return should warn that
the IV rows are gone; the dose table's clock-or-offset duality; the unit
toggles, now with the height message's contradictory range as a concrete
instance; and whether phone and tablet use is an intended target, which
decides F-09.

> **Four of those six were answered within the day, and this paragraph is kept
> as it was written rather than quietly updated.** Corrected 2026-12-14, after
> it was read back to him as the thing standing in his way, which it was not;
> he had decided most of it specifically to unblock the testing.
>
> - **The dose at exactly Max time**: ruled — "leave the sliver" — and shipped
>   as `6c7b9f1a` (#1305). The warning's wording went with it:
>   `plotTimeCounts()` counts `doses > plotMaximum`, strictly after, so a dose
>   on the boundary raises no warning at all.
> - **The GasEngineR return warning**: fixed (r3 devin #3).
> - **The unit toggles**: `not a defect, as decided` (r1 chatgpt #1); the
>   height message's contradictory range fixed and verified (r3 chatgpt #3).
> - **F-09**: carried in the register as `confirmed, ours`, so work. How far it
>   goes still turns on whether a phone is an intended target, which is not
>   recorded as answered either way.
>
> **The `heparin` / `heparinCPB` pair stays on the list**, and the first draft
> of this correction took it off. Its row reads `confirmed, ours`, but its
> notes read "Shafer's call whether to refuse the pair, pick one, or leave it:
> it touches 'the program chooses the model, never the physician'." A status
> column is not the record; the row is (CodeRabbit on PR 1323, which caught
> this correction committing the error it was written to fix).
>
> So what remains his: the `heparin` / `heparinCPB` pair; the clock-typed
> physiology event that loses its wall clock when the Procedure start moves
> (`devin-pr1269` #1, `confirmed; needs Shafer's ruling`), whose complete fix
> means recording the entry format on each event row and so changing `ET`
> itself; and r1 devin #4, where end-tidal and arterial CO2 settle about
> 3 mmHg above the specification, filed as `not a defect; a gap it exposes
> needs a ruling`. **Three, not six.**
>
> **Both of the round's two fixes are done**, and are not waiting on anything:
> the paper regimen that loaded two drugs' doses onto one model (r3 chatgpt #1,
> `fixed, verified`; a paper that models two drugs is now refused outright,
> Shafer 2026-12-13) and the threshold inputs hidden under the scrollbar
> (r3 gemini #F-10, `fixed, verified`).
>
> **`findings.csv` is the register; an assessment is a snapshot of the day it
> was written.** Read the row — status *and* notes — before telling anybody
> what is waiting on them. This file is not maintained as rulings arrive, and
> the next reader of any round's assessment should take its open lists the
> same way. The register itself can lag a merge: r3 devin #1 still said a
> generated repeat at Max time was dropped and open for Shafer after #1305 had
> given it, which is corrected in the same change as this.

**The investigator links (1, but the rule is wrong)** — `Krogh-Madsen M` links
to Martin K. Madsen because the linker matches the surname and initials *after*
the hyphen; a bare `Lim` in prose links to the registry's only Lim. The second
is the case the round-1 rule **deliberately allows**, so it is not a gap in the
fix but evidence that the rule is wrong: uniqueness *in the registry* is not
uniqueness in the world, which `AGENTS.md` already warns for F-15. This is the
second time that warning has come true.

**Layout and cosmetic (7)** — the axis ticks, the four phone/tablet viewports,
the wrapped help links, the four small display faults, the clipped drug names,
the Word report's tables, and the gas References panel's empty source list.

**Configuration, not defects (2)** — the idle disconnects and the hour-end
reload offers, both `session_idle_seconds` on the soak.

## Is there a round 4?

Not of the same kind. Round 3 produced three auditors covering much the same
ground, two of them finding the same three defects independently; the marginal
finding is getting expensive. What it did produce that rounds 1 and 2 did not
is **two defects that show a wrong number**, and both were found by looking at
a place the earlier rounds had already visited and classified. That argues for
changing the method rather than repeating it:

- Give Check 5 to an auditor that can render the Drug Library.
- Ask explicitly for *displayed* against *stored* across every dialog, which is
  how the thresholds defect was found and how Devin's pass missed it.
- Leave the layout findings alone until the rulings are in; several of them
  (F-09 above all) are not defects at all if the answer is that a phone is not
  a target.

A release decision is not blocked by the audit's depth now; it is blocked by
six rulings and two fixes.

*(By 2026-12-14, by three rulings; both fixes are complete. See the correction
above. The soak tests themselves were never blocked by any of them.)*
