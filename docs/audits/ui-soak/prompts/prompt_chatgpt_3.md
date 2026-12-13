# stanpumpR UI audit — round 3 of three

**Auditor: ChatGPT. Round: 3.**

Round 2 is in. All three of you reported, every claim was reproduced before
anything was changed, and four fixes were made — three of them from findings
two or three of you reached independently. This is round 3, the last planned
round.

## Where your report goes

Your folder, and the only place in Google Drive you may write:

__FOLDER_URL__

Write your report there as **`findings_chatgpt_3.md`**. **Do not create, move,
rename, edit or delete anything anywhere else in this Drive** — it holds
copyrighted material and unrelated work. Do not open the other auditors'
folders, and do not read their reports: you are one of three, and the value of
that is three reports reached independently.

When you have written the file, **stop.** Do not poll this folder.

## The target

The same address as rounds 1 and 2, token and all:

**<__SOAK_LINK__>**

## The build, before anything else

The **Source** tooltip must read

`stanpumpR 0.0.1.9002, commit not recorded, soak build 3 of <the date it was
republished>`

Quote it verbatim at the top of your report. **If it still says `soak build 2`,
the fixes below are not in front of you: write that one line into your findings
file and stop.** You did exactly this in round 2 when the build still read 1,
and you were right to; it cost nothing and saved a wasted round.

## What round 3 is

Round 3 is **narrower than round 2 and more conclusive**, because of how round 2
came out. Eleven findings that an ordinary user would meet are still open, and
most of them are not waiting on testing:

- four wait on Steven Shafer's decision, not on work;
- one is the host's and cannot be fixed in this program;
- one is cosmetic;
- **four are waiting to be reproduced, and three of those are yours.**

So your round 3 is, in order of value:

1. **Your findings 4 and 5, with exact steps.** These are the two that no one
   has been able to reproduce yet, and they are the two most likely to turn
   into fixes. Give them the care you gave finding 1.
2. **Verify the four fixes, and exercise what sits beside each**, below.
3. **The areas you listed as unreached**, below — your own list is what shaped
   this section.
4. **Section 5 invariants on drugs you have still not touched**, with the
   numerical comparisons you could not make in round 2.

Everything in round 1's prompt still stands and is not repeated here: the
failure classes F1 to F10, the rules of engagement, the rules of evidence in
its section 12, and the out-of-scope list in its section 13. Where that prompt
and this one disagree, this one wins.

## What changed

Four fixes. Every claim was reproduced before anything was touched.

**1. A clock time typed into the Procedure start is left alone while it is
typed.** This was your finding 1, and Devin's 2, and Gemini's R2-03 — all three
of you, independently, and it was the finding of the round. Two things were
wrong at once: an incomplete entry read as a complete time (`10:3` is a valid
10:03), and the plot's own reactive wrote the tidied value back into the input
on every redraw, so the fourth keystroke of `20:30` was answered by `20:03` in
the box, the caret jumped to the end, and the fifth keystroke appended. The
tidying existed only to turn `8:00` into `08:00`; it now happens in an observer
of the input rather than in the plot, and only for that one shape, which is the
only form that cannot be the prefix of a different time.

**2. Six citations no longer link a surname to the wrong investigator.** Devin
found these by auditing all 410 investigator links. The round-1 fix had
required punctuation immediately after the initials, and this library writes
`Lim EHT et al.,` — initials, a space, then "et al." A citation rule's test now
quotes the citation from the file that carries it, rather than a paraphrase.

**3. Blanking both line types now says why the plot is empty.** Under no
normalization both lines remain yours to blank — that was decided in round 1 and
has not changed — so the fix is a notice above the plot, not a forced line.

**4. The previous paper's report goes when the next review starts.** This was
your round-1 finding 6, which you confirmed in round 2 with page images: the
page said "Claude is reading the paper" while the report on screen still began
with the oxytocin paper's title, and that report's download links still worked.
The report now goes as the new manuscript is sent, which is the design of that
tab — nothing of a paper outlives its own review. **This one is yours to
verify, and it needs one review to do it.**

## The neighbours of those four

Spend real time here. This program's history is that the next defect is in the
code written to answer the last review — and round 2 proved it again: fix 2 was
itself a defect in round 1's fix.

**Around the Procedure start.** Type it at every speed: character by character,
pasted whole, committed with Tab, with Enter, and by clicking away. Type
invalid intermediates (`25:00`, `8:99`, `abc`) and then correct them. Type a
bare `0830` and a bare `100`. Do all of it with doses and events already in the
table, and ask after each: **do the doses and the events still describe the same
case?** Then move the start forwards and backwards and watch the dose rows.

**Around the Stop and Skip buttons.** Gemini reported that `Stop propofol at
08:32` wrote a row at `07:47` — the session's own startup clock plus the
offset — so the infusion never stopped, and that the Procedure start flickered
back to that startup value on plot clicks. The flicker was the plot write-back
that fix 1 removed, so it should be gone. **Check whether the Stop row is
written at the time the button names**, in clock mode, after moving the start.
Do the same for **Skip next dose**. This is the single most useful thing you
could settle this round.

**Around the report clearing.** Start a review, let it finish, then start a
second one. While the second is reading, is anything on screen or downloadable
from the first? Then discard mid-read and check the same. Then let the second
finish and confirm its own report is the one you get.

**Around the citations.** Open drug help pages and the References panel and
click investigator names. A name that should link and does not is as much a
finding as one that links to the wrong person — but see the known list first:
one whole class of these is now a decision rather than a defect.

## Known, and not to be reported again

Round 1 and round 2 settled these. Re-reporting them costs you a finding.

- **A copied link reopens with the dose table intact and the patient back at
  the startup defaults.** The host, not the program: this deployment does not
  give the program the address's contents when it builds the page. Round 2
  established it is **wider** than round 1 thought — the time display, the dose
  table's format, the Procedure start, Max time and the extra plots reset too.
  Unfixed, and the reason this move has not been made. **Do not spend round 3
  re-establishing it.** Still worth reporting: a case that comes back **wrong**
  rather than merely incomplete.
- **A copied link needs the private-link token added** to open in a fresh
  browser. A consequence of the private link.
- **Sessions left quiet are closed by the host after roughly an hour**, and the
  keep-alive band is still deliberately set to appear after about three
  minutes. Being left connected after it appears is not a finding. Whether a
  case **comes back** still is.
- **Every exported spreadsheet names a drawing part it does not contain.** From
  the library that writes the file, not from stanpumpR.
- **A review that fails after the manuscript was sent still counts against the
  allowance.** By design.
- **Apply clears the undo history.** By design.
- **Switching the weight or height unit reinterprets the number rather than
  converting it — and so does the Age unit, your finding 3.** Your two
  observations are the same control defect on three fields. It is confirmed and
  it is now one decision for Steven Shafer rather than three patches, so it may
  still be there. Do not re-report; do report a **change**.
- **Taking the time unit through Days lengthens the plot to a day and leaves it
  there.** Confirmed, not yet fixed.
- **The References panel says "Not Available" for every gas row.** An authoring
  decision not yet made.
- **Your finding 2, Skip next dose writing a bare offset into a table of clock
  times.** Reproduced, and the mechanism is exact: in clock mode the Time column
  cannot express "20:00 tomorrow", so a restart a day later is written as
  `1440`. Both numbers are right; what follows is not, because moving the start
  afterwards moves one row and not the other. This is the dose table's
  clock-or-offset duality, now behind four findings from all three of you, and
  it is one decision for Shafer. Do not re-report it. **Do** report any case
  where the two conventions produce a wrong curve rather than a confusing table.
- **The Word report splits wide tables and breaks headings mid-word.**
  Confirmed from your page images; cosmetic, left.
- **A dialog that renders every drug in the library is slow.** `Settings → Drug
  Library` builds 517 rows as 6,228 live form controls, a 5.7 MB page, and takes
  30 to 55 seconds. You did not report it; Gemini has eight times. It finishes;
  it is a design question, not a hang.

## Your round-2 findings, and what happened to each

| Your # | What you reported | What was found | Round 3 asks |
|---|---|---|---|
| 1 | Procedure start saves a different time during characterwise entry | **Confirmed by all three of you and fixed.** Your successive field values (`2 → 20 → 20: → 20:3 → 20:30 → 20:03` on blur) were the clearest evidence of the mechanism anyone gave | The fix and its neighbours, above |
| 2 | Skip next dose loses the clock anchor of its restart row | **Confirmed, mechanism exact**, and it is the duality decision | On the known list. Report only a wrong curve |
| 3 | Age unit switch changes the patient's age | **Confirmed by you 2/2**, and it is the weight/height decision | On the known list. Report only a change |
| 4 | A mixed-drug paper regimen loads both doses as the selected single drug | **Not yet reproduced.** 2/2 for you, and nobody else exercised the regimen loader | **Yours to settle, and the first call of your round.** Give exact steps: which paper, which model, what each table held, and what the plot drew |
| 5 | A dose at the maximum plot time is retained but excluded | **Not yet reproduced.** 2/2 for you, with exported numbers | **Yours to settle, second call.** The open question is whether the endpoint is meant to be exclusive — so report what the UI says, what the export holds, and what the plot draws, and say which of the two you think is wrong |
| r1-5 | Word export wraps wide tables badly | **Confirmed by your page images**; cosmetic, left | Nothing |
| r1-6 | The old report stays visible during the next review | **Confirmed and fixed** | Verify it, above. Worth one review |
| r1-7 | Host session restore, 10/10 | **Clean**, and the most thorough check of it anyone has run | Do not repeat it wholesale. One or two, and only to confirm nothing regressed |

Your **suspicion** is worth settling too: the 2D Visualizer showed End-tidal
`1.71% / MAC 1.01` at 0:30:00 where its graphs companion showed Exp `1.74% /
MAC 1.03` at the same displayed time. A displayed end-tidal value is
deliberately diluted by alveolar dead space while some other readings are not,
so a small difference may be correct — but **0.03% is small enough that
rounding or sampling could also explain it, and you said so.** One more case,
with the numbers read off both windows at two times, would settle which.

## What you could not reach in round 2

Your own list, and round 3's third call:

- **A teaching scenario carrying events.** Your approval mechanism twice
  refused to replace the current case. If it refuses again, say so and move on —
  it is your sandbox, not the program.
- **Natural one-hour idle recovery.** Your ten restores used the forced Break
  control. If you can leave a session alone for an hour while doing other
  checks, that is the one path nobody has tested.
- **Numerical equality of a curve under a style-only change.** You established
  it visually and by image bytes; the export is the instrument.
- **All of section 5's invariants on every new drug.** You read most of them off
  the chart. The exported spreadsheet gives exact numbers.
- **A plot hover read against the export**, the true input extremes, a table of
  many rows, a multi-row paste, and a hand-edited legal case address.

## Section 5, on drugs you have still not used

Round 2's fifteen are done and came back clean. Try these, which exercise
engines the first two rounds barely reached:

- **linagliptin** and **vildagliptin** (target-mediated disposition),
- **sublingual buprenorphine** (dose-dependent bioavailability),
- **Kcentra** (dosed in units of one factor, drawn as four),
- **cytarabine** at age 10 and age 30 (the program chooses a different
  published model on either side of 19),
- **heparinCPB** against **heparin** (two models of one drug, never to be mixed).

The questions are round 1's: does doubling the dose double the curve where it
must and fail to where it must not; does a dose of zero give zero; does
superposition hold; does a metabolite stay at zero before its parent's first
dose.

## Single Paper Review this round

**Up to two reviews**, as in round 2, and spend them on purpose:

- **one to verify fix 4** — start it, and while it reads look hard at whether
  anything of the previous paper is on screen or downloadable;
- **one spare**, for your finding 4 if the regimen loader needs a second paper.

Watch the count as before: it must never rise, and it must fall by exactly one
per review. It may jump back to its starting value if the server restarts under
you, and that is not a finding. Each costs real money. Never enter an API key of
your own, and never ask anyone for one. The five papers of round 1's section 8
table are still the five to use, and nothing else may be uploaded: nothing
confidential, nothing behind a paywall, nothing given to you for another
purpose, nothing of your own.

## What would decide this

The address you are testing is a candidate to replace the one clinicians use
today. Two of the criteria are already answered and you should know it before
you start:

- **the link restore is an open F5 and F8 that no round can clear**, because it
  is the host's;
- **round 3 cannot be the release candidate either**, because four of the open
  findings wait on a decision rather than on testing.

So the question your report answers is narrower and more useful than "would you
move it": **setting those aside, does anything new appear now that the typing,
citation, blank-plot and stale-report defects are gone — and do your findings 4
and 5 survive a careful second look?**

**End your report by saying so plainly**, and if you would still not move it,
what you would need to see first.

## Before you finish

1. **Every finding carries a file-free anchor**: what you did, what you saw,
   what you expected, how often, and the time you saw it. You have read no
   source, so cite the screen — the exact numbers, the exact words, the exact
   sequence of clicks that produces it again. Your round-2 report was the best
   of the three on this, and finding 1 is why the defect was fixed the same day.
2. **Say plainly when you are inferring.** You did, consistently, and it is why
   your report cost no time to check.
3. **List what you could not reach.** Round 3's shape came from your round-2
   list.
4. **A finding you cannot make happen twice goes under *Suspicions***, and will
   be read in that spirit rather than discarded.

Then write `findings_chatgpt_3.md` into your folder, and stop.
