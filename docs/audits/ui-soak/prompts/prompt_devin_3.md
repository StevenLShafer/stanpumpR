# stanpumpR UI audit — round 3 of three

**Auditor: Devin. Round: 3.**

Round 2 is in. All three of you reported, every claim was reproduced before
anything was changed, and four fixes were made. **All three of your round-2
findings are among them.** This is round 3, the last planned round.

## Where your report goes

Your folder, and the only place in Google Drive you may write:

__FOLDER_URL__

Write your report there as **`findings_devin_3.md`**. **Do not create, move,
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

Quote it verbatim at the top of your report, as you did in both earlier rounds,
in both browsers. **If it still says `soak build 2`, the fixes below are not in
front of you: write that one line into your findings file and stop.**

## What round 3 is

Eleven findings that an ordinary user would meet are still open after round 2,
and most are not waiting on testing: four wait on Steven Shafer's decision, one
is the host's, one is cosmetic. **Four are waiting to be reproduced** — and
your method is the one that would settle them, because three of the four turn on
exact numbers rather than on appearance, and you are the auditor who reads the
exported spreadsheet rather than the chart.

So your round 3 is, in order of value:

1. **Verify your own three fixes and exercise what sits beside each**, below.
   You found all three; you are the right person to say whether they hold.
2. **The four numerical checks** of the next section. These are the round's
   real work.
3. **Your five suspicions**, below, each of which you flagged honestly as
   unconfirmed.
4. **Section 5 on drugs you have not touched**, with the same export-based
   rigour as round 2.

Everything in round 1's prompt still stands and is not repeated here: the
failure classes F1 to F10, the rules of engagement, the rules of evidence in
its section 12, and the out-of-scope list in its section 13. Where that prompt
and this one disagree, this one wins.

## The four numerical checks

Each of these is open because nobody has produced numbers for it yet. Two were
reported by another auditor and have not been reproduced; two are yours.

**A. A dose placed exactly at Max time.** Add a drug at time 0, set Max time to
1440 minutes, add a second dose of the same drug at exactly 1440, and Apply.
Report: whether the row stays in the dose table; whether the exported Dose Table
holds it; what any warning says; whether the plot draws a second rise; and the
exported concentration at 1440. Then move that dose to 1400 as a control and do
it again. **The open question is whether the end of the plot is meant to be
exclusive** — so say what the UI claims and what it does, and which of the two
you would change.

**B. The x-axis in clock time.** In **Actual time**, at Max time 120 minutes and
again at 1440, report the x-axis tick labels exactly as rendered, and the plot
width in pixels. Another auditor reports them running together into unreadable
strings at narrow widths; nobody has measured the width at which they separate.
Give that width if you can find it.

**C. The Drug Thresholds dialog.** Open `Settings → Drug Thresholds` and report,
for each row, the value as rendered and the value as stored. Another auditor
reports every value clipped under double scrollbars, with some rows entirely
hidden. Report the viewport you used, since this is a layout defect and may
depend on it.

**D. A curve's numerical equality under a style-only change.** You established
in round 2 that normalization draws cleanly at every line style. The stronger
claim is that a curve's **numbers** do not move when only a line style changes.
Export the Simulation Results at two line styles and diff them. The same for
each extra panel turned on and off.

## What changed

Four fixes. Every claim was reproduced before anything was touched.

**1. Six citations no longer link a surname to the wrong investigator.** Your
finding 1, and the best piece of auditing in the round: you checked all 410
links in the Bibliography to find them. The round-1 fix had required punctuation
immediately after the run of initials, and this library writes `Lim EHT et al.,`
— initials, a space, then "et al." So round 1's own test passed on a paraphrase
while every real citation still misattributed. A citation rule's test now quotes
the citation from the file that carries it. Your six were `koh-j`, `lee-s`,
`li-l`, `simon-m`, `sun-l` and `xu-j`.

**2. A clock time typed into the Procedure start is left alone while it is
typed.** Your finding 2, and all three of you found it independently. An
incomplete entry read as a complete time (`09:3` is a valid 09:03), and the
plot's own reactive wrote the tidied value back into the input on every redraw,
which is why your trial 3 saw the field revert to `07:15` mid-entry and then
read `07:150`. The tidying now happens in an observer of the input rather than
in the plot, and only for the one shape that cannot be the prefix of a different
time. Your diagnosis — a server-overwrite race on partial values — was right.

**3. Blanking both line types now says why the plot is empty.** Your finding 3.
Under no normalization both lines remain yours to blank, which was decided in
round 1 and has not changed, so the fix is the notice you suggested rather than
a forced line. Your optional/polish rating was the right one.

**4. The previous paper's report goes when the next review starts.** Another
auditor's: the page said "Claude is reading the paper" while the report on
screen still began with the previous paper's title, and its download links
still worked. You tested upload replacement in round 2 and found it clean; this
is the next step along the same path, and worth one review to confirm.

## The neighbours of those four

This program's history is that the next defect is in the code written to answer
the last review — and round 2 proved it again: your finding 1 was itself a
defect in round 1's fix for the same thing.

**Around the citations.** Re-audit the Bibliography's links as you did before.
Then go one step further than round 2: check the class where a bare surname is
followed by **no** initials at all. See the known list first — that class is now
a decision rather than a defect, so what is useful is the **count and the
list**, not a report that it exists.

**Around the Procedure start.** Type it at every speed and commit it every way:
character by character at human speed, pasted whole, with Tab, with Enter, by
clicking away. Include invalid intermediates and then corrections. Do it with
doses and events already in the table. Then the question that matters: after the
start settles, is every dose and event still where it was?

**Around Stop and Skip in clock time.** Another auditor reports that `Stop
<drug> at 08:32` wrote a row at `07:47` — the session's own startup clock plus
the offset — so the infusion never stopped. The mechanism it also described, the
Procedure start flickering back to the startup value on plot clicks, was the
plot write-back that fix 2 removed, so it should be gone. **Check that the Stop
row is written at the time the button names**, in clock mode, after the start has
been moved. Your round-2 Stop check passed at `09:30`; this is the same check
after a start change. Do the same for Skip next dose. Your suspicion 3 is part
of this.

**Around the report clearing.** Start a review, let it finish, start a second,
and while it reads look for anything of the first on screen or downloadable.
Then discard mid-read and check again.

## Known, and not to be reported again

- **A copied link reopens with the dose table intact and the patient back at the
  startup defaults.** The host, not the program. Round 2 established it is
  **wider** than round 1 thought: the time display, the dose table's format, the
  Procedure start, Max time and the extra plots reset too. Unfixed, and the
  reason this move has not been made. Still worth reporting: a case that comes
  back **wrong** rather than merely incomplete.
- **A copied link needs the private-link token added** to open in a fresh
  browser.
- **Sessions left quiet are closed by the host after roughly an hour**, and the
  keep-alive band deliberately appears after about three minutes.
- **Every exported spreadsheet names a drawing part it does not contain.** From
  the library that writes the file.
- **Apply clears the undo history**, and **a review that fails after the
  manuscript was sent still counts.** Both by design.
- **Switching the weight, height or Age unit reinterprets the number rather
  than converting it.** Confirmed across three fields and now one decision for
  Steven Shafer rather than three patches. Report only a **change**.
- **Taking the time unit through Days lengthens the plot to a day and leaves it
  there.** Confirmed, not yet fixed.
- **Skip next dose writes a bare offset into a table of clock times.**
  Reproduced, and the mechanism is exact: in clock mode the Time column cannot
  express "20:00 tomorrow", so a restart a day later is written as `1440`. Both
  numbers are right; moving the start afterwards then moves one row and not the
  other. This is the dose table's clock-or-offset duality, behind four findings
  from all three of you, and it is one decision for Shafer. Do not re-report.
  **Do** report a case where the two conventions produce a wrong **curve**.
- **Your suspicion 1, bare-surname links with no following initials.** This is
  the decision above: `Kim EM` (2018) and `E. Kim` (2012) share a surname and an
  initial and are different people, so no rule over the text can separate them.
  Your five (`Sun 1995`, `Sun 1994`, `Clark 2013`, `Adams 2003`, `Lee 2014`) are
  recorded. A count and a list are useful; a finding is not.
- **Your suspicion 2, the ventilation row.** Half answered: the default
  ventilation follows the patient's oxygen consumption, which is read from the
  weight, so **weight, height and the fat-free-mass switch moving it while sex
  and age do not is correct by design.** The other half is a real open question
  — the auto-added `air` row does not follow the ventilation once it is there —
  and it is already with Shafer. Do not re-report either half.
- **`Settings → Drug Library` is slow.** It builds 517 rows as 6,228 live form
  controls, a 5.7 MB page, and takes 30 to 55 seconds. It finishes. A design
  question, not a hang. Check C above is a *different* dialog.
- **The References panel says "Not Available" for every gas row.** An authoring
  decision not yet made.

## Your round-2 suspicions

You flagged five, honestly, as unconfirmed. Three are worth settling:

| Your # | What you suspected | Round 3 asks |
|---|---|---|
| 1 | Bare-surname links without following initials | On the known list. A list, not a finding |
| 2 | Ventilation not recomputed on sex/age; `air` row fixed | On the known list. Half by design, half already with Shafer |
| 3 | Skip appeared as "Add a dose" at your click coordinate | **Settle it.** Skip is offered only when the drug you clicked has a scheduled dose at or after the time you clicked, and never for an infusion or a TCI target. Click a scheduled drug's curve *before* one of its repeats and say whether Skip appears |
| 4 | The GasEngineR return path was not verified end to end | **Settle it.** Go out through `Export → Continue in GasEngineR`, make a change there, and come back. Report what survived the round trip and what did not |
| 5 | Visualizer MP4 was not verified end to end | **Settle it if your browser can.** If headless Chrome cannot encode, say so as your limitation, not the program's |

## What came back clean, and what to do with it

Round 2 found **zero** PK/PD, invariant, isolation or crash defects across 15
drugs, and 20 concurrency sessions fully isolated with no errors. That is the
most reassuring result of the whole audit and it does not need repeating
wholesale.

- **Concurrency**: one short run to confirm nothing regressed, not twenty.
- **Section 5**: new drugs rather than the same fifteen — **linagliptin** and
  **vildagliptin** (target-mediated disposition), **sublingual buprenorphine**
  (dose-dependent bioavailability), **Kcentra** (dosed in units of one factor,
  drawn as four), **cytarabine** at age 10 and again at age 30 (the program
  chooses a different published model on either side of 19), and **heparinCPB**
  beside **heparin** (two models of one drug, never to be mixed).
- **Bayesian updating and Suggest Dosing** passed; one confirmation each.
- **Firefox**: keep it, it is cheap and nobody else does it.

## Single Paper Review this round

**Up to two reviews.** You spent no paid reviews in round 2, using dummy PDFs
for the upload-replacement check, which was exactly right. Spend one this round
to verify fix 4: start a review, let it finish, start a second, and watch what
the page shows and offers while the second reads. The second spare is yours.

Watch the count: it must never rise, and it must fall by exactly one per review.
It may jump back to its starting value if the server restarts under you, and
that is not a finding. Each costs real money. Never enter an API key of your
own, and never ask anyone for one. The five papers of round 1's section 8 table
are still the five to use, and nothing else may be uploaded.

## What would decide this

Two criteria are already answered and you should know it before you start:

- **the link restore is an open F5 and F8 that no round can clear**, because it
  is the host's;
- **round 3 cannot be the release candidate either**, because four of the open
  findings wait on a decision rather than on testing.

So the question your report answers is narrower and more useful than "would you
move it": **setting those aside, does anything new appear now that the typing,
citation, blank-plot and stale-report defects are gone — and what do the four
numerical checks say?**

Your round-2 recommendation named two things to fix before cutover and both are
fixed. **Say whether that still stands**, and if you would not move it, what you
would need to see first.

## Before you finish

1. **Every finding carries a file-free anchor**: what you did, what you saw,
   what you expected, how often, and when. Your reproduction steps have been
   the easiest of the three to follow; keep them that way.
2. **Say plainly when you are inferring.** You separate findings from suspicions
   better than anyone in this audit, and it is why your suspicions get read
   rather than discarded.
3. **List what you could not reach.**
4. **Exact numbers wherever a number exists.** The exported spreadsheet is your
   instrument and it is the one the other reports lack.

Then write `findings_devin_3.md` into your folder, and stop.
