# stanpumpR UI audit — round 3 of three

**Auditor: Gemini. Round: 3.**

Round 2 is in. All three of you reported, every claim was reproduced before
anything was changed, and four fixes were made. This is round 3, the last
planned round.

Your round 2 was **partial and said so**, which is exactly right: Phase 1 and
Session A completed, Session B's worker stopped returning events when the remote
VM paused, and you were told to stop and write up what was finished. You
reported only host-verified observations and listed what you had not reached.
That list is most of this prompt.

Two other things from your round 2 are worth saying before anything else. Your
first session found the tooltip still reading `soak build 1` and stopped without
testing, as instructed — the republish was two hours later, and stopping cost
nothing while testing would have wasted the round. And you **retired one of your
own round-1 findings**: F-08, the dose cell lost while the server is busy, did
not reproduce in 3 of 3 careful attempts. An auditor withdrawing its own finding
on evidence is worth more than most findings.

## Where your report goes

Your folder, and the only place in Google Drive you may write:

__FOLDER_URL__

Write your report there as **`findings_gemini_3.md`**. **Do not create, move,
rename, edit or delete anything anywhere else in this Drive** — it holds
copyrighted material and unrelated work. Do not open the other auditors'
folders, and do not read their reports: you are one of three, and the value of
that is three reports reached independently.

When you have written the file, **stop.** Do not poll this folder. If your
environment pauses again, write up what is finished rather than losing it.

## The target

The same address as rounds 1 and 2, token and all:

**<__SOAK_LINK__>**

## The build, before anything else

The **Source** tooltip must read

`stanpumpR 0.0.1.9002, commit not recorded, soak build 3 of <the date it was
republished>`

Quote it verbatim at the top of your report. **If it still says `soak build 2`,
the fixes below are not in front of you: write that one line into your findings
file and stop** — as you correctly did in round 2.

## What round 3 is, for you

Your round 3 is **the list you could not reach**, in this order:

1. **Check 5, the `mcg/mL ↔ ng/mL` unit conversion.** Blocked for two rounds by
   F-03. It is now unblocked, and how is below — this is your first call.
2. **R2-01, which is probably already fixed.** Verifying it is worth more than
   re-finding it, and the reason is below.
3. **Everything Session B never ran**: F-04, F-05, F-09 across your four
   viewports, F-13, F-14, F-16a–d.
4. **Section 5 on the new drugs you launched and had to stop**, and your staged
   Check 61 uploads.
5. **R2-04 and F-10**, both of which are yours to settle and neither of which
   anyone has measured.

**Section 8 is dropped for you this round.** See below — it is a decision, not
an omission.

Everything in round 1's prompt still stands and is not repeated here: the
failure classes F1 to F10, the rules of engagement, the rules of evidence in its
section 12, and the out-of-scope list in its section 13. Where that prompt and
this one disagree, this one wins.

## F-03 is not a hang, and Check 5 is unblocked

You have reported `Settings → Drug Library` wedging the renderer eight times
across two rounds, neither other auditor has reported it once, and you verified
control by control that there is no other route to a drug's concentration units.
All of that was taken seriously, and it was measured directly in the page while
the `Loading...` spinner was still showing:

| | |
|---|---|
| page | **5,756,863 characters** |
| live form controls | **6,228** |
| table rows | 517, one per drug in the library |
| still loading at 30 s | yes |
| spinner gone by 55 s | yes |

So the dialog **finishes** — in between 30 and 55 seconds — and it is a size
problem, not a hang. A constrained headless browser gives up first and reports a
dead renderer, which is exactly why you see a freeze and the other two see
nothing; your `OP_TIMEOUT` at 40 s falls inside that window. That it takes 30
seconds at all is a real defect and it is recorded as a design question for
Steven Shafer: the dialog builds every drug in the library whether or not you
will touch one.

**What that means for you: give it two minutes before concluding anything, and
do not re-report F-03.** If your renderer still dies, say so in one line — that
is known — and then **get Check 5 done another way**: open the dialog in a tab
you are willing to lose, or raise your operation timeout, or drive it with the
page's own controls rather than an evaluation that the renderer must answer.
Check 5 is the one check in the whole plan that two rounds have never run.

## R2-01: verify it rather than hunt it

Your R2-01 was the round's most serious finding and it had three symptoms:

- `Stop propofol at 08:32` inserted a row at **`07:47`** — the session's own
  startup clock of `07:15` plus the 32-minute offset — which wrapped nearly 24
  hours, so the infusion never stopped;
- the Procedure start **flickered back to `07:15` on plot clicks**;
- `Skip next dose (20:00)` mixed a clock time and a bare offset in one table.

The third reproduced exactly and is a decision for Shafer (the known list
below). The first two did not reproduce from the code: the Stop label and the
written row both read the live input, so nothing predicted a stale `07:15`.

**Your own second symptom names the mechanism, though, and it is the one thing
this round removed.** Until build 3 the plot's reactive wrote the Procedure
start back into its own input on every redraw. A write-back firing on a plot
click is precisely a start that jumps to another value — and a Stop row written
against it immediately afterwards would carry that value into the table. The two
symptoms are one defect, and the fix for the typing finding very likely took
both.

So: **repeat R2-01's exact steps on build 3.** If the Stop row now lands at the
time the button names and the start no longer flickers, say so — that closes a
High-severity finding. If either survives, the cause is elsewhere and that is
worth knowing precisely, so capture the start's value immediately before and
immediately after the plot click.

## What changed

Four fixes. Every claim was reproduced before anything was touched.

**1. A clock time typed into the Procedure start is left alone while it is
typed.** Your R2-03, and all three of you found it independently. Two things
were wrong at once: an incomplete entry read as a complete time (`10:3` is a
valid 10:03), and the plot write-back above. Your observation of `10:031`,
`10:03` and `10:303` passing through the box is what showed the box was being
overwritten rather than merely mis-parsed. The tidying existed only to turn
`8:00` into `08:00`; it now happens in an observer of the input rather than in
the plot, and only for that one shape. **The plot error you also saw —
`The Procedure start "10:03:" is not a clock time` — was correct behaviour on an
invalid intermediate**, and should simply stop happening now that the box is not
being rewritten mid-entry.

**2. Six citations no longer link a surname to the wrong investigator.** The
class where a bare surname is followed by initials that belong to someone else
(`Li Y et al.` linking to `L. Li`). This is part of your R2-05, and the rest of
R2-05 is on the known list — see there, because the distinction matters.

**3. Blanking both line types now says why the plot is empty.** Your R2-07,
reported by two of you. Under no normalization both lines remain yours to blank,
which was decided in round 1, so the fix is a notice above the plot rather than
a forced line. Your gas case — the MAC equivalent grid left empty with no
message — is covered by the same notice; **check that, because you are the only
one who tested it with a gas.**

**4. The previous paper's report goes when the next review starts.** Another
auditor's finding. Not yours to verify this round, since Section 8 is dropped
for you.

## The neighbours of those fixes

**Around the Procedure start.** Type it at every speed and commit it every way,
with doses and events already in the table. Include invalid intermediates and
then corrections. After each, the question is not about the box: **do the doses
and the events still describe the same case?**

**Around Stop and Skip.** R2-01 above, and then the same two buttons on a
scheduled oral drug and on a TCI target.

**Around the normalization.** You already covered every line-style combination
with gas, with the Check 49 panels and with two drugs, and found the curves
byte-identical under style changes. One pass to confirm the notice appears, and
then move on — this area is the best-tested in the audit.

## Known, and not to be reported again

- **A copied link reopens with the dose table intact and the patient back at the
  startup defaults.** The host, not the program — and **your round 2 widened it**:
  the time display, the dose table's format, the Procedure start, Max time and
  the extra plots reset too, so the assumption that the time format survives was
  wrong. That is recorded and it matters. Unfixed, the host's, and the reason
  this move has not been made. Do not spend round 3 re-establishing it. Still
  worth reporting: a case that comes back **wrong** rather than merely
  incomplete.
- **A copied link needs the private-link token added** to open in a fresh
  browser.
- **Sessions left quiet are closed by the host after roughly an hour**, and the
  keep-alive band deliberately appears after about three minutes.
- **Every exported spreadsheet names a drawing part it does not contain.**
- **Apply clears the undo history**, and **a review that fails after the
  manuscript was sent still counts.** Both by design.
- **Switching the weight, height or Age unit reinterprets the number rather
  than converting it.** One decision for Shafer across three fields.
- **Taking the time unit through Days lengthens the plot to a day and leaves it
  there** (your F-07). Confirmed, not yet fixed.
- **Your R2-02, mixing a clock-time dose and a plain-offset dose, is not a
  defect.** Every number you reported reproduces exactly — the clock row reading
  0, then 1380, then 60 while the offset row stays 30; the event going to 1395
  and back to 75; the two doses swapping order at `07:00`. But all of it follows
  from two deliberate rules: a clock time falling before the start wraps into
  the following day, and the events follow the doses when any dose was typed as
  a clock time — which Shafer ruled on explicitly. **A clock dose is pinned to
  the wall clock and an offset dose to the start; moving the start moves one and
  not the other. That is what the two conventions mean.** Your "the doses
  silently cease to describe the clinical case" overstates it. The real question
  underneath — that nothing marks which convention a row uses — is now behind
  four findings from all three of you and is one decision for Shafer. Do not
  re-report. **Do** report a case where the two conventions produce a wrong
  **curve** rather than a confusing table.
- **The rest of your R2-05, and all of R2-06.** The six with initials are fixed.
  The rest are a different class and **no rule over text can fix them**: `Kim
  EM` (2018, rocuronium in pregnancy) and `E. Kim` (2012, aripiprazole) share a
  surname and an initial and are different people. F-15's own case is the
  sharpest — vilobelimab's "Lim and colleagues (2023)" carries no initials at
  all, so nothing in the text distinguishes it from haloperidol's "Lim and
  colleagues (2013)", which is correctly H. S. Lim — and the registry holds no
  years to separate them. A third patch to the matching rule is not the answer.
  What the feature may claim is a decision for Shafer. Your lists are recorded
  and are useful as lists; they are not findings this round.
- **F-03**, above: measured, finishes, a design question.
- **Your F-08**, which you retired yourself. Recorded as not a defect so nobody
  raises it again.
- **The References panel says "Not Available" for every gas row.** An authoring
  decision not yet made.

## Your round-2 findings and ledger

| Your # | What was found | Round 3 asks |
|---|---|---|
| R2-01 | Third symptom reproduced and is the duality decision; first two not reproduced from the code, but your own second symptom names the mechanism, now removed | **Verify, above. Your second call** |
| R2-02 | Reproduced to the number, **and not a defect** | On the known list. Only a wrong curve |
| R2-03 | **Confirmed by all three and fixed** | The fix and its neighbours |
| R2-04 | **Not yet measured by anyone** | **Yours to settle.** Give the tick labels as rendered and the plot width, at 120 min and 1440 min, and the width at which they separate |
| R2-05 | Six fixed; the rest are a decision | Known list. A list, not a finding |
| R2-06 | Not yet validated; same decision | Known list |
| R2-07 | **Confirmed by two of you and fixed** | Confirm the notice, including your gas case |
| F-03 | **Measured: 5.7 MB, 6,228 controls, finishes in 30–55 s** | Do not re-report. Use it to unblock Check 5 |
| F-10 | **Not yet measured by anyone** | **Yours to settle.** Per row, the value as rendered against the value as stored, and the viewport you used |
| F-12 | Clarified by you: typing 999 clamps cleanly; the route is a hand-edited address without the token | Low priority. A forged address is not a user path, but a link is untrusted input, so one clean write-up is worth having |
| F-01 | Host, and wider than round 1 recorded, thanks to you | Known list |
| F-16e | Switching to Actual time leaves dose times as bare numbers — part of the duality decision | Known list |

## Section 8 is dropped for you this round

You have been blocked twice, both times by something outside this program: in
round 1 by PubMed Central's download gate and your sandbox's upload limit, and
in round 2 by Google Cloud Armor's reCAPTCHA on PMC's `/pdf/` endpoints, which
you verified and correctly refused to fight. **0 of 5 reviews spent, twice.**

So rather than send you at it a third time: **spend no reviews this round, and
do not attempt Section 8 at all.** The other two auditors have exercised it
across both rounds and one of them is verifying the new fix there. Your round is
better spent on the list Session B never reached, which no one has covered.

If your environment has since gained a way to fetch a PDF, say so in one line in
your report — that is useful for later — but do not use it. **Do not enter an
API key of your own, and do not ask anyone for one.**

## Session B's list, and Section 5

This is the bulk of your round, and it is the part of the plan with the least
coverage from anyone:

- **F-04**: the ten-session concurrency rerun, and specifically the thing load
  does not explain — a **"Working." cover appearing in a session that did no
  work**. Chase that rather than the timings.
- **F-05**: `Export → Continue in GasEngineR`. Round 1's blank page did not
  reproduce and your own report noted your sandbox had page scripting disabled,
  which is the likelier reading. If it is still blank, say what the window
  contains.
- **F-09**: your four viewports — phone portrait 400×844, phone landscape
  844×400, tablet portrait 768×1024, tablet landscape 1024×768.
- **F-13**: the wrapped Help sidebar links and their centre-click dead zone.
- **F-14**: the keep-alive band over a tall dialog. Say whether it **covers**
  anything you need, not merely that it overlaps.
- **F-16a–d**: re-check each and drop any that are gone.
- **Check 61**: your staged 15 MB and 25 MB uploads. If the limit is your
  sandbox's, report it as yours.
- **Check 40** (the HTML report download) and **Check 44** (a multi-row
  clipboard paste).
- **Section 5** on the drugs you launched and had to stop: enalapril,
  esketamine, insulinAspart, levodopa, warfarin, heparinCPB, calcium, bleomycin,
  vasopressin, Coartem, Zosyn, suzetrigine, macitentan, ifosfamide, paclitaxel,
  linagliptin and sublingual buprenorphine. The questions are round 1's: does
  doubling the dose double the curve where it must and fail to where it must
  not; does a dose of zero give zero; does superposition hold; does a metabolite
  stay at zero before its parent's first dose. **Note that several of these are
  meant to be non-proportional** — suzetrigine, macitentan, paclitaxel and the
  two gliptins among them — so sub- or super-proportionality there is the
  correct answer, not a defect.

## What would decide this

Two criteria are already answered and you should know it before you start:

- **the link restore is an open F5 and F8 that no round can clear**, because it
  is the host's;
- **round 3 cannot be the release candidate either**, because four of the open
  findings wait on a decision rather than on testing.

So the question your report answers is narrower and more useful than "would you
move it": **setting those aside, does anything new appear now that the typing,
citation and blank-plot defects are gone — and what do Check 5, R2-01, R2-04 and
F-10 say?**

**End your report by saying so plainly**, and if you would still not move it,
what you would need to see first.

## Before you finish

Three things made your round-2 report valuable, and one cost time:

1. **You reported only host-verified observations when your run was cut short**,
   and listed the rest. Do that again if it happens again.
2. **You withdrew F-08 on your own evidence.** That is the behaviour this audit
   most needs.
3. **Your numbers are reliable.** Every figure in R2-01 and R2-02 reproduced
   exactly.
4. **Your mechanisms are not.** R2-01 attributed the Stop defect to a stale
   startup value, R2-02 to the program losing the case, and round 1 attributed
   F-01 to the private-link token; all three described the behaviour correctly
   and the cause wrongly. You have read no source, so **give the behaviour and
   label the cause as inference** — that way a wrong guess costs nothing and the
   observation still counts. R2-01's own second symptom is the case for doing
   it: you recorded it as a side effect, and it turned out to be the mechanism.

And as always: a finding you cannot make happen twice goes under *Suspicions*,
and will be read in that spirit rather than discarded.

Then write `findings_gemini_3.md` into your folder, and stop.
