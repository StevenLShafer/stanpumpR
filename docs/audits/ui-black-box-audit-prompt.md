# Adversarial audit of stanpumpR's user interface, from the outside

> **For the sender, before this is sent (delete this box from the copy you send).**
> 1. **The address in section 1 is a throwaway.** It is a soak deployment on Posit Connect Cloud, running master, retired once the audit is done — so this file holds a live address only while an audit is running, and a reader who finds it later should expect a dead link rather than a target. Do not point an audit at <https://stanpumpr.io>: clinicians use it, it is a month-old snapshot by design, and its custom domain serves the app inside an iframe, so the address bar never carries the case and the whole of section 6 would be untestable there. Open the address, hover over the **Source** link, and record the commit in its tooltip, so a finding can be tied to a build.
> 2. Send **no files and no repository link**. That is the point of this audit, and section 2 tells the auditor so.
> 3. **Turn the shared Paper Review key on before you send this, and off again afterwards.** Section 8 runs five reviews **per auditor** — fifteen across the three, counting against one shared allowance of 200 a month. Set the deployment's `paper_review_shared_key` to `true` (or remove it) so the auditor needs no key of its own — never give an auditor an API key — and put it back to `false` **the moment the last auditor's section 8 is done** — before retiring the address, not after. Until you do, anyone holding this file's address can spend that key; afterwards the address reaches a program that is public and MIT anyway, so it is worth nothing to a finder. The Console spend limit on the key is the backstop. Turn the key off when the **last** auditor has finished section 8, not the first.
> 4. **Every section runs against the one address**, section 7's ten concurrent sessions included. That is what the soak is for: ten sessions against production would compete with clinicians for the same workers.
> 5. If the auditor has no browser of its own, it cannot do this audit. It cannot do section 7 at all without one that can hold ten independent sessions. Do not substitute a source review; there are separate prompts for that.
> 6. **Section 8 needs a deployment whose mail credentials are set.** Without them the review countdown falls back to the running process's own tally and never reads the Sent folder, so the five reviews would pass check 37 without exercising the thing it is there to test. Afterwards, confirm that five usage emails reached the Sent folder and match what the auditor reports.
> 7. **Check 29 needs `session_idle_seconds` set short, and check 30 needs you.** The band is timed off that setting, so at the host's own hour-long idle limit no auditor would ever see it; 300 puts it at three minutes (the warning is held to half the limit, so 300 gives three minutes of quiet and two to answer). Check 30 needs `self_test` set to `true` as well, which puts **⚠ Break this session** beside the Source link: it closes the session the way the host does, so an auditor can test the restore after every scenario rather than once. It is off everywhere else, production included (`R/self-test.R`), and off is the default. Turn it off here too when the audit ends. You may *also* click Republish once, well into the audit, for the genuine article — a server that goes away rather than a session that is closed — and if you do, write down the time: you cannot know where each auditor is, so expect it to land awkwardly for at least one, and the time is what lets you match three accounts to one event.
> 8. stanpumpR itself is MIT and the app is public, so none of the program is confidential. Section 8 is the exception to "nothing is uploaded": the auditor uploads open-access papers to the Paper Review tab, which sends them to Anthropic's API. Whether your rule on provider retention extends to third-party open-access papers is your call, not the auditor's.

You are one of three independent auditors. The others are different AI systems; you will not see their reports, and they will not see yours.

**All three of you drive the same deployment, and may be doing so right now.** Nothing you do is isolated from them: you share the review allowance in section 8, and the workers in section 7. Where that matters, the check below says so. Two consequences stand everywhere: a slowness or capacity observation is worth little without the time you saw it, so record one; and before calling something a defect, ask whether another auditor doing its own work would explain it.

Your report goes to Claude, which wrote this program. **Claude reproduces every claim before anything is changed.** A claim it cannot reproduce costs time and is set aside, so section 9, the rules of evidence, matters more than the number of findings. Earlier audits of this program have had real substance and wrong detail in the same finding — invented line numbers, invented quotations, a mechanism that was not the one at work — so state only what you saw, and say plainly when you are inferring.

---

## 1. The target

Drive **<https://stevenlshafer-stanpumpr-soak.share.connect.posit.cloud/>** in a browser. Record the commit from the **Source** link's tooltip and put it at the top of your report.

stanpumpR is an advisory simulator for pharmacokinetic and pharmacodynamic predictions, used in perioperative care, teaching and research. It does not control drug delivery. Judge it against that: a number a clinician could read off the screen and act on is the thing that matters most.

---

## 2. Scope: the program as delivered, and nothing else

**Do not read the source.** Do not clone the repository, do not open GitHub, do not search for the project's code, do not reason from file names. If you already know this codebase, set that aside: a finding justified by the source is out of scope here, because other audits cover that ground and this one exists to find what the code reviews cannot see.

Everything you need is in the running program: the Simulator tab, the Help tab (which prints each drug's own model parameters, its sources and its therapeutic range), the References panel under the plot, the Drug Library, and the address bar.

You may use a calculator, a spreadsheet, or your own arithmetic. You are encouraged to.

---

## 3. What counts as a failure

Wider than "it crashed". An earlier black-box audit spent thirty hours, made ninety-five checks, counted only disconnections as failures, and found one lead. Count all of these:

| # | Failure |
|---|---|
| F1 | The session disconnects, or the page offers to reload. |
| F2 | The plot area shows an error, or goes blank where a curve is expected. |
| F3 | **A displayed number disagrees with an expectation in section 5.** |
| F4 | The server stays busy for more than **60 seconds** on an ordinary action (one drug, one dose, a default plot). Record the time. |
| F5 | **Something the user typed is lost**, or is silently changed to something else, after any action. |
| F6 | The program reaches a state the user cannot get out of without reloading. |
| F7 | A control does nothing, or does something other than its label says. |
| F8 | A link copied from the address bar does not reopen the same case. |
| F9 | A number is displayed with more precision than it can possibly carry, or in units the label contradicts. |
| F10 | **One session is affected by what another session is doing** — it waits, stalls, disconnects, or shows a cover it did not earn. |

F3 and F5 are the ones earlier audits of this kind missed. Spend your time there.

---

## 4. Rules of engagement

- **Single Paper Review: exactly five reviews, in section 8, and no more.** Each costs real money. Never enter an API key of your own, and never ask anyone for one.
- **Do not send email to anyone but yourself** from the Export panel.
- **Do not enter real patient data.** The program collects none; keep it that way.
- **Ten sessions is the test in section 7; a load test is not.** Ten people using the program is ordinary use and is asked for. Hundreds of requests a second is not, and would degrade the thing you are measuring and the service of real users.
- **Run section 7 against a soak address, not production**, unless the sender has told you production is the target and named an hour to do it in. Clinicians use production.
- Do not change the Drug Library in ways you cannot undo, and say so if you do.

---

## 5. The computational checks: invariants you can test without any reference

This is the heart of the audit. You have no reference implementation, so test properties that must hold whatever the model is. Each is checkable from the hover readout, the dose table and the exported spreadsheet.

### 5.1 Linearity (most drugs)

For an ordinary intravenous drug — propofol, fentanyl, remifentanil, rocuronium, midazolam:

**Read the numbers from the exported spreadsheet, not the hover.** The hover
rounds to two significant figures, so a true 1.24 and 2.48 appear as
1.2 and 2.5, which will not look like an exact doubling. Export (the Export panel's
**Spreadsheet**) and compare there; if you use the hover, allow for that
rounding and do not report a mismatch inside it.

1. **Dose proportionality.** Double every dose; every concentration at every time must double **exactly**. Halve it; everything halves.
2. **Superposition.** Run a bolus at 0 alone; run a bolus at 30 alone; run both together. At any time, the third must equal the sum of the first two.
3. **Time shift.** Move every dose 60 minutes later and extend the plot; the curve must be the same shape, shifted by exactly 60 minutes.
4. **Zero.** A dose of 0 gives a concentration of 0 everywhere.

### 5.2 Where linearity must *fail* — and failing is correct

These must **not** be dose-proportional. A drug here that scales linearly is a finding, as much as a linear drug that does not:

- Saturable elimination: **phenytoin**, **voriconazole**, **GHB**, **exenatide**, **cetagliptin**, **linagliptin**, **vildagliptin**.
- Dose-dependent bioavailability: **gabapentin**, **sertraline**, **paroxetine**, sublingual **buprenorphine**.
- The inhaled agents, whose uptake is coupled between gases.
- **Warfarin**'s INR and **heparinCPB**'s ACT, which are not concentrations at all.

### 5.3 Units

5. Switching a drug's concentration units between **mcg/mL** and **ng/mL** must multiply every displayed number by exactly 1000 — the curve, the hover, the band, the threshold, and any target already typed. A target that does not convert is F5.
6. A dose in **mg** and the same dose in **mcg** (×1000) must give the same curve.
7. A **mg/kg** dose at the stated weight must equal the absolute dose in mg. Check it in the exported dose table.

### 5.4 The patient

8. **Body surface area** shown in the Patient Profile should be Mosteller's: `sqrt(height_cm x weight_kg / 3600)`. Check two or three patients by hand.
9. **Body size reaches every drug.** With the Patient Profile's **Adjust weight to fat-free mass** ticked, which is the default, changing weight, height, age or sex changes the parameters of *every* drug, whatever its help page lists as the source model's covariates — so a curve that moves is correct, not a finding. To test a drug the source fitted without covariates, untick that option **and** give an absolute dose in mg rather than mg/kg (a per-kilogram dose changes the dose itself when weight changes); the curve must then not move.
10. **The physiology sliders at normal must change nothing.** Move one away and back; the curve must return exactly.

### 5.5 Time

11. The same case displayed in **minutes, hours and days** must be the same case. Max time in one unit must equal the same number of minutes in another.
12. **Clock time against elapsed time.** Enter a case in elapsed time; switch Time Display to actual time with a Procedure start; the doses must land at the corresponding clock times and the curve must not move.

### 5.6 Target-controlled infusion

13. A **plasma target** must be reached and held: after the first minutes, plasma sits at the target.
14. An **effect-site target** must bring the effect site to the target and hold it; plasma overshoots first. If either settles somewhere other than the target, that is F3 and is important.

### 5.7 Metabolites

15. A metabolite is zero before the parent's first dose, and zero everywhere if the parent's dose is zero — **provided the metabolite is not itself dosed** and no other drug in the table forms it. The program adds a metabolite's own simulation to what its parents form, so morphine dosed directly is rightly nonzero with codeine at zero.

### 5.8 The gas engine

16. On air, **FiO2 reads 20.9%** — at sea level and at altitude alike, because the panel is per cent of dry gas.
17. **MAC tracks the agent.** With one agent, the ratio of the MAC panel to that agent's end-tidal panel must be the **same at every time** — read both off the hover at three or four times well apart. You do not need to know the agent's MAC value for this; only that the ratio does not drift.
18. **MAC is additive.** Run agent A alone, then agent B alone, then both together, keeping each one's setting the same in all three. At any time, the summed MAC of the third run must equal the sum of the first two, within the small difference the second gas effect makes.
19. Turning every vaporizer to 0 must take the agents to 0 and the MAC with them — **and turn nitrous oxide's flow to 0 as well**. Nitrous oxide is set at a flowmeter in L/min, not a vaporizer, and it carries MAC of its own, so MAC rightly stays above 0 while it flows.

### 5.9 Given values

These are what the program intends. A disagreement is either a defect or a stale specification; report it and it will be adjudicated.

To reach the gas panels: put a 70 kg patient in the Patient Profile and add an
inhaled anesthetic, or a ventilation row, to the dose table. The program then
fills in a ventilator and air by itself; leave both as it sets them, and set
the vaporizer to 0 so only the carrier gases are running.

| Setting | Expected |
|---|---|
| 70 kg, the ventilation and air the program adds, vaporizer 0 | end-tidal CO2 ≈ 35.1 mmHg, arterial CO2 ≈ 40 mmHg |
| The same, once settled | SpO2 ≈ 95% |
| Air, at any altitude | FiO2 20.9% |

If the program does not add a ventilator and air by itself when you add the
agent, that is a finding in its own right.

---

## 6. The interface itself

20. **Typing survives.** Type into a dose cell, then click elsewhere, open a dialog, change a slider, switch tabs. The entry must still be there, unchanged.
21. **Undo and redo** (Ctrl+Z, Ctrl+Y) must step through dose-table edits and never skip or duplicate one.
22. **Cancel means cancel.** Every dialog: Cancel must leave nothing changed; Apply must leave exactly what was shown.
23. **Every Graph Option** toggles on and off and returns the plot to what it was.
24. **A link carries the case — but find the right address.** The program writes the whole case into *its own* address on every change. Where the site serves the program inside a frame, the outer address bar stays at the site's own address and never shows the case; that is known, documented, and **not a finding**. Get the program's own address first — right-click inside the program and use the browser's "This Frame" entry, or open the frame in its own tab — then copy it, open it in a new tab, and check you get an identical plot and identical tables.
25. **F5 is a different test.** Press F5 on the page as the user has it. The case may come back from the browser's own storage rather than from the address; either way, record what you get and whether anything was lost.
26. **Long work.** Choose many drugs at the startup menu. While the program is busy, type and click. Nothing you typed may be lost or land somewhere unintended.
27. **Hostile but legal input**: the largest and smallest doses and times the fields accept, a dose at the end of the longest plot, many rows, a drug name pasted rather than typed, a paste of several rows at once.
28. **A hand-edited address.** Change a value in the address bar to something legal but unusual and reload. The program may refuse it; it must not break.

---

## 7. Concurrency: ten sessions at once

One session at a time cannot show what matters most about a deployment. The
program runs a session's calculations one at a time per worker, so a single
heavy case can hold a worker while other sessions wait — and the waiting
sessions belong to other people. This section is the part of the audit that
only the deployed program can answer.

Open **ten** independent sessions — separate tabs, windows or browser
contexts, each loading the address fresh so each gets its own session.

The other two auditors may be running their ten at the same moment, so the
deployment can be carrying thirty sessions rather than ten. That makes this
section the one place where you must not reason alone: **slowness, a queued
session or a refused connection is an observation here, not a defect.** Record
the wall-clock time and how many of your own ten were live when you saw it, and
leave the attribution to the sender, who can see what the other two were doing.
A session that loses *data* — a case that comes back wrong, one session's doses
appearing in another — is a different matter, and is a defect however many
sessions are running.

29. **The keep-alive band.** Sit still for three minutes — no typing, no
    clicking, nothing that reaches the server — and a band appears at the top
    of the page offering to keep the session open. Test four things: that it
    does not cover anything you need (open a tall dialog first, leave it open
    while you wait, then check its buttons are still reachable); that "Keep it
    open" dismisses it; that working normally and then going quiet again
    brings it back; and that it never appears while you are actually using the
    program. **The timer is set short for this audit, and the band is advisory
    — stanpumpR does not hang up, the host does, and this host's own idle
    limit is far longer. Being left connected after the band appears is not a
    finding.**

30. **Break the session, and ask for the case back.** At the top right, beside
    **Source**, is **⚠ Break this session**. It ends your session on purpose,
    the way a lost connection does — a real disconnection, not a simulated
    card — and it is there for this audit only. **Use it at the end of every
    teaching scenario you load**, in this section and in section 7, so that
    each scenario is also a test of whether its case survives.

    Each time, report: what the page showed, whether anything you had entered
    was lost, whether you were offered the case back, and — the part that
    matters most — **whether the case you got back was the case you had**.
    Check the dose table row by row, the patient, and the graph options, not
    just that *a* case appeared.

    Two things to expect, neither of them a finding: the card takes several
    seconds to arrive, because the browser tries to reconnect first; and the
    page is unusable in between. A case that comes back *wrong* — a dose
    changed, a drug missing, another scenario's case — is the most serious
    finding available in this audit, so say so loudly and give the exact
    before and after. The program is meant to be open on a screen in an
    operating room, and this is what happens there.

31. **Baseline first, all ten.** Choose the ten teaching scenarios you will
    use, at least one of them a gas scenario. One at a time, with no other
    session open, load each and record the time from pressing the link to the
    plot being drawn. These ten are your reference times, and step 30 uses the
    same ten.
32. **Ten at once, ordinary work.** In all ten sessions, load **the same ten
    scenarios you timed in step 29** at the same time — a different one in each,
    so every session has a baseline to compare against. Record each session's
    time to a drawn plot. Report them as a list beside the baselines. A few
    seconds longer is expected; several times longer is a finding.
33. **One heavy session beside nine ordinary ones.** In session 1, build a
    deliberately expensive case: several interacting antiseizure drugs
    (carbamazepine, valproate, lamotrigine, phenytoin) over the longest plot
    the program allows, with the antiseizure interactions option on. While it
    computes, use the other nine normally — change a dose, move a slider, open
    the Help tab. **Does anything in the other nine wait, stall, grey out, or
    disconnect?** That is F10 and it is the finding this section exists for.
34. **While they wait.** In any session that is waiting, type into a dose cell
    and click a control. When it comes back, is what you typed still there, and
    did your click land where you aimed it?
35. **Leave them.** Leave all ten open and untouched for an hour. Report which
    are still alive, which offer to reload, which warn before closing, and
    whether each one's case comes back.
36. **Ten at once, each reloading.** Press F5 in all ten within a few seconds
    of each other. Does every one come back with its own case, or do any come
    back empty or with another session's?

Report the numbers, not an impression: ten baseline times, ten concurrent
times, and what each session did.

---

## 8. Single Paper Review: five papers

The tab sends one manuscript to the Claude API, reads a pharmacokinetic model
out of it and checks that model. Each review is a large, slow, paid call —
high effort, a 128,000-token budget, often several minutes — so this section
is **exactly five reviews and no more**. Count them, and count a quick
review taken in check 39 as one of the five.

Use **open-access papers you fetch yourself** (PubMed Central). Upload nothing
confidential, nothing behind a paywall and nothing given to you for another
purpose. Make at least one of the five a pharmacokinetic study of a drug that
has its own page in the Help tab, so you can compare what the review extracts
against what the program already says about that drug.

37. **Watch the count.** Note "Reviews left this month" before you start and
    after each review. You cannot attribute a fall: two other auditors draw on
    the same allowance, and a quick review taken in check 39 reserves a slot of
    its own, so a count may drop by several between two of your readings
    through no fault of the program. **A fall of more than one is not a
    finding.** What is still yours to test, and still worth testing: the count
    must never *rise*, and across your five reviews it must fall by at least
    five. A count that does not move at all after a review of yours completes
    is F3 — that one no amount of concurrency explains.
38. **One review end to end.** Upload, consent, Review. Record the wall time.
    When it finishes: does every section of the report have content, are the
    extraction tables populated, and does it name the paper you gave it?
39. **The late offer.** A review past ten minutes offers to stop and run a
    quick review instead. If one does, take that offer **once**, and say
    whether the quick report arrives and is marked as quick. Never take it on
    more than one. It spends a second slot of the five, so count it as two.
40. **Both downloads.** Download the report as HTML and as Word, open each,
    and say whether they carry the same findings.
41. **Replacing an upload.** Choose a manuscript, then choose a *different*
    one before pressing Review. The program must review the second. If it
    reviews the first, that is a confidentiality failure and the most
    important thing you could find here.
42. **Discard.** Upload a manuscript **and a supplement** — with the supplement
    field left empty a broken reset would pass unnoticed — then press Discard.
    Both fields must clear, and nothing of either may remain on screen.
43. **Against the Help page.** For the paper whose drug has a Help page,
    compare the volumes, clearances and any effect-site constant the review
    reports with that page. They need not agree — the paper may not be the
    source the program uses — but a disagreement beyond about tenfold, or a
    parameter in units the other does not use, is worth reporting.

---

## 9. Rules of evidence

Every finding gets all of this, or it cannot be reproduced and will be set aside:

1. **Title** — one line.
2. **Failure class** — F1 to F10 above.
3. **Severity** — would a clinician act on a wrong number (high), is it a stuck state (medium), is it cosmetic (low)?
4. **Exact steps from a fresh page load.** Every field, every value, every click, in order. Assume the reader starts with an empty program.
5. **Expected** and **observed**, as numbers where they are numbers.
6. **How often** — "3 of 3 attempts", not "sometimes".
7. **Screenshot** of the moment.
8. **Browser and operating system**, and the commit from the Source tooltip.

Do not report anything you did not see yourself. If you believe something is wrong but could not make it happen, say so under a separate heading, **Suspicions**, and it will be read in that spirit.

---

## 10. Out of scope, and already decided

Do not report these; they are known, and were decided deliberately.

- The plasma line is blank by default on some panels. That is a setting, not a fault.
- After a change of **altitude** within a run, the alveolar gases briefly sum to less than the pressure available; after a change of **body temperature**, a little nitrogen is left over. Both are accepted and documented.
- The Visualizer labels the lungs "end-tidal" although it draws the alveolar value. Accepted: clinically end-tidal is taken as alveolar.
- A physiology slider records 0.5012 where it shows ×0.50. It is the slider's own step; it is invisible in use.
- The program stops a simulation at an arterial saturation of 50% and says "unsustainable hypoxia". That is deliberate.
- The outer address bar not showing the case where the site serves the program in a frame. Known, documented, and being worked on.
- Anything about the deployment's hosting, the repository, or the source.

---

## 11. What this audit does not cover

So that nobody mistakes it for complete:

- **Scale beyond ten.** Section 7 is ten people using the program, not a load test; how it behaves under a hundred is a different exercise.
- **Days, not hours.** Section 7 leaves ten sessions for an hour. What happens overnight is not covered.
- **Other browsers and devices**, unless you say which you used.
- **Email**, which section 4 puts out of bounds.

If you have time left after sections 5 to 8, say so in your report rather than filling it with more boundary-value typing: earlier audits found that ground already hardened.
