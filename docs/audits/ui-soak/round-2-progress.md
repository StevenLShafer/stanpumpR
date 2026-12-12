# Round 2, in progress

**The soak is frozen.** Build 2 (`stanpumpR 0.0.1.9002, commit not recorded,
soak build 2 of 2026-12-12`, published from `8bb03410`) stays up until all
three reports are in. Do not republish.

## Who has reported

| Auditor | Report | Build | State |
|---|---|---|---|
| ChatGPT | `findings_chatgpt_2.md` (20 KB, 08:51Z) | build 2 | in, 5 findings |
| Devin | `findings_devin_2.md` (19 KB, 08:20Z) | build 2 | in, 3 findings |
| Gemini | `findings_gemini_2.md` (471 B, 00:46Z) | — | **not an audit** |

Gemini's file is a note, not a report: it looked at 00:46Z, saw the Source
tooltip still reading `soak build 1`, and stopped as the prompt tells it to
rather than audit the old build. The republish landed about two hours later.
It got stuck, was restarted, and was running at about 22:30 local on
2026-12-11 (Steven Shafer: "It seems to be working well"). Collect its report
before assessing any of the three, per the collection-order rule.

## What two auditors found independently

**The Procedure start field corrupts a clock time typed character by
character.** ChatGPT finding 1 (high) and Devin finding 2, reproduced
separately: `21:00`, select all, type `20:30` one character at a time, blur —
the field saves **`20:03`**, and a clock dose at 20:40 and a physiology event
at 20:50 then read 37 and 47 min where the entered start requires 10 and 20.
Devin saw 2 of 4 trials fail (`09:30` → `09:03`; one reverted to `07:15`
mid-entry and ended `07:150`). Committing with Enter succeeded in both
reports. Two auditors, two methods, same defect, next to the round-1 event
anchoring fix: this is the round's strongest signal and the first thing to
reproduce.

## Confirmed and fixed tonight

**Devin finding 1 — six wrong-person investigator links**, and worse than
reported: `Lim EHT et al.` still linked to H. S. Lim, the very case PR 1269's
fix was written for. Cause: the rule demanded a comma or full stop straight
after the run of initials, and the test paraphrased the citation as
`Lim EHT, et al.` with that comma, so the test passed while every citation in
the library — written `Lim EHT et al.,` — went on misattributing. A capital
run now counts as another author's initials when it ends the word and is
followed by a comma, a full stop **or "et al"**.

`R/help-investigators.R` and `tests/testthat/test-audit-soak-round1.R` are
changed **in the working tree of `claude/soak-build-2-map` and not committed**
(the user had not asked for a commit). Round 1 landed as one PR carrying the
round's findings and its fixes; round 2 should do the same once Gemini is in.
Verified: the six are gone and `Eleveld DJ`, `Struys MMRF`, `James LBM (kg)`,
`Al-Sallami FFM (kg)` and bare prose still link; `test-audit-soak-round1.R`
53 pass, `test-help-investigators.R` 585 pass, `test-help-content.R` 11,458
pass, 0 failures.

## Still to reproduce (ChatGPT, all rated high but unvalidated)

1. **Skip next dose loses the clock anchor of its restart row.** Acetaminophen
   1000 mg bid at 21:00 in clock time, skip the 09:00 dose: the table holds
   `21:00 / 1000`, `09:00 / 0`, `1440 / 1000`. Move the start to 20:00 and the
   gap from the skipped dose to the restart is 660 min where bid needs 720.
   The restart row is written as a bare number, so it is an offset while its
   neighbours are clock times — directly inside the rule Shafer ruled on
   ("Yes, anchor it").
2. **Age yr → mo reinterprets rather than converts**: 50 yr becomes 50 mo.
   Same shape as the weight/height toggle already waiting on his ruling, so it
   joins that question rather than being answered separately.
3. **A paper regimen loads both drugs' doses into whichever single drug is
   selected** (Single Paper Review → Load regimen, PMC3175511: rocuronium and
   sugammadex rows both land under each model chosen).
4. **A dose exactly at Max time is kept but excluded**, and warned as falling
   *after* the end.

Devin finding 3, the blank plot with both line styles blank under
Normalization `<none>`, is not a new defect: the round-2 prompt leaves that to
the user and ChatGPT correctly declined to count it. It is the open question
of what an empty panel should *say*.

## Clean in round 2

Zero PK/PD, invariant, isolation or crash defects across 15 newly tested drugs
(linear, nonlinear, non-concentration endpoints, combination products); 20
concurrency sessions, 10 sequential and 10 simultaneous, 100% isolated, 0
errors; 10/10 forced-disconnect case restores; Firefox; Bayesian updating;
Suggest Dosing; help search; scenario URLs. Both auditors declined to
re-report the known host items (the Connect Cloud query-string loss, copied
links omitting the token, idle timeouts, the `.xlsx` drawing part).
