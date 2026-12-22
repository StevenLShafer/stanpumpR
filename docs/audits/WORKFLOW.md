# The audit workflow: one Claude author, four auditors

Steven L. Shafer, 2026-12-22: the copy-and-paste between auditors and the
requesting session is the bottleneck, and Google Drive did not work as the
exchange (the connector cannot reliably see files it did not make, reads PDFs
and tables badly and has no way to wake a session).

**The exchange is this repository.** Every party already reaches it: Devin and
Claude natively, ChatGPT through Codex or its GitHub connector, Gemini through
Antigravity or the same. A pull request also does what Drive cannot: it pins
the code under review to a commit SHA, it threads replies, and
`subscribe_pr_activity` wakes the requesting session when something lands, so
the user is no longer the courier.

## Roles

| Party | Role | Notes (from this repo's record) |
|---|---|---|
| Author Claude session | Writes code, papers, the audit request; triages; fixes | Never audits its own round |
| Devin | Reproduction and browser QA; reviews PRs natively | Commits and comments itself |
| ChatGPT (Codex) | Mathematics, documents, cross-file consistency | Good when it can run the code |
| Gemini | Hypothesis generator; wide sweeps | Verify every claim; it has invented quotes |
| Claude auditor (Fable 5.2 or Opus 5.6) | Fresh-context independent review | A NEW session with no author context; never the author's session |

Which model is Claude auditor is a per-round choice. Running the same round
with both Fable 5.2 and Opus 5.6 is a cheap way to compare them.

## One round

Name: `<topic>-rN`, e.g. `gas-engine-r8`. All files under
`docs/audits/<topic>/rN/`.

1. **Author opens the round.** On a branch `audit/<topic>-rN` the author
   commits `REQUEST.md` (scope, files, what is and is not in question, what was
   already declined, with the SHA under review), then opens a **draft PR** from
   it. The PR body is the request, so an auditor that only sees the PR still has
   everything. The author tells the user one thing: "Round opened, PR #n".
   `REQUEST.md` uses the template below. It carries the standing rules
   (path, line, quoted line for every finding; reproduce before claiming;
   do not edit code).
2. **User dispatches, once per auditor,** with one line, the same for all:
   > Audit round `<topic>-rN`: read `docs/audits/<topic>/rN/REQUEST.md` on
   > branch `audit/<topic>-rN` of StevenLShafer/stanpumpR at the SHA it names,
   > and follow it. Return your report as described there.
   Before sending, the user confirms the provider does not retain uploads
   (standing rule, `AGENTS.md`, *Retention is checked by the SENDER*). Papers
   stay out of the repository; an auditor needing one gets it from the user, not
   from git.
3. **Auditors return exactly one file each**, `reports/<auditor>.md`
   (`chatgpt`, `devin`, `gemini`, `claude-fable`, `claude-opus`), in the report
   format below. How it gets back depends on what the auditor can do. Try them
   in this order and use the first that works:
   - **A. Pushes.** The agent pushes `reports/<auditor>.md` to the branch
     `audit/<topic>-rN-<auditor>` (its own branch, so two auditors never
     conflict and nobody reads another's report before finishing theirs) and
     comments "report ready" on the PR. Devin, Codex and any Claude session can.
   - **B. Comments.** The agent posts the whole report as one PR comment headed
     `## REPORT <auditor>`. Anything that can use the `gh` CLI or GitHub
     connector can.
   - **C. One paste.** A chat-only auditor: the user pastes its reply, unedited,
     into a PR comment headed `## REPORT <auditor>`. This is the only manual step
     and it is one paste into one place, not a file shuffled to a session. If the
     reply is long, GitHub's web "Add file" upload of the `.md` is equivalent.
   - **D. Drive (fallback, ChatGPT chat and possibly Gemini).** ChatGPT's Drive
     connector can save files, but its separate action-approval gate blocks the
     write unless each request authorizes it (ChatGPT's own account, 2026-12-22,
     not yet tested here). The request therefore carries this sentence, which the
     user pastes with the one-line dispatch:
     > I authorize you to read the referenced files and save your completed
     > report, supporting code and requested deliverables directly into the
     > Drive folder `<folder name>`, as `<auditor>-<topic>-rN.md`.
     The author then reads it with `search_files` by title. Drive is not
     reliable (the gate may still intervene, and the Claude connector reads
     files badly, so reports must be plain `.md`/text, never a Doc with tables),
     so prefer A to C when the auditor can do them. Gemini's ability to write to
     Drive is untested.
   Which tier each auditor lands on should be settled by a 10-minute pilot (see
   below), not assumed.
4. **Author is woken, not told.** The author session calls
   `subscribe_pr_activity` on the PR when it opens the round. Comments (B, C)
   and "report ready" notes (A) arrive as events. The author fetches tier-A
   branches itself:
   `git fetch origin audit/<topic>-rN-<auditor>` and copies the file into
   `reports/`.
5. **Author triages** into `triage.md`: one row per finding ID, with
   `reproduced` / `not reproduced` / `real, different mechanism` /
   `declined (reason)` / `for Shafer`, plus the commit that fixes it. The repo's
   rule applies: an auditor's claim is a lead until reproduced against the code
   and the primary source. Items only Shafer can decide get `[decision]` and go
   to the user in one list at the end, not one at a time.
6. **Fixes go on the PR** as ordinary commits, each message citing finding IDs
   (`G-03, D-01`). Tests go in with the fix.
7. **Verification pass (optional, recommended for anything touching
   mathematics or the clinical numbers).** The author posts the new SHA; the
   *other* auditors check only the finding IDs marked fixed, and reply with one
   line each: `verified` / `still wrong: <why>`. This is where cross-auditing
   happens, after each has reported blind.
8. **Close.** The author updates `triage.md` and the PR description, marks
   ready, and the user merges. The round's folder stays as the record, like
   `docs/gas-engine-audit/`.

## Finding IDs and report format

IDs are `<auditor-letter>-NN`: `C-` ChatGPT, `D-` Devin, `G-` Gemini, `F-`
Claude Fable, `O-` Claude Opus. Every report is this shape, so the author can
triage mechanically:

```markdown
# <auditor> report, round <topic>-rN, SHA <full sha>

## Summary
<3 lines: what was covered, what was not, what could not be run>

## Findings
### <ID> <one-line claim>
- **Severity:** high | medium | low | nit   (reach: everyday user | forged input | doc only)
- **Where:** `path/file.R:123`
- **Quoted line:** `<the exact line>`
- **Claim:** <what is wrong and why>
- **Reproduction:** <command or steps and the observed output; or "not reproduced: reasoned only">
- **Suggested direction:** <optional; no patch required>

## Checked and found fine
<what was examined and held, so the author does not re-check it>
```

Rules the request repeats: no finding without path, line and the quoted line;
say "not reproduced" rather than imply it was; do not edit files outside your
own `reports/` file; do not read other auditors' reports before filing yours.

## `REQUEST.md` template

```markdown
# Audit request: <topic>-rN
- Repository: StevenLShafer/stanpumpR   Branch: audit/<topic>-rN   SHA: <full sha>
- Scope: <files / areas>        Out of scope: <incl. declined items, cube(), etc.>
- Question for you specifically: <per auditor if they differ>
- How to run: `devtools::load_all(".")`, `devtools::test()` (cloud container can
  run testthat; five packages too old)
- Standing rules: finding format in docs/audits/WORKFLOW.md; quote the line;
  reproduce or say not reproduced; do not change code; American spelling.
- Return: tier A/B/C as in WORKFLOW.md, file `reports/<auditor>.md`
```

## Pilot before trusting it

The pilot also settles whether tier D works for ChatGPT with the authorization
sentence, and whether Gemini can use it at all.


Open a throwaway round `pilot-r0` whose request is "read `DESCRIPTION`, report
its R version and Imports count in the report format, plus one invented
finding." Send the one-line dispatch to all four. In ten minutes you learn, for
each auditor, whether it can read the branch, which return tier it can do, and
whether the author session was woken. Record the result in the table above and
delete the pilot branch.

## What this does not fix

- Chat-only auditors (tier C) still need one paste. Everything else is automatic.
- `subscribe_pr_activity` sees PR comments and reviews, not a push to another
  branch, hence the "report ready" comment in tier A.
- Auditors reading a stale SHA: every report states its SHA in the first line, and
  the author rejects a report whose SHA is not the one in `REQUEST.md`.
