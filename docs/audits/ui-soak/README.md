# The UI soak audit: three auditors, three rounds

An adversarial audit of stanpumpR's user interface run from the outside, by
**ChatGPT**, **Gemini** and **Devin** against the Posit Connect Cloud soak
deployment, over three rounds. The prompt they are given is
`../ui-black-box-audit-prompt.md`. This directory is the durable record: the
reports arrive in Google Drive, the triage lives here, because git merges and
Drive does not, and because a finding in the repository gets a commit history
tying it to its fix and a test that can cite it.

**The cycle will outlive any one session's context.** A later session picks it
up from these files, not from a conversation. Everything it needs is here.

## How a round runs

1. Claude writes `prompt_<auditor>_<round>.md` into that auditor's folder in
   Google Drive and notifies Steven Shafer.
2. He opens a **new** session with each auditor — new, not continued, so that
   round *n* meets the code cold rather than arriving holding round *n-1*'s
   conclusions — points it at its folder, and tells Claude it is running.
3. Each auditor writes `findings_<auditor>_<round>.md` back into its own folder.
4. Claude validates each finding as it lands. **Nothing is accepted
   unreproduced**: the standing rule in AGENTS.md, *Adversarial review by
   another LLM*, is that an external report yields leads, not findings.
5. **The soak is frozen for the whole round.** Claude does not republish while
   any auditor is still working: two auditors testing different builds produce
   findings that cannot be compared, which destroys the overlap that is the
   reason there are three of them, and a republish drops every live session,
   which would cut an auditor off mid-run.
6. When all three reports are in and the confirmed findings are fixed, Claude
   merges to `master`, bumps the soak build (below), republishes, confirms the
   new build is serving, and notifies him.

## The auditors' folders

In Steven Shafer's own Google Drive, under **stanpumpR UI audit**
(`1s4562RFsxJjIz3lst21zWdP3re14J0Qo`):

| Auditor | Folder id |
|---|---|
| ChatGPT | `12BDMEgKmsieBMYLodBEeNIWDGCNqaMZh` |
| Gemini | `1jUKZnVHictDcxjhdGed625VPmbRioRQm` |
| Devin | `1T_ePvNsQPD-B9Bun41yJ2mm8w3L863_-` |

One folder each, and each auditor is told not to open the others'. That is a
convention and not a control: ChatGPT and Gemini reach Drive as Steven Shafer
himself, so permissions cannot separate them. What protects independence is
collection order — hold every report until the last one lands, and show no
auditor another's.

**The soak's private link is not in this repository and must not be.** It is a
bearer capability (anyone holding it can use the app anonymously, and the
Single Paper Review tab spends the operator's Anthropic key against a cap of
200 reviews a month), and this repository is public. It lives in the prompt
files in Drive. A redacted copy of a prompt may be committed; the link may not.

## Which build a report is about

A host that publishes from git runs neither deploy workflow, so it writes no
`config.yml`. **Through round 3 that meant the Source tooltip read *commit
not recorded*, and the sentences below were written for that.** Since PR 1311
`commitFromCheckout()` reads the commit from the checkout itself --- on such
a host the content IS the repository --- so the tooltip now names it, as
measured on 2026-12-16: *stanpumpR 0.0.1.9002, commit 5ba7eae, soak build 4
of 2026-12-13*. A report is still worth nothing against an unknown build, and
the soak is republished between rounds, so the build also carries a number of
its own in `inst/extdata/deploy.json` (`soakDeploy()`, `R/app_globals.R`),
shown in that tooltip as *soak build N*. Both are now available; give an
auditor the whole tooltip.

It is deliberately not a SHA: a file cannot record the commit that contains it.
**`master` holds `soakBuild` 0**, which is no marker at all, so a build
installed from master never claims to be a soak build. It is bumped in the
commit immediately before each republish, and mapped to its commit here:

| Soak build | Commit | Published | Round |
|---|---|---|---|
| (none) | `273db640` | 2026-12-10 | round 0, the channel test: all three passed |
| (none) | `b73c91ea` | 2026-12-11 | republished to clear the mail block, below |
| 1 | `8f01879e` | 2026-12-11 | round 1. The marker was bumped in `cf0016e8`; the tip
    published is one docs-only commit later, which is the self-reference this
    scheme cannot escape and the reason the map exists. |
| 2 | `8bb03410` | 2026-12-12 | round 2. Bumped in `ce850af8`, the squash merge
    of the round-1 fixes; the tip published is one digest-only commit later. |
| 3 | `8c23bf6c` | 2026-12-13 | round 3. Bumped in `f031357d`, the squash merge
    of the round-2 fixes (#1281); the tip published is five commits later, and
    every one of the 48 files they change is under `papers/`, so the program
    the auditors see is #1281's exactly. **Its label reads `soak build 3 of
    2026-12-12`**: `soakPublished` was written the day the bump was, and the
    merge did not land until the next morning. The build NUMBER is the
    identifier and it is right; the date in the label is a day early, and this
    row is where the real one is kept. |

`pendingDeploy` in the same file is for the deployment notice: the browser
reads it from the GitHub copy over `raw.githubusercontent.com`, which serves
`Access-Control-Allow-Origin: *` with a five-minute cache, so a notice can be
raised without redeploying. The notice itself shipped in #1268; it is left
off on the soak, a banner mid-round being noise an auditor would report.

## The finding table

`findings.csv`, one row per finding, keyed by `round` + `auditor` +
`finding` (the auditor's own identifier, kept as it wrote it, so a row can be
traced back to its report). Columns:

- `claim` — one line, in Claude's words, not the auditor's prose.
- `file`, `line`, `check` — what the report anchored the finding to, and which
  numbered check of the prompt it came from.
- `reproduced` — `yes`, `no`, `partial`, or `not_attempted`. Nothing is fixed
  on a `no`, and a `no` is recorded rather than dropped, so a later round does
  not raise it again.
- `user_reachable` — `yes` where an ordinary user doing ordinary things would
  meet it; `no` where it needs a forged link, a value near a limit, or an
  unusual sequence. **This is the measure of whether the audit is finished**,
  not the count of findings. Carbon's four passes went from defects a user
  would hit to defects needing forged input, and AGENTS.md already says that a
  pass finding only the latter is the signal to space the audits out. A round
  that turns up no `user_reachable` defect is the release candidate.
- `in_prior_fix` — `yes` where the defect is in code written to answer an
  earlier round. Four of the fifteen session-restore findings were, which is
  why *review the fixes for a review's findings* is a rule. This should fall
  across rounds; if it does not, the fixes are the problem.
- `status` — `fixed`, `left`, `not_a_defect`, or `duplicate`.
- `duplicate_of` — the key of the finding it repeats, where two auditors found
  the same thing independently. Overlap is evidence, and this is where it is
  counted.
- `test` — the test that is red before the fix and green after.

## Each round's assessment

`round-<n>-assessment.md`, in the shape of
`../session-restore-audit-assessment.md`: what each report found, what
reproduced, what did not, what was fixed, what was left and why, and the shape
of the round. It is written when all three reports are in, never before.

## Round 0: the channel test, 2026-12-11

Before any auditing, each auditor was asked to do four things and stop: quote a
code that existed only in a file in its folder, confirm the app loaded and
report its tab title, confirm one PubMed Central article opened, and write
`findings_<auditor>_0.md` back into the same folder. The point was to separate
a channel that never delivered from an auditor that found nothing — without
it, silence in round 1 would have been unreadable.

**All three passed.** Every token came back exact, so the read is real and not
reconstructed; every one reported the tab title exactly; all three reached PMC;
all three wrote genuine `.md` files rather than Google Docs. ChatGPT reads and
writes Drive through its connector, Gemini through a `gdrive` CLI, Devin
through a Drive MCP connector, and each has a browser and an HTTP fetch of its
own.

Three things it taught, which round 1's prompts carry:

- **The first page load can take 15 to 30 seconds** and may time out. Connect
  Cloud cold-starts the container. ChatGPT's first navigation timed out and
  then succeeded; Devin saw a spinner for about 15 seconds before the startup
  dialog. Unsaid, this would have produced three identical false findings about
  the app being unreachable or slow.
- **Table 1 of PMC12106900 is an image (`fx1.jpg`), not HTML text** (Gemini).
  That is the oxytocin paper, and check 43 compares its parameters with the
  Help page — so the numbers need the image or the PDF, on top of the already
  recorded caution that the model comes from that paper's pharmacokinetic
  appendix rather than its main text.
- **Saving a downloaded file into Drive is still untested.** Round 0 did not
  exercise it, and it is what checks 2D and 2E of the plan depend on. Round 1
  asks for it but tolerates failure: if the report cannot be saved, its text is
  pasted into the findings file instead.

One thing to note about write scope. Devin reported, unprompted, that while
setting its connector up — nineteen minutes before any prompt existed — it had
created a test document in My Drive root and moved it to the bin. That was
verified: it is there, trashed, and it is the only such file. The disclosure
was accurate, and it confirms that an auditor holds write access to the whole
of this Drive, which holds the paper archive. The instruction not to write
outside its own folder is in every prompt from round 0 on, and it is a
convention rather than a permission.

## The soak could not count the month's reviews, and what was concluded wrongly

Found 2026-12-11, before round 1 was sent, by checking the audit's own
prerequisites rather than trusting them.

The Single Paper Review tab on the soak said **"This month's reviews could not
be counted just now."** That is not cosmetic: the shared key **fails closed**,
so a count that cannot be read refuses the key, and section 8's checks 37 to
43 would not have run for any auditor. Fifteen reviews would have discovered
one configuration fault.

**Which failure, though, decides what happened** (2026-12-15; the distinction
was missed here and in a reply to Shafer, and it is not academic, the key
being live):

- **Credentials present, the count fails** --- `paperReviewSharedKeyAdmit()`
  refuses with `shared_unverified` (`R/paper-review-usage.R:352`). Fails
  closed, as written above.
- **Credentials absent** --- `paperReviewMailConfigured()` is FALSE, and the
  admission takes an early return to THIS PROCESS's own tally (`:342`),
  admitting reviews until that one process reaches 200. **The monthly cap is
  then not enforced across processes at all**, and the key is spendable. Not
  closed; wide open, per worker.

**So the displayed message and the deployment's present configuration cannot
both be explained by "no credentials"**: absent credentials give no message
and an open key, where the auditors saw a message and could not use the key.
The reading that fits every observation is that the variables WERE set at the
time of the audit, **with the account password** --- `mailConfigured` TRUE,
IMAP attempted, AUTH denied, the promise rejects, the tab says "could not be
counted", admission fails closed, checks 37 to 43 never run. That is exactly
what mailcheck reproduced on 2026-12-15 when first given that password. It
would also mean the variables were removed between the audit and 2026-12-15,
which nothing here records. **Stated as the leading hypothesis and not as a
finding**: what would settle it is the deployment's own log from 2026-12-11,
or its settings history if Connect Cloud keeps one.

> **CORRECTION, 2026-12-14. The paragraphs below were wrong, and the error is
> instructive enough to keep rather than delete.** Posit Support (Autumn
> Infandino, ticket #135999) replied within fifteen minutes of being asked:
> **port 587 was never closed. Connect Cloud blocks only outbound 25, and
> nothing else** --- 465 and 993 included. So "it is the mail ports" was an
> inference from a single failure, not a finding, and it travelled from a
> sentence here into a help page, a recorded decision and a bug report to a
> vendor before anybody tested it.
>
> Two things follow. **Our senders already use `smtp.gmail.com:587`**
> (`R/sendSlide.R`, `paperReviewSendUsageEmail()`), so Email Slide may work on
> Connect Cloud and has never been tried --- the paragraph below says as much
> about its own evidence and was read as settled anyway. And **the A/B did not
> hold everything constant**: production's credentials are written from GitHub
> secrets, the soak's were typed into the content environment by hand, and a
> Gmail app password is displayed in four groups of four. That difference was
> never tested.
>
> What nobody has is the actual error. `paperReviewCountUsageEmails()` stops,
> the tab says "could not be counted just now", and the curl message is
> discarded. `inst/mailcheck/` exists to see it: DNS, TCP, TLS and AUTH as
> separate rungs, with the error verbatim, run on the host itself.
>
> Read what follows as the reasoning of the day, now known to be unsound at
> its conclusion.

> **RESOLVED, 2026-12-15, by running the probes rather than reasoning about
> them.** `mailcheck` was published to Connect Cloud as a repository of its
> own (`StevenLShafer/mailcheck`, root `app.R`) and run there. Every rung:
>
> ```
> HTTPS (control)                    OK    status 204
> TCP smtp.gmail.com:587             OK    220 smtp.gmail.com ESMTP ...
> TCP imap.gmail.com:993             OK    connected
> TCP smtp.gmail.com:25 (control)    FAIL  135.66s, cannot be opened
> TLS imaps://imap.gmail.com:993     OK    certificate verified
> TLS smtps://smtp.gmail.com:465     OK    certificate verified
> SMTP login on 587                  OK    status 214; authenticated
> IMAP count, as stanpumpR makes it  OK    counted 2 usage message(s) in
>                                          [Gmail]/Sent Mail since 01-Dec-2026
> ```
>
> **Connect Cloud runs stanpumpR's whole mail path, counter included.** Only
> 25 is blocked, exactly as Posit documents, and stanpumpR never uses it.
>
> **The cause was two faults, neither of them the host.** First, the
> deployment the auditors read (content `01a26167-f2e6-6dc0-eece-63fc29b6bcab`)
> **has no `STANPUMPR_EMAIL_USERNAME` and no `STANPUMPR_EMAIL_PASSWORD`, and
> never did** --- its seven secrets are the Anthropic key, the deploy notice,
> the gas engine URL, the shared-key switch, the self test, the idle seconds
> and the title. Connect Cloud publishes from git, where `config.yml` is not,
> so with no variables there are no credentials and `emailAvailable()` is
> FALSE. **So the sentence above about credentials "typed into the content
> environment by hand" is itself wrong**: they were never entered at all, and
> the A/B differed by their presence, not their formatting.
>
> **What the missing credentials do NOT explain is the message the auditors
> saw** (CodeRabbit on PR 1343, checked against the code and upheld). With no
> credentials `paperReviewMailConfigured()` is FALSE, and both the admission
> check and the display take an early return to this process's own tally
> (`paperReviewSharedKeyRemaining()`, `R/paper-review-usage.R:417`): no IMAP
> is attempted, no promise rejects, and `x$error` is never TRUE, so "This
> month's reviews could not be counted just now" is not reached. The obvious
> rescue --- that the code was different in December --- does not hold either:
> that early return has been there since `a1d82990`, 2026-11-17, three weeks
> before the audit.
>
> **So the cause of the displayed message is not established, and this file
> should not pretend otherwise.** Two things are established: the deployment
> has no mail credentials, and Connect Cloud's mail path works. What would
> settle the rest is the deployment's own log from 2026-12-11, or supplying
> the credentials and seeing whether the message returns. Recorded as open
> rather than closed, which is the whole lesson of the entry above.
>
> Second, when credentials were finally supplied they were the ACCOUNT
> password, and Gmail denied both services at AUTH in a third of a second.
> **An app password cannot sign in to mail.google.com**, so a value that logs
> into the web interface is by that fact not one; Google has refused account
> passwords for SMTP since removing less-secure-app access in 2022, and App
> Passwords require 2-Step Verification, so turning 2SV off would have removed
> the only mechanism that works. A generated 16-character app password
> authenticated first time.
>
> **What the episode cost**: a wrong cause recorded in this file, a help page,
> a decision and two support tickets; `email_enabled` built to withdraw a
> feature that was never broken (the switch is sound and stays, defaulting
> TRUE, and nothing in the repository disables mail); and a vendor asked to
> open a port that was already open. What it needed was the twenty minutes of
> probing that a single failure had been taken to stand in for.

**The cause is the host, not the credentials**, established by an A/B with
everything else held constant. Production on shinyapps.io runs the same
counter against the same Gmail account, the same `[Gmail]/Sent Mail` and the
same month, and read **198 of 200** — so it reached `imap.gmail.com:993`,
authenticated and counted. The soak could not. The soak's own log shows
outbound HTTPS working there (it downloads Google Fonts at startup), so it is
not egress in general: it is the mail ports.

**This matters more for the migration than for the audit.** SMTP on 587 is the
same kind of connection, so Email Slide is very likely dead on Connect Cloud
too — that has not been proved, because proving it means sending mail. If
stanpumpR.io moves to this host as things stand, the email export stops
working and the shared review key stops admitting reviews. Either Posit opens
those ports, or the mail path moves to an HTTP API, which is a design question
about how usage is counted.

**Decided 2026-12-14: ask Posit to open the port, and hold the HTTP API as the
fallback** (Steven L. Shafer). A request went to `support@posit.co` that day,
signed by him and this program, asking for outbound 587 and saying that losing
the ability to send mail from the application would be a significant loss of
functionality; it asks, if the port cannot be opened, what the supported path
is for a Connect Cloud application that needs to send mail, so that we can
build to it. It carries the A/B above as the evidence that the cause is the
platform — the same account and mailbox reached `imap.gmail.com:993` from
shinyapps.io and read 198 of 200, and outbound HTTPS works on Connect Cloud —
and notes that other applications migrating from shinyapps.io will meet the
same thing.

Posit routes Connect Cloud support through a ticket at support.posit.co rather
than a mailbox, so the same text was also submitted that day through Connect
Cloud's own Contact Support form, which carries his login.  Posit has the
request by both routes, as tickets #135998 and #135999.

**ANSWERED THE SAME DAY, and the answer is that we asked for something that
was never closed.** Autumn Infandino, 2026-12-14, within fifteen minutes:

> Port 587 is already open. Connect Cloud blocks only outbound port 25, to
> prevent spam. All other outbound ports are open, including 587 and 465 ...
> The docs don't name port 993, but it isn't port 25, so the published policy
> doesn't block it either.

She asked two things in return: which host and port Email Slide sends on, and
the exact error for both attempts.  The first is answered --- both senders
already use `smtp.gmail.com:587` --- so her leading hypothesis does not apply
and **Email Slide may work on Connect Cloud**, untested.  The second cannot be
answered yet, because `paperReviewCountUsageEmails()` stops and the tab says
"could not be counted just now" while the curl message is discarded.  That is
why `inst/mailcheck/` exists: DNS, TCP, TLS and AUTH as separate rungs, the
error verbatim, run on the host.

**The trap that remains is no longer about ports.** The counting reads the
Sent folder over IMAP on 993 (`paperReviewSharedKeyAdmit()`) while sending uses
587, so the two features can fail independently --- but by Posit's answer
neither port is blocked, and the candidates are now a credential the provider
refuses, a value damaged on its way into the content environment, and a
mailbox the account cannot select.  **Do not put `STANPUMPR_EMAIL_USERNAME`
and `STANPUMPR_EMAIL_PASSWORD` back into the Connect Cloud environment until
mailcheck has run**: with credentials present and the count still failing for
whatever the real reason is, it fails closed and refuses the shared key, which
is exactly the fault that opened this section.

For the audit, the code already supports the way out:
`paperReviewMailConfigured()` treats absent credentials as a supported state
and admits the shared key on the running process's own tally. So
`STANPUMPR_EMAIL_USERNAME` and `STANPUMPR_EMAIL_PASSWORD` were removed from
the soak's environment on 2026-12-11 and it was republished; the tab now reads
**200 of 200** and section 8 can run. The costs, stated plainly: the 200-a-month
cap is no longer enforced across processes, leaving the Console spend limit as
the backstop, which the audit prompt already calls it; no usage emails are
sent, so the Sent-folder confirmation is not part of this round; and the email
checks are untestable on this host, which the blocked port had already settled.
Both values are held in the GitHub secrets the production deploy uses
(`SHINY_CONFIG_EMAIL_USERNAME`, `SHINY_CONFIG_EMAIL_PASSWORD`) and by Steven
Shafer, so nothing was lost.

**A redeploy was watched end to end, by accident.** The republish destroyed a
live session and the app came back offering *"Restore your case? stanpumpR
still has the case you had open at 10:09 PM: propofol, fentanyl. Nothing was
lost when the connection closed."* That is the session-restore work surviving a
genuine redeploy on Connect Cloud — the case Thomas Henthorn reported, and the
half of it that had not been tested, since every earlier check had closed a
connection rather than taken the server away.

## Warning users before a deployment

Step 9 of the plan, built 2026-12-11 while round 1 was running (`R/session-restore.R`,
*The notice before a deployment*; AGENTS.md has the design).  A deployment ends every
session live at the time, on either host, so the program warns of one coming.

It is **not live yet**: the page polls an address only where `deploy_notice_url` names
one, and the soak has no such setting.  Turning it on is one content environment
variable, which restarts the content and so cuts off whoever is connected — it waits
for the next republish, between rounds:

| | |
| --- | --- |
| Setting | `STANPUMPR_DEPLOY_NOTICE_URL` |
| Value | `https://raw.githubusercontent.com/StevenLShafer/stanpumpR/master/inst/extdata/deploy.json` |
| Where | Connect Cloud → the content → Settings → Environment |
| Production | the Actions variable `DEPLOY_NOTICE_URL`, which the deploy writes into `config.yml` |

Announcing one, once it is on:

0. Check that the Actions variable `DEPLOY_ON_PUSH` is not `"true"` (`gh variable list`;
   it is unset today, and production is deployed by hand).  **This step is not a
   formality.** With that variable set, a push to master deploys once its check passes
   — so the announcement commit would itself trigger the deployment it was announcing,
   before anybody had read the notice, which is the precise opposite of the point
   (CodeRabbit on PR 1268).  Announce from a build that is already published, or turn
   the variable off first.
1. On master, set `pendingDeploy` in `inst/extdata/deploy.json` to the hour it will
   happen — `{"at": "2026-12-12T15:00:00Z"}`, with an optional one-line `note`.
   With step 0 satisfied **nothing is deployed by this**: the page reads GitHub's copy,
   so the commit alone changes what every live session says, within five minutes.
2. Leave it long enough to be read.  Anyone who then starts a case has been told.
3. Republish.
4. Set `pendingDeploy` back to `null` in the same commit as the build map's new row.

Step 4 matters more than tidiness: the republish in step 3 publishes master's tip,
which still carries the announcement, so until it is cleared the **new** build tells its
users that an installation is coming.  A notice nobody clears stops warning two hours
after its stated hour, which bounds the damage but is not the same as none.

**During a round, none of this runs.** The soak is frozen while an auditor is working:
a republish would cut them off mid-report and would mean two auditors testing different
builds, which is what makes their overlap evidence.


## Round 2

The three prompts are written and sit in the auditors' own Drive folders as
`prompt_chatgpt_2.md`, `prompt_devin_2.md` and `prompt_gemini_2.md`
(2026-12-12). Each is built from that auditor's own round-1 report, not from a
common template: its own findings with what reproduced and what did not, its
own list of what it could not reach, and the neighbours of the three fixes.
They are shorter than round 1's and lean on it — round 1's prompt stays in the
folder, and the failure classes, rules of engagement and rules of evidence are
not repeated.

**Round 2 cannot start until the soak carries the fixes.** Every prompt opens
by telling its auditor to quote the **Source** tooltip and to **stop if it
still reads `soak build 1`**, because retesting round 1 against round 1's build
produces findings that are already known. So, in order:

1. Bump `soakBuild` to 2 in `inst/extdata/deploy.json`, with `soakPublished`
   set to the day of the republish, and merge that to master with the round-1
   fixes. **The label is published, not applied afterwards**: the soak builds
   from the repository, so a label bumped after the republish is not in the
   build the auditors see, the tooltip still reads `soak build 1`, and every
   one of them is told to stop there (CodeRabbit's review of PR 1269, which
   caught this order the wrong way round).
2. Republish the soak from master. This destroys any live session there, which
   is why it waits for a gap between rounds.
3. Open the soak and read the **Source** tooltip. It must say `soak build 2`
   before anyone is told the round has started.
4. Tell the three auditors the prompt is there. They were told in round 1 not
   to poll for it.

**What the prompts say that round 1's did not.** The link restore is named as
the host's and as the one open finding round 2 cannot clear, so no auditor
spends the round re-establishing it; the known-and-settled list has grown to
nine items, each with the verdict and the reason; and the question each report
must end on is narrowed from "would you move it" to "setting that aside, is
there anything else in the way?"

**The review budget is not even, deliberately.** ChatGPT and Devin get at most
two reviews each, as round 1's section 11 said. Gemini gets up to five, because
it spent none in round 1 — PubMed Central's download gate and its own sandbox's
upload limit stopped all five — so section 8 is entirely unexercised by one of
the three. That stays inside what round 1 already authorised (fifteen across
three, of which ten were spent), but it is a spend, and it is Steven Shafer's
to veto.

**The keep-alive timer stays short.** `session_idle_seconds` is 300 on the soak
so that the band can be exercised in three minutes rather than thirteen; the
prompts say again that this is deliberate and that being left connected after
the band appears is not a finding. Production is a different matter:
`config.yml.sample` says 3600 for Connect Cloud, and the hour-long close both
auditors measured is the host's own limit, not this setting.

## Round 3

The three prompts are written, committed redacted in `prompts/` (see its own
README) and in the auditors' Drive folders as `prompt_chatgpt_3.md`,
`prompt_devin_3.md` and `prompt_gemini_3.md` (2026-12-12). As in round 2, each
is built from that auditor's own round-2 report and leans on rounds 1 and 2
rather than repeating them.

**What round 3 is for has changed, and the prompts say so.** Round 2's findings
are all in `findings.csv` now, and counted on the `user_reachable` column —
which this file calls the measure of whether the audit is finished — they say
it is not: **eleven findings an ordinary user would meet are still open.** Four
of the eleven wait on Steven Shafer's decision rather than on work, one is the
host's, one is cosmetic, four need reproducing and one is probably already
fixed. So **round 3 cannot be the release candidate whatever it finds**, and
each auditor is told that at the start so none of them spends the round proving
it. Their closing question is narrowed to match: not "would you move it" but
"does anything new appear now that the four fixes are in, and do the findings
nobody has reproduced survive a second look?"

The per-auditor shape, which is the whole reason for writing three:

- **ChatGPT** leads with its own findings 4 and 5 — the paper regimen that loads
  both drugs' rows, and the dose placed exactly at Max time — because they are
  two of the four that need reproducing and nobody else exercised either area.
  Two reviews, one of them to verify the report-clearing fix, which was its own
  round-1 finding.
- **Devin** gets four numerical checks, because it is the auditor that reads the
  exported spreadsheet rather than the chart and three of the four open findings
  turn on numbers rather than appearance. All three of its round-2 findings were
  fixed, so verifying them is its own work. Its five suspicions are triaged in
  the prompt: two are on the known list (one of them half answered by design),
  three are worth settling.
- **Gemini** gets the list its interrupted Session B never ran — F-04, F-05,
  F-09's four viewports, F-13, F-14, F-16a–d, the staged 15 MB and 25 MB
  uploads, and the Section 5 drugs it launched and had to stop — because that is
  the part of the plan with no coverage from anyone. Plus **Check 5, unblocked**:
  F-03 was measured rather than taken on trust, and `Settings → Drug Library` is
  a 5.7 MB render of 6,228 form controls that finishes in 30 to 55 seconds, so
  the prompt tells it to wait two minutes instead of reporting a hang a ninth
  time.

**Section 8 is dropped for Gemini, as a decision and not an omission.** It has
been blocked twice by things outside this program — PubMed Central's download
gate and its own sandbox's upload limit in round 1, Google Cloud Armor's
reCAPTCHA on PMC's `/pdf/` endpoints in round 2 — spending 0 of 5 reviews each
time, while the other two auditors have exercised that section in both rounds
and one of them verifies the new fix there. Alternative PDF routes were probed
before deciding (Europe PMC's `fulltextRepo` and `?pdf=render`, its REST
`fullTextXML`, and NCBI's own OA service at both its old and current hosts): all
answered 403, 500 or an error page, so there is no cheap route to hand it. **So
the review budget falls from round 2's seven to four**, two each for ChatGPT and
Devin.

The same pre-flight applies as in round 2, and in the same order: bump
`soakBuild` to 3 and merge it **with** the fixes, republish, read the tooltip,
and only then tell the auditors. **The label is published, not applied
afterwards.**

Round 3's findings are in `findings.csv` and the round is assessed in
`round-3-assessment.md`: all four round-2 fixes verified by two auditors each,
two round-1 findings retired on evidence by the auditor that raised them, and
**two defects that put a wrong number on screen** -- a paper regimen that loads
two drugs' doses onto one model, and a Drug Thresholds dialog whose scrollbar
hides the end of every value. Both had been carried as something milder. What
is left is six rulings and two fixes, not more auditing; the assessment says
why a fourth round of the same kind would not pay.

That order was not kept, and the gate caught it. Devin was pointed at its
prompt on 2026-12-13 while #1281 was still in CI, read `soak build 2` in both
Chromium and Firefox, wrote that one line to `findings_devin_3.md` and stopped
without spending a review. It is the third time the build check has paid for
itself, and the first time it has protected the round from this end of it
rather than from an auditor's stale tab. The soak was republished the same
morning, once the merge landed.

### Still parked for the next republish

Turning the deployment notice on (`STANPUMPR_DEPLOY_NOTICE_URL`, the table
above) restarts the content, so it waits for a gap between rounds. With
`pendingDeploy` null it would show nothing, so switching it on costs this round
nothing and gains it nothing; what it buys is having the path live for the
round after. The hazard to weigh is the obvious one: once it is on, anybody who
sets `pendingDeploy` on master raises a banner in front of whichever auditor is
working, which is noise they would rightly report.

