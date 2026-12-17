# Deploying without disconnecting the people using it

Thomas Henthorn reported that stanpumpR, used for teaching in an operating
room, "gets cut off from the server (happens quite frequently)" and that a
reload brings the case back only about half the time. The half that fails is
fixed: the case is kept in the browser now (`R/session-restore.R`, and the
*case kept in the browser* section of AGENTS.md). **The cutting off is not**,
and this file is where the work on it is kept.

## The problem, as measured rather than assumed

A deploy replaces the R process every live session lives in, so every live
session dies. Three numbers:

- **shinyapps.io**: a redeploy starts instances on a new image and destroys the
  old ones (Posit's own documentation).
- **Posit Connect Cloud**: the same. 7 of 7 live sessions dropped in the
  overnight probe of 2026-12-10. **Moving hosts does not fix this**, which is
  worth saying plainly because it was an open question until that probe and
  AGENTS.md still carried the question after the answer arrived.
- **How often**: master merged 550 times in the 30 days to 2026-12-09, 19.6 a
  day, 84% of them in waking hours. Someone teaching for an hour had roughly an
  even chance of being cut off.

Production is now deployed BY HAND, about monthly (Shafer, 2026-12-10), which
is a workaround and not a fix: it trades the interruption for a month of
staleness, and the one deploy still lands on whoever is using it.

## Two proposals

**Shafer's, 2026-12-10**: master promotes to `stanpumpR_test` on every merge,
and one promotion to the live address at a quiet hour. It narrows the window to
one interruption a day at the hour fewest people are there.

**Charles Minto's, by email of 2026-12-12** — forwarded through another session,
close to his words rather than read from the email here:

> A deploy kills every session because it replaces the R process they live in,
> and moving to Connect Cloud won't change that. Run two copies of the app,
> `stanpumpR-a` and `stanpumpR-b`, and deploy to whichever is idle; then point
> stanpumpr.io at the freshly deployed copy. New visitors get the new version;
> anyone already using it carries on undisturbed on the old copy, which nobody
> touches and which sleeps once the last user leaves. The next release goes to
> the other copy, and so on. Both copies sit on steveshafer.shinyapps.io, so
> the case saved in the browser should carry across. The same should work on
> Connect Cloud with two content items.

His open question: whether the custom domain can be switched from a script or
only by hand in the dashboard. Nobody has looked.

Charles's is the stronger idea, because it does not narrow the window — it
almost closes it. Nobody is interrupted by the release they are living through;
they finish on the copy they started on.

**One precondition, which his own "deploy to whichever is idle" implies and
which is worth stating because it bounds the release cadence**: a copy must have
no live sessions before it receives the next deploy. With two copies, a user who
stays on the old copy after the domain moves is still there when the release
AFTER next comes round, and deploying to their copy disconnects them — the very
thing the scheme exists to prevent. So either the gap between releases exceeds
the longest session, or the deploy waits for the old copy to drain, or there are
more than two copies.

At a monthly hand deploy, or at a daily promotion, that is not a constraint: the
copy has a month or a day to empty and sessions last hours at most. It would
bite only if releases returned to something like today's 19.6 a day, where a
one-hour teaching session and a two-copy rotation would collide. So the scheme
does not make deploy timing irrelevant, as the first draft of this file claimed
(CodeRabbit on PR 1285). What it does is replace "is anyone using it right now",
which is a matter of luck, with "has the copy we are about to overwrite emptied
since we last used it", which is checkable — and checking it is what the
hand-deploy workaround and the quiet-hour promotion are each paying for in
staleness instead.

## The one thing that does not work as proposed, verified

**"The case saved in the browser should carry across" is false as the code
stands.** Checked in `inst/www/app.js` on 2026-12-13, not taken on trust:

- `caseOwnUrl()`: `var here = window.location.origin + window.location.pathname;`
  then `return url.indexOf(here + '?') === 0;`
- `caseOtherApp()`: `return url.indexOf(window.location.origin + window.location.pathname) !== 0;`

`caseRead()` returns NULL the moment `caseOtherApp()` is true, and deliberately
does not forget the entry. Both key on origin **plus pathname**. shinyapps.io
puts each app on its own path, so a case saved under `/stanpumpr-a/` is
invisible under `/stanpumpr-b/` — neither offered nor cleared.

**That check cannot simply be widened to the origin.** It is there BECAUSE a
pull request's preview, which shinyapps.io puts on another path of the same
origin, was deleting production's kept case (Devin's review of PR 1252).
Relaxing it to the origin re-breaks exactly what it was written to fix, and the
failure is silent and destroys a user's work. Anyone who reads the two
functions and thinks "just drop the pathname" has found the bug, not the fix.

**How much it matters is narrower than it first looks**, and this should be said
to Charles rather than letting it read as an objection to his scheme: the whole
point of two copies is that live users are never disconnected, so the kept case
is only reached by someone who reloads AFTER the domain switch. It is the
recovery path that breaks, not the sessions. But that is precisely the person
the recovery exists for, so it has to be fixed before the scheme is relied on.

## The shape the fix would take

**Not built, and NOT WANTED as a pair: Shafer declined the two-copy scheme and
case portability with it on 2026-12-13 (see Decided, below).**  This section is
kept because the first change stands on its own merits and the second is the
reason the scheme was declined, so both are worth having written down -- the
first as work that could still be done for its own sake, the second as a
record of what would have been needed and why that was the wrong bet.

Two changes, and the first is an improvement on what is there now whatever
happens to the two-copy scheme:

1. **Store the query, not the whole address.** Today the entry keeps the full
   bookmark (`caseMine = {at, url, label, drugs}`) and a restore calls
   `window.location.replace(url)`. If it kept only the query string, a restore
   would apply it to whatever page the user is actually on. That is strictly
   safer than today — nothing untrusted would ever supply an origin or a path,
   where today the stored address is checked as text precisely because it
   could — and it happens to make a case portable between copies for free.
2. **Make ownership an app identity the server declares** (a name in
   `config.yml`), not the path.  *This is the half that was declined: it is the
   load-bearing change the scheme needed, and the one that cannot be tested on
   the host being migrated to.* `stanpumpR-a` and `stanpumpR-b` then share one
   identity and read each other's cases, while a PR preview gets its own and
   still cannot read or delete production's. This is what keeps PR 1252's fix
   intact; widening to the origin does not.

## How long a deploy takes, measured

Steven L. Shafer, 2026-12-14, on watching a Connect Cloud publish: "that seems
nearly an order of magnitude faster than shinyapps.io". It is, on the numbers
to hand:

**Two different quantities, and they must not be confused** (CodeRabbit on
PR 1339, which caught the first draft of this section conflating them).

*How long until a change is visible*, which is what a maintainer waits for:

| | |
|---|---|
| **shinyapps.io** | **8 to 11 minutes** for the whole workflow, eight successful runs, consistently about 9 (`shiny-deploy-production.yaml`, 2026-12-10 and 2026-12-11) |
| **Connect Cloud** | **about a minute**, Publish click to a running stanpumpR, 2026-12-14 |

*How long the deploy step itself takes* --- the nearest measured thing to
what reaches a user, though not the same thing. Most of the workflow is
runner-side and never touches the deployment. Its steps, in the most recent
successful run:

| step | |
|---|---|
| checkout, pandoc, R, renv, install, help index | about 3 minutes, none of it touching the live app |
| **`Authorize and deploy app`** | **239 s** |
| `Deploy GasEngineR` | 154 s (a second content item) |

So the comparable figure for shinyapps.io is **about four minutes, not nine**.

**239 s is not an upper bound on anything a user experiences**, and the first
draft of this section said it was (CodeRabbit on PR 1339, twice). It bounds
the deploy STEP. A failure window could start before that step -- as soon as
the old instances are told to go -- and could outlast it, while the new
instance starts and warms; a step that reports complete has not promised that
anything is serving. The two quantities are not nested, so neither bounds the
other.

**What is NOT measured on SHINYAPPS.IO**: whether requests fail during a
deploy there, when they start failing, and when they stop. That every live
session is destroyed by a deploy IS measured, on both hosts (2026-12-10), and
session termination establishes none of the rest. **On Connect Cloud this HAS
now been measured** by polling across a republish (below): one failure in 114
requests, bounded inside nine seconds.

**The warm-cache caveat belongs with the Connect Cloud number**: stanpumpR was
already deployed on that account from the same `renv.lock`, so the minute was
almost certainly a warm package cache. A cold build -- a repository Connect
Cloud has not seen, with its own lockfile -- has not been timed. Publishing
`inst/mailcheck/` from a small repository of its own would measure one.

Why any of it matters here: every deploy destroys every live session, and
somewhere around that there is a window in which a new visitor may be turned
away -- its length unknown. Four minutes of deploy step against one minute of
whole publish is still a different proposition for the daily promotion, and
different again for any scheme that drains one copy before overwriting it,
but the figure to quote at
anybody is the one that has been measured, said as what it measures.

## A thing found while publishing, 2026-12-14

**Connect Cloud's "Automatically publish on push" is ON by default** in the
Publish form. It is off for the content item published that day only because
it was turned off by hand.

Whether the stanpumpR content item has it on is **not known and should be
checked**: if the default was accepted when that item was created, every merge
to master has been republishing it and dropping its live sessions -- the exact
harm the monthly hand deploy exists to prevent, and the switch AGENTS.md
records as never to be enabled without Shafer's decision. Two clicks on the
item's Source settings settle it.

## What to measure before building any of it

- **Whether requests actually fail during a deploy, and for how long.**
  **MEASURED ON CONNECT CLOUD, 2026-12-16: one 502, bounded inside nine
  seconds, once.**
  A full stanpumpR, public, with no users on it, was polled from a
  cookie-less client across a republish: 114 requests over seven minutes, of
  which **exactly one failed** --- a single 502 at 15:30:22, seven seconds
  after the republish was confirmed at 15:30:15. Every other sample returned
  200, before and after.

  **Read it as the samples allow, and the first draft of this entry did not**
  (CodeRabbit on PR 1351). An outage caught by one poll began after the last
  success before it and ended before the first success after it, so the bound
  is the gap between those two, not the interval:

  ```
  15:30:17  200     <- last success
  15:30:22  502
  15:30:26  200     <- first success after
  ```

  **So the outage lies strictly inside nine seconds**, not the "about four"
  the average interval suggested --- more than twice the figure first written
  here. Its actual length is not resolved at all, only bounded: a single
  failing sample is consistent with anything from an instant to nine seconds.
  And it is ONE republish of ONE app, not a distribution.

  **What it may change, stated as may** (CodeRabbit on PR 1351, which
  declined the stronger claim). Seconds of 502 against a session loss that is
  total SUGGESTS the cost of a Connect Cloud deploy is mostly the sessions,
  not the visitors turned away --- but the poll ran against an app with no
  users, so it measures neither how many people are mid-session at a deploy
  nor how many arrive during the window. Weighting the two needs traffic
  figures nobody here has. What is established is narrower and still useful:
  the turn-away window is seconds, where the session loss is everybody. The
  two were never the same quantity --- this file has said so since PR 1339 ---
  and now one of them has a number.

  **Still unmeasured: shinyapps.io.** The same poll across a production
  deploy there would need production to be deployed, which is the thing the
  measurement is for. The PR preview account deploys the same package and is
  the nearest safe proxy, on a different plan and instance size.

  **On Connect Cloud a PROXY can be had for nothing.** `mailcheck` is
  deployed there with no users and auto-publish off: republish it and poll
  it. But `mailcheck` contains none of stanpumpR --- 31 packages against 147,
  no help index, no gas engine --- so it measures its own deploy and startup,
  not stanpumpR's, and a short window there would not show that stanpumpR
  stays up (CodeRabbit on PR 1343). Useful as a floor and as a check that the
  polling harness works. **The stanpumpR figure was then taken that way**: a
  second content item published from this repository, public, with no users
  on it and no environment variables, polled across a republish on
  2026-12-16. (The duplicate stanpumpR item published in error on 2026-12-14
  would have served, and was deleted on 2026-12-15 before anyone thought to
  use it that way.)

  **On shinyapps.io it cannot**, which is the asymmetry to state rather than
  work around: the only stanpumpR there is production, and measuring the
  window would mean interrupting the people the measurement is for. The PR
  preview account deploys the same package and is the nearest safe proxy, on
  a different plan and instance size.


- **Storage partitioning.** Both copies would be framed by stanpumpr.io, so
  they should share a top-level site and therefore a storage partition. Measure
  it. Third-party frame storage has already bitten this program once: the
  welcome marker had to move from a cookie to localStorage because the cookie
  was third-party inside the stanpumpr.io frame (Carbon's second repository
  audit, A2-F16).
- **Whether the custom domain can be switched by script**, Charles's own
  question, on each host. It decides whether this is automatable or whether
  every release needs a hand on a dashboard — which would make it a worse
  workaround than the one in place.
- **Two copies on Connect Cloud**, if the move happens: two content items and
  whichever of its addresses can be repointed.

## Decided

**The two-copy scheme is not being built** (Steven L. Shafer, 2026-12-13: "For
now we will not implement the two-copy switch. It introduces a potential
failure surface that we can't investigate, so it might actually introduce new
problems. We have a good solution in place. Better is the enemy of good.").
The reasoning is the obstacle this document records: the kept case is keyed by
origin AND path, so it does not follow a user from one copy to the other, and
the path check cannot be widened because it is exactly what stops a pull
request's preview from deleting production's saved case. A scheme whose one
load-bearing sentence needs a change we cannot test on the host we are
migrating to is a worse bet than the recovery already in place.

So the second decision falls with it: the kept case is NOT made portable
between copies, and the path check stays as PR 1252 left it.

What remains in place and is NOT affected: the browser-kept case, the
disconnect card, the deployment notice, and the fact -- measured on both hosts
on 2026-12-10 -- that a redeploy destroys every live session on shinyapps.io
AND on Connect Cloud, so moving hosts fixes nothing here by itself.

Charles was replied to on 2026-12-13, framed as the scheme working with one
sentence of it needing a change, not as an objection.

## Open, for Steven L. Shafer

- `[decision]` Whether to adopt his own daily promotion -- master to
  `stanpumpR_test` on every merge, one promotion to the live address at a quiet
  hour -- once the Connect Cloud move settles. It is the smaller change, and
  independent of the scheme now declined. The measurements that argue for it
  are above: 550 merges in 30 days, 96% of production restarts landing in an
  hour that had use.