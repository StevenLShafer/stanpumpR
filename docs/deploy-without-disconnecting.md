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

## The nightly deploy, built 2026-12-22

**It is the platform's own scheduler, not a workflow.** Posit Connect Cloud has
a Schedule tab on each content item (Settings -> Schedule): an Enable toggle, a
time zone, Repeat (Monthly / Weekly / Daily / Hourly / Does not repeat), Every,
At, Skip weekends, and a "Next automatic publish time" readout. It builds a
cron in the chosen time zone. It was found while costing the alternative, and
it removed the alternative:

- a GitHub Actions nightly would have needed a Connect Cloud client credential
  (created at `login.posit.cloud/identity/credentials`, the secret shown once)
  that nobody had asked for and that this session had no standing to create;
- it would have run `rsconnect::deployApp(appId = <Content ID>)`, a CLIENT
  deploy of an uploaded bundle, and **whether that converts a git-backed
  content item into a bundle-uploaded one is undocumented** --- which is the
  one thing that would have been discovered in production;
- a GitHub cron fires in UTC, so 11pm Pacific would drift an hour twice a year
  unless the workflow computed the offset itself. The platform's scheduler is
  timezone-aware and does not.

So nothing was built. Three settings pages were filled in.

**What is set**, each confirmed by reloading the page and finding Save greyed
out with the next-publish readout filled:

| content | time (America/Los_Angeles) | content ID |
| --- | --- | --- |
| stanpumpR (production) | 11:00 PM daily | `01a28147-3df5-917d-af5b-0d3ac20ea79d` |
| GasEngineR | 11:15 PM daily | `01a286c7-d54d-a4af-cbe6-fedacaa13662` |
| TDMEngineR | 11:30 PM daily | `01a29b02-1acd-eda4-ac98-809c9dfd9906` |
| AmiodaroneR | 11:45 PM daily | not recorded |

AmiodaroneR's row was added on 2026-12-30, when Steven L. Shafer created that
content item and set its schedule himself (`docs/amiodarone-r.md`, *As
published*); the three above it are the ones this section was written about.
Skip weekends is unchecked on all four. **The stagger is a judgement, not a
measurement**: whether Connect Cloud serialises builds across an account is
undocumented and was not tested, and fifteen minutes is cheap insurance that
stanpumpR --- the only one of the three with users --- is not queued behind two
apps that have none. All three times are inside the quiet band the evidence
picks out.

**The hour is measured.** `measure-usage.yaml` was run over 90 days on
2026-12-21 (run 50963480958, 7m29s), reading shinyapps.io's own metrics:

- 2161 hours in the window, **1883 of them (87%) with use**, counted by
  connections;
- **the quietest hours of the day were 05:00, 06:00 and 07:00 UTC**;
- 468 production restarts, all 468 measured, **444 of them (95%) landing in an
  hour that had users**.

05:00-07:00 UTC is 9pm to midnight Pacific. 11pm Pacific is 07:00 UTC under PST
and 06:00 UTC under PDT, so it sits inside the quiet band in both halves of the
year, which no fixed UTC hour does. **Going later would be worse**, not better:
2am Pacific is 09:00-10:00 UTC, outside it.

The 95% here and the 96% above are two windows, not a correction: the figure
above is 30 days, this one 90.

**What it does not do, stated plainly: it does not wait for the app to be
idle.** Connect Cloud publishes no live-usage signal. Its Content Usage page
carries historical charts, concurrent connections among them, with a CSV
export, but it is a dashboard: no API, nothing live. Account Usage is
historical too, `usage.html` is billing, and `visitor_information.html` is
request headers read inside a running app. So the hour is evidence-chosen and
the publish fires whether or not somebody is mid-session. On the measurements
above that is the best available, and it is not the thing that was asked for.

**What stays off.** Auto-publish on push is off on every content item and the
Actions variable `DEPLOY_ON_PUSH` is unset, so a merge to master still deploys
nothing anywhere. The shinyapps.io production deploy is still by hand. The
nightly publish takes master as it stands at 11pm, with no staging step and no
soak.

**What the nightly makes sharper.** Neither of these is new and neither is
fixed here; what the schedule changes is how often they will be met.

- **The restore residual.** A deploy sends everyone it interrupts through
  *Reload this case*, and on Connect Cloud that path still mis-restores one
  kind of case: the gas rules run against the LIVE patient controls before the
  link's patient arrives, and `ensureGasVentilation()` only ever RAISES the
  earliest ventilation row, so a saved child's case comes back with the right
  patient profile and an adult's ventilation floor (`AGENTS.md`, from Devin's
  and CodeRabbit's reviews of PR 1287, each reproducing it independently). That
  was a rare path while production was deployed by hand about once a month. An
  unattended nightly publish makes it a routine one. It is still not fixed, for
  the reason already recorded --- it cannot be tested anywhere but on that host,
  so building it blind would mean merging unverifiable code into the restore
  path --- but the cost of leaving it has gone up, and it belongs with the
  republish that can confirm it.
- **The build stamp.** A Connect Cloud publish records no commit, so the Source
  link's tooltip reads "commit not recorded" and a live session cannot be
  matched to the build that served it. That was a soak limitation; from tonight
  it is a production one, every night. An audit, or a clinical report of a wrong
  number, has nothing to anchor to. The shinyapps.io workflow stamps its own
  SHA into `config.yml`; the git publish writes nothing, so the stamp would have
  to come from the content environment or a file committed with the source.

Both were raised by CodeRabbit on PR 1377. Each is work of its own, not a line
in this file.

**A content item with auto-publish off and no schedule never updates again.**
That is not hypothetical: GasEngineR and TDMEngineR were in exactly that state
from the moment they were created until 2026-12-22, frozen at the code they
were first published with, and it was found only by opening their Schedule tabs
to set this. Open the Schedule tab of any new content item.

**Two traps on that settings page**, both met while setting it:

- the **Repeat** control is a filtering combobox, so setting its text to
  "Daily" leaves the form on Monthly until the "Daily" option under it is
  clicked --- the "Every (month)" and "Day" fields are the tell;
- the **At** control is an `<input type="time">`, so it takes "23:00" and is
  silently cleared by "11:00 PM".

And the rule that has already cost this migration twice: **a Connect Cloud
settings page persists only what is saved from that page.** Navigating away
discards it, with no warning.

## Three traps in standing the apps up, met 2026-12-22

Not about deploying but about the dashboard that deploys, and each of these
cost time, or nearly left a broken app serving, while GasEngineR and
TDMEngineR were stood up. They are here because AGENTS.md's deploy bullet
points at this file, and because the first of them is why the rule AGENTS.md
already carries --- a deployment is verified by WHICH APP answers, never by a
200 --- is worth the words it takes.

**Public access set in the content-creation form does not persist.**
TDMEngineR came up PRIVATE: a valid certificate, a clean TLS handshake, HTTP
200, and what it served was a Posit login page. Nothing about the response
said otherwise. The which-app check caught it, the page `<title>` being
Posit's and not `TDMEngineR`, and nothing else would have. Set public access
on the content item's own Access page after the item exists, and then look at
what the domain actually serves.

**Organization access and Public access are coupled**: setting either resets
the other, so **Public is set last**. The other order leaves the item private
again, which is the trap above wearing a different hat. The cost of that order
is that organization access ends at Viewer rather than Disabled, which for a
public app is nothing.

**The TLS validation record is account-wide and predictable**, so a cutover
need not have a gap at all. Connect Cloud asks for two DNS records when a
custom domain is added: the routing record (`@` to `edge.connect.posit.cloud`),
which is what ownership verification reads, and a separate DCV record for the
certificate --- and that one's target is
`<domain>.<account-uuid>.dcv.connect.posit.cloud`, carrying the ACCOUNT's UUID
and not one minted per domain, so it can be read off a domain already set up
and the next one's placed BEFORE the domain is added. Posit then shows
"Verified records --- no action required" at once and issues the certificate
while the apex still points at the old host. Wait for the edge to hold a
certificate for the name --- `openssl s_client -connect
edge.connect.posit.cloud:443 -servername <domain> -verify_hostname <domain>
-verify_return_error` tests exactly that without touching DNS --- and only
then move the apex. **Both verification flags are load-bearing**, and leaving
them off is this file's own warning in miniature: `-servername` only sends
SNI, and `s_client` carries on past a verification failure, so for a name the
edge has never heard of it returns `subject=CN=*.share.connect.posit.cloud`
--- a fallback wildcard --- together with `Verify return code: 0 (ok)`,
which reads as a certificate that is ready. With the flags the same name
gives `hostname mismatch`, code 62, and a name that is ready gives its own
`CN` and code 0 (measured on 2026-12-23, OpenSSL 3.5.5). That is how gasenginer.io went
live with no TLS gap, and how tdmenginer.io, cut over first and the other way
round, did not.

Two smaller ones, for completeness. A DCV name is validation-only and has no
address at the end of its chain, so a CNAME lookup that does not ASK for the
CNAME (`Resolve-DnsName <name>` without `-Type CNAME`) returns nothing and
reads exactly like a record that has not propagated; it cost about 25 minutes
here before `nslookup -type=CNAME` answered instantly. And Cloudflare's
WWW-to-root redirect template ships with **Preserve query string unchecked**,
which for stanpumpR would strip the saved case out of every `www` link, so it
is ticked on all three domains.

## A fourth trap: a saved variable is not an applied variable, met 2026-12-24

Production had been telling every user, every thirteen minutes, that their
session was about to close. The worker log said why, on every start:

```
Configuration: STANPUMPR_SESSION_IDLE_SECONDS does not read as numeric and was left out.
```

so `session_idle_seconds` fell through to `SESSION_IDLE_SECONDS_DEFAULT`, 900
seconds, on a host whose own timeout is about an hour. The variable had been
set the day before, and the nag was still there.

**The nightly publish does not carry a variable change.** It was saved at about
10:05 Pacific on the 23rd and deliberately not republished, because
republishing mid-morning disconnects everyone using the app; the scheduled
23:01 publish then ran, and the workers it left behind --- started 04:29 and
04:34 on the 24th, hours later and certainly the new build --- still logged the
line. Saved again on the 24th and finalized with the Environment page's own
**Republish** button, the workers started at 10:11:28, :30 and :34 logged
nothing at all. Only that button applies a variable; a scheduled publish, which
re-clones the code, does not.

**So the Save and the Republish go in ONE page visit.** The banner that Save
raises --- "Reminder: Changes have been made to one or more variables. Please
republish to finalize these updates." --- is gone if you navigate away and come
back. Whether the staged value is discarded then, or merely stops being
announced, could not be settled: the value is masked, and it is now
overwritten. Both readings call for the same procedure, so take it, and do not
trust a save made earlier in the session.

**The log line itself says which failure you have.** `configEnvValue()`
(`R/config-environment.R`) returns NULL in silence when a variable is unset or
empty, and says something only when a non-empty value cannot be read as the
setting's type. The message therefore proved the variable held something that
was not a number --- `"0"` would have parsed --- rather than nothing at all,
which is what narrowed this to the save and away from the spelling of the name.
What the old value was is unknown; it stayed masked throughout.

**A short secret is not redacted.** The publish log says so itself: "The
following secrets will not be redacted in the logs because their values are
either too short or too long (min=4, max=512)". Harmless for a `0`. Worth
knowing before a real secret shorter than four characters is stored anywhere on
this host.

And a republish re-clones from git, so it ships whatever master is at that
moment: fixing a setting at 10:11 on the 24th also carried production from the
night's `0b60539` to `223dccb`, several merges on. That is the mechanism
working rather than a surprise, but it is one more reason to prefer the quiet
hour wherever the change is not urgent.

**And an applied variable does survive the nightly publish, measured
2026-12-25.** The 23:01 publish on the 24th re-cloned the code and left
production on `250ff18`, stamped `deployed 2026-12-25 07:01 UTC`; the workers
it left behind --- started 06:08 and 06:21 Pacific on the 25th, hours later and
certainly the new build --- logged no `Configuration:` line at all, and the
Environment page still listed `STANPUMPR_SESSION_IDLE_SECONDS` among its seven
variables with no pending-republish banner. So a setting is applied once and
then carries across every later scheduled publish; only a save that was never
republished is lost, which is the trap above. It does not need re-applying each
night.

**Both halves of that test are needed.** The absent log line alone does not
settle it, because `configEnvValue()` is silent for a value that parses AND for
a variable that is gone --- and a variable a publish had dropped would fall
back to 900 seconds and bring the nag back, in silence. The Environment page's
own listing supplies the other half: present, and therefore parsed. Read the
page and the log, not either one.

**Ask which app answers more than once.** The first fetch of gasenginer.io that
morning returned the platform's own shell, titled `Posit Connect Cloud`, rather
than the app --- a cold start, the worker waking on an item nobody had opened
in hours. Three retries about twenty seconds apart all returned `GasEngineR`.
So a single fetch of a cold item reads as the wrong app, and the which-app rule
needs a retry before it is allowed to fail.

## Open, for Steven L. Shafer

- `[decision]` Whether to adopt his own daily promotion -- master to
  `stanpumpR_test` on every merge, one promotion to the live address at a quiet
  hour -- once the Connect Cloud move settles. It is the smaller change, and
  independent of the scheme now declined. The measurements that argue for it
  are above: 550 merges in 30 days, 96% of production restarts landing in an
  hour that had use. **Half of it is now built** (the section above): the live
  address does publish once a day at a quiet hour. What is NOT built is
  the staging half --- nothing promotes master to `stanpumpR_test` on
  merge, and nothing soaks there before the nightly publish, so the
  nightly publish takes master exactly as it stands at 11pm. Whether to
  add that step is still his.