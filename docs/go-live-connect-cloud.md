# Going live on Posit Connect Cloud

What has to be true before stanpumpR.io serves from Connect Cloud instead of
shinyapps.io, in the order the work should happen.  Written 2026-12-15 from
Steven L. Shafer's plan of that day ("one more round with the auditors ...
then a review by Fable ... then we go live ... then an adversarial audit of
the live UI") with the steps he did not name added, and the two review steps
moved behind the measurements.

The reason for the migration is not performance.  It is that **a shinyapps.io
deploy destroys every live session**, master merged about twenty times a day,
and a user teaching for an hour had roughly an even chance of being cut off --
which is what Thomas Henthorn reported.  `deploy-without-disconnecting.md`
holds the measurements; this file holds the move.

---

## 0. The gating question: does a custom domain SERVE or FRAME?

**Nothing else should be planned until this is answered.**

stanpumpR.io today is shinyapps.io's custom-domain wrapper: a page holding
`<iframe src="https://steveshafer.shinyapps.io/stanpumpr/">`.  The frame syncs
no URL, so the address bar stays at `stanpumpr.io` whatever the user does.
**That is the whole reason a reload opens an empty program**: the case is
written into the inner address, and F5 reloads the outer one.  Every piece of
`R/session-restore.R` exists to work around it.

So: when Connect Cloud serves a custom domain, does the browser's address bar
show that domain **with the query string**, or is it another frame?  If it
frames, the migration reproduces the defect it is meant to cure, and the case
for moving collapses to deploy frequency alone.

**How to answer it** (Shafer, 2026-12-15): point a **subdomain of a domain
already owned** -- `test.stanpumpr.io` -- at a Connect Cloud deployment.  No
registration, no cost, and it rehearses the same custom-domain flow and the
same CNAME.  He proposed registering `stanpumpRtest.io`; a subdomain does the
same work for nothing.

**What is now known** (looked at in the console, 2026-12-15):

- **Custom domains exist**, at the ACCOUNT level, not per content: Admin ->
  **Domains** -> **Add Domain**, which says "Domains and subdomains (e.g.
  app.example.com) can be connected to your team's content and are
  automatically secured with SSL".  None is added yet.
- **The mechanism is real DNS**, not a wrapper page: the dialog takes "a
  domain or subdomain you already own" and its wildcard option says it "will
  create a DNS record that covers all subdomains".  A domain is then
  **assigned to** a content item.
- **The apex is separate**, confirming the caveat above in Posit's own words:
  "When using a wildcard domain, the primary domain (example.com) will not be
  included and must be added separately if desired."
- **On Connect Cloud's own domain the app is SERVED, not framed**: at
  `stevenlshafer-stanpumpr-soak.share.connect.posit.cloud` the address bar
  carries the app's whole bookmark, `_inputs_` and `_values_` and all, which
  is what stanpumpR.io's shinyapps.io wrapper never does.

So the remaining doubt is narrow: DNS plus a certificate is not how a framing
wrapper is built, but **only adding a domain and looking settles it**.  The
per-content URL tab, separately, offers a vanity name within
`share.connect.posit.cloud` (the audit deployment uses `stanpumpr-soak`) and
no custom domain, which is why the setting is easy to miss.

**The limitation to know before cutover**: an apex domain cannot take a CNAME.
If `stanpumpr.io` is served at the apex, the real move needs ALIAS/ANAME or A
records, which a subdomain test does not rehearse.  Learn that at the test
domain, not at the cutover.

---

## 0b. ANSWERED: Connect Cloud SERVES a custom domain --- but the login
##     round trip eats the query string

**Measured 2026-12-16** on `test.stanpumpr.io`, a subdomain CNAMEd to
`edge.connect.posit.cloud` with a second CNAME for ACME validation, both
**DNS only** in Cloudflare (proxied is wrong: Cloudflare would answer with
its own addresses and Posit could never provision the certificate).

**It serves. It does not frame.** At `https://test.stanpumpr.io/` the app is
the top document: the page tools see its controls directly, where inside
Connect Cloud's own embedded preview the same controls are invisible because
that IS a cross-origin iframe. So the migration genuinely cures the reload
problem that `stanpumpR.io` has today, where Cloudflare proxies a CNAME to
shinyapps.io and shinyapps.io serves a wrapper page holding an iframe.

**But the first visit loses the case, and this would have bitten at cutover.**
The same link that restores perfectly on `share.connect.posit.cloud` was
IGNORED on its first visit to the custom domain: the startup menu opened on
an empty dose table and the app overwrote the address with its own defaults
(female, 50 yr, 60 kg, minutes). The second visit to the identical link
restored everything.

The mechanism is in the redirect. A browser with no session cookie for the
new origin is sent through Posit's OAuth, and the `state` parameter carries
`{"redirect": "https://test.stanpumpr.io/"}` --- **the origin and path, with
the query string dropped**. The case is gone before the app ever starts. Once
a cookie exists there is no redirect and the link works.

**MEASURED THE SAME DAY, and public content is fine.** stanpumpR was
published as a second content item from the same repository with **no
environment variables at all** --- no Anthropic key, no mail credentials, no
self-test --- public access enabled, auto-publish off, and `test.stanpumpr.io`
pointed at it. Then:

- **A cold request with no cookies, carrying a query string, returned HTTP
  200 with ZERO redirects and the query intact**, and the body was stanpumpR
  rather than a login page. No `oauth/authorize`, no `__posit-login__`.
- **A browser that had never visited the domain restored the whole case**:
  male, 73 years, 95 kg, 180 cm, highly tolerant, hours, a 12-hour plot, MEAC
  on, both drugs.

So **the query survives for public content, and the failure is confined to
content that requires a login.** Production is public, so shared links work.

**One trap met while measuring it, worth knowing.** Chrome, which had visited
the domain while it served the PRIVATE deployment, failed the same test after
the switch to public: it still held a session cookie for that origin, was
redirected, and lost the query --- and the app, seeing no bookmark, offered
the kept case instead. The clean browser passed. **A stale cookie at an
origin whose content has changed reproduces the private-content failure**, so
test a link from a browser that has never been there, not from the one used
to set it up.

What remains true, and is the reason to keep this entry: **if production is
ever put behind a login (organization access rather than public), every
shared link loses its case on a recipient's first visit.** That is a property
of Posit's OAuth redirect, not of stanpumpR, and nothing in the app can
recover a query string it never receives.

## 1. Verifications owed, none of which needs a domain

**The link round trip, which has never been verified anywhere.**  Round 1 of
the UI soak found that Connect Cloud does not give the page build its query
string, so **no Shiny input restores from a link there** -- the whole Patient
Profile, every Graph Option, the genotypes -- while `DT`, `ET` and the rest of
`_values_` come back through the websocket.  A shared link therefore reopened
a case with the right doses for the wrong patient.  `restoredInputValues()`
(PR 1287) was built to fix it and **merged unverified, because it cannot be
tested anywhere but on that host**.

**VERIFIED 2026-12-15, and it works.**  A link carrying age 73, 95 kg, 180 cm
(in cm, not inches), male, opioid tolerance "high", CYP2D6 poor, hours as the
time unit, a 12-hour plot, `showMEAC` on and a two-drug dose table was opened
cold on the audit deployment.  Every field came back: the Patient Profile
showed 73 yr / 95 kg / 180 cm / Male / Highly tolerant with "Adjust weight to
fat-free mass" ticked, and the derived line read **BSA 2.18 m2, BMI 29.3**,
which is 95 kg at 180 cm -- so the values reached the model and not merely the
controls.  The plot was in hours to 12 h, the dose table said "times in
hours", and the MEAC lines were drawn.  The app then rewrote the address bar
with its own bookmark carrying all of it back.

Two notes.  The CYP2D6 field is not VISIBLE for propofol and fentanyl, since
`relevantFields()` shows a covariate only while a drug reads it -- correct
behaviour, and it means that field was confirmed through the re-written
bookmark rather than on screen.  And the gas-ventilation residual below was
not exercised by this link; it needs a case with a child and a ventilation
row.

**The known residual, deliberately not fixed** (Devin and CodeRabbit on PR
1287, independently): the gas rules run against the live controls in the
restore's own flush, before the pushed patient arrives, and
`ensureGasVentilation()` only ever RAISES the earliest ventilation row.  So a
restored child's case is lifted to the adult floor and the later run cannot
put it back: the profile shows the child and the dose table an adult
ventilation.  It needs either a notion of "the link's inputs are in flight"
that the app does not have, or the link's ventilation rows written again once
the patient lands.  **Verify it is still the only residual**, then decide.

**The build stamp: ALREADY SOLVED, and this entry was wrong when written.**
It said the tooltip reads "commit not recorded" on a host that publishes from
git, citing a probe of 2026-12-10.  That probe predates `commitFromCheckout()`
(PR 1311, "A copy that was published from git can say which commit it is"),
which reads the commit from the checkout itself -- on such a host the content
IS the repository -- guarded so that an installed copy running inside someone
else's git project cannot report THAT project's HEAD (Devin on PR 1311).

Measured on the Connect Cloud deployment, 2026-12-16:

```
stanpumpR 0.0.1.9002, commit 5ba7eae, soak build 4 of 2026-12-13
```

So a live session there CAN be matched to a build, which is what an audit or
a clinical report of a wrong number needs.  Recorded as the error it was: a
stale observation repeated into a checklist without rechecking, which is the
habit `deploy-without-disconnecting.md` keeps cataloguing.

**The request-failure window**, still unmeasured on either host: see
`deploy-without-disconnecting.md`.  `mailcheck` is a proxy for the harness
only; the stanpumpR figure needs a stanpumpR deployment with no users on it.

---

## 2. Configuration that must be right at the new address

- **"Automatically publish on push" must be OFF.**  It defaults **ON**
  (confirmed on the publish form, 2026-12-15), and a Connect Cloud republish
  destroys every live session exactly as shinyapps.io does (7 of 7, probe of
  2026-12-10).  With it on, every merge to master republishes production.
  Neither this nor the Actions variable `DEPLOY_ON_PUSH` is to be turned on
  without Shafer's decision.
- **The shared Anthropic key**, `STANPUMPR_ANTHROPIC_API_KEY` (CodeRabbit on
  PR 1345, which caught its absence from the first draft of this file).  The
  production deploy writes it into `config.yml`, which Connect Cloud never
  receives, and it is the one setting the generic environment mechanism does
  NOT carry --- `CONFIG_ENV_ELSEWHERE` excludes it, because
  `paperReviewApiKey()` has read `PAPER_REVIEW_KEY_ENV` directly since the tab
  was built.  **Omit it and Single Paper Review has no shared key at all**,
  and every user must bring their own.  Verify the shared-key path before
  cutover, not after.
- **The mail credentials**, `STANPUMPR_EMAIL_USERNAME` and
  `STANPUMPR_EMAIL_PASSWORD`, as content environment variables: Connect Cloud
  publishes from git, where `config.yml` is not.  The password must be a
  **Gmail app password**, not the account password, which Gmail has refused
  for SMTP since 2022 (`docs/audits/ui-soak/README.md`).
- **Why that is not optional**: with credentials ABSENT the shared Anthropic
  key is not refused -- the admission falls back to this process's own tally
  and admits reviews until one worker reaches 200, so **the monthly cap is not
  enforced across processes** (`R/paper-review-usage.R:342`).  Not closed;
  open, per worker.
- **`STANPUMPR_SESSION_IDLE_SECONDS`** to match the host's own limit.  The
  soak ran 300 against a host limit of about 3600, which is why the keep-alive
  band warned 55 minutes early.
- **`STANPUMPR_DEPLOY_NOTICE_URL`**, if the notice before a deployment is
  wanted at the new address.
- **`STANPUMPR_GAS_ENGINE_URL`**, if the GasEngineR link is wanted.  Its value
  must begin `https://` (`gasEngineUrlAccepted()`, which excepts only
  localhost); without it the Export panel shows no "Continue in GasEngineR".
- **`STANPUMPR_PAPER_REVIEW_SHARED_KEY`**, which withdraws the shared key when
  FALSE.
- **NOT `STANPUMPR_SELF_TEST`.**  It is on at the audit deployment, where it
  adds a **Break this session** button that closes the session on purpose, and
  it must not carry over to production: `self_test` is FALSE in
  `DEFAULT_CONFIG` precisely so that it is absent unless asked for.

**One consequence of changing origin, and the first draft of this file was
too breezy about it** (CodeRabbit on PR 1345): the case kept in the browser is
keyed by origin and path, so **a case saved at stanpumpR.io before cutover is
not offered after it**.  The next session starts fresh, and the user can reach
the old case only by opening the shinyapps.io address, if it still serves the
app --- which is open question 4 below.  So the two decisions are coupled:
**keeping shinyapps.io alive for a period IS the recovery procedure**, and
without it there is none.  Decide which before cutover rather than after, and
if there is none, say so here.

---

## 3. The review steps, last

**A Fable 5.2 adversarial review** (Shafer's proposal, 2026-12-15: "Yes, it's
you, but I think a new session using Fable could still conduct an adversarial
review").  Cheap and worth taking, with honest expectations: a fresh session
escapes this one's context and its attachment to the decisions, but not the
model's blind spots.  Of everything that found real defects in the week of
2026-12-08, the catches came from CodeRabbit, Devin, and **running things** --
the mail probes, the deploy-step timings -- rather than from more of the same
reasoning.  It does not substitute for section 1.

**One more auditor round**, targeted rather than general.  Rounds 1 to 3 of
the UI soak reached the point where most findings were questions for Shafer
rather than defects, and the repository's own guidance says a pass finding
only edge cases needing forged input is the signal to space them out.  Spend
the round on what section 1 changes: the restore round trip at a custom
domain.

**The live audit** Shafer wants after cutover is right, with one caveat worth
stating: it audits the same code the soak audits, so what it adds is the real
domain, real DNS and real traffic -- not new coverage of the app.

---

## Open, for Shafer

1. **Does the Connect Cloud custom domain serve or frame?**  Section 0.  If it
   frames, reopen the whole migration.
2. **The restore residual** (the gas ventilation floor): fix before the move,
   or accept and record?
3. **Does production keep its shinyapps.io deployment** after cutover, as a
   fallback, and for how long?
4. **The daily promotion to `stanpumpR_test`**, adopted 2026-12-14 and not yet
   built: does it survive the move, or does Connect Cloud's one-minute publish
   make it unnecessary?
