# mailcheck

One file, `app.R`, that answers a single question: **what is actually stopping
the mail on this host?**

It carries none of stanpumpR — base R, shiny and curl — so it publishes in
seconds instead of installing a package of several hundred drug models to
test two sockets.

## Why it exists

A deployment of stanpumpR on Posit Connect Cloud could not count the month's
Single Paper Review usage. From that one failure we inferred that the mail
ports were blocked, said so on a help page, recorded it as a decision, and
sent it to Posit Support as a request to open 587.

Autumn Infandino replied that **587 was never closed**: Connect Cloud blocks
only outbound 25. Our senders already use 587, so Email Slide may work there
and we have never tested it. The inference was wrong, and it was never
checked because stanpumpR reports *"This month's reviews could not be counted
just now"* and swallows what curl said.

Nobody has seen the error. This app exists to see it.

## It reports observations. It does not declare causes.

That rule is the whole design, and it is written in blood. The first draft of
the app told the reader that two failed sockets *were* a blocked port and a
failed login *was* a rejected password — the same unearned certainty that
sent a wrong bug report to a vendor. Both reviewers caught it. So did the
first draft of this README, twice over.

A diagnostic that guesses is worse than none, because its guess gets quoted.

Each probe reports the stage its error named, prints the error verbatim, and
says `unclassified` where the error names no stage. The report lists
candidate causes; the rows choose between them.

## What it probes

| | what a failure there means |
|---|---|
| DNS | the name did not resolve |
| TCP | the port did not answer — a refusal, a timeout, or a name that did not resolve; the probe cannot tell these apart |
| TLS | the handshake did not complete — a certificate or protocol problem. Tested with and without credentials |
| AUTH | the login was not accepted, or the mailbox could not be selected — the latter being stanpumpR's own failure rather than the host's |

A timeout, a refusal, a certificate error and a login error each point
somewhere different, which is what Posit asked us to distinguish. Where the
error does not say which, the report says so rather than choosing.

**The IMAP rung makes the call that actually fails**: the same mailbox
(`[Gmail]/Sent Mail`, or an override), the same `SINCE` and `SUBJECT` search,
and the same check that a `* SEARCH` response came back — which the counter
rejects a reply without. A probe of `INBOX` could pass while the count still
failed.

## The controls

- **HTTPS.** Connect Cloud downloads web fonts at startup, so this normally
  succeeds there. If it fails, treat every mail row as needing investigation
  before it is relied on — though a DNS or TLS failure against this one
  endpoint can happen while the mail endpoints are fine.
- **Port 25.** Posit blocks it on Connect Cloud and blocks nothing else, so a
  failure there is expected. On a laptop it is normally open, which is the
  contrast the control exists for. An open 25 on Connect Cloud is an
  observation worth investigating, not proof that the harness is broken — but
  if the mail rows failed in the same way as a 25 that also failed, read that
  as evidence about the harness rather than about any port.

Without the controls, a row of failures could equally mean a blocked port, a
sandbox with no outbound sockets at all, or a bug in this file.

## Deploying it on Connect Cloud

Publish `inst/mailcheck/app.R` as its own content item, and set two content
environment variables (Settings → Environment):

```
MAILCHECK_USERNAME   the mail account
MAILCHECK_PASSWORD   its app password
```

It also falls back to `STANPUMPR_EMAIL_USERNAME` and
`STANPUMPR_EMAIL_PASSWORD`, so the soak's own values can be used unchanged.
`MAILCHECK_MAILBOX` overrides the mailbox searched.

With no credentials it still runs every rung that does not need them —
including the TLS rungs — which is enough to settle whether the ports open
and whether this host trusts Gmail's certificates.

**The repository's root `renv.lock` names 147 packages.** If Connect Cloud
takes it, publishing from this repository will install all of stanpumpR's
dependencies to test two sockets, which is the overhead this app exists to
avoid. Watch the build log the first time; if that happens, publish it from a
small repository of its own instead.

## Who can run it

Set `MAILCHECK_KEY` and the button asks for it before running. Leave it unset
**only** where the content item is private: a viewer who can open the app can
otherwise read the account address and trigger mailbox searches.

## What the password does and does not do

It is never printed and never logged. The report gives only its length,
whether it contains whitespace, and whether it looks like a placeholder.

It **is** sent to Gmail, over TLS, by the SMTP and IMAP rungs — that is what
authenticating means, and those rungs exist to find out whether Gmail accepts
it. An earlier version of this file said the password "never leaves the R
process", which was simply false.

The whitespace line is not padding. A Gmail app password is displayed in four
groups of four and is commonly pasted with the spaces left in, and that is
the one difference the original A/B never held constant: production's
credentials are written from GitHub secrets, while the soak's were typed into
the Connect Cloud environment by hand.

## Nothing is sent

The SMTP rung authenticates and stops. No message is composed and no
recipient is named, so running this cannot mail anybody — and equally, a
successful SMTP rung does **not** show that mail can be delivered.

## Reading the result

| 587 and 993 | SMTP and IMAP | what was observed, and what to weigh |
|---|---|---|
| open | fail | the sockets opened, so a blocked port is not among the candidates. Weigh a password the provider refused, a value damaged on its way into the environment, and — for the IMAP row specifically — a mailbox the account cannot select, which the report names separately because it is stanpumpR's own failure |
| did not connect | fail | the connections failed; candidates are a blocked port, a name that did not resolve, and a timeout. The detail column holds the verbatim error, which is what Posit asked for |
| open | succeed | the SMTP login and the IMAP search both worked. Neither sent a message, so delivery is not shown: send a test message before switching the soak's mail back on |

That last row is a real possibility, and worth saying plainly: we have never
once run this test.
