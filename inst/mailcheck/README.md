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

## What it does

It reports **what it observed** and names candidate causes. It never declares
one. The first draft of the app told the reader that two failed sockets *were*
a blocked port and a failed login *was* a rejected password — the same
unearned certainty that sent a wrong bug report to a vendor. A diagnostic that
guesses is worse than none, because its guess gets quoted.

Each probe reports the stage its error named, prints the error verbatim, and
says `unclassified` where the error names no stage.

It climbs a ladder, and **the rung that fails is the answer**:

| rung | what a failure means |
|---|---|
| DNS | the name does not resolve |
| TCP | the port does not answer — a block, or a timeout |
| TLS | the handshake fails — a certificate or protocol problem |
| AUTH | the credentials are refused — the provider, not the host |

A timeout, a refusal, a certificate error and a login error each point
somewhere different, which is exactly what Posit asked us to distinguish.

**It carries its own controls**, so that a result can be trusted at all:

- **HTTPS must succeed.** Connect Cloud downloads web fonts at startup, so if
  this fails the problem is egress in general, not mail.
- **Port 25 must fail *there*.** Posit blocks it and nothing else. If 25 is
  reported open on Connect Cloud, the harness is lying and no other row means
  anything. On a laptop 25 *is* open — that is the discriminator.

Without the controls, a row of failures could mean a blocked port, a sandbox
with no outbound sockets at all, or a bug in this file. With them, the shape
of the result says which.

## Deploying it on Connect Cloud

Publish `inst/mailcheck/app.R` as its own content item, and set two content
environment variables (Settings → Environment):

```
MAILCHECK_USERNAME   the mail account
MAILCHECK_PASSWORD   its app password
```

It also falls back to `STANPUMPR_EMAIL_USERNAME` and
`STANPUMPR_EMAIL_PASSWORD`, so the soak's own values can be used unchanged.

With no credentials it still runs every rung that does not need them, which
is enough to settle whether the ports are open.

## Who can run it

Set `MAILCHECK_KEY` and the button asks for it before running. Leave it unset
**only** where the content item is private: a viewer who can open the app can
otherwise read the account address and trigger mailbox searches.

## The password is never shown

It is never printed, never logged, and never leaves the R process. The report
gives only its length, whether it contains whitespace, and whether it looks
like a placeholder.

That whitespace line is not padding. A Gmail app password is displayed in
four groups of four and is commonly pasted with the spaces left in, and this
is the one difference between the two deployments that the A/B never held
constant: production's credentials are written from GitHub secrets, while the
soak's were typed into the Connect Cloud environment by hand.

## Nothing is sent

The SMTP rung authenticates and stops. No message is composed and no
recipient is named, so running this cannot mail anybody.

## Reading the result

| 587 and 993 | SMTP and IMAP | what it means |
|---|---|---|
| open | fail | the ports are fine; the refusal is the provider's — an app password rejected from a new address, or a value mangled in transit |
| closed | fail | a blocked port, and the detail column is what Posit asked for verbatim |
| open | succeed | nothing is wrong now; whatever failed before has gone, and the soak's mail can be switched back on |

That last row is a real possibility, and worth saying plainly: we have never
once run this test.
