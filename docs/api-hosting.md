# Publishing the APIs on Posit Connect Cloud

Written 2026-12-25, when Steven L. Shafer chose the addresses
`api.stanpumpR.io`, `api.GasEngineR.io` and `api.TDMEngineR.io`.  Nothing
here has been done yet: this is the list of steps, in order, with what each
one proves.  The DNS pattern is the one `test.stanpumpr.io` already used
(`go-live-connect-cloud.md`, section 0b).

One router serves every API (`stanpumpR::apiRouter()`, the repository's root
`plumber.R`), so each of the three addresses answers every path.  The
addresses differ only in which app they sit beside.

## 1. Connect Cloud: publish the API (do this first)

The DNS records in step 2 need a value that Connect Cloud shows only after a
domain is added, so the content item comes first.

1. **Publish** -> from GitHub -> repository `StevenLShafer/stanpumpR`, branch
   `master`, primary file **`plumber.R`** (the one at the repository's root).
   If the form asks for a framework, it is **Plumber**.
2. Before the first publish, as for the production app: **Automatically
   publish on push OFF**; **Public access ENABLED** (a program calling an API
   cannot go through Posit's login).
3. No environment variables are needed.  In particular do NOT set
   `STANPUMPR_APP`: that selects among the Shiny apps and the API ignores it.
4. Give it the nightly schedule the apps have (Settings -> Schedule, Daily,
   America/Los_Angeles; 11:45 PM follows TDMEngineR's 11:30), or it never
   updates again.

**What proves it worked**: at the item's own `share.connect.posit.cloud`
address, all four of these return `"status":"ok"`:

    /health    /tci/v1/health    /gas/v1/health    /tdm/v1/health

A 200 alone proves nothing; read the body.  If the first publish fails or
serves a Shiny app, that is the one thing this plan could not check in
advance (whether Connect Cloud publishes a plumber API from a root
`plumber.R` with `renv.lock` alone): stop there and bring the build log back.

**Whether one content item can hold three custom domains is not known.**  If
it takes only one, publish the same repository and file three times, one
item per address.  They are identical; only the domain differs.

## 2. Connect Cloud: add the three domains

Admin -> **Domains** -> **Add Domain**, once for each:

    api.stanpumpr.io
    api.gasenginer.io
    api.tdmenginer.io

For each, Connect Cloud shows two DNS records to create: the CNAME for the
name itself and an `_acme-challenge` CNAME for the certificate.  Copy both
exactly as shown; the targets below are what `test.stanpumpr.io` was given
and may differ.

## 3. Cloudflare: the records

In each zone (`stanpumpr.io`, `gasenginer.io`, `tdmenginer.io`) -> DNS ->
Records -> Add record, twice:

| Type | Name | Target | Proxy status |
|---|---|---|---|
| CNAME | `api` | `edge.connect.posit.cloud` (or as Connect Cloud shows) | **DNS only** |
| CNAME | `_acme-challenge.api` | the value Connect Cloud shows for this domain | **DNS only** |

**DNS only (grey cloud), never Proxied.**  Proxied, Cloudflare answers with
its own addresses and Posit can never issue the certificate.

Change nothing else in any zone.  In particular leave the apex and `www`
records of `stanpumpr.io` alone: they are production.

### For the Claude in Chrome panel

> In the Cloudflare dashboard, for each of the zones stanpumpr.io,
> gasenginer.io and tdmenginer.io, open DNS -> Records and add two CNAME
> records: name `api` with target `edge.connect.posit.cloud`, and name
> `_acme-challenge.api` with the target I will paste for that zone.  Set
> both to "DNS only" (proxy off, grey cloud), TTL Auto.  Do not edit or
> delete any existing record.  Show me each record before saving it.

## 4. Connect Cloud: assign and verify

When each domain shows *Verified*, assign it to the API content item and
republish.  Then, from a browser or `curl`:

    https://api.stanpumpr.io/health
    https://api.gasenginer.io/gas/v1/health
    https://api.tdmenginer.io/tdm/v1/health

each returns `"status":"ok"` with the build.

## 5. Afterwards, in the repository

- Remove "These addresses are being set up" from `inst/app-help/apis.md` and
  from *Base URL* in `inst/apidocs/api.md`.
- Decide whether the three APIs without an OpenAPI document get one (the
  rule of 2026-11-02 deferred it until a host could serve an API).
- **This service is not for a pump controller.**  `docs/tci-api.md` 7.1
  asks for mutual TLS or a bearer token at the ingress, no rate limiting and
  several workers for the controller path; this item has no authentication
  and one worker, which a gas request may hold for 40 seconds, during which
  a controller's request waits and its cycle is missed.  `/tci/v1` here is
  for development and for FauxTCI-style demonstrations.  A controller needs
  a deployment of its own (`run_tci_api()`).  `/tci/v1` stays on the
  public router, without authentication (Steven L. Shafer, 2026-12-25:
  "Keep TCI in", asked after Devin's and CodeRabbit's reviews of PR 1421):
  it holds no state and controls no pump, so what an unauthenticated caller
  can do is use the worker, as with every other route here.
- The 1 MB body limit outside `/tci/` is applied after the HTTP server has
  read the body, which it does up to 8 MB (the TCI limit, one number for
  the process): it bounds the work, not the buffering.  A limit before the
  body is read needs a proxy in front.
- The service has no rate limit and one worker answers one request at a
  time; a gas request may take 40 seconds.  If the public address is
  abused, the remedy is a Cloudflare rule in front of it, which needs the
  records Proxied and therefore a different certificate arrangement.
