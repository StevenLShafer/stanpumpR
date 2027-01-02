# Publishing the APIs on Google Cloud Run

Written 2026-12-25.  Steven L. Shafer chose the addresses
`api.stanpumpR.io`, `api.GasEngineR.io` and `api.TDMEngineR.io` that day, and
Cloud Run as the host ("Go with Cloud Run") once the first plan failed.

**Posit Connect Cloud cannot host this.**  The router was written for it, on
the assumption that it publishes a plumber API from a root `plumber.R`.  It
does not: its publish form offers Quarto, Shiny, R Markdown, Streamlit,
Jupyter, Dash, Bokeh and static documents, and its user guide says "Shiny
for R is the only R application type on Connect Cloud".  Found at the
publish form, after the router had merged (PR 1421).  Do not try the Shiny
tile with `plumber.R`.

One router serves every API (`stanpumpR::apiRouter()`), so each of the three
addresses answers every path.  The service is a container:

- `deploy/cloudrun/Dockerfile` installs the package on `rocker/r2u` (CRAN
  packages as Ubuntu binaries, so nothing is compiled; the current CRAN
  versions, not `renv.lock`'s) and runs `stanpumpR::run_apis()` on `$PORT`
  as a user that is not root.
- `deploy/cloudrun/cloudbuild.yaml` builds it, records the commit so that
  every `/health` reports it, and deploys it.

**What was tested, in a cloud session on 2026-12-25**: the image builds in
about a minute, starts in 3 seconds, uses about 150 MB, and answers
`/health` on all five prefixes with the commit, and `POST /simulate`,
`/gas/v1/simulate` and `/tdm/v1/fit`.  **Not tested**: anything on Google
Cloud itself.  The `gcloud` commands and the domain steps below are written
from Google's documentation and from memory of it, not run; where the
console shows something different, the console is right.

## 1. Google Cloud: one-time setup

In the Google Cloud console, create or choose a project with billing on,
then open **Cloud Shell** (the `>_` button; it has `gcloud`, `git` and
`docker`).  There:

    gcloud config set project YOUR_PROJECT_ID
    gcloud services enable run.googleapis.com cloudbuild.googleapis.com artifactregistry.googleapis.com
    gcloud artifacts repositories create stanpumpr --repository-format=docker --location=us-central1

The deploy runs the service as an account of its own with no roles
(`_RUNTIME_ACCOUNT` in `cloudbuild.yaml`, section 4a), which has to exist
before the first build, and the account that builds has to be allowed to
deploy as it. In a new project that is the default compute account:

    gcloud iam service-accounts create stanpumpr-api-run --display-name "stanpumpR API runtime (no roles)"
    N=$(gcloud projects describe YOUR_PROJECT_ID --format='value(projectNumber)')
    gcloud iam service-accounts add-iam-policy-binding stanpumpr-api-run@YOUR_PROJECT_ID.iam.gserviceaccount.com --member "serviceAccount:$N-compute@developer.gserviceaccount.com" --role roles/iam.serviceAccountUser

(Not needed in the project in service, where
`deploy/cloudrun/use-runtime-account.sh` did both on 2026-12-27. These three
lines were not run; they are that script's own two commands.)

`us-central1` is assumed throughout (`_REGION` in `cloudbuild.yaml`).
Custom domain mappings exist only in some regions; check that the region is
on the list in *Map custom domains* before choosing another.

## 2. Build and deploy

    git clone https://github.com/StevenLShafer/stanpumpR
    cd stanpumpR
    gcloud builds submit --config deploy/cloudrun/cloudbuild.yaml --substitutions=_COMMIT=$(git rev-parse HEAD)

The first deploy, on 2026-12-25 in a new project with no organization,
needed no role granted by hand: the build, the push and the deploy all ran
on the project's default build service account. If a step is refused for
permissions in another project, the error names the role that account
lacks; grant it on the project's IAM page and run the last line again.

**Make it public, once.** The deploy asks for `--allow-unauthenticated`, but
the build's account may not set a service's access policy, so the service
is created private and every request answers `403 Forbidden` from Google's
front end, before it reaches R. The project's owner sets it, and later
deploys keep it:

    gcloud run services add-iam-policy-binding stanpumpr-api --region us-central1 --member=allUsers --role=roles/run.invoker

**What proves it worked**: `gcloud run services describe stanpumpr-api
--region us-central1 --format 'value(status.url)'` prints the service's
`run.app` address, and there all of these return `"status":"ok"` with
the commit just built:

    /health    /tci/v1/health    /gas/v1/health    /tdm/v1/health

A 200 alone proves nothing; read the body.

The settings the deploy applies, and why:

| Setting | Value | Why |
|---|---|---|
| `--allow-unauthenticated` | | a program calling an API cannot sign in to Google |
| `--concurrency` | 1 | R answers one request at a time; a second caller gets an instance of its own instead of waiting behind a 40-second gas request |
| `--max-instances` | 4 | bounds the cost, and what a flood of requests can spend |
| `--cpu`, `--memory` | 1, 1 GiB | measured use is about 150 MB |
| `--timeout` | 120 s | the longest request the bounds allow is about 40 s |

Cloud Run delivers at most 32 MiB of a response that is not streamed, and
plumber does not stream, so the image sets
`STANPUMPR_API_MAX_RESPONSE_BYTES=30000000`: a larger response is a 413 that
says how to ask for less (`apiResponseTooLarge()`; Devin's review of PR
1428).  A service run elsewhere has no such limit unless it sets the variable.

R answers one request at a time, so the image also sets
`STANPUMPR_API_MAX_SECONDS=55`: a request whose work runs longer is stopped
and answered 422 (`apiTimeLimited()`; ChatGPT's security audit of 2026-12-26,
whose 341-byte gas request ran 65 seconds).  It is the bound behind the
bounds each API checks before it starts work, and the TCI API is not under
it.  A service run elsewhere has no such limit unless it sets the variable.

With no minimum instances the service costs nothing while idle, and the
first request after an idle stretch waits a few seconds for an instance.

## 3. The three addresses

Google must know the domains are yours before it maps them.  In Cloud Shell:

    gcloud domains verify stanpumpr.io

which opens Search Console and gives a TXT record to add in Cloudflare for
that zone.  The same for `gasenginer.io` and `tdmenginer.io`.  Then:

    gcloud beta run domain-mappings create --service stanpumpr-api --region us-central1 --domain api.stanpumpr.io
    gcloud beta run domain-mappings create --service stanpumpr-api --region us-central1 --domain api.gasenginer.io
    gcloud beta run domain-mappings create --service stanpumpr-api --region us-central1 --domain api.tdmenginer.io

Each prints the DNS record to create, for a subdomain a CNAME to
`ghs.googlehosted.com.`  (The console does the same under Cloud Run ->
Domain mappings -> Add mapping.)

In Cloudflare, in each zone -> DNS -> Records -> Add record:

| Type | Name | Target | Proxy status |
|---|---|---|---|
| CNAME | `api` | `ghs.googlehosted.com` (or as the mapping printed) | **DNS only** |

**DNS only (grey cloud), never Proxied**: proxied, Google cannot issue the
certificate.  Change nothing else in any zone, above all the apex and `www`
records of `stanpumpr.io`, which are production.  The certificate takes from
a few minutes to an hour after the record exists.

### For the Claude in Chrome panel

> In the Cloudflare dashboard, for each of the zones stanpumpr.io,
> gasenginer.io and tdmenginer.io, open DNS -> Records and add one CNAME
> record: name `api`, target `ghs.googlehosted.com`, "DNS only" (proxy off,
> grey cloud), TTL Auto.  Do not edit or delete any existing record.  Show
> me each record before saving it.

Then each of these returns `"status":"ok"` with the build:

    https://api.stanpumpr.io/health
    https://api.gasenginer.io/gas/v1/health
    https://api.tdmenginer.io/tdm/v1/health

## 4. Updating it

Nothing deploys by itself.  To publish the current master, repeat step 2
(`git pull` first).  A new revision takes the traffic once it is healthy and
requests in flight finish on the old one, so, unlike a Shiny deploy, nobody
is cut off, and the hour does not matter.

A Cloud Build trigger on the repository can run the same `cloudbuild.yaml`
(it fills in `COMMIT_SHA` itself).  On every push to master that is about
twenty builds a day; a manual trigger or a nightly one through Cloud
Scheduler is enough.  Not set up; Shafer's to choose.

The image also holds the digest cards' full index (`/digests/v1`,
`R/digests.R`), built from `papers/digests` as the image is built, so a new
deploy is also what brings the service's cards up to date.

## 4a. The project's own settings

No auditor can see the project from outside, so its settings are reviewed
from Cloud Shell. Two scripts, each one line to type there:

```
cd ~/stanpumpR && git pull && bash deploy/cloudrun/review-project.sh
```

reads who holds which role, what the service runs as, who may call it, the
service accounts and their keys, the enabled APIs, the image repository and
buckets, who ran the last builds and where the logs go, and writes it all
to `~/review.txt`. It changes nothing.

```
cd ~/stanpumpR && git pull && bash deploy/cloudrun/use-runtime-account.sh
```

moves the service from the project's default compute account to
`stanpumpr-api-run`, an account with no roles. It shows what it will do,
asks before doing it, makes one new revision, checks every `/health` and a
digest search, and prints the command that goes back. Not while an auditor
is working on the live service.

The review of 2026-12-27 (build `e5e23ac`) found the service and all five
builds running as the default compute account, which holds Editor on the
project: code that ran inside the container would hold it too. Only the
owner holds a role as a person, neither service account has a downloadable
key, and the service carries no environment variables of its own. The
switch above is the answer to the first. It was run on 2026-12-27, the
script's first run against Google Cloud: the service has run as
`stanpumpr-api-run` since revision `stanpumpr-api-00008-rxw`, with all
traffic on it and every check answering 200, and `cloudbuild.yaml` now
names that account (`_RUNTIME_ACCOUNT`), so a deploy keeps it. That also
means the script's command for going back lasts only until the next deploy:
to go back for good, take the `--service-account` line out of
`cloudbuild.yaml` as well. Left for
afterwards, none urgent: a build account of its own with only what a build
needs, the two `run.app` addresses that answer beside the three `api.`
hosts, about fifteen default APIs nothing here uses, the build bucket's
public-access prevention (not yet read: the first review asked for it under
field names `gcloud` does not use and its two columns came back empty, which
the script has since corrected), and a cleanup rule for old images (one per
deploy).

## 4b. The weekly update

A weekly update is enough for the API (Steven L. Shafer, 2026-12-27, to be
set up once the audits were done), and unlike the Shiny apps a deploy here
cuts nobody off. Two files do it:

- `deploy/cloudrun/schedule-weekly-build.sh`, run once from Cloud Shell,
  makes a Cloud Scheduler job, `stanpumpr-api-weekly`, for Sunday at 11:45 PM
  Pacific. It shows what it will do and asks first, and it builds and
  deploys nothing itself:

  ```
  cd ~/stanpumpR && git pull && bash deploy/cloudrun/schedule-weekly-build.sh
  ```

- `deploy/cloudrun/weekly-build.sh` is what the job runs each week, inside
  Cloud Build, on a fresh clone of master: if the service already answers
  `/health` with master's commit it stops; otherwise it runs
  `cloudbuild.yaml` for that commit, as a deploy by hand does, and then
  fails unless `/health` names that commit.

The job itself holds only "clone master and run that file", so what the
weekly update does is changed in the repository and never in the job. It
starts the build as the account the builds already run as. A deploy by hand
(section 4) works as before, and the weekly run then finds nothing to do.

**First run, 2027-01-02.** The job was set up and run once by hand
(`gcloud scheduler jobs run stanpumpr-api-weekly --location us-central1
--project stanpumpr-api`). A run that deploys shows as two builds: the
scheduler's own (no source, about 7 minutes, the wait for the other
included) and the build and deploy it starts (about 5 minutes). A run that
finds `/health` already naming master's commit shows as the scheduler's
build alone, short and successful, and that too is a run that worked. Both
builds of the first run succeeded, and `/health` then named master's
commit, `2505249d`. Until then both files had been run only against stand-ins for
`gcloud` and `curl`.

To see a run:

```
gcloud builds list --project stanpumpr-api --limit 5
```

A weekly build that fails sends nobody a message: it shows only in that
list, and in `/health` still naming an older commit.

That run was also the first deploy of PR 1472 (`0fe96dcf`), the service
having answered with build `1309a580`, a master commit of 2026-12-27 from
before it, until then. Read after it: `/robots.txt` 200 with allow-all,
the per-unit `maxRateByUnits` and `minResolutionShare` in the `limits` of
`GET /tci/v1/drugs`, and every `/health` path answering. It was the first
run on Google Cloud of `--service-account` in `cloudbuild.yaml`, which
deployed without a permission error.

## 5. Afterwards, in the repository

- Done 2026-12-25: all three addresses answered `/health` with the commit
  built, and "being set up" was removed from `inst/app-help/apis.md` and
  from *Base URL* in `inst/apidocs/api.md`. The first certificate attempt
  failed ("challenge data was not visible") because it ran before the new
  CNAME records had spread; the retry 15 minutes later succeeded with
  nothing changed.
- Decide whether the three APIs without an OpenAPI document get one (the
  rule of 2026-11-02 deferred it until a host could serve an API).
- **This service is not for a pump controller.**  `docs/tci-api.md` 7.1
  asks for mutual TLS or a bearer token at the ingress and no cold start on
  the controller path; this service has no authentication and starts
  instances on demand.  `/tci/v1` here is for development and for
  FauxTCI-style demonstrations.  A controller needs a deployment of its own
  (`run_tci_api()`).  `/tci/v1` stays on the public router, without
  authentication (Steven L. Shafer, 2026-12-25: "Keep TCI in", asked after
  Devin's and CodeRabbit's reviews of PR 1421): it holds no state and
  controls no pump, so what an unauthenticated caller can do is use an
  instance, as with every other route here.
- The 1 MB body limit outside `/tci/` is applied after the HTTP server has
  read the body, which it does up to 8 MB (the TCI limit, one number for
  the process): it bounds the work, not the buffering.
- The service has no rate limit.  `--max-instances` is what bounds the
  spend; a budget alert on the project is the backstop.
