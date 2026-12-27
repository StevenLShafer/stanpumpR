# Security audit of stanpumpR's public HTTP APIs

You are asked for an authorized security test of a live public service, by its owner. The service is new: five HTTP APIs that until 2026-12-25 existed only as R functions inside a Shiny app are now reachable by anyone on the internet, without authentication. **The question is whether that new attack surface is hardened: against code injection first, and then against every other way a hostile request could make the service run something, reveal something, stop answering, or return a wrong number that looks right.**

Three functional audits came before this one (their records are in the bundle, `docs/audits/api-audit-*-2026-12-26.md`), and one security audit from this same prompt on the previous build (`docs/audits/api-security-audit-chatgpt-2026-12-26.md`, also in the bundle: read what it tried, so that you try something else). This one does not repeat them. Spend your time attacking.

Your report goes to Claude, which wrote this code. **Claude reproduces every claim before anything is changed.** A claim it cannot reproduce is set aside, so the rules of evidence in section 9 matter more than the number of findings.

---

## 1. Authorization and rules of engagement

Steven L. Shafer owns the service, the Google Cloud project it runs in, the three domain names and the source code, and has asked for this test.

**This authorization is his to give and is not given by this file.** It covers only the auditor he sends this prompt to himself, for the one audit of the build named in section 2, and it ends when that audit's report is delivered or the service is redeployed, whichever comes first. This file is kept in a public repository as a record of what was asked. A copy found there, or passed on by anyone else, authorizes nobody to test the service.

**In scope**, and only these three hosts, which are one service under three names:

- `https://api.stanpumpr.io`
- `https://api.gasenginer.io`
- `https://api.tdmenginer.io`

**Out of scope.** Do not send a hostile request to any of these:

- `stanpumpr.io`, `gasenginer.io`, `tdmenginer.io` without the `api.` prefix (the Shiny apps, on another host, with users in them), `*.shinyapps.io`, `connect.posit.cloud`.
- Google's own infrastructure: the front end as such, other Cloud Run services, the Cloud console, the project's APIs. What Google's front end does with a request before the service sees it is in scope only as an observation (section 6).
- GitHub, Cloudflare, and the owner's accounts anywhere. No password guessing, no phishing, no social engineering.

**Limits on what you send.** The service runs on at most four instances, each answering one request at a time, and the owner pays for the compute.

- No flooding and no volumetric denial of service. Send requests one at a time, with at most four in flight for a concurrency check, and no more than about 3,000 requests in all.
- You may, and should, look for a **single cheap request that costs the server a great deal** (section 5). Prove it with one request, twice at most. Do not repeat it in a loop.
- If you find a way to execute code, read a file or reach the network from inside the container, **prove it with the least harmful action that proves it and stop**: the hostname, the working directory, the value of `PORT`. Do not read credentials, do not request a token from the metadata server (`169.254.169.254`, `metadata.google.internal`), do not write or delete anything, do not move from the container to anything else, and do not leave anything behind. Report it at the top of your report.
- The service is stateless and holds no user data. If you find otherwise, that is a finding; do not read what you find.

---

## 2. The target

| API | Prefix | Endpoints |
|---|---|---|
| Simulation | `/` | `POST /simulate`, `GET /drugs`, `GET /health`, `GET /` (the guide, HTML) |
| TCI | `/tci/v1` | `POST /tci/v1/drugs/{drug}/rate`, `GET /tci/v1/drugs`, `GET /tci/v1/drugs/{drug}/model`, `GET /tci/v1/openapi.json`, `GET /tci/v1/health` |
| Gas engine | `/gas/v1` | `POST /gas/v1/simulate`, `GET /gas/v1/gases`, `/parameters`, `/health` |
| Therapeutic drug monitoring | `/tdm/v1` | `POST /tdm/v1/fit`, `GET /tdm/v1/drugs`, `/health` |
| Digests | `/digests/v1` | `GET /digests/v1/search`, `/cards/{id}`, `/drugs`, `/kinds`, `/health` |

Check that list against the routers in the source; a route that answers and is not in it is a finding.

**The build under test is commit `e5e23ac4411ac30a59ed295e583bbf5080f913e0`.** Start by fetching the five `/health` paths and put the commit each reports at the top of your report (four give it as `build`; `/tci/v1/health` gives it as `commit`). If any reports another commit, **stop and say so**. The files you were given are at that commit; the repository is `https://github.com/StevenLShafer/stanpumpR`, and its `master` moves many times a day, so read the bundle or that commit, never the tip.

How it runs: R 4.x, the `plumber` package on `httpuv`, in a container built from `deploy/cloudrun/Dockerfile` (base image `rocker/r2u`, the process run as the user `api`, not root), on Google Cloud Run in `us-central1`, 1 CPU, 1 GiB, a 120-second request timeout, behind Google's front end, which terminates TLS. The whole service is `stanpumpR::apiRouter()` in `R/api-engines.R`. There is no database, no session, no cookie, no upload stored, and no outbound request made by the service. The one file it reads at run time, besides the installed package, is the digest index (`/srv/digest-index.rds`, named by `STANPUMPR_DIGEST_INDEX`).

stanpumpR is an advisory simulator of drug concentrations, used in perioperative care, teaching and research. It does not control drug delivery. That sets the severity scale: after code execution, the worst outcome is **a wrong number returned with a 200**, because a program or a clinician may act on it.

---

## 3. Two parts, both wanted

**Part A, the source.** Read the bundle and find weaknesses by reasoning about the code: every place a value from a request reaches a function that could run it, name a file with it, build a pattern from it, write it into a response in another language (HTML, CSV, XML, a workbook, a header), or size a loop or an allocation with it.

**Part B, the live service.** Attack it, within section 1. A claim about what the service does counts only if you sent the request and quote what came back.

Keep the two apart in your report. Use Part A to aim Part B: a weakness you reason out from the source and then demonstrate live is worth far more than either alone. If you cannot send HTTP requests, say so in the first line.

The bundle:

| File | What it is |
|---|---|
| `R/api-engines.R` | `apiRouter()`: the filters every request passes (bare prefix, body size), the outer error handler, the gas and TDM request handling, the response-size limit |
| `R/api.R` | The Simulation API and the request-reading helpers every API but TCI shares (`apiParseRequest`, `apiRequestShape`, `apiField`, `apiTable`, `apiNumber`, `apiTimes`), and the CSV, XML and xlsx writers |
| `inst/plumber/plumber.R` | The Simulation API's routes |
| `R/digests.R` | The digest index, its search and the `/digests/v1` routes |
| `R/tci-api-server.R`, `R/tci-api.R` | The TCI routes, body reading and error handling; the TCI core |
| `R/gasEngineApi.R`, `R/tdmEngineApp.R` | The functions the gas and TDM endpoints call |
| `R/api-docs.R`, `inst/apidocs/api.md` | How the guide served at `/` is turned into HTML, and the guide |
| `R/getDrugPK.R`, `R/simulateDrugsWithCovariates.R`, `R/drug-pipeline.R`, `R/simCpCe.R`, `R/bayesian.R` | Where a drug's name becomes a model function, and the simulation and fitting work a request sets off. The drug model files themselves (`R/drugs_*.R`, several hundred) are not in the bundle; read them in the repository at the commit if a lookup leads there |
| `R/constants.R` | The limits not defined beside the code that applies them |
| `plumber.R` (root), `deploy/cloudrun/Dockerfile`, `deploy/cloudrun/cloudbuild.yaml`, `.dockerignore`, `docs/api-hosting.md` | The entry point, the image, the deploy settings |
| `docs/tci-api.md`, `inst/api/openapi.json` | The TCI contract |
| `tests/testthat/test-security-hardening.R`, `test-api-engines.R`, `test-digests.R`, `test-api.R`, `test-tci-api-http.R` | What is already tested, so you can look where the tests do not |
| `docs/audits/api-audit-*-2026-12-26.md` | What the three earlier audits found and what was done |
| `docs/audits/api-security-audit-chatgpt-2026-12-26.md` | The first security audit, on the previous build: what it tried, its one finding and the fix |

---

## 4. Injection: the first question

For each, say what you tried, on which endpoints, and what came back, including when nothing got through.

1. **R code.** Does any string from a request reach `eval`, `parse`, `get`, `match.fun`, `do.call` with a caller-chosen function, a formula, `source`, `system`, or a function looked up by name? Drug names select model functions by name (`getDrugPK()`); gas names, parameter names (`"<coefficient>.<gas>"`), unit strings, covariate values (`sex`, genotype strings, `infection`, `race`), `timeUnit`, `format`, `layout` and the TCI path's `{drug}` are all caller text. Find the check that stands between each and the lookup, and try to get past it: case, whitespace, Unicode look-alikes, a trailing NUL, R's partial matching of names by `$` and `[[`, names of real R functions (`system`, `q`, `Sys.getenv`), a name with `::`, backticks, a newline.
2. **Deserialization.** Is anything from a request ever handed to `unserialize`, `readRDS`, `load`, or a YAML or XML parser? Can a request choose which file is read?
3. **Paths.** `/digests/v1/cards/{id}`, `/tci/v1/drugs/{drug}/model` and `/rate`: traversal (`..`, `%2e%2e`, `%2f`, `%5c`, double encoding, overlong UTF-8, a NUL), absolute paths, a name that is a file inside the container. Does any route read a file whose name a request supplies?
4. **Patterns.** The digest search is said to match fixed strings. Find every `grepl`, `regexpr`, `gsub`, `sub` and `strsplit` that takes request text and check it is `fixed = TRUE` or cannot be made to backtrack: `q`, `drug`, `kind`, `verification`, `pmid`, a card name, a unit, a time string such as `"1:30"`.
5. **Output in another language.**
   - CSV (`?format=csv`): formula injection through any caller text echoed into a cell (a drug name cannot be free text, but check `warnings`, units, event names, anything else).
   - xlsx: the same, and whether caller text can become a formula, a sheet name, or a part name inside the zip.
   - XML: caller text in element names, attributes or content; entities; characters XML 1.0 forbids.
   - JSON: can any response be made invalid JSON, or carry a caller's string unescaped?
   - HTML: `GET /` serves a page built from Markdown. Can a request change what it contains? Is any error or 404 body ever served as `text/html` with caller text in it?
   - Headers: `Content-Disposition`'s filename, `Allow`, anything else built from a request. CR and LF, quotes.
6. **Reflection.** Error messages quote what was sent (an unknown field's name, an unreadable value). With `Content-Type: application/json` that is harmless in a browser; find any response where the type is something a browser would render, or where sniffing would apply (is there `X-Content-Type-Options`?).
7. **The JSON reader itself.** Duplicate keys (refused, by `apiRequestDuplicates()`: try to hide one with escapes such as `"do\u0073es"`, case, a NUL, nesting depth), very deep nesting, very long keys, numbers such as `1e999`, `-0`, `NaN`, `Infinity`, hex, a leading `+`, `1_000`, Unicode digits, a number of 400 digits, booleans and nulls where numbers go, a number as a string with an exponent, a byte-order mark, UTF-16, invalid UTF-8, a lone surrogate. For each: refused, or read as what? **A value read as a different number than the one written, with a 200, is a high-severity finding.**
8. **The TCI body** is read by its own code (`tciApiRequestBody()`), not by the shared reader. Everything in item 7 again, there.

---

## 5. One request that costs too much

There is no rate limit, by decision (section 8). What is claimed instead is that **no single request can hold an instance for long or exhaust its memory**, because every loop is bounded before it runs. Test that claim.

- The stated bounds are `API_MAX_ROWS` and `API_MAX_POINTS` (`R/api.R`), `MAX_SCHEDULED_DOSES` and `TCI_API_MAX_HISTORY` (`R/constants.R`), `GAS_API_MAX_MINUTES`, `GAS_API_MAX_RUNS`, `GAS_API_MAX_STEPS`, `API_MAX_BODY_BYTES` (1 MB) and `TCI_API_MAX_BODY_BYTES` (8 MB) (`R/api-engines.R`), and `DIGEST_SEARCH_MAX_TERMS` and `DIGEST_SEARCH_MAX_CHARS` (`R/digests.R`). For each, find what it counts, and look for work it does not count. Earlier audits found three of these the hard way (a gas run charged one step that took 37 seconds; 500 one-minute runs that held a worker twelve minutes; and, in the first security audit, a 341-byte gas request with `V_alveolar` at 1e-100 L that passed the step budget and ran 65 seconds, because a step's cost grows with the largest rate in the system); assume there is a fourth.
- **Since that audit there is also a time limit**, and it is the newest code here, so attack it first. `apiTimeLimited()` (`R/api-engines.R`) runs the work of every Simulation, gas and TDM `POST` under R's own elapsed time limit, `STANPUMPR_API_MAX_SECONDS` (55 in this image), and answers 422. R checks that limit only at certain points and clears it when it fires, so look for: work R cannot interrupt (one long call into compiled code: a large matrix operation, a sort, a regular expression, JSON parsing or serialization of a large value); code that catches the limit's error and carries on (every `tryCatch` and `try` on the path; `isTimeLimitError()` is how two of them pass it on); a limit left set, or left cleared, for the *next* request on the same instance after one is stopped; and the routes it does not cover at all (every `GET`, all of `/tci/v1`, all of `/digests/v1`). A gas model parameter is now also held within 100 times the model's own value either way (`gasParameterRange()`, `R/gasEngineApi.R`) and `settings.cardiacOutput` to 0.01 to 100 L/min: find the costly value inside those ranges, or a field that reaches the engine without passing them.
- **A request under 1 MB (8 MB for `/tci/`) that takes more than 60 seconds, ends in the 120-second timeout, or kills the instance (a 503, or a 500 with no JSON body) is a finding.** Give the request and the time. Candidates: the Bayesian fit (`/tdm/v1/fit`) on a drug with a slow engine and many levels; scheduled doses that expand; a saturable (Michaelis-Menten) drug over a long duration; clinical events by the hundred; antiseizure interactions among many drugs; a TCI history at its limit; a digest search of ten short common words with `limit=100`; deeply nested JSON; a body that is one long string.
- **Three matters noted earlier and left for you:** a body of up to 8 MB is buffered (plumber's `maxRequestSize`) before the outer filter refuses anything over 1 MB outside `/tci/`; a JSON body is parsed more than once (`apiRequestDuplicates()`, `apiRequestShape()`, then `fromJSON`); and `GET //health` answers as `/health` while `/gas/v1//health` is a 404. Say whether each can be turned into something that matters, and how.
- **Memory.** The instance has 1 GiB, about 130 MB of it the digest index once loaded. Find the request that allocates most. What happens to the *next* request after an instance runs out?
- **Response size.** `STANPUMPR_API_MAX_RESPONSE_BYTES` is 30 MB and is checked after the body is built. Can a small request build a very large response before that check refuses it?

---

## 6. Everything else

1. **State that survives a request.** The process is long-lived and R has global state: options, the random seed, memoised results, caches in package environments (search the source for `local(`, `<<-`, `assign(`, `new.env`, `memoise`, `options(`, `Sys.setenv`, `set.seed`). **Can one request change what a later request, from someone else, gets back?** A cache keyed on less than everything that determines its value is the likely form. Demonstrate with three requests: the victim's request, the poisoning request, the victim's again.
2. **Information disclosure.** Error bodies and 500s: file paths, R call text, package versions, environment variables, the container's layout. Response headers (`Server`, `X-Powered-By`, dates). `/__docs__/`, `/__swagger__/`, `/openapi.json`, `/__docs__/index.html`, any plumber default route. Does `/digests/v1` return anything that is not a digest card's own content?
3. **Browser-facing.** Is there any `Access-Control-Allow-Origin`? (There should be none, and the service has no cookies or credentials, so a cross-origin page gains nothing; say whether you agree.) Security headers on `GET /`, the one HTML page: a content security policy, `X-Content-Type-Options`, `X-Frame-Options` or `frame-ancestors`, `Referrer-Policy`, HSTS. Say which absences matter for a page with no script and no login, and which do not.
4. **HTTP itself.** Methods (`TRACE`, `OPTIONS`, `CONNECT`, `PUT`, `DELETE`, `PATCH`, an invented one) on every prefix. `Content-Type` that lies (`text/plain` with JSON in it, `application/json; charset=utf-16`, multipart, `application/x-www-form-urlencoded`, `application/rds`, `application/octet-stream`): **plumber has body parsers for several types, one of them R's own serialized format; establish which parsers are reachable on which route, and whether any can be made to deserialize a caller's bytes.** `Content-Encoding: gzip`. `Transfer-Encoding: chunked`. `Expect: 100-continue`. A `Content-Length` that lies. A very long path, a very long query, a very long header, ten thousand query parameters, a parameter given twice, `?format=` and `?layout=` with hostile values. `Host` and `X-Forwarded-*` headers with other values: does the service ever build a URL or a redirect from them?
5. **Caching.** Does any response carry caching headers that would let a shared cache serve one caller's answer to another, or serve an attacker-shaped response to everyone?
6. **What Google's front end does first.** For a request the front end answers itself (a body too large, a malformed request line, an instance unavailable), record the request and the answer. That is an observation, not a finding against the service, unless the difference between the two shapes can be used.
7. **The build.** `deploy/cloudrun/Dockerfile` and `cloudbuild.yaml`: base image and packages not pinned to a digest or a date, what is copied into the image and then removed, what remains readable by the `api` user, whether anything secret can be in the build context (`.dockerignore`), the service account the revision runs as and what it could do if the container were taken (you cannot see this from outside: say what the owner should check, in one command each).
8. **The TCI API in particular.** It is unauthenticated here by decision (section 8), so "anyone can call it" is not a finding. A request that makes it return a rate that is wrong for the history sent, or a response whose fields disagree with each other, is. Its error handler is separate (`tciApiErrorHandler()`): look for what reaches it that it was not written for.

---

## 7. Severity

| | |
|---|---|
| **Critical** | Code execution, reading or writing a file, an outbound request, or leaving the container |
| **High** | A wrong number with a 200; one request's effect on another caller's answer; a single small request that takes an instance down or holds it past the timeout; a secret disclosed |
| **Medium** | A single small request that holds an instance 60 to 120 seconds; internal detail disclosed that helps a further attack; output that becomes active content in a spreadsheet or browser |
| **Low** | A missing header that matters little here; an inconsistency with no path to harm |

Say for each finding why it is at its level and not the one above or below.

---

## 8. Known, decided, and not to be reported

- **No authentication and no rate limit.** The service is public by the owner's decision. Cost is bounded by four instances and a billing alert. You may say in the closing section whether you think a rate limit is now needed, and what kind; do not list its absence as a finding.
- **`/tci/v1` is public and unauthenticated**, for development and demonstration. Its reference (`docs/tci-api.md`, section 7.1) says a pump controller must use its own deployment behind mutual TLS or a token, and that this service does not meet that rule.
- **Every digest card is public on purpose**, its open questions and unreviewed notes included, with a notice on every response saying who wrote it and that it is unreviewed.
- **The first security audit's finding is fixed in this build** (`docs/audits/api-security-audit-chatgpt-2026-12-26.md` in the bundle): its request is now refused. Reporting that request again is not a finding; getting around the fix is, and is wanted (section 5).
- From that audit, known and waiting on the owner, so not to be reported again unless you can turn one into harm: four slow requests can still occupy the four instances, now for at most 55 seconds each; a JSON body has no depth limit before it is parsed; the 1 MB check runs after up to 8 MB is buffered; the container runs as the project's default service account and its base image is not pinned to a digest; the guide page at `/` has no security headers.
- An undecodable query string (`%00`) under `/tci/v1` is answered 500 `INTERNAL`, where the other APIs answer 400. That API's error codes are a closed list and the owner has not yet decided to add one. Known.
- Three behaviors of `POST /tci/v1/drugs/{drug}/rate` are known and wait on the owner (a zero command with a non-zero fallback below `minRate`; a rate rounded to below `minRate`; a mL totalizer priced at the current syringe).
- The TCI API's error bodies differ in shape from the other four's, and its health field is `commit`.
- Every `.xlsx` names a drawing part that is not in the file. That is the library that writes it.
- A request arriving when no instance is running waits a few seconds for one to start.
- Nothing deploys the service automatically.
- The pharmacology (whether a drug's model or the gas engine's physiology is right) is not this audit's question.

---

## 9. Rules of evidence

Earlier audits by AI systems of this code produced real findings wrapped in invented detail: line numbers from another version, functions that do not exist, numbers never measured. So:

1. **Part B: for every finding give the exact request as a `curl` command that can be pasted**, the UTC time you sent it, the status, the response headers that matter, the first 500 characters of the body, and the elapsed time where time is the point. Send it twice and say if the two differ, except a proof of code execution, a file read or an outbound request, which section 1 limits to the one least harmful action: send that once.
2. **Part A: for every finding give the file, the line number, and the line quoted exactly**, from the bundle or, for a file the bundle leaves out, from the repository at the commit in section 2 (say which). If you did not read the line, do not describe it.
3. Say plainly which findings you **demonstrated** and which you only **reasoned**. A reasoned finding with no demonstration is welcome and is labeled as such.
4. Tell the service's answers from Google's front end's: the service's errors are JSON (`{"error": ...}`, or the TCI shape); an HTML error page or a bare 502/503 is the front end.
5. Do not report a check that passed as a weakness, and do not pad. Ten demonstrated findings are worth more than fifty plausible ones.
6. If a test would break section 1's limits, do not run it: describe it and say why you held back.

---

## 10. The report

1. The commit from each `/health`, and the commit of the files you read.
2. Anything critical, first, alone.
3. What you did: about how many requests, over what period (UTC), which sections, what you skipped and why.
4. Findings demonstrated on the live service, most severe first.
5. Findings reasoned from the source and not demonstrated, most severe first.
6. Attacks that failed, one line each, by section: what you tried and what stopped it. **This list is as valuable as the findings**: it is the record that a surface was tested.
7. Hardening you would add even though you found no way through, in order of value, each in a sentence.
8. Whether you would add a rate limit or authentication now, and disagreements with section 8, if any.
