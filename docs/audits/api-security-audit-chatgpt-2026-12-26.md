# The security audit of the public APIs: ChatGPT, 2026-12-26

The first security audit of the service at `api.stanpumpr.io`, by ChatGPT, of
the build `19989e44eb05a87ff2a2276e76c21bcbbedaae4a`, from
`api-security-audit-prompt.md` as it stood before this pull request's
corrections to it. About 126 requests over ten minutes, with the source
bundle. Every finding was reproduced before anything was changed.

The auditor confirmed the build on all five `/health` paths and on the two
other host names. It demonstrated no code execution, file read, outbound
request or way out of the container.

## Found and fixed

**F1, medium: one 341-byte gas request held a worker 65 seconds.** Reproduced:
the same request took 23 s here with no parameter, 40 s with `V_alveolar` at
1e-100 L and 76 s at 1e-300. The gas API's budget counts the engine's steps,
and the cost of a step is not constant: the matrix exponential squares once
for each doubling of the largest rate, and a rate is a flow over a volume, so
a volume of 1e-100 L cost about 330 squarings a step where the model's own
costs about ten. Three changes:

- **A model parameter is taken within 100 times the model's own value for the
  patient, either way** (`GAS_PARAMETER_FACTOR_MAX`, `gasParameterRange()` in
  `R/gasEngineApi.R`), for the volumes, the cardiac output, the oxygen
  consumption and every coefficient, in `simulateGases(parameters =)` itself
  and so in the API. The factor is Claude's choice and a decision for Shafer.
- **A request's work is stopped at the service's time limit**
  (`apiTimeLimited()`, `STANPUMPR_API_MAX_SECONDS`, 55 in the container; none
  elsewhere unless set), answered 422 with how to ask for less. This is the
  bound behind every other bound: it holds whatever the work is, on the
  Simulation, gas and TDM POST routes. R clears its time limit as it raises
  it, so the two places that catch one run's error pass this one on
  (`isTimeLimitError()`), and an answer that arrives late all the same is not
  sent. The TCI API is not under it: its error codes are a closed list.
- **`settings.cardiacOutput` is taken from 0.01 to 100 L/min.** Found beside
  F1: 1e200 L/min reached the engine and came back as R's own "missing value
  where TRUE/FALSE needed".

**Hardening 3: `format` or `layout` given twice in the query string is
refused** (400), where the first was taken without a word (`apiQueryOnce()`).

## Not changed, for Shafer

- **A rate limit.** The auditor recommends a modest per-client budget on the
  computational POST routes: four slow requests at once still occupy all four
  instances, now for at most 55 seconds each. That is a setting of the host
  (Cloud Armor, or an API gateway in front of Cloud Run), not of this package.
- **JSON depth and structure limits before the body is parsed, and the 1 MB
  check on the bytes as buffered** (hardening 2). The auditor did not
  demonstrate a cost from either; the time limit now bounds both.
- **The container**: the base image is a tag and the dependencies are the
  current CRAN binaries, so a rebuild of one commit can differ; the checkout
  is copied in one layer and removed in a later one; the deploy names no
  runtime service account, so the service runs as the project's default
  compute account. The two commands the report gives show that account and
  its roles. A dedicated account with no roles is the usual hardening.
- **Response headers on the guide at `/`**: no `X-Content-Type-Options`,
  content security policy, frame policy or referrer policy. The page is
  static, with no script and nothing from the request in it; the auditor
  found nothing to exploit.
- An undecodable query string under `/tci/v1` is still a 500 `INTERNAL`.

## Tried, and stopped by the service

R function names as drug, parameter and path names; R-serialized bodies on
every POST route; path traversal in every encoding on the card and drug
routes; a backtracking pattern as a digest search; formula, markup and CR/LF
in CSV, xlsx, XML and headers; duplicate keys hidden by escapes and case;
`1e999`, `NaN`, a lone surrogate, UTF-16; a body over 1 MB; a 20,000-event TCI
history (200 in 11 s); every HTTP method on every prefix; lying content types;
`X-Forwarded-Host`. The auditor's table is in its report.

## Tests

`tests/testthat/test-api-engines.R`, the block *ChatGPT's security audit of
2026-12-26*.
