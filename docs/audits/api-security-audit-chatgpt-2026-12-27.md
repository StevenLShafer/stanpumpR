# The second security audit of the public APIs: ChatGPT, 2026-12-27

The second run of `api-security-audit-prompt.md`, by ChatGPT, of the build
`e5e23ac4411ac30a59ed295e583bbf5080f913e0`, the one with the first run's fix
(`api-security-audit-chatgpt-2026-12-26.md`). 216 requests over ten minutes,
with the source bundle and without access to the repository. Every finding
was reproduced here before anything was changed.

The auditor confirmed the build on all five `/health` paths and on the two
other host names. It demonstrated no code execution, file read, outbound
request or way out of the container, and no effect of one request on
another's answer. The first run's request (`V_alveolar` at 1e-100) was
refused with a 422 in 0.24 s, and `cardiacOutput` at 1e200 with a 400.

## Found and fixed

**F1, high: a 31.5 KB gas request was answered a bare 503, twice (33 and 40
seconds).** 500 runs read at 2,000 times over a hundredth of a minute kept
every bound (runs, times, steps, minutes, the body's megabyte) and asked for
a million rows of answer. Not run whole here; measured at a tenth: 100,000
rows are 27 MB of JSON, about 275 bytes a row, so the request built some
275 MB of text beside the table itself in a 1 GiB instance, and the
response's own 30 MB limit is asked only once the body exists. Fixed:
`GAS_API_MAX_ROWS`, 50,000 rows (runs x times read), asked before anything
is run; the request is now refused in well under a second. Whether the 503
was the instance running out of memory is in Cloud Run's logs, which nobody
here has read.

**F2, high: a cell written as an array was read as a number.** `"Dose":
[true]` beside an ordinary dose in another row was a dose of 1 mg, `"Time":
[true]` a dose at 1 minute, and a level `"Concentration": [true]` was 1
mcg/mL and entered the fit, each with a 200. Reproduced on all three. The
check added after the first functional audit refused a `true` in a numeric
cell and did not look inside an array; with another row beside it the
column became a list, which was flattened. Fixed in `apiRequestShape()`, on
the request as it was sent: a cell of a table that is an array or an object
is refused, in every column, in both ways of writing a table.

**F3, high: an escaped NUL cut a string short.** `"propofol\u0000system"`
was read as propofol and simulated; under `/tci/v1`,
`"mg/min\u0000mcg/min"` was read as mg/min and `"male\u0000female"` as
male, and a rate came back with a 200 for a token that is not in the closed
list. Reproduced. The JSON reader ends a string at a NUL. Fixed: a body that
holds an escaped NUL is refused before it is parsed (`apiEscapedNul()`, in
`apiParseRequest()` and in the TCI API's body reader, where it is 400
`INVALID_JSON`, an existing code). A backslash followed by the text `u0000`
is not a NUL and is read. **This is a change under `/tci/v1`, whose contract
is Shafer's**: it refuses bodies that were answered, with a code the
contract already has; it is in because the alternative is a rate for a unit
nobody sent.

**F4, high by the prompt's rule: a `true` among `output.times` was a time.**
`[true, 0]` was read as 0 and 1 minute (0 and 60 with `timeUnit` hours).
Reproduced; an array inside the array was flattened too. Fixed in the same
check: each element is a number or a string.

**F7, low: `?q=%FF` under `/digests/v1` was a 500.** Bytes that are not
UTF-8. Fixed: a 400 with the notice (`digestApiArg()`).

**Read in the source, not shown live: the arterial oxygen's reading caught
the request's time limit.** `gasBatchRead()` caught every error from
`gasArterialOxygen()`; had the limit fired there, R having cleared it, the
batch would have run on. Fixed: it passes that error on, as the two other
catches do. A test holds it.

## Left for Shafer, all under `/tci/v1`

- **F5:** an integer past 2^53 (`9007199254740993` as `volumeInfused`) comes
  back as the nearest double. Every JSON number here is a double; a bound on
  the fields' ranges would refuse it, and bounds are the contract's.
- **F6:** `pump.rateResolution` of 1e-320 is a 500 `INTERNAL`, quickly. A
  practical floor for the field is the contract's too.
- A second of `60` is accepted on any date; a 1e308 mg/kg bolus in the
  history is a quick 500.

## Noted and not changed

- A dose sent as the string `"0x10"` is read as 16 (R reads hexadecimal). A
  number sent as a number is unaffected.
- The guide page has no security headers; `GET //health` answers as
  `/health`; the image and its packages are not pinned; the build copies its
  whole context into a layer. As in the first run.
- The runtime account: the review of the project the same day found the
  service and its builds running as the default compute account, with
  Editor. `deploy/cloudrun/use-runtime-account.sh` is the switch
  (`docs/api-hosting.md`, 4a); not yet run.
- The auditor recommends a rate and concurrency limit on the POST routes at
  the host. Still Shafer's decision.

Tests: `test-api-engines.R` (the block headed with this audit's date),
`test-digests.R`, `test-tci-api-http.R`.

## Afterwards, the same day

Steven L. Shafer's decisions on what was left for him:

- **The escaped NUL under `/tci/v1`:** kept ("Keep the INVALID_JSON error
  code"), and now written in `docs/tci-api.md` 4.3.
- **F5 and F6, and the bounds in general** ("OK, but pretty extreme. Should
  we narrow them so they don't look ridiculous?", then "I accept your
  recommendations"): a number at or past 2^53 is 422 `INVALID_VALUE`;
  `pump.rateResolution` is at least a millionth of `pump.maxRate`; and
  `pump.maxRate` has a ceiling for each rate unit in place of one 1e5 for
  all. Tests in `test-tci-api.R`. The 1e308 mg/kg bolus in the history and
  the second of `60` were not part of this and are as they were.
- **A rate or concurrency limit at the host:** not now; at the six-month
  review, or sooner on real use or abuse.
- **The runtime account:** switched (`docs/api-hosting.md`, 4a).
