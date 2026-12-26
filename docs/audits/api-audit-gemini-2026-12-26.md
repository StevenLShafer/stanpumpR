# The API audit of 2026-12-26: Gemini's report, and what was done

The second of the three auditors of `docs/audits/api-audit-prompt.md`, reading the build `a7ac4eb` on the live service (about 265 requests, by its count) and the bundle of source files at that commit. Every finding below was reproduced on that commit before anything was changed. None failed to reproduce, and two were larger than reported. The report's own identifiers are kept (B the live service, A the source, C the documentation); where a B and an A finding are one defect they are one row.

The baselines reproduced: the gas run (1.65 and 0.98 at 10 minutes, 1.72 and 1.01 at 20), and the fit against the Simulation API. No request ended in a 500. The lines of code it quoted were in the files as quoted.

## Fixed

| Finding | What was wrong | What it does now |
|---|---|---|
| B1, A1 | In `/gas/v1/simulate`, a run's value written as an object of two keys (`{"value": 2.5, "units": "L/min"}`), as an empty object, or as any object under a name the API does not know, was dropped when `runs` was read into a table: the run was simulated at the model's own value and answered 200 with no warning | 400, `` `runs[1].Q_cardiac` must be a single value, not an object or an array `` (`apiGasShape()`, on the request as sent), for `settings` and `parameters` too |
| B2, A2 | A numeric time was written out with `as.character()` before it was read, which gives `5e-05`, and the reader of typed times takes no exponent: a time under a ten-thousandth of the unit was refused by all three compute APIs. **Larger than reported**: `as.character()` also gives `1e+05`, so a time of 100,000 or more that is a multiple of 100,000 was refused whenever it arrived as a number with a decimal point, or in a column with a fractional time (`"time": 100000.0`, or `[0.5, 100000]`), in a simulation long enough to hold it | A number is converted as a number; a string holding a number with an exponent is read too (`apiTimes()`) |
| B3, A3 | More than 20,000 `output.times` sent to the gas API were refused as "more than 20000 times", where its limit is 2,000 | The endpoint's own limit is named |
| B4 | An inhaled agent sent to `/simulate` or `/tdm/v1/fit` was refused with "the API does not simulate inhaled agents yet" | The refusal names `POST /gas/v1/simulate` |
| A4 | The digest header parser: a comment after a one-line list (`drugs: [x]   # note`) made the list unreadable; a list in brackets on the line after its key was not read; a block item kept its comment; and a quoted value on two lines kept its opening quote and lost a later line that began with `#`. **Larger than reported**: the report took the first for a source defect no card met, but 162 cards on master write `drugs: [...]   # note`, and the 81 of them with a drug in the list had no drug in the index, so they were under no `drug=` filter, in no `/digests/v1/drugs` count and on no drug's help page. Eleven cards' `doi: ""   # not printed` was read as a DOI | The list ends at its closing bracket; a quoted value is joined before its quotes are read; a `#` inside an open quoted value is its own text. Rebuilding the catalog changed 80 cards' drugs (from none) and 11 DOIs (to none), and nothing else |
| C1 | The guide said "Inhaled anesthetics are not available through the API yet" | It says `/simulate` refuses them and points to the gas API |
| C2 | The guide's table of errors had no 404 | It has |
| C3 | The guide did not say the fit returns `levels` in order of time | It says so, and to match a level by its `Time` |
| C4 | Five sentences in the guide and two help pages listed the APIs without the digests (and one without the TCI API), and one said every API takes a JSON request | Each names all five; the digest API is said to be read with `GET` |
| C5 | The gas API's 500-row and 1 MB limits and the fit's default grid and 20,000-time limit were left to be inferred; "coarser where that would pass 2,000 times" described a case 720 minutes cannot reach | Stated; the unreachable case is removed |

## Not changed, and why

- **C2, a 503**: the report lists 503 as missing from the table without having received one. The service itself never answers 503; what Google's front end answers when every instance is busy was not measured, so nothing is written about it.
- **A5, the tests it lists as missing**: a test now holds each finding above (`test-api-engines.R`, `test-digests.R`). One past each of the gas API's limits is now tested too. Not added: a comparison of the fit with every optional patient field against the Simulation API, the two reading the patient with one function (`apiPatient()`), and further hostile inputs to the digest API beyond the bounds its tests already hold.
- **The older copy of the guide at `stanpumpr.io/api`**: it is the Shiny app's, which publishes nightly from master, so it is a day behind the API's own copy at most.

## For the security audit that follows

The report's three observations, none acted on here: a body of up to 8 MB is buffered before the 1 MB filter refuses it (the TCI API's limit is the process's); every JSON body is parsed three times (plumber, then twice in `apiParseRequest()`); and `GET //health` answers as `/health` while `/gas/v1//health` is a 404.

## Still for Steven Shafer to decide

The three TCI contract questions of the first audit (`api-audit-chatgpt-2026-12-26.md`), which this auditor was told of and did not report again.
