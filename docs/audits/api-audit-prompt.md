# Adversarial audit of stanpumpR's HTTP APIs

You are one of three independent auditors. The others are different AI systems, working one after another; you will not see their reports and they will not see yours.

**This audit has one purpose: to establish that the live service does what its documentation says, and that the numbers it returns are right.** A separate security audit follows this one, so you are not asked for a penetration test. If you notice a security weakness on the way, report it in its own section (section 12), but do not go looking at the cost of the checks below.

Your report goes to Claude, which wrote this code. **Claude reproduces every claim before anything is changed.** A claim it cannot reproduce costs time and is set aside, so the rules of evidence in section 11 matter more than the number of findings.

---

## 1. The target

Five HTTP APIs served by one process:

| API | Prefix | Main endpoint |
|---|---|---|
| Simulation | `/` | `POST /simulate` |
| TCI | `/tci/v1` | `POST /tci/v1/drugs/{drug}/rate` |
| Gas engine | `/gas/v1` | `POST /gas/v1/simulate` |
| Therapeutic drug monitoring | `/tdm/v1` | `POST /tdm/v1/fit` |
| Digests | `/digests/v1` | `GET /digests/v1/search` |

Base address: **`https://api.stanpumpr.io`**.

Two more addresses, `https://api.gasenginer.io` and `https://api.tdmenginer.io`, are the same service under other names: each serves all five APIs. Do your work against the first, and check once that the other two answer every `/health` with the same `build` and give the same answer to one `POST` of each API. A difference among the three is a finding.

**The build under audit is commit `e59fe924fa18b6968fe108c6e944e4ed28792496`**, deployed on 2026-12-26 and held there for this audit. It is not the build either auditor before you read: what those two audits found has been fixed in it, so every check below is worth making afresh. The files you were given, or the repository you read (`https://github.com/StevenLShafer/stanpumpR`), must be at that commit, not at the tip of `master`, which moves many times a day.

Start by fetching `/health`, `/tci/v1/health`, `/gas/v1/health`, `/tdm/v1/health` and `/digests/v1/health`. Put the commit each reports at the top of your report: four of them give it as `build`, and `/tci/v1/health` gives it as `commit` (that API's field names are fixed by its own reference, so the different name is not a finding). If any reports a commit other than the one above, **stop and say so**: the service has been redeployed and this prompt no longer describes it.

stanpumpR is an advisory simulator for pharmacokinetic and pharmacodynamic predictions, used in perioperative care, teaching and research. It does not control drug delivery. Judge the APIs against that: a number a program will act on that is wrong, or right for a different request than the one sent, matters more than an untidy error message.

**The gas engine's, TDM's and digests' endpoints are new and have never been audited.** The Simulation and TCI APIs have been audited before, but have never been served from this router or this host. Spend most of your time on the three new ones, on the router that joins the five, and on the documentation.

The service runs in a container on Google Cloud Run. Each instance answers one request at a time and there are at most four instances; a request that arrives when none is running waits a few seconds for one to start. Nobody else is known to be using the service yet.

---

## 2. Three parts

**Part A, the source.** Read the attached files and look for defects by reasoning about the code.

**Part B, the live service.** Send requests to the address in section 1 and compare what comes back with the guide and with your own arithmetic.

**Part C, the documentation.** Read the guide and the help pages as a programmer who has never seen the code would, and check every statement in them against the live service (section 9a).

**All three are wanted.** Part B is not optional: a claim about what the service does counts only if you sent the request. If you cannot send HTTP requests, say so in the first line of your report and do Parts A and C from the files alone. Keep their findings apart in your report, and never support a Part B finding with a guess about the code or a Part A finding with a response you did not actually receive.

---

## 3. The files (Part A)

| File | What it is |
|---|---|
| `R/api-engines.R` | **New.** The gas and TDM request handling, the shared HTTP helpers, the response-size limit and `apiRouter()`, which mounts all five APIs |
| `R/digests.R` | **New.** The digest index, its search, and the `/digests/v1` routes |
| `plumber.R` (repository root) | **New.** The entry point the host runs |
| `R/tci-api-server.R`, `R/tci-api.R` | The TCI router (`tciApiMounted()` was split out of `tciApiRouter()` for the combined router) and the TCI core it calls |
| `inst/plumber/plumber.R` | The Simulation API's routes, mounted at `/` |
| `R/api.R` | The Simulation API, and the helpers the new code reuses (`apiField`, `apiTable`, `apiPatient`, `apiDoses`, `apiOutputTimes`, `apiSeries`, `apiError`) |
| `R/gasEngineApi.R` | `simulateGasesBatch()`, which the gas endpoint calls |
| `R/tdmEngineApp.R` | `tdmEngineFit()`, which the TDM endpoint calls |
| `inst/apidocs/api.md` | **The contract.** The guide a client is written from |
| `inst/app-help/apis.md` | The in-app page listing every address |
| `inst/app-help/simulation-api.md`, `inst/app-help/tci-api.md` | The in-app pages for the two older APIs |
| `docs/tci-api.md`, `inst/api/openapi.json` | The TCI API's normative reference and its OpenAPI description |
| `inst/app-help/scripting.md` | The R functions behind the endpoints, for a reader who scripts in R |
| `docs/api-hosting.md` | How the service is hosted, and its limits |
| `deploy/cloudrun/Dockerfile`, `deploy/cloudrun/cloudbuild.yaml` | How the running image is built and with what settings (instances, memory, timeout, the response limit) |
| `tests/testthat/test-api-engines.R`, `tests/testthat/test-digests.R` | The tests of the new code |
| `tests/testthat/test-api.R`, `R/api-docs.R` | The Simulation API's tests, and how the guide is turned into the page served at `/` |

You are not asked to audit the pharmacokinetic engines themselves (`simulateGases()`, `bayesianUpdateDrugs()`, the drug models). They have their own audits. A finding that the gas engine's physiology or a drug's model is wrong is out of scope here; a finding that the API hands the engine something other than what the request said is exactly in scope.

---

## 4. What counts as a failure

| # | Failure |
|---|---|
| F1 | **A response's numbers are not what the same request gives the underlying function**, or not what the guide says they are (wrong units, wrong time base, wrong run, wrong patient). |
| F2 | **A field of the request is silently ignored, or silently read as something else**, without a 400 or a line in `warnings`. |
| F3 | The guide (`inst/apidocs/api.md`) says one thing and the service does another: a field, a default, a limit, a status code, the shape of a response. |
| F4 | A request that should be refused is run, or one that should run is refused. |
| F5 | A request outside the documented limits is accepted, or the limits can be evaded (many small requests are not evasion; one request that does more work than its limit allows is). |
| F6 | An error is a 500, or a 200 with an error inside it, or not JSON, or leaks a file path, a stack trace or internal state. |
| F7 | A path under one prefix is answered by another API, or a 404 has the wrong shape for its prefix. |
| F8 | One run's values appear under another run's number, or a failed run's row is attributed to the wrong run. |
| F9 | Anything in a response that cannot be valid JSON, or that a strict JSON parser reads differently from a lenient one (`NaN`, `Infinity`, a bare `NA`, a scalar where the guide promises an array, an object where it promises an array of rows). |
| F10 | A request takes longer than **60 seconds**, or longer than its documented bound implies. Record the time. |

F1, F2 and F8 are the ones that would hurt a user without anyone noticing. Spend your time there.

---

## 5. The gas engine, `/gas/v1`

Read *The gas engine: `/gas/v1`* in the guide first. Then check, at least:

1. **The baseline.** This request should return three rows, at `Time` 0, 10 and 20. At `Time` 10, `sevoflurane.alveolar` near 1.65 and `MAC` near 0.98; at `Time` 20, near 1.72 and 1.01; `PaCO2` near 40 and `PETCO2` near 35 throughout (per cent of an atmosphere, MAC, mmHg). Report what you get.

   ```json
   {"patient": {"weight": 70, "height": 170, "age": 50, "sex": "male"},
    "duration": 20,
    "doses": [{"Drug": "ventilation", "Time": 0, "Dose": 6.2, "Units": "L/min (FGC)"},
              {"Drug": "oxygen", "Time": 0, "Dose": 6, "Units": "L/min"},
              {"Drug": "sevoflurane", "Time": 0, "Dose": 2, "Units": "%"}],
    "output": {"interval": 10}}
   ```

2. **One run three ways.** The same request with no `runs`, with `"runs": [{}]`, and with the request's `parameters` moved into a single run, must give the same series.
3. **Runs are independent and correctly numbered.** Send several runs that differ in one parameter each; then send the same runs in another order. Each run's series must follow its own parameters, not its position.
4. **A run overrides the request, field by field.** With `settings: {"temperature": 32}` and `runs: [{}, {"temperature": 37}, {"altitude": 3000}]`, say what temperature and altitude each run should have by the guide, and check the series are consistent with it (a cooled patient has a lower end-tidal carbon dioxide; altitude lowers the arterial oxygen).
5. **Direction checks you can reason about without the code.** A lower `lambda_blood.sevoflurane` raises the alveolar partial pressure early. A lower `Q_cardiac` raises it too. A higher ventilation lowers `PaCO2`. Turning the vaporizer to 0 partway through makes the alveolar value fall. If any goes the wrong way, that is a finding only if you can show the request was read wrongly; otherwise it belongs to the engine's audit, so say which you think it is.
6. **A failed run.** One run with an impossible parameter (`"Q_cardiac": -1`) among good ones: the good runs must be unaffected, the bad one must have nulls and one row in `errors` with its own number. All runs bad: a 422.
7. **Hypoxia.** A request with ventilation and no oxygen source at altitude, or ventilation set to 0 partway: the guide says values after unsustainable hypoxia are null. Check where the nulls begin and that `Time` itself is never null.
8. **Times.** `output.times` unsorted, repeated, at 0, at exactly `duration`, past `duration`, negative, fractional, as strings. `output.interval` of 0, negative, tiny, larger than `duration`, and one that does not divide `duration`. With neither given, how many rows come back for a `duration` of 1, 60 and 720?
9. **The dose table.** A drug that is not a gas (`propofol`); a gas with another drug's unit; a unit in the wrong case or with extra spaces; `Units` missing or null; a negative dose; a dose row after `duration`; two rows for one gas at one time; rows out of time order; the columns sent in lower case, and as an object of columns in place of an array of rows; an unknown extra column.
10. **Names.** The guide says a field name is matched whatever its case and separators. Is that true of `parameters`, `settings` and the keys inside a run, or only of the request's top level? Whichever it is, does the guide say so? What happens to `"Temperature": 32` in `settings`?
11. **Limits.** Exactly at, and one past: 720 minutes, 500 runs, 15,000 engine steps (counted as the engine takes them: each interval between two changes of setting in sub-steps growing from 0.01 minute to `step`, which is `duration` ÷ 601 when not given; about 640 for a run whose rows are all at time 0, more with each later row), 2,000 times, and the dose table's row limit (find it; the guide gives it for the Simulation API). Is each refused before any run is started? Is there a combination inside every limit that still takes more than 60 seconds? (`settings.step` controls the engine's step; see what a very small one does.)
12. **A response too large to deliver.** The public service refuses a response over 30 MB with a JSON 413 that says how to ask for less. Find a request inside every other limit whose response would pass 30 MB (many runs and many times) and check the status, the body and that it names a remedy. Do the same once for `/simulate`.
13. **`?format=csv`.** The same series as the JSON, every column, the header right, a failed run's blanks, and `errors` (which the CSV cannot carry: is that said?).

## 6. Therapeutic drug monitoring, `/tdm/v1`

Read *Therapeutic drug monitoring: `/tdm/v1`* in the guide first.

1. **The baseline.** This request should return `estimate.clearance` near 0.43 and `estimate.volume` near 0.68, with `levelsUsed` 2, and each level's `Individual` nearer its `Concentration` than its `Population` is. Report what you get.

   ```json
   {"patient": {"weight": 70, "height": 170, "age": 50, "sex": "male"},
    "timeUnit": "hours", "duration": 48,
    "doses": [{"Drug": "vancomycin", "Time": 0, "Dose": 1000, "Units": "mg"},
              {"Drug": "vancomycin", "Time": 12, "Dose": 1000, "Units": "mg"}],
    "levels": [{"Time": 11.5, "Concentration": 14}, {"Time": 23, "Concentration": 22}],
    "output": {"interval": 12}}
   ```

2. **No levels is the Simulation API.** With `levels` removed, the `population` series must equal `POST /simulate`'s series for the same patient, doses and output times, to the last digit shown. Check it for three drugs of different kinds.
3. **Levels that agree with the model.** Take the population curve's own values at two times and send them back as the levels. The estimate should be very close to 1 and 1. How close, and does it depend on the drug?
4. **Direction.** Levels well above the population curve should give a clearance below 1; well below, above 1. Tightening `variability.residual` should pull the individual curve toward the levels; tightening `variability.clearance` and `volume` should pull the estimate toward 1.
5. **Time units.** The same case sent in minutes, hours and days must give the same estimate and the same series. The response is always in minutes: check `levels.Time` and `timeseries.Time`.
6. **Levels the fit cannot use.** A level before the first dose, at the first dose, after `duration`, at time 0, duplicated, and a level of 0 or a negative number. Which are refused, which are set aside, and is each one said in `warnings`? Does `levelsUsed` count what was actually used?
7. **Concentration units.** The guide says levels are in the units the drug is plotted in. Check a drug in ng/mL and one in mcg/mL: is a level 1,000 times off refused, flagged, or fitted without a word? (Fitting it is as designed; saying nothing about an estimate at the search's limit is worth reporting.) Try `warfarin`, whose level is an INR.
8. **One drug.** Two drugs in `doses`; `drug` disagreeing with `doses`; a combination product; a metabolite-only drug; an inhaled agent; a drug that does not exist; an illicit-category drug (the Simulation API needs an option to allow those: what does this endpoint do, and does the guide say?).
9. **Drugs the fit handles specially.** A drug with saturable elimination (`phenytoin`), one with an active metabolite also in the library (`codeine`, whose metabolite is `morphine`), `carbamazepine` (which induces its own metabolism), a drug dosed on a schedule (`"mg PO bid"`) over 30 days, and a TCI target row (`"Units": "Plasma target"`). For each: does it run, how long does it take, and is the `timeseries` sensible (which `Drug` values appear, is the metabolite there, is anything doubled)?
10. **The estimate at its limits.** Levels a thousand times too high or too low. Is the estimate held at a bound, and is that said anywhere?
11. **The patient.** Every optional patient field the Simulation API documents (`creatinine`, `albumin`, the genotypes, `pregnant`, and the rest): does this endpoint apply each one, or accept and ignore some? Compare `population` here with `/simulate` for a patient with a `creatinine` of 3 on a renally cleared drug.
12. **Time.** Find the slowest legal request you can and report its time.

## 6a. The digest cards, `/digests/v1`

New and never audited. It serves evidence cards about published papers (5,713 of them at this build); it computes nothing. Files: `R/digests.R`, `tests/testthat/test-digests.R`, and the guide's *The digest cards*.

- **Every response carries `notice`**, word for word as the guide prints it: `/health`, `/search`, a card, `/drugs`, `/kinds`, and every error this API returns (a 400, a 404 for a card that does not exist, a 413). A response without it is a finding.
- **Names are the card's own.** A card's `drugs` are spelled as the card spells them (capitals kept), while the `drug` filter ignores case and spaces: `drug=nitrous oxide`, `drug=nitrousoxide` and `drug=NitrousOxide` should find the same cards. A `kind` or `verification` value never carries a trailing `#` comment.
- **Accented letters are letters.** Search for authors with accents (for example `Fernández`, `Jørgensen`) and confirm citations come back as text, never as an escape such as `<U+00ED>`.
- **Search is what the guide says**: every word required, case ignored; `drug`, `kind`, `verification` and `pmid` each narrow it; `total` is the same whatever `limit` and `offset` are; paging through with `offset` returns every card once and none twice.
- **A card round-trips**: for twenty results of different kinds, fetch `/digests/v1/cards/{card}` and compare its fields with the search result's. Fetch by bare PMID and confirm it is that paper's own card.
- **The counts agree**: `/drugs` and `/kinds` against searches filtered by the same value, and `/health`'s `cards` against an unfiltered search's `total`.
- **Hostile input**: very long `q`, a `q` of regular-expression characters (`.*`, `[`, `\`), percent-encoded and non-ASCII text, a parameter given twice, `limit` and `offset` at and past their bounds, a card name with `..`, `/` or `%2F`. Nothing may answer 500, and nothing may return a file's contents that is not a card.
- **Fidelity**: for ten cards, open the card's `url` on GitHub and compare it with `text` and `openQuestions`. The index may be older than the repository; a card changed since `indexBuilt` is not a finding, a card that differs and was not changed since is.

You are NOT asked to judge whether a card reads its paper correctly; that is another audit, and you do not have the papers.

## 7. The router, and the two older APIs on it

1. Every documented path of all five APIs answers on the one address, with the method the guide gives and no other (`GET /gas/v1/simulate`, `POST /gas/v1/gases`, `PUT`, `DELETE`, `OPTIONS`, `HEAD`).
2. A wrong path under each prefix (`/gas/v1/nothing`, `/tdm/v1/`, `/tci/v1/nothing`, `/digests/v1/nothing`, `/nothing`, `/gas/v1`, `/gas/v2/simulate`, `/GAS/v1/health`, a trailing slash, a doubled slash) returns a 404 in that API's own error shape. Note that the TCI API's error shape differs from the others by design; check each against its own documentation.
3. `/` serves the guide as HTML. Does the guide served there describe the gas, TDM and digest endpoints? Are its internal links intact? The same guide is also served by the stanpumpR app at `https://stanpumpr.io/api`; that copy is published nightly from the tip of `master`, so it may be newer than the build under audit, and a difference between the two is worth one line, not a finding.
4. **The Simulation API is unchanged by being mounted.** Its documented behaviour (`inst/apidocs/api.md`, everything above the gas and TDM section) should hold exactly. Spot-check: the four response formats, `?format=` and `?layout=`, a 415 for a non-JSON content type, an unknown dose column being a 400, a duplicated field being a 400.
5. **The TCI API is unchanged.** Its `/tci/v1/openapi.json` should describe what the service does. Send one valid `rate` request from its documentation and check `timing` in the response is plausible (it stamps when the request arrived; that stamp is now set by the outer router).
6. Bodies: empty; not JSON; JSON that is an array, a string or `null`; a body over 1 MB; a body declared `application/json; charset=utf-8`; declared `text/plain`; declared nothing; a byte-order mark; duplicate keys; a key repeated in different case.
7. `/__docs__/` and any other path plumber serves by default: is anything exposed that the guide does not mention?
8. Response headers: `Content-Type` on every response, including errors and the CSV. Anything that names the server, the R version or a file path.

## 8. Slow requests

Each instance answers one request at a time (at most four instances), there is no rate limit and no authentication. These are known and are listed in section 10; do not report them as findings. This is not a load test and not a security test. What is worth reporting:

1. The slowest request you can construct inside every documented limit, for each of `/gas/v1/simulate`, `/tdm/v1/fit` and `/simulate`, with its time.
2. Whether a slow request delays a `/health` sent at the same moment, and by how much.
3. Whether a request that fails or times out leaves the service unable to answer the next one.
4. Whether any request makes the service restart (a `/health` that fails, or a long gap, straight afterwards).

Send slow requests one at a time, and no more than twenty in total. The service is public and paid for by the minute it runs.

## 9. Part A only: things to look for in the source

These are places the author thinks a defect is most likely. They are leads, not findings; confirm each before you report it, and report what you find elsewhere too.

1. `apiGasSimulate()` builds each run's arguments from the request's `settings` and `parameters` overlaid by the run's own. Follow one value from the JSON to the argument `simulateGases()` receives, for a setting, a model parameter and a flag (`endobronchial`). Is anything dropped, coerced or given twice?
2. It runs each run through `simulateGasesBatch()` separately and joins the tables. What happens to a column one run has and another lacks? To the `run` column? To an error raised before the batch's own error handling?
3. `runs` arrives as whatever `jsonlite::fromJSON(simplifyVector = TRUE)` makes of an array of objects, which is a data frame when the objects are regular and a list when they are not. Is every shape handled, including an array of empty objects, an array with one object, objects with different keys, and a `null` inside one?
4. `apiTdmFit()` simulates on the output times plus the levels' own times, then reports only the output times. Can a level's time change a reported value? Can two levels at one time, or a level exactly at a dose, break the interpolation it uses for `levels.Individual`?
5. `apiTdmPatient()` passes on only the patient fields `recalculatePK()` names. Is any field the Simulation API applies missing from it, so that `/tdm/v1/fit` and `/simulate` would disagree for the same patient?
6. The error handler set on each mounted router re-parses the body to turn a JSON parse failure into a 400. Can it turn some other error into a misleading 400, or hide a 500?
7. `apiRouter()` mounts the Simulation API's router at `/` last. Does the order of mounting, or the outer router's own 404 and error handling, change any response from what each API gives when served alone?
8. `apiResponseTooLarge()` is asked by the two functions that send a result. Is there a response that reaches the client by another path and so is never measured (a CSV, the workbook, an error, the digests' own sender)?
9. `digestParseCard()` reads a card's header line by line, not with a YAML parser. Write a header it would misread (a colon inside a value, a list written on one line, a quoted value containing `#`, a value continued on the next line) and say what the search would then return for that card.
10. `digestSearch()` ranks a word in the title above one in the header above one in the text, and requires every word. Can a card that matches be left out, or counted in `total` and never returned on any page?
11. The tests in `test-api-engines.R` and `test-digests.R`: what do they not cover that they should? Name the missing test, not the general area.

## 9a. Part C: the documentation

The guide (`inst/apidocs/api.md`) is the contract a client is written from, and `inst/app-help/apis.md` is what a clinician or researcher reads first. Audit them as documents, against the live service and against each other.

- **Every example runs.** Send each request the documents print, exactly as printed, and compare the response with what the document says comes back: status, field names, units, and any number it quotes.
- **Every path exists, and no path is missing.** List every path the documents name and fetch it; then look for routes the service answers that no document names.
- **Every stated limit is the limit.** Where a document gives a bound (a maximum duration, number of runs, rows, body size, response size), send a request just inside it and one just outside, and report the status and message of each.
- **Every field is described, and described correctly.** For each request and response field: its name, type, unit, default, and whether it is required. Send a request that omits each optional field and confirm the stated default is what the response reflects.
- **Every error is documented.** For each status the service returned to you in Part B, find the sentence that predicts it. An error a client could not have foreseen from the documents is a finding.
- **The documents agree with each other.** The guide, the help pages, the TCI reference and the OpenAPI description describe overlapping things; quote both sides of any disagreement.
- **A newcomer can get a first answer.** Starting from `inst/app-help/apis.md` alone, write the shortest request that returns a simulation, a gas run, a TDM fit and a digest search. Report anything you had to guess, and anything you could only learn from the source.
- **Units and time.** Every number in a response should be traceable to a stated unit. Report any that is not.

For a Part C finding give the file, the line number, **the sentence quoted exactly**, and the request and response that contradict it (or, for an omission, the request and response the documents do not predict).

- **The addresses.** The documents write the three addresses with capitals (`api.stanpumpR.io`); host names ignore case, so that is not a finding. Check that every address a document prints answers.

Known, and not to be reported: `docs/api-hosting.md` says "all four prefixes" in two places where there are now five.

## 10. Known, decided, and not to be reported

- No authentication and no rate limit. The service is public by decision.
- One request at a time per instance, at most four instances; a request that arrives when none is running waits a few seconds for one to start.
- The gas API does not apply the rules stanpumpR's app applies to a dose table (adding air, a minimum ventilation). A request brings its own ventilation and fresh gas. This is documented.
- No physiology events in version 1 of the gas API: `settings` hold for the whole run.
- The TDM API has no endpoint for suggesting a dose schedule yet.
- The Simulation, gas, TDM and digest APIs have no OpenAPI document. The TCI API has one.
- The TDM estimate is a clearance factor and a volume factor only, at normal physiology. That is the method, not a defect.
- The TCI API's error bodies have a different shape from the other four, and its `/health` names the commit `commit` where the others say `build`.
- `/tci/v1` is on this public service without authentication, for development and demonstration. Its own reference (section 7.1 of `docs/tci-api.md`) says a pump controller must use a deployment of its own behind mutual TLS or a token, and that this service does not meet that rule. That is a decision, not an oversight.
- The digest index inside the running image was built when the image was built (`indexBuilt` in `/digests/v1/health`); cards added to the repository since are not in it. The list of cards on each drug's help page in the app comes from a catalog rebuilt weekly and may differ from the API's by the cards of a week.
- Whether a digest card reads its paper correctly is not this audit's question.
- Nothing deploys the service automatically; it changes only when its owner rebuilds it.
- The Simulation API refuses inhaled agents; they belong to `/gas/v1`.
- Three behaviors of `POST /tci/v1/drugs/{drug}/rate` are known and wait on the owner's decision, because within `/tci/v1` a meaning is never changed: (1) a rate below `pump.minRate` is commanded as 0 while the `fallback` is planned afresh and can be above 0; (2) the floor is applied before the rounding down to `pump.rateResolution`, so a rate just above `minRate` can be rounded to a value below it and above 0; (3) a `delivered.volumeInfused` in mL is converted to mass at the concentration of the syringe now on the pump, also for volume given before a change of concentration. Do not report these three; a fourth of the same family is a finding.
- Every `.xlsx` the Simulation API returns names a drawing part that is not in the file and gives its sheets a dimension of `A1`. Both are how the library that writes the workbook writes it; Excel opens the files.
- A request stopped by Google's front end before it reaches the service (a body of several MB answered with a 502 or an HTML page, a malformed request line) is answered in the front end's shape, not the service's. The guide says so.
- The copy of the guide the Shiny app serves at `https://stanpumpr.io/api` is published nightly and can be a day behind the copy this service serves at `/`. Audit the service's own copy.
- Three matters are kept for the security audit that follows this one and are not findings here: a body of up to 8 MB is buffered before the 1 MB limit refuses it; a JSON body is parsed more than once; and `GET //health` answers as `/health` while `/gas/v1//health` is a 404.
- What Google's front end answers when every instance is busy has not been measured and is not documented. If you receive such an answer, record it with its request and time; it is evidence, not a finding against the documents.

If you think one of these decisions is wrong, say so in one paragraph at the end of your report. Do not list it among the findings.

## 11. Rules of evidence

Earlier audits by other systems have produced confident findings that named functions that do not exist, quoted code that was never in the file, and reported numbers nobody could reproduce. Each cost more time to disprove than a real finding takes to fix. So:

**For every Part A finding:**
- the file path and the line number;
- **the exact line or lines, quoted character for character** from the file you were given;
- the input that shows the defect, written out in full;
- what the code does with it, and what it should do.

If you cannot quote the line, you do not have a finding. Do not reconstruct code from memory; open the file.

**For every Part B finding:**
- the full request: method, path, headers that matter, and the body, exactly as sent;
- the full response: status, `Content-Type`, and the body (trim a long `timeseries` to the rows that matter and say that you did);
- what you expected and where the expectation comes from: a sentence of the guide (quote it), another response (give it), or your own arithmetic (show it);
- the time you sent it (UTC), and the `build`.

**For both:**
- One finding per defect. If two symptoms have one cause, say so.
- Rate each finding by what it would do to a user: **wrong number unnoticed**, **request misread**, **wrong status or shape**, **documentation**, **robustness**. Do not use "critical" and "high".
- Say how sure you are, and what would change your mind.
- "I could not test this" is a useful sentence. A guess written as a result is not.

## 12. The report

1. The `build` from each `/health`, and the commit of the files you read.
2. What you did: how many requests, which sections, what you skipped and why.
3. Part B findings, most harmful first.
4. Part A findings, most harmful first.
5. Part C findings, most harmful first, each with the sentence quoted.
6. Checks that passed, one line each, so that a silent section is not read as an untested one.
7. Anything that looked like a security weakness, briefly, for the security audit that follows. Do not expand on how to exploit it.
8. Disagreements with section 10, if any.
