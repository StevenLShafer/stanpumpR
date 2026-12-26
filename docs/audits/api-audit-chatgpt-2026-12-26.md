# The API audit of 2026-12-26: ChatGPT's report, and what was done

The first of the three auditors of `docs/audits/api-audit-prompt.md`, reading the build `90c8d70` on the live service (1,009 HTTP exchanges, all captured). Every finding below was reproduced on that commit before anything was changed, most of them from the auditor's own request bytes. None failed to reproduce. The report's own identifiers are kept (C for the TCI API, S for the Simulation API and the shared input handling, G gas, T therapeutic drug monitoring, D digests, R the router).

The baselines reproduced: the gas run, the vancomycin fit, and all 35 comparisons of the fit's population curve with the Simulation API. No request ended in a 500.

## Fixed

| Finding | What was wrong | What it does now |
|---|---|---|
| S2, S3, S8 | A key written twice inside a row of `doses` or `levels`, one run, or `pkMultipliers` was read as its first value (a dose of 10 or of 100 by the order of the keys), and a `?format=` in the address skipped the body's duplicate check | 400, naming the key and where (`apiRequestShape()`, on the request as sent) |
| S4, T1 | `true` where a number belongs was read as 1: a dose, an age, a duration, a cardiac output, a measured concentration | 400 |
| S5 | A `patient` in an array was read as that patient, without the unknown-field warning; `options: []` passed for an object | 400 |
| S6 | `request$output` matched `output2` by its start and missed `Output` | Read as every other field is |
| S7 | The `Accept` header was searched as text: `Text/CSV` and `application/json;q=0, text/csv` both gave JSON | Read by type, whatever the case, with `q` |
| G1 | `meta.units.partialPressure` said "% of one atmosphere"; the scale is 713 mmHg per 100% | The label says so |
| G2 | `settings.cardiacOutput` silently replaced each run's `Q_cardiac`: a sweep came back identical | A run with both is a 400 |
| G3 | A `null` among `runs`, a `null` setting in a run, and an empty `runs` each ran as if nothing was sent | 400 |
| G4 | `deadSpace` in both `settings` and `parameters` was a 422 about a `deadSpace.1` nobody sent | 400 naming both |
| G5, T4 | Interval errors offered `"native"` and 20,000 rows, neither of which these endpoints take, and an interval that was itself refused | Each names a remedy the endpoint takes |
| T2 | A dose after `duration` was dropped without a warning; a history wholly after it was a curve of zeros | Warned, as the Simulation API warns |
| T3 | The refusal of an illicit-category drug told the client to set an option the fit does not have | Says the endpoint does not take it |
| T7 | An estimate held at a twentieth was said to have reached "20 times" | The warning gives both ends (the app's too: `R/bayesian.R`) |
| D1 | `PMID_25162818`'s closing `---` is on the end of its last header line, so the card had no header | The parser takes the mark off that line; the card itself is the archive's to mend |
| D2 | A comment on a line of its own after `pmid:` was read into the identifier (`PMID_1642341`) | Such a line belongs to no field |
| D3 | `/digests/v1/drugs` counted by spelling: `nitrousoxide` 17 and `nitrous oxide` 6, where a search for either finds 23 | Counted as it is matched |
| D4 | A quoted item of a one-line list was split at its comma | Split outside quotes only |
| R2 | A 413 or a wrong method under `/digests/v1` had no notice | It has |
| R3 | `/tci/v1` without its slash was answered by the Simulation API | By its own API |
| R5 | Inside a mount plumber's own 405 looked the path up in the outer router: `POST /tci/v1/health` was answered in plumber's shape with an empty `Allow`, and 60 of 75 wrong-method answers had an empty `Allow` | plumber's 405 is off; every router answers a wrong method itself, 405 with `Allow`, in its own shape (`apiEngineNotFound()`) |
| R6 | The error handler re-read the body of any failed request, so an unrelated failure of a `GET` could be reported as an empty request | Only for a `POST` |
| C2 | A client's key went into the error's JSON Pointer unescaped (`/patient/weight/kg`) | RFC 6901 tokens (`weight~1kg`) |

## Documentation corrected, behavior unchanged

- **S1, T2**: the guide and the scripting page said a dose "at or after" `duration` is ignored. A dose exactly at the end is given (Shafer, 2026-12-13); only one after it is ignored.
- **S9**: carbamazepine takes `pkMultipliers`; the exclusion is about a drug's own model, and its autoinduction is one of the antiseizure interactions, applied on top.
- **S10**: a combination product comes back as its components.
- **R1, R4**: the 1 MB refusal is JSON where every API is served together; the public service's proxy answers some malformed requests itself, not in JSON; a chunked body may be read there.
- **GC1 to GC3**: the settings' units and defaults, the rule that names inside `settings`, `parameters` and a run are exact, and the 0.1% figure, which holds at a constant setting.
- **T5, T6, T8**: the fit's limits, its `drug` field, what its response holds, and the ACT's unit (seconds).
- **DC1 to DC3**: a card has no `snippet`; the list of kinds is open; the input bounds.
- **C5 to C10**: `delivered.fromHistory` is what passed through the pump (a hand bolus is not in it, as the worked example already showed); the height range is 20 to 250 cm; `/model` and `/openapi.json` carry no `apiVersion`; the worked example's -17.38 is -17.39; the content type is advisory; `mlPerHour` and two predictions are present only when the request gives what they need.

## Not changed, and why

- **S11, the workbook**: every `.xlsx` names a drawing part that is not in it, and gives its sheets a dimension of `A1`. Both are how `openxlsx` 4.2.9 writes a workbook (recorded in the soak audit of 2026-12-11); Excel opens the files. Open for Shafer: whether to repair the file after it is written.
- **R4 and the 502 at 8 MB**: the proxy's answers, not the service's. Documented.

## For Steven Shafer to decide: the TCI contract

Within `/tci/v1` the rule is that a meaning is never changed, and FauxTCI is built to it, so these three were reproduced and left as they are.

1. **C3, a zero command with a non-zero fallback.** A rate below `minRate` is sent as 0, but the fallback is planned afresh and can be positive (0 now, 75.8 mL/hr as the fallback). Section 7's rule 4 says a command of 0 falls back at 0; section 5.7 says the fallback is the controller's next step. Both cannot hold here.
2. **C4, a rate below the floor.** The order is: below `minRate` gives 0, then round down to `rateResolution`. With a floor of 39.1 and a resolution of 1, an ideal 39.2 becomes 39, which is above 0 and below the floor.
3. **C1, the totaliser after a syringe change.** A `volumeInfused` in mL is converted to mass at the concentration of the syringe now on the pump. After a change of concentration, 4 mL that the history prices at 30 mg is reported as 40 mg and warned about, and 3 mL passes.
