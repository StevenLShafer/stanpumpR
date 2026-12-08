---
file: DOI_10.1212_wnl.98.18_supplement.537.pdf
pmid: null
doi: 10.1212/WNL.98.18_supplement.537
citation: "Greene SA, Rosenfeld WE, Ferrari L. Cenobamate plasma concentrations in patients reaching >=50% or 100% responder rates for >=12 months: a post-hoc analysis (S13.004). Neurology 2022;98(18 Suppl):537 (AAN 2022 meeting abstract)."
kind: other
drugs: [cenobamate]
source_read: "page image of PDF page 1 (the whole abstract, rendered at scale 2 and read); page 2 (disclosures and the archive's provenance note) from the text layer"
digest_by: Claude Opus 5.5 (unattended digest_run.py), 2026-12-07
checked_against: stanpumpR master 6cc0370d
verification: matches
open_questions:
  - "[source] The abstract does not give the sampling time of the 'trough' relative to the last dose, nor confirm that every Visit 9 patient was still on exactly 200 mg/day (titration allowed increases toward 400 mg/day), nor whether the 158 responders and 60 seizure-free patients are subsets of the 177 or of the 240. The full C021 report or a poster would settle it; it bears on comparing the means with the model's 200 mg/day trough (R/drugs_cenobamate.R:220-225, tests/testthat/test-drugs-cenobamate.R:153-156)."
---

# Greene 2022: cenobamate troughs in C021 responders and seizure-free patients (AAN abstract)

## Study
A sponsor (SK Life Science) post hoc analysis, published only as a meeting abstract (AAN 2022, S13.004; the
archived PDF is a print of the publisher's web page, 2 pages). Source: 10 US sites of the open-label phase 3 safety
study C021. Population: adults with uncontrolled focal seizures on stable doses of 1-3 other antiseizure
medications (age, weight, sex not reported). Titration: 12.5, 25, 50, 100, 150, 200 mg/day, each step biweekly;
further increases to 400 mg/day in 50 mg/day steps every two weeks were allowed. Trough plasma cenobamate was
measured at Visit 9, the first maintenance-phase visit; means were computed for all patients, for >=50% responders
(during maintenance) and for those seizure-free >=12 months at data cut-off. Assay, sampling time relative to dose,
SD/range: not reported. No PK model.

## Model and parameters
No model. Observed mean trough concentrations (PDF p 1, Results; units ug/mL = mg/L):

```yaml
parameters:
  - {name: trough_mean_all_remaining, value: 15.1, unit: ug/mL, source: "p 1, Results", note: "mean trough at Visit 9, 200 mg/day, patients remaining on cenobamate at cut-off (n 177 of 240 analysed)"}
  - {name: trough_mean_responders50, value: 15.2, unit: ug/mL, source: "p 1, Results", note: ">=50% responders during maintenance, n 158"}
  - {name: trough_mean_seizure_free_12mo, value: 14.5, unit: ug/mL, source: "p 1, Results", note: "seizure-free >=12 months (mean 23.5 months), n 60"}
  - {name: phase2_reference_range_responders, value: "11.3-18.7", unit: ug/mL, source: "p 1, Background", note: "quoted from the phase 2 trials C013/C017 at 200 mg/day, not new data"}
  - {name: phase2_reference_range_seizure_free, value: "10.8-19.8", unit: ug/mL, source: "p 1, Background", note: "quoted from phase 2, seizure-free >=12 months"}
```

## Pharmacodynamics and end points
End points: >=50% seizure-frequency reduction during maintenance, and seizure freedom >=12 months. No
concentration-response analysis, no EC50, no ke0/tPeak, no therapeutic or toxic range proposed; the authors only
conclude the C021 troughs agree with the phase 2 reference ranges (the comparator is the phase 2 studies C013 and
C017 at 200 mg/day). Not an opioid paper; no MEAC or potency ratio.

## Covariates
None reported.

## Caveats
- Meeting abstract: no SD, range, assay, sampling time or demographics; sponsor authors (Greene, Ferrari
  employees; Rosenfeld paid consultant).
- Mean troughs in responders (15.2) and seizure-free patients (14.5) are about the same as in everyone (15.1), so
  the abstract gives no evidence that concentration separates responders from non-responders.
- 158 responders of 177 remaining (derived: 89%) is high; the denominator for the subgroups is not stated, and
  completers at cut-off are a selected population.
- Patients were on 1-3 other ASMs, some of which (phenytoin, carbamazepine, clobazam) change cenobamate clearance.

## Used by stanpumpR
- `R/drugs_cenobamate.R:220-225` (context said 180, 229-230; the file has moved): C021 mean troughs at 200 mg/day
  as a check of the model's steady-state trough and the band discussion; reference at `:270-271`.
- `inst/app-help/drugs/cenobamate.md:51` (context said `inst/help/...:49,51`; the help is under `inst/app-help/`):
  same three means quoted against the model's 13.7.
- `tests/testthat/test-drugs-cenobamate.R:153-156`: model 200 mg/day trough / (15.1, 15.2, 14.5) must lie in
  0.88-0.96.

## Verification against stanpumpR
- **R/drugs_cenobamate.R:220-225**: "post hoc, 10 US sites", "mean trough at the first maintenance visit on
  200 mg/day 15.1 mg/L in the 177 patients still taking cenobamate, 15.2 in the 158 50% responders and 14.5 in the
  60 seizure-free for 12 months or more". All values, n and the Visit 9 / first-maintenance-visit timing match p 1;
  ug/mL = mg/L, no conversion issue. Ratios: 13.68/15.1 = 0.906, /15.2 = 0.900, /14.5 = 0.943 (derived), so
  "0.90-0.94" is right. **Matches.**
- **inst/app-help/drugs/cenobamate.md:51**: same three numbers, labelled AAN 2022. **Matches.** The help calls them
  "on 200 mg/day", as the abstract does (see open question on dose at Visit 9).
- **tests/testthat/test-drugs-cenobamate.R:153-156**: 15.1, 15.2, 14.5 transcribed correctly; the derived ratios
  0.90-0.94 lie inside the 0.88-0.96 bounds. **Matches.**
- The model's trough is for the library's reference adult without co-medication covariates; the C021 means are in
  patients on other ASMs. The repo states this context in its header (adjunctive patients, inducers not modelled),
  so the comparison is framed correctly. The abstract's "consistent with" refers to phase 2 ranges, and the repo
  separately compares the model with those (Greene and Kamin AAN 2021), not this abstract's claim.
- Unrelated to this card's numbers: `R/drugs_cenobamate.R:95-97` quotes a phase 3 mean steady-state concentration
  of 15.5 mg/L from Greene 2022 (Clin Transl Sci), a different source; this abstract's Visit 9 mean trough is 15.1.
  Not a discrepancy, since it is attributed elsewhere.
- Authors are not named in the repo citation (`R/drugs_cenobamate.R:270`); they are Greene SA, Rosenfeld WE,
  Ferrari L (p 1).
