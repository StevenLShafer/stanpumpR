---
file: DOI_10.1212_wnl.96.15_supplement.1377.pdf
pmid: null
doi: 10.1212/WNL.96.15_supplement.1377
citation: "Greene SA, Kamin M. Cenobamate trough plasma concentrations in patients with uncontrolled focal seizures achieving 50% and 100% seizure reduction in two randomized clinical studies (1377). Neurology 2021;96(15 Suppl):1377 (AAN 2021 meeting abstract)."
kind: other
drugs: [cenobamate]
source_read: "text layer and page images (PDF pages 1-2, all of it; an archive print of the publisher's web page, no publisher PDF exists)"
digest_by: Claude Opus 5.5 (unattended digest_run.py), 2026-12-07
checked_against: stanpumpR master 6cc0370d
verification: partly-verified
open_questions:
  - "[source] The abstract says each box holds '90% of patients' but not which 90% (5th-95th percentile, or some other cut). R/drugs_cenobamate.R:216 and inst/app-help/drugs/cenobamate.md:51 call it the 'central 90%', and tests/testthat/test-drugs-cenobamate.R:151 takes each box's midpoint (rowMeans) as its centre. The poster or the sponsor's report would settle it."
  - "[source] The 5-35 mg/L claim is stated for '95%' (Results) and 'at least 95%' (Methods) of the pooled responders; data-raw/antiseizureRegistry.R:77 and inst/extdata/antiseizureRegistry.csv:6 say '>95%'. Several dose-group boxes reach outside 5-35 (4.6 at 100 mg 50% SR; 35.2 and 35.8 at 400 mg), so the pooled coverage cannot be checked from the abstract; the poster would show it."
---

# Greene 2021: cenobamate trough concentrations in responders (AAN abstract 1377)

## Study
Meeting abstract (AAN 2021), both authors employees of the sponsor, SK Life Science. Post hoc analysis of
steady-state **trough plasma** cenobamate concentrations sampled periodically during the maintenance phase of
two controlled adjunctive trials in adults with uncontrolled focal seizures, YKP3089C013 (C013) and YKP3089C017
(C017). Each patient's trough concentrations were averaged, and patients were grouped by dose (100, 200,
400 mg/day) and response: 50% seizure reduction (50% SR) or seizure freedom (SF, 100% reduction).

| Dose (mg/day) | n, 50% SR | n, SF |
|---|---|---|
| 100 | 42 | 4 |
| 200 | 95 | 32 |
| 400 | 50 | 18 |

(PDF p 1, Design/Methods.) Whether the SF patients are a subset of the 50% SR patients is not stated (they
should be, by definition). Assay, matrix beyond "plasma" (total, presumably), sampling times relative to dose,
age, weight and sex: not reported. Box plots: box covering 90% of patients, whiskers the full range; the
figure itself is not in the abstract.

## Model and parameters
No pharmacokinetic model or parameters. Concentration results (PDF p 1, Results; units µg/mL = mg/L;
range holding 90% of patients in each group, per-patient average trough):

| Dose (mg/day) | 50% SR | SF |
|---|---|---|
| 100 | 4.6-9.3 | 5.1-9.7 |
| 200 | 11.3-18.7 | 10.8-19.8 |
| 400 | 20.8-35.2 | 21.9-35.8 |

Pooled, troughs of 95% of patients with 50% SR or SF lay between 5 and 35 µg/mL; the authors propose 5-35 µg/mL
as a trough "reference range (not a target therapeutic range)". A toxic range was not established. All numbers
confirmed on the rendered PDF page 1.

```yaml
parameters: []   # no PK parameters; trough concentration ranges only
reference_range:
  - {name: trough reference range, low: 5, high: 35, unit: "mg/L (ug/mL)", source: "PDF p 1, Results/Conclusions", note: "covers 95% of pooled 50% SR or SF patients; not a therapeutic range"}
trough_ranges_90pct:
  - {dose_mg_day: 100, group: 50% SR, n: 42, low: 4.6, high: 9.3, unit: mg/L}
  - {dose_mg_day: 200, group: 50% SR, n: 95, low: 11.3, high: 18.7, unit: mg/L}
  - {dose_mg_day: 400, group: 50% SR, n: 50, low: 20.8, high: 35.2, unit: mg/L}
  - {dose_mg_day: 100, group: SF, n: 4, low: 5.1, high: 9.7, unit: mg/L}
  - {dose_mg_day: 200, group: SF, n: 32, low: 10.8, high: 19.8, unit: mg/L}
  - {dose_mg_day: 400, group: SF, n: 18, low: 21.9, high: 35.8, unit: mg/L}
```

## Pharmacodynamics and end points
End point: seizure response (≥50% reduction, or freedom) during the maintenance phase. No
concentration-response relation, EC50, ke0 or hysteresis reported. No non-responder concentrations are given,
so the range does not separate responders from non-responders; it describes where responders' troughs lie,
which tracks dose (the ranges roughly double with dose). Not an opioid; no MEAC or potency ratio.

## Covariates
None reported. Co-medication (other antiseizure drugs, which shift cenobamate clearance) not addressed.

## Caveats
- Abstract only; sponsor authors; no figure, no means, no non-responder comparison.
- "90% of patients" is not defined as a central interval (see open_questions).
- SF at 100 mg/day has n = 4, so a 90% range there is essentially the whole group.
- Several per-dose 90% ranges cross the 5-35 bounds (4.6 at 100 mg SR; 35.2 and 35.8 at 400 mg), so the
  pooled 95% coverage depends on the dose mix and cannot be checked here.
- Explicitly a reference range, not a therapeutic one; no toxic threshold.

## Used by stanpumpR
- `R/drugs_cenobamate.R:210-220` (context gave :171, :227, :228; lines have moved): the BAND section records
  this abstract as the source of the former 5-35 mg/L band and compares the model's troughs with each range.
- `R/drugs_cenobamate.R:268-269`: reference list.
- `inst/app-help/drugs/cenobamate.md:51` (context gave `inst/help/drugs/cenobamate.md:49,51`; the file is now
  under `inst/app-help/`): the former band and per-dose ranges.
- `tests/testthat/test-drugs-cenobamate.R:145-152` (context gave :131): the model's troughs at 100/200/400 mg/day
  must lie inside every range and at 0.88-1.0 of its midpoint.
- `data-raw/antiseizureRegistry.R:77`, `inst/extdata/antiseizureRegistry.csv:6`: registry summary.

## Verification against stanpumpR
- **Current band**: the shaded band is now 10-25 mg/L, typical 18 (Hart 2026 AGNP; `inst/extdata/drugDefaults_global.csv:133`
  and `R/drugs_cenobamate.R:333`). This abstract no longer sets it; the code describes 5-35 as the former band.
  **matches** (as a historical statement).
- **Transcription** (`R/drugs_cenobamate.R:210-218`, help :51, test :147-148): 5-35 mg/L, 95%, "not a target
  therapeutic range" quote, no toxic range, n 42/95/50, ranges 4.6-9.3, 11.3-18.7, 20.8-35.2 and 5.1-9.7,
  10.8-19.8, 21.9-35.8, all identical to PDF p 1. Units: µg/mL = mg/L, correct. C013/C017 correct. **matches**.
- **Model comparison** (`R/drugs_cenobamate.R:219-220`): troughs 6.8, 13.7, 27.4 mg/L (test uses 13.68 x dose/200).
  (derived: 6.84/6.95 = 0.98, 6.84/7.40 = 0.92; 13.68/15.0 = 0.91, 13.68/15.3 = 0.89; 27.36/28.0 = 0.98,
  27.36/28.85 = 0.95), so "inside every range at 0.89-0.98 of their midpoints" is arithmetically right; the
  "midpoint" reading depends on the 90% being central, which the abstract does not say. **partly verified**.
- **Registry wording** "`>95%`" (`data-raw/antiseizureRegistry.R:77`): the abstract says 95% / at least 95%;
  minor wording difference, not a numeric error (open question).
- "Reference range in the sense of the ILAE" (`R/drugs_cenobamate.R:226-227`): the ILAE framing is the repo's;
  the abstract only says reference, not therapeutic, range. Consistent.
