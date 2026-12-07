---
file: DOI_10.1055_s_0033_1353293.pdf
pmid: null
doi: 10.1055/s-0033-1353293
citation: "Laib AK, Böttcher M, Hiemke C, Havemann-Reinecke U. Therapeutic drug-monitoring for opiate-dependent patients receiving buprenorphine for substitution. Pharmacopsychiatry 2013;46(6):A32 (congress abstract, 28th AGNP Symposium)."
kind: other
drugs: [buprenorphine]
source_read: "page images (PDF page 1 of 1, rendered at scale 2.5) and text layer; the archived file is a printout of the publisher's abstract web page, whose Conclusions stop after 'Sin[...]'"
digest_by: Claude Opus 5.5 (unattended digest_run.py), 2026-12-07
checked_against: stanpumpR master 6cc0370d
verification: discrepancy
open_questions:
  - "[decision] inst/extdata/therapeuticRanges.csv:43 (notes) cites this work as 'Laib 2024'. It is a 2013 congress abstract: Hart 2026 (PMID_42392224) writes 'Laib et al. 2024' in its Table 5 text but its reference 769 is this 2013 abstract. Correct the year in the notes to 2013 (and say Hart's in-text year is wrong)?"
  - "[source] The Conclusions are cut off on the publisher's page after 'Sin'; the full abstract (printed supplement, Pharmacopsychiatry 2013;46(6):A32) would show what the authors concluded about the 0.7 to 1.6 ng/mL range."
  - "[source] The abstract does not say whether its percentages (10% within, 40% above, 50% below the range; 65% below guideline doses) are of the 20 samples or the 13 patients; they fit 20 samples (2, 8, 10 and 13 of 20), not 13 patients. Units of the dose-corrected range (0.03 to 1.18) are not printed. The full abstract or a later full paper would settle both."
---

# Laib 2013: buprenorphine trough levels in substitution therapy (TDM abstract)

## Study
Congress abstract, one page (PDF page 1; journal page A32). Retrospective analysis of routine TDM samples.
- 20 buprenorphine plasma levels from 13 patients under buprenorphine maintenance therapy for opiate dependence;
  77% male (derived: 10 of 13); age 40 ± 16 y (mean ± SD); weight not given.
- Buprenorphine alone 62% (derived: 8/13) or with naloxone 38% (derived: 5/13). No concomitant illegal opiate use at
  sampling.
- Dose 2 to 10 mg/day, mean 6.3 ± 3.2 mg/day; 65% below the guideline dose of 8 to 16 mg/day. Route not stated
  (presumably sublingual; not said). Dosing interval not stated.
- Sampling: trough, at steady state. Matrix: plasma. Assay not described. No timing beyond "trough" is given.

## Model and parameters
No pharmacokinetic model and no PK parameters: this is a descriptive TDM study.
```yaml
parameters: []  # no PK parameters; observed concentrations only, recorded below
observations:
  - {name: trough plasma buprenorphine, value: "0.2 to 7.3", unit: ng/mL, source: "PDF p1 Results", note: "range of 20 samples, 13 patients, 2 to 10 mg/day"}
  - {name: dose-corrected level, value: "0.03 to 1.18", unit: "not printed (presumably ng/mL per mg/day)", source: "PDF p1 Results", note: range}
  - {name: preliminary reference range quoted, value: "0.7 to 1.6", unit: ng/mL, source: "PDF p1 Introduction", note: "quoted from earlier work, source not named in the abstract"}
```

## Pharmacodynamics and end points
- Opioid audit: **no MEAC**, no minimum analgesic concentration (the population is opioid-dependent patients on
  substitution, not analgesia); **no ke0, t½ke0, tPeak or hysteresis**; **no potency or equianalgesic ratio**.
- Plasma levels correlated with dose (p = 0.007). Against the preliminary TDM range of 0.7 to 1.6 ng/mL (plasma;
  total vs free not stated): 10% within, 40% above, 50% below (denominator unclear, see open questions).
- No side effects or withdrawal symptoms were recorded in the charts at the time of sampling (retrospective chart
  review, not a structured rating).

## Covariates
Dose only (significant correlation). No others examined in the abstract.

## Caveats
- Abstract only, and truncated: the Conclusions are missing.
- Small (13 patients), retrospective, mostly below guideline doses (mean 6.3 mg/day), so it says little about
  levels at 8 to 24 mg/day.
- No assay, no dosing interval, no route, no weights; dose-corrected values printed without units.
- Not a pharmacokinetic study in the usual sense: single trough samples from routine monitoring.

## Used by stanpumpR
- `inst/extdata/therapeuticRanges.csv:43` (context file says :42; line 43 counting the header as line 1), buprenorphine
  row, `notes` column: the guideline's range (Hart 2026, 0.5 to 2.5 ng/mL serum, 24 h after a dose) is said to come
  from pharmacokinetic studies "(Laib 2024, Vierke 2020, Elarabi 2022)".

## Verification against stanpumpR
- **Identity and year — discrepancy (minor, inherited).** The notes say "Laib 2024". Hart 2026's Table 5 text
  (`_build/text/PMID_42392224.txt`, buprenorphine row) also says "Laib et al. 2024", but its reference 769 is this
  abstract, dated 2013 (Pharmacopsychiatry 2013;46). The repo copied Hart's in-text year. No 2024 Laib buprenorphine
  paper is in the archive.
- **What the paper supports — partly.** The notes correctly report what Hart says (the range rests on PK studies
  including this one). The abstract itself is a retrospective trough-level TDM study, not a PK study; it quotes a
  preliminary range of 0.7 to 1.6 ng/mL (plasma) and found troughs of 0.2 to 7.3 ng/mL at 2 to 10 mg/day. It does
  not derive 0.5 to 2.5 ng/mL, does not say "24 h", and used plasma, where the CSV row says serum (the matrix is
  Hart's). The "troughs of 0.7 to 1.4 ng/mL at 8 to 24 mg/day" in the same note are attributed to Laffont 2022, not
  to this abstract, which is right.
- **Band** (0.2 to 1 ng/mL effect site, analgesic, from McQuay 1980): unrelated to this paper; not checked here.
- **PK model** (`R/drugs_buprenorphine.R`): the abstract has no PK parameters and no sample times, so there is
  nothing to compare.
- Units: ng/mL throughout, as in the CSV; no conversions involved.
