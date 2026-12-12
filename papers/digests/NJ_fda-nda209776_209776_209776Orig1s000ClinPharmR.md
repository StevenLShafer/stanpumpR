---
file: NJ_fda-nda209776_209776_209776Orig1s000ClinPharmR.pdf
pmid: ""
doi: ""
citation: "FDA CDER. Clinical Pharmacology and Biopharmaceutics Review(s), NDA 209776 (Vabomere, meropenem and vaborbactam, Rempex), file 209776Orig1s000ClinPharmR: review addendum (Reference ID 4137607; Wei, Jang, Florian, Zhuang, Reynolds) and the clinical pharmacology review of 7 June 2017 (Reference ID 4108785)."
kind: review
drugs: [meropenem]
source_read: "partial, for the meropenem population PK model. 147 pages, text layer. Read: the addendum (PDF p1-10, its Table 2 on PDF p5); section 4.2, Population PK Analysis (PDF p63-71), with Table 4.2-1 (PDF p64), the model text and Figure 4.2-3 (PDF p66), equations (1)-(3) and Table 4.2-2 (PDF p67), and the reviewer's comments and Table 4.2-3 (PDF p70-71). Tables 4.2-1 and 4.2-2 and PDF p66 read on page images (Table 4.2-1 is an image with no text layer). Vaborbactam, the clinical efficacy sections, the PK/PD target attainment and the label review were not read. Downloaded from Drugs@FDA in Chrome, 2026-12-10."
digest_by: Claude Opus 5.5, 2026-12-10
checked_against: stanpumpR master d58dbbb0
verification: matches
open_questions:
  - "[check] R/drugs_meropenem.R:119-131 anchors CL and CLd at Trang 2021's Table 1 (431 subjects), saying the review model's own cohort is 'not printed apart (the review, read for its equations, is not archived)'. The review is now archived, and its Table 4.2-1 (PDF p64) prints the analysis population of the meropenem and vaborbactam models: 404 subjects, medians 52.0 years, 75.0 kg, 168 cm, BSA 1.83, 180 men (45%) and 224 women; the meropenem data set is 386 of them. Against MEROPENEM_COHORT (53 years, 75 kg, 168 cm, 192 men and 239 women) only the age and the counts differ, so the anchor would barely move; the comment is what is out of date."
  - "[check] The reviewer's own assessment (PDF p70) is that the pcVPC 'over-predicts exposure in subjects with normal renal function and mild renal impairment', and that the eGFR <= 30 cut-off for the lower CLNR 'appeared arbitrary' and makes total CL drop sharply there (Table 4.2-3: 3.62 L/h at 30, 6.54 at 35). The header's THE STEP AT AN eGFR OF 30 keeps the step as printed; neither it nor inst/app-help/drugs/meropenem.md mentions the FDA's reservations."
  - "[source] Table 4.2-2 prints the residual error as 'Plasma proportional error 0.0388' and 'Plasma additive error 0.0213' without saying whether they are variances (NONMEM SIGMA; then about 19.7% and 0.146 mg/L as SDs) or SDs. Trang 2021's Table S1 prints the same numbers, equally unlabelled."
  - "[source] Table 4.2-2 prints the 44.8% IIV on the row 'CL'; Trang 2021's Table S1, the same model, prints it on 'CLr,max'. Which the eta multiplies (total CL or only the renal maximum) changes how the variability scales with renal function."
---

# FDA 2017: Vabomere (meropenem and vaborbactam) clinical pharmacology review

## Study
Section 4.2 (PDF p63-64). The applicant's population PK report (Study 00373-1) pooled two phase 1 and two phase 3 studies: **501**, 98 healthy subjects given meropenem 1 or 2 g with vaborbactam as single or multiple infusions (cohort 6, given over 1 h, excluded); **504**, 40 subjects with normal function or mild, moderate or severe renal impairment or ESRD (eGFR < 10 by MDRD; hemodialysis before and after a dose), single 1 g of each; **505**, 271 patients with cUTI or acute pyelonephritis, 2 g of each q8h over 3 h (1 g in 31 with renal impairment), samples on day 1 within 0.5 h and 2-3 h after the infusion and on day 3 and the end of IV therapy; **506**, the first 23 patients with suspected carbapenem-resistant Enterobacteriaceae infections at the interim analysis. Plasma and urine.

Table 4.2-1 (PDF p64), all 404: median age 52.0 years (18-92), BMI 26.1, BSA 1.83 m2, height 168 cm (148-193), **eGFR 90.9 mL/min/1.73 m2 (4.80-241)**, weight 75.0 kg (40.1-177); 180 men (45%), 224 women. The meropenem data set: **386 subjects, 4,172 plasma** and 834 urine concentrations (84 subjects).

## Model and parameters
Two compartments, zero-order input, first-order elimination (PDF p66). The renal clearance is a Hill function of MDRD eGFR plus an intercept for CLNR (IIV on CL fell from 82.3% to 59.3% with it, against 78.8% linear and 69.8% power). Weight was significant on Vc and Vp, not on CL; CLNR is proportionally lower at eGFR <= 30 mL/min/1.73 m2 (RGRP = 1), because CL was over-predicted in study 504's severe and ESRD subjects; age was added on CL. Equations (1)-(3) (PDF p67):

    CLt = (3.78 (1 - RGRP) + 3.78 x RGRP x 0.349 + 6.60 eGFR^1.94 / (40.8^1.94 + eGFR^1.94)) x (AGE/58)^-0.430
    Vc = 17.4 (WTKG/80)^0.487        Vp = 2.50 (WTKG/80)^0.324        CLd 1.52 L/h

The text calls the shift "a reduction in the CLNR clearance by 35%" (PDF p67); the equation and the table make 0.349 the fraction kept, a 65% reduction.

```yaml
parameters:
  - {name: CLNR, value: 3.78, unit: L/h, source: "Table 4.2-2 (PDF p67)", note: "%SEM 5.60; x 0.349 at eGFR <= 30 (%SEM 11.2)"}
  - {name: CLr,max, value: 6.60, unit: L/h, source: "Table 4.2-2", note: "%SEM 8.60"}
  - {name: eGFR50, value: 40.8, unit: mL/min/1.73 m2, source: "Table 4.2-2", note: "%SEM 13.7"}
  - {name: Hill, value: 1.94, unit: "", source: "Table 4.2-2", note: "%SEM 9.90"}
  - {name: age exponent on CL, value: -0.430, unit: "", source: "Table 4.2-2; equation (1)", note: "%SEM 14.4; reference 58 years"}
  - {name: Vc, value: 17.4, unit: L, source: "Table 4.2-2", note: "%SEM 4.00; x (WTKG/80)^0.487 (%SEM 31.8)"}
  - {name: CLd, value: 1.52, unit: L/h, source: "Table 4.2-2", note: "%SEM 12.6"}
  - {name: Vp, value: 2.50, unit: L, source: "Table 4.2-2", note: "%SEM 7.30; x (WTKG/80)^0.324 (%SEM 37.0)"}
```

Table 4.2-3 (PDF p71, the reviewer's analysis, age ignored): total CL 1.32 L/h at eGFR 0, 3.62 at 30, 6.54 at 35, 9.37 at 100, 9.64 at 120.

The addendum (PDF p4-5) refits the model to study 504 alone with the hemodialysis subjects added and a hemodialysis clearance: CLNR 2.62 L/h, Hill 1.75, Vc 12.1 L, Q 2.83 L/h, Vp 3.59 L, ESRD shift 0.568, CLHD 7.9 L/h (CLr,max, eGFR50 and the covariate exponents fixed). It was used for the timing of dialysis, not as the population model.

### Variability
"Interindividual variability was described for the following parameters using a log-normal parameter distribution: CL, Vc, and Vp"; "a combined additive plus proportional error model" for plasma and urine (PDF p66). Table 4.2-2 prints the IIV as %CV. No covariance, between-occasion variability or shrinkage is reported.

```yaml
variability:
  iiv:
    - {parameter: CL, value: 44.8, scale: "%CV", form: exponential, source: "Table 4.2-2 (PDF p67)", note: "%SEM 15.7; printed on the CL row (Trang 2021 Table S1 prints it on CLr,max)"}
    - {parameter: Vc, value: 44.3, scale: "%CV", form: exponential, source: "Table 4.2-2", note: "%SEM 23.5"}
    - {parameter: Vp, value: 11.6, scale: "%CV", form: exponential, source: "Table 4.2-2", note: "%SEM 19.9"}
    - {parameter: CLd, value: "none", scale: "", form: "", source: "Table 4.2-2; PDF p66", note: "no IIV"}
  correlation: []      # not reported
  iov: []              # not reported
  residual:
    - {type: proportional, value: 0.0388, scale: "as printed (variance or SD not stated)", source: "Table 4.2-2", note: "plasma; %SEM 5.60"}
    - {type: additive, value: 0.0213, scale: "as printed (variance or SD not stated; mg/L basis)", source: "Table 4.2-2", note: "plasma; %SEM 11.2"}
    - {type: proportional, value: 0.210, scale: "as printed", source: "Table 4.2-2", note: "urine; %SEM 19.5"}
    - {type: additive, value: 0.0575, scale: "as printed", source: "Table 4.2-2", note: "urine; %SEM 50.1"}
  shrinkage: []        # not reported
```

## Pharmacodynamics and end points
PK/PD target attainment (45% fT>MIC for meropenem) is reviewed elsewhere in the document and was not read for this card.

## Covariates
MDRD eGFR (Hill, with a step in CLNR at 30), age on CL, weight on Vc and Vp. Weight was not significant on CL.

## Caveats
The reviewer's comments (PDF p70): the pcVPC over-predicts exposure at normal and mildly impaired renal function, so exposure there may be lower than the model predicts; the eGFR 30 cut-off is arbitrary and makes total CL fall by 2.9 L/h between 35 and 30. Only 23 of study 506's patients were in this data set (Trang 2021 refitted with all 50).

## Used by stanpumpR
- R/drugs_meropenem.R:1-44 - the source, the four studies, equations (1)-(3) and Table 4.2-2, the 35%/65% slip.
- R/drugs_meropenem.R:46-55 - why this model rather than Trang 2021's final one.
- R/drugs_meropenem.R:82-88 - the step at an eGFR of 30.
- R/drugs_meropenem.R:148-184 - constants and meropenemClearance().
- R/drugs_meropenem.R:199-254 - the parameter set and reference string.
- inst/app-help/drugs/meropenem.md:3-8 - model narrative.
- tests/testthat/test-drugs-meropenem.R:13-43 - the equations and the shift.

## Verification against stanpumpR
Checked against master d58dbbb0, on the archived PDF.
- CLNR 3.78, shift 0.349 at eGFR <= 30, CLr,max 6.60, eGFR50 40.8, Hill 1.94, age (AGE/58)^-0.430, Vc 17.4 (WT/80)^0.487, CLd 1.52, Vp 2.50 (WT/80)^0.324: R/drugs_meropenem.R:32-35, :149-162; equations (1)-(3) and Table 4.2-2. Match.
- RGRP 1 at eGFR <= 30, 0 above (the code's `egfr <= MEROPENEM_EGFR_LOW`): PDF p67. Match.
- The prose's "by 35%" against the equation's 0.349 (:37-44): PDF p67. Match.
- Source attribution "Study 00373-1 Report, Page 51, Table 10" (:13-14): PDF p67. Match. The header's "review pages 55-57" are printed pages 56-57 (PDF p66-67).
- The model's clearance at eGFR 100 (9.4 L/h at 58 years, 3.78 + 5.66, :59-61) agrees with the reviewer's Table 4.2-3 (9.37). Match.
- The variability is not used by the code; recorded above for the Bayesian update.
