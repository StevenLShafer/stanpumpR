---
file: NJ_dailymed-3f04ca06.pdf
citation: "Methergine (methylergonovine maleate) tablets, USP 0.2 mg; Lupin Pharmaceuticals, Inc.; ANDA 091577; DailyMed setid 3f04ca06-fe52-46d6-96cd-2e77ef6fa36f; label issued 01/2016, revised 3/2024 (repo catalogue date 2024-03-22)."
kind: label
drugs: [methylergonovine]
source_read: "text layer of the whole label (all sections: Clinical Pharmacology, Warnings, Precautions, Overdosage, Dosage and Administration, package data). No page image was rendered; the label's page numbers are not given because the text layer carries none, so sections are cited by name."
digest_by: Claude (unattended digest_run.py), 2026-11-27
checked_against: stanpumpR master e484ebda
verification: partly-verified
open_questions:
  - "[source] The label's 78% intramuscular bioavailability, 0.41 h peak and 5918 pg/mL peak are given for an unnamed study ('during delivery' for the 78%) with no n, assay or dose basis (Clinical Pharmacology section). R/drugs_methylergonovine.R:61-75,197-198 uses 0.78 and ka from the 0.41 h. The original study would settle whether 78% is delivery-specific and whether it applies to non-delivery patients."
  - "[source] The label gives no assay for its concentrations; R/drugs_methylergonovine.R:96-106 suspects a radioimmunoassay (hypothesis). The cited primary studies would settle it."
---

# Methergine tablets label (Lupin, ANDA 091577), 2024

## Study
Generic of Methergine tablets (0.2 mg methylergonovine maleate), oral. The label also carries the old Novartis text for intramuscular and intravenous use in Dosage and Administration. Indication: routine management of uterine atony, haemorrhage and subinvolution after placental delivery. Not a study; the PK text summarises unnamed studies in fasting healthy women and in postpartum women.

## Model and parameters
All from the Clinical Pharmacology section:
```yaml
parameters:
  - {name: oral_bioavailability, value: 0.60, unit: fraction, source: "Clinical Pharmacology", note: "about 60%, no accumulation on repeated doses"}
  - {name: IM_bioavailability_during_delivery, value: 0.78, unit: fraction, source: "Clinical Pharmacology", note: "increased to 78% during delivery; no comparator stated"}
  - {name: Cmax_oral_0.2mg, value: 3243, unit: pg/mL, source: "Clinical Pharmacology", note: "mean, SD 1308; fasting healthy women"}
  - {name: Tmax_oral_0.2mg, value: 1.12, unit: h, source: "Clinical Pharmacology", note: "SD 0.82"}
  - {name: Cmax_IM_0.2mg, value: 5918, unit: pg/mL, source: "Clinical Pharmacology", note: "mean, SD 1952"}
  - {name: Tmax_IM_0.2mg, value: 0.41, unit: h, source: "Clinical Pharmacology", note: "SD 0.21"}
  - {name: Vdss_over_F, value: 56.1, unit: L, source: "Clinical Pharmacology", note: "SD 17.0; route not stated"}
  - {name: CLp_over_F, value: 14.4, unit: L/h, source: "Clinical Pharmacology", note: "SD 4.5; route not stated"}
  - {name: t_half_elimination, value: 3.39, unit: h, source: "Clinical Pharmacology", note: "mean, range 1.5-12.7; biphasic decline"}
  - {name: Tmax_oral_postpartum_continuous, value: 3, unit: h, source: "Clinical Pharmacology", note: "approximate; delayed GI absorption possible"}
```
Other statements: distribution from plasma to tissues within 2-3 minutes or less after IV; tablet absorption equals that of the IM solution given orally; IM solution about 25% greater extent than the tablet; oral absorption of the solution dose-proportional over 0.1, 0.2, 0.4 mg. Elimination mostly hepatic; low oral F attributed to first-pass. No AUC, assay, dose basis (salt vs base) or sampling design is given. Concentrations are in pg/mL (not ng/mL).

## Pharmacodynamics and end points
Direct uterine smooth-muscle action: onset immediate IV, 2-5 min IM, 5-10 min oral. No ke0, tPeak, EC50 or concentration-effect relationship, no therapeutic or toxic concentration range. Overdose: oral LD50 mouse 187, rat 93, rabbit 4.52 mg/kg; children ingested up to 2 mg without apparent harm.

## Covariates
None quantified. Caution with hepatic or renal impairment (no data); geriatric and paediatric data absent. CYP3A4 inhibitors should not be co-administered (inducers likely reduce effect).

## Caveats
Studies unnamed, no n, assay, or dose basis. Mean peak and CL/F figures come from an unspecified assay. Pregnancy: contraindicated.

## Used by stanpumpR
No `locations` in the context. The repo catalogues this file as the tablet label (inst/extdata/fdaLabels.csv:116) and R/drugs_methylergonovine.R:89-94 states that the tablet and injection label PK numbers were compared with Drugs@FDA 006035s080 and are the same. The model's F_IM 0.78 and ka (to the 0.41 h peak) are read from the Methergine label (R/drugs_methylergonovine.R:61-75,197-198; test-drugs-methylergonovine.R:53,61-62).

## Verification against stanpumpR
- IM F 0.78 (drugs_methylergonovine.R:198): **matches** the label's 78%. Note the label ties it to delivery; the code applies it to every IM dose and says so (header lines 176-178).
- IM peak 0.41 h (header line 68-69; test line 62): **matches** the label's Tmax 0.41 h. I did not recompute ka 1.7256/h from the model.
- Label Cmax 5918 pg/mL (5.9 ng/mL): matches the header's 5.9 ng/mL; the header states the model predicts 1.75 ng/mL.
- Label CL/F 14.4 L/h and Vdss/F 56.1 L: header (lines 98-100) quotes 14.4 L/h correctly. The model's women's IV values (CL 22.2 L/h, Vss 50.8 L, de Groot 1995) differ from the label: label CL/F is lower (concentrations higher) than de Groot's measured CL, a difference the code header already records; direction: label is against de Groot's women, as the header states. The label's CL/F divides by an unstated F, so it is not comparable with an IV CL.
- Label half-life 3.39 h versus the model's beta t1/2 1.94 h (de Groot): the label's is longer; not discussed in the header. Cannot say why (assay or sampling duration not given).
- Oral route absent from the model by design (header lines 77-87); label's oral F 60% and Cmax 3243 pg/mL are not used.
- Header says label PK numbers match 006035s080: this PDF's numbers match those quoted in the header; I did not open 006035s080.
