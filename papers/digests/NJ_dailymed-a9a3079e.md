---
file: NJ_dailymed-a9a3079e.pdf
pmid: none
doi: none
citation: "Methylergonovine Maleate Injection, USP, 0.2 mg/mL, American Regent, Inc. (NDC 0517-0740; ANDA 090193); DailyMed setid a9a3079e-b62b-4858-920e-d8f5cb38481e; label text revised August 2025, DailyMed record revised 3/2026 (fdaLabels.csv gives 2026-03-05)."
kind: label
drugs: [methylergonovine]
source_read: "text layer, all 12 pages read; no page image rendered, so no number was confirmed on a rendered page"
digest_by: Claude (unattended digest_run.py), 2026-11-27
checked_against: stanpumpR master e484ebda
verification: partly-verified
open_questions:
  - "[check] Every PK number below (F 78%, Cmax 5918 pg/mL at 0.41 h, Vdss/F 56.1 L, CL/F 14.4 L/h, t1/2 3.39 h) comes from the text layer only; R/drugs_methylergonovine.R:61-68 pins F 0.78 and the 0.41 h peak, so re-read the Pharmacokinetics paragraph on the rendered page."
  - "[source] The label gives no assay (RIA vs HPLC), no study citation, no n and no dose basis (maleate vs base) for its PK values, and the 78% 'during delivery' figure has no comparator; R/drugs_methylergonovine.R:61-75 uses it as F_IM for every IM dose. Only the original study report or the NDA review would settle this."
---

# American Regent methylergonovine injection label (ANDA 090193)

## Study
Not a study: a generic prescribing-information label (DailyMed), 1 mL single-dose vial, 0.2 mg methylergonovine maleate per mL, IM or IV. The PK paragraph cites no study, population size, assay or sampling scheme. Sections read: Description, Clinical Pharmacology (mechanism, pharmacodynamics, pharmacokinetics), Indications, Contraindications, Warnings, Precautions, Overdosage, Dosage and Administration, How Supplied, package label.

## Model and parameters
No compartmental model is given. Values stated (all from the Pharmacokinetics paragraph, text layer; the label gives no table):
- IV: rapid distribution from plasma to tissues within 2-3 min or less.
- Oral bioavailability about 60%; with IM injection during delivery, 78% (no comparator or method stated).
- Oral 0.2 mg tablet, fasting healthy women: Cmax 3243 +/- 1308 pg/mL at 1.12 +/- 0.82 h; Tmax about 3 h in postpartum women on continuous treatment.
- IM 0.2 mg: Cmax 5918 +/- 1952 pg/mL at 0.41 +/- 0.21 h. IM absorption about 25% greater than the tablet.
- IM: Vdss/F 56.1 +/- 17.0 L; CLp/F 14.4 +/- 4.5 L/h (absolute litres, not per kg).
- Plasma decline after IM biphasic, mean elimination half-life 3.39 h (range 1.5-12.7 h).
- Hepatic metabolism mostly; no hepatic or renal impairment studies.

```yaml
parameters:
  - {name: F_oral, value: 0.60, unit: fraction, source: "Pharmacokinetics paragraph", note: "reported about 60%"}
  - {name: F_IM_delivery, value: 0.78, unit: fraction, source: "Pharmacokinetics paragraph", note: "during delivery; no comparator or method stated"}
  - {name: Cmax_IM_0.2mg, value: 5918, unit: pg/mL, source: "Pharmacokinetics paragraph", note: "mean +/- 1952; assay not stated"}
  - {name: Tmax_IM, value: 0.41, unit: h, source: "Pharmacokinetics paragraph", note: "mean +/- 0.21"}
  - {name: Cmax_oral_0.2mg, value: 3243, unit: pg/mL, source: "Pharmacokinetics paragraph", note: "mean +/- 1308"}
  - {name: Tmax_oral, value: 1.12, unit: h, source: "Pharmacokinetics paragraph", note: "mean +/- 0.82; about 3 h postpartum"}
  - {name: Vdss_F_IM, value: 56.1, unit: L, source: "Pharmacokinetics paragraph", note: "mean +/- 17.0; absolute"}
  - {name: CL_F_IM, value: 14.4, unit: L/h, source: "Pharmacokinetics paragraph", note: "mean +/- 4.5; absolute"}
  - {name: t_half_elim, value: 3.39, unit: h, source: "Pharmacokinetics paragraph", note: "mean, range 1.5-12.7, after IM"}
```

## Pharmacodynamics and end points
Mechanism: direct action on uterine smooth muscle (tone, rate, amplitude of contractions). Onset: immediate IV; 2-5 min IM; 5-10 min oral. No ke0, t1/2ke0, tPeak or hysteresis; no EC50; no therapeutic or toxic concentration range (so no MEAC). Not an opioid. Dose: 0.2 mg IM (repeat every 2-4 h), or 0.2 mg IV over at least 60 s (IV not routine, hypertension/stroke risk); oral 0.2 mg three or four times daily for up to 1 week. Oral LD50 (mg/kg): mouse 187, rat 93, rabbit 4.5.

## Covariates
None quantified. Caution in hepatic or renal impairment (no studies); geriatric: no difference identified; pediatric: not established; contraindicated in pregnancy (uterotonic) but given after the placenta or at delivery of the anterior shoulder. CYP3A4 inhibitors should not be co-administered; inducers likely reduce effect.

## Caveats
No assay, study design, n, dose basis (maleate vs methylergonovine base) or reference is given. The 78% IM figure is labelled "during delivery" without a comparator, and is below the oral F (about 60%) only in the sense that both are different studies; the label also says IM absorption exceeds the tablet's by about 25%. CL/F and Vdss/F are apparent (divided by F).

## Used by stanpumpR
The context file records no locations (cited_in_repo false), but `R/drugs_methylergonovine.R` cites this label: its header (lines 89-94) names this American Regent label (ANDA 090193, setid a9a3079e...) as a filed copy whose PK numbers were compared with Drugs@FDA 006035s080 and found the same; the IM bioavailability (0.78) and time of peak (0.41 h) are read from the Methergine label, and the label's CL/F and Cmax are used as a comparison. `inst/extdata/fdaLabels.csv:117` lists the file.

## Verification against stanpumpR
- `R/drugs_methylergonovine.R:198` METHYLERGONOVINE_F_IM = 0.78 vs label "78%": **matches** (text layer). Note the label states it "during delivery", and the code applies it to every IM dose (header lines 176-178 says so).
- `R/drugs_methylergonovine.R:199` ka 1.7256 /h, chosen (header lines 66-68) to reproduce the label's tPeak 0.41 h: label value **matches**; I did not rerun the ODE to confirm that ka gives 0.41 h.
- Header lines 96-106: label CL/F 14.4 L/h vs de Groot-based 29.21/0.78 = 37 L/h; (derived: 37/14.4 = 2.6 fold, direction: label clearance is lower, so label concentrations are higher). The stated 3.4-fold peak (5.9 vs 1.75 ng/mL, derived: 5918/1750 = 3.4) and 2.6-fold area ratios are consistent with the label numbers read here. The model's own header and reference string already state this difference. **matches** (label values correctly transcribed: CL/F 14.4, Vdss/F 56.1, Cmax 5918 pg/mL = 5.9 ng/mL, unit conversion pg/mL to ng/mL correct).
- Header lines 183-187 "label gives onset only: immediate IV, 2 to 5 minutes IM": **matches**; tPeak 0, MEAC 0 and no band agree with the label giving no concentration range.
- Header line 63 / reference string at lines 256-257 cite Drugs@FDA 006035s080 (a different label); this file is the generic American Regent copy, which the header says carries the same PK numbers. I have not read 006035s080.
- Verdict partly-verified because no rendered page was read (see open questions).
