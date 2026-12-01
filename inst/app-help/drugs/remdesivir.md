### The model

The model comes from Roberts and colleagues (*Clin Pharmacokinet* 2025, doi 10.1007/s40262-025-01496-2). They studied 33 adults hospitalised with COVID-19 in four Australian hospitals, all given the licensed regimen. The model was built in 25 of them (15 men and 10 women, aged 25 to 97 years, median 69; median weight 92 kg) and checked against the other 8. Patients with an eGFR below 30 mL/min/1.73 m² were excluded.

Remdesivir is a prodrug. Within minutes it is converted, through an intermediate, to its nucleoside metabolite [GS-441524](help:drugs/remdesivirGS441524), which carries most of the exposure and is drawn on its own panel. The model has one compartment for each:

- **Remdesivir:** clearance 105 L/h, volume 121 L, a half-life of 0.8 hours. A tenth of its clearance is renal, fixed by the source; the rest forms GS-441524, mole for mole.
- **GS-441524:** clearance 15.9 L/h at an eGFR of 80 mL/min/1.73 m², volume 429 L at 68.5 years (see [GS-441524](help:drugs/remdesivirGS441524)).

The curves are remdesivir and GS-441524 in plasma, in ng/mL.

### Covariates

The eGFR is the CKD-EPI 2021 estimate (without race, as the source cites) from the Patient Profile's serum creatinine, or from an assumed normal creatinine for the patient's age and sex when it is blank. Lower kidney function lowers GS-441524's clearance. Older age lowers its volume, so older patients have higher concentrations.

Below the studied eGFR of 34 the model extrapolates the same relation. GS-441524 is cleared by the kidneys, and the label reports its exposure rising in severe renal impairment.

### Body size

The source found no effect of weight or height. The clearances and volumes are therefore scaled by fat-free mass when [the scaling switch](help:models/fat-free-mass) is on. The scaling is anchored at the source's typical patient (92 kg, 69 years, BMI 30), who gets the published values.

Children, whom the label doses from birth, are an extrapolation.

### Checks

These checks are against the Veklury label (section 12.3, Table 13: 147 adults with COVID-19, 100 mg daily), for a 70-year-old man with a serum creatinine of 1 mg/dL (eGFR 81) and [the scaling switch](help:models/fat-free-mass) off. Each dose is entered as `100 mg qd`:

| GS-441524 at steady state | This model | Label |
|---|---|---|
| AUC over 24 h (ng·h/mL) | about 2700 | 2410 |
| Peak (ng/mL) | about 150 | 143 |
| Trough (ng/mL) | about 72 | 61.5 |

The source's own simulation at an eGFR of 80 and 70 years gives a day-5 trough of 0.26 µmol/L (76 ng/mL), which this model reproduces.

**Remdesivir's own peak is low:** about 670 ng/mL after 100 mg over 30 minutes, against the label's 2700. Roberts had remdesivir concentrations from only 12 patients, mostly well after the infusion, so the parent's volume is poorly determined. GS-441524, which carries the exposure, is not affected.

### Dose

Doses are entered in mg of remdesivir, as labelled:

- **Adults and children of 40 kg or more:** 200 mg intravenously on day 1, then 100 mg once daily, each over 30 to 120 minutes. Enter an infusion as a rate (for example 200 mg/hr at 0 and 0 mg/hr an hour later). A daily dose entered as `mg qd` is given as a bolus: it draws GS-441524 almost as the infusions do, but remdesivir's own brief peak comes too early and too high.
- **Children under 40 kg:** 5 mg/kg on day 1, then 2.5 mg/kg daily; newborns and infants under 3 kg take half those doses.

The label's courses are 3 days for a patient not in hospital at high risk of progressing; 5 days in hospital, extended up to 10 if the patient does not improve; and 10 days on invasive mechanical ventilation or ECMO.

### What is not modelled

The following are not modelled:

- **GS-704277:** the intermediate metabolite.
- **GS-443902:** the active triphosphate inside cells.
- **The vehicle:** sulfobutylether-β-cyclodextrin, which accumulates in renal impairment.
- **Hepatic impairment and interactions.**

### What is not plotted

No band is drawn. Roberts compared GS-441524 with in vitro EC50 and EC90 values corrected for protein binding (0.08 to 5.6 and 0.71 to 3.9 µmol/L). These depend on the variant, the cells and the assay, and no exposure-response relation in patients is established.
