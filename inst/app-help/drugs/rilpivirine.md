### The model

Rilpivirine's parameters come from the population model of Aouri and colleagues (*Antimicrob Agents Chemother* 2017;61:e00899-16, doi 10.1128/AAC.00899-16). It was fitted to 325 plasma concentrations from 249 adults with HIV-1 in routine therapeutic drug monitoring at six Swiss centres, all at steady state on 25 mg once daily, taken with emtricitabine and tenofovir disoproxil fumarate in one tablet. Most patients gave a single sample, drawn 1.25 to 36 hours after their last dose. The patients were 22 to 80 years old (median 46) and weighed 42 to 112 kg (median 74); 73% were men.

The model has one compartment, with apparent (oral) parameters and a **zero-order absorption**: each dose enters the model at a constant rate for 4 hours, so the peak falls at the end of those 4 hours. The parameters are apparent, divided by a bioavailability that has never been measured, so this is the model's input, not the amount that reaches the circulation. First-order absorption and a lag did not fit the data better.

- **Clearance:** CL/F 11.7 L/h.
- **Volume:** V/F 401 L.
- **Absorption:** zero order over 4 hours (a mean absorption time of 2 hours).

No covariate was retained. Women's clearance was 13% lower, but the difference was not statistically significant. None of the genotypes tested (CYP3A4, CYP3A5, CYP2C19, UGT1A1 and UGT1A4) improved the fit.

### The half-life is too short

The model's half-life is 24 hours. The Edurant label gives about 50 hours. The authors explain the difference by their design: most samples were drawn within 28 hours of a dose, which cannot show the slow return of drug from the tissues. A two-compartment model of the phase 3 trials had a volume of 1,064 L, against 401 L here.

So for the typical patient the curve fits a dosing interval at steady state and is too fast on either side of it. Accumulation over the first week and the fall after the last dose are drawn too quickly, and a missed dose lowers the typical trough further than the label's longer half-life implies. Clearance varies between patients (33% in the source), so any one patient may sit above or below the curve.

### Checks

The authors simulated an average trough of 69 ng/mL at steady state on 25 mg once daily, with between-patient variability. The typical patient of this model has a trough of 65 ng/mL and a peak of 117 ng/mL 4 hours after the dose, and an AUC over the day of 2,137 ng·h/mL. The label's phase 3 trials in previously untreated adults (n = 679) report a median AUC of 2,096 ng·h/mL and a median trough of 73 ng/mL. The trough here is 11% lower, in the direction the short half-life predicts. The label puts the peak "within 4–5 hours".

### Food

Edurant is taken with a meal. Fasting lowers exposure by about 40%, and a protein drink alone by about 50% (label). The source recorded neither food nor whether doses were missed. Its parameters come from outpatients taking the drug as they did, but the curve assumes every dose entered was taken, so a patient who misses doses may have less drug than it shows. It is the typical patient's curve: any one patient's clearance differs, and their levels may sit above or below it.

### Dose

"Each EDURANT 25 mg tablet contains 27.5 mg of rilpivirine hydrochloride, which is equivalent to 25 mg of rilpivirine." The source dosed the labelled 25 mg, so doses are entered as labelled, in mg of rilpivirine. Edurant PED (2.5 mg tablets for oral suspension, for children) and the long-acting injection given with cabotegravir (Cabenuva) are different products, not described by this model.

### Body size

The source has no size covariate, so its values belong to its own patients. With [the scaling switch](help:models/fat-free-mass) on, the model is scaled by fat-free mass from the cohort's median patient (74 kg, 175 cm, 46 years); a patient like the cohort's receives the published values. With the switch off, every patient receives them.

### Not modelled

- **Interactions.** Rilpivirine is cleared by CYP3A. The label contraindicates strong inducers such as rifampin and carbamazepine, and proton-pump inhibitors, which reduce absorption.
- **Unbound rilpivirine.** It is 99.7% bound, mainly to albumin.
- **Children.** The source studied adults only.

### No band

No therapeutic range is established. In the phase 3 trials ECHO and THRIVE, patients with a baseline viral load below 100,000 copies/mL whose trough was under 44 ng/mL (the lowest quartile) had about twice as many virological failures as those above 123 ng/mL, as Aouri and colleagues quote; a minimum of 50 ng/mL has been proposed from that. Studies also compare troughs with 12 ng/mL, the protein-adjusted concentration that inhibits 90% of viral replication in cell culture. Neither is a therapeutic range, and neither is drawn.
