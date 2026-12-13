### The model

Davies and colleagues (1977, *Clin Pharmacol Ther* 21:593-601, doi [10.1002/cpt1977215593](https://doi.org/10.1002/cpt1977215593)) gave five healthy men 300 micrograms of clonidine hydrochloride, intravenously and, on another occasion, as tablets. They fitted each man's intravenous curve to two compartments. stanpumpR uses the average of each man's volumes and clearances per kilogram, which gives the paper's own mean clearance and volume:

- CL = 3.05 mL/min/kg; V1 = 0.51 L/kg; total volume 2.09 L/kg
- half-lives 7 minutes and 8.3 hours
- 75% of a tablet is absorbed

For the reference man (70 kg) the clearance is 12.8 L/h.

Davies printed no absorption rate. The rate is from Keränen and colleagues (1978, *Eur J Clin Pharmacol* 13:97-101), who gave the same dose to eight volunteers: an absorption half-life of 0.6 hours.

### Choices stanpumpR made

- **The dose is the hydrochloride**, as the US tablets are labelled. Davies analysed the doses as clonidine base, 86% of the hydrochloride, and the curve is of clonidine base.
- **A renal term that is an assumption.** The kidney clears about 60% of clonidine (Davies's renal clearance, 1.82 of 3.05 mL/min/kg). No study relating its clearance to renal function was found, so the model takes the renal share to be in proportion to the Cockcroft-Gault creatinine clearance, read from the Patient Profile's serum creatinine (a normal value for age and sex when that is blank), with the non-renal share unchanged. At a creatinine clearance of 12 mL/min clearance is 47% of normal and the terminal half-life about 17.5 hours. The label says the half-life rises to as much as 41 hours in severe renal impairment, against 12 to 16 hours normally, so in severe impairment the curve may still fall too fast.
- **Body size.** Every parameter is per kilogram, at stanpumpR's pharmacokinetic weight with **Adjust weight to fat-free mass** ticked and at total weight unticked.
- **The patch** (Catapres-TTS) is not modelled.
- **Adherence.** The volunteers took every dose under supervision. A patient at home may miss doses, and the curve assumes every dose entered was taken (see [Cautions](help:cautions)).

### The band

The shaded band is 0.2 to 2.0 ng/mL. The US label says the antihypertensive effect "is reached at plasma concentrations between about 0.2 and 2.0 ng/mL in patients with normal excretory function. A further rise in the plasma levels will not enhance the antihypertensive effect." Davies saw the fall in blood pressure lessen above 1.5 to 2 ng/mL.

### Checks

- **Davies 1977, the tablets:** a mean peak of 1.35 ng/mL at 1 hour. The model gives 1.09 ng/mL at 1 hour.
- **Keränen 1978:** a peak of 1.17 ng/mL at about 2 hours, and an elimination half-life of 7.7 hours, close to this model's 8.3. During 75 micrograms three times daily the level was 0.30 to 0.35 ng/mL; the model's average is 0.48.
- **The label** gives a peak in 1 to 3 hours and an elimination half-life of 12 to 16 hours, longer than either study found.
