### The model

The model comes from Schipani and colleagues (*J Antimicrob Chemother* 2011;66:1332-1339, doi 10.1093/jac/dkr087). They studied 275 adults with HIV in therapeutic drug monitoring in Germany and London: 161 men and 114 women, aged 18 to 82 years and weighing 47 to 132 kg. Every patient had taken nevirapine for at least 4 weeks, most 200 mg twice daily.

The model has one compartment with first-order absorption. Its parameters are apparent (divided by the bioavailability, which is over 90%):

- **Absorption:** ka 1.20 /h.
- **Clearance at steady state:** CL/F 3.51 L/h at 72.5 kg, plus 0.018 L/h per kg of weight above 72.5, lower with the CYP2B6 variants (below).
- **Volume:** V/F 150 L.

The curve is total nevirapine in plasma; about 60% is bound to protein.

### Autoinduction, derived from the label

Nevirapine induces the enzymes that clear it. The label says its apparent clearance rises 1.5- to 2-fold over the first two to four weeks, and its half-life falls from about 45 hours after one dose to 25 to 30 hours. No published population model describes how fast this happens. Kappelhoff 2005, in the 2NN trial, estimated clearance separately in the first 14 days (2.02 L/h) and after 28 days (2.81 L/h), a ratio of 1.39, but not the rate between them, and its first period already includes patients partly induced. So stanpumpR derives the induction from the label:

- **Induced clearance:** Schipani's, measured after at least 4 weeks. With his volume its half-life is 29.6 hours, within the label's 25 to 30.
- **Uninduced clearance:** the clearance that gives the label's 45-hour single-dose half-life at the same volume, 1/1.52 of Schipani's. The fold, 1.52, is within the label's 1.5 to 2.
- **How fast it changes:** the enzyme turns over with a half-life of 6.3 days, so induction is 90% complete three weeks after dosing starts, the middle of the label's two to four weeks.
- **How much drug induces:** induction is near its maximum at any usual concentration (half-maximal at 0.1 mcg/mL), because both 200 and 400 mg a day induce fully.

The clearances in the generated tables on this page are the uninduced ones, Schipani's divided by 1.52.

The fold comes from the label. The enzyme's half-life and the concentration that half induces it are this derivation's choices, not measurements. The induction is carried through the whole dose table, so the troughs fall over the first weeks and the induction fades after the last dose. This is why the label starts with 200 mg once daily for 14 days: the uninduced patient clears the drug more slowly.

### CYP2B6

The **CYP 2B6** field in the Patient Profile changes the clearance:

- **Intermediate** takes Schipani's 516G>T heterozygote term, 0.5 L/h lower.
- **Poor** takes his 516T>T homozygote term, 1.3 L/h lower.
- **Normal, rapid and ultrarapid** are unchanged.

Schipani also found 1.4 L/h lower clearance in 983T>C heterozygotes (9 patients). The field cannot express that genotype, because a 983T>C carrier is an intermediate or a poor metaboliser depending on 516.

### Body size

Weight is the source's own covariate on clearance. It is evaluated at the pharmacokinetic weight when [the scaling switch](help:models/fat-free-mass) is on. It is held to the weights studied, 47 to 132 kg; below 47 kg the 47 kg clearance is scaled by (weight/47)<sup>0.75</sup>. For a 14.5 kg child that gives 1.26 L/h. Bienczak 2017 found 1.31 L/h for a typical 14.5 kg African child in 414 children, but its model cannot be rebuilt here because its equations are in a supplement not available to stanpumpR.

The volume has no size term in the source. It is scaled by fat-free mass and anchored at Schipani's cohort.

### Checks

These checks use the reference patient (72.5 kg) with [the scaling switch](help:models/fat-free-mass) off, against the label (section 12.3):

| | This model | Label |
|---|---|---|
| One 200 mg dose, peak (mcg/mL) | 1.26 at 3.7 h | 2 ± 0.4 at 4 h |
| 200 mg once daily for 14 days, then twice daily: trough on day 42 (mcg/mL) | 4.21 | 4.5 ± 1.9 on 400 mg a day |
| 400 mg once daily from the start: trough on day 42 (mcg/mL) | 3.63 | 4.5 ± 1.9 on 400 mg a day |

**Children:** on 150 mg/m² once daily for two weeks and then twice daily, the label reports mean troughs of 4 to 6 mcg/mL. On day 42 this model gives:

- 4.75 mcg/mL at 1 year and 9 kg.
- 4.94 mcg/mL at 5 years and 18 kg.
- 5.04 mcg/mL at 10 years and 30 kg.

The troughs agree. The single-dose peak is 37% low because Schipani's volume, 150 L, is large: 200 mg in 150 L cannot exceed 1.33 mcg/mL. The label's intravenous volume is 1.21 L/kg, about 85 L. Schipani's samples were mostly troughs from monitoring, which measure clearance well and the volume poorly. Only clearance measures a physiological process, so the model is used as published. Expect the peaks, especially of the first doses, to be lower than the patient's.

### Dose

Doses are entered in mg of nevirapine, as labelled:

- **Adults:** 200 mg once daily for the first 14 days, then 200 mg twice daily (or 400 mg once daily as the extended-release tablet, which is not modelled).
- **Children from 15 days:** 150 mg/m² once daily for 14 days, then 150 mg/m² twice daily, at most 400 mg a day.

The 14-day lead-in lowers the risk of rash. If dosing is interrupted for more than 7 days, the label restarts the lead-in.

### What is not modelled

Sex is not applied. The label reports 13.8% lower clearance in women, which Schipani tested and did not keep. Interactions are not modelled, so the curve is for a patient taking none of them:

- **Rifampin and other inducers** lower nevirapine.
- **Fluconazole** raises it.
- **Nevirapine itself** induces CYP3A and CYP2B6, lowering many other drugs.

### Safety

Nevirapine carries a boxed warning for severe, sometimes fatal, hepatotoxicity and skin reactions, mostly in the first 18 weeks. The risk is higher in women with CD4 counts above 250 cells/mm³ and men above 400. The concentration curve says nothing about this risk.

### A curve assumes every dose was taken

The model was fitted to monitoring samples, around doses whose times were recorded. A patient taking nevirapine at home who misses or delays doses will have less exposure than the curve shows. See [A curve assumes the drug was taken](help:cautions).

### What is not plotted

No band is drawn. A trough of 3 mcg/mL is the proposed minimum effective concentration (Schipani 2011), and 3 to 8 mcg/mL the trough range of a 2006 monitoring guideline (La Porte 2006, as quoted by Bienczak 2017). That guideline has not been read here, and its authors' range has not been validated in children.

### Pregnancy

Exposure may be lower late in pregnancy, but by how much is not settled:

- **Capparelli 2008:** in 26 women, the third-trimester AUC was 0.90 of postpartum, a difference that was not significant.
- **Lamorde 2010:** in 15 Ugandan women, exposure was about 20% lower.
- **Olagunju 2016:** in Nigerian women, clearance was higher only in carriers of a CYP2B6 variant allele, by 41 to 52%.
- **The label:** troughs range from no different to about 29% lower.

Nothing is changed when **Pregnant** is ticked.
