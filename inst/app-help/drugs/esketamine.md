### The model

Esketamine is S(+)-ketamine, one of the two enantiomers of the library's racemic [ketamine](help:drugs/ketamine). Its parameters are from Perez-Ruixo and colleagues (*Clin Pharmacokinet* 2021;60:501-516, [doi:10.1007/s40262-020-00953-4](https://doi.org/10.1007/s40262-020-00953-4)). They pooled 13 of Janssen's studies of the Spravato nasal spray: 820 people aged 18 to 86 years, 564 of them with treatment-resistant depression, and 18 healthy subjects who received 28 mg intravenously, 84 mg nasally and 84 mg by mouth on separate occasions.

The drug distributes into two peripheral compartments and is eliminated only in the liver. The central compartment exchanges with a hepatic compartment at the liver's blood flow, and the drug is metabolised there, mostly to noresketamine. Without covariates:

- central volume 192 L, peripheral volumes 143 and 417 L, intercompartmental clearances 84.3 and 37.6 L/h;
- hepatic flow 151 L/h, hepatic volume 101 L, intrinsic clearance 392 L/h;
- so 72% of the drug reaching the liver is extracted, and the plasma clearance is 109 L/h.

The paper's text gives 114 L/h, from the extraction ratio rounded to 0.71. Because the liver is a compartment of its own, an intravenous bolus falls with four exponentials rather than the three the library's other models have. It is solved exactly, by the same matrix-exponential engine as enalapril's transit chain.

### The nasal spray

Spravato is a 28 mg device, two sprays, one in each nostril. A dose is entered in **mg IN** and given as devices **5 minutes apart**, as the label instructs, starting at the time entered: 56 mg is two devices at 0 and 5 minutes, 84 mg three at 0, 5 and 10. Of each device:

- part is absorbed through the nose straight into the blood, with a mean absorption time of 20 minutes: 54% of the first device, and 38% less (33%) of each device after it, which the authors attribute to esketamine's own constriction of the nasal vessels;
- the rest is swallowed. Of that, 64% survives the gut and is absorbed into the liver (a mean absorption time of 1.2 hours), where most of it is extracted on its first pass.

So 63% of a 28 mg dose reaches the blood, and 54% and 51% of 56 mg and 84 mg, as the paper reports; the Spravato label gives about 48% on average. The label puts the peak 20 to 40 minutes after the last spray; here it is 34 to 36 minutes after the last device. A dose that is not a multiple of 28 mg ends with a partial device. The model reproduces the paper's own predicted peaks and 24-hour exposures (its Table 4) within 1% for 28, 56 and 84 mg, at every race and age it lists.

### Covariates

- **Age.** Hepatic blood flow falls by 21.9 L/h for each decade over 60, held at the oldest age studied, 86. At 70 the peak is about 2% higher and the 24-hour exposure about 9% higher (the paper's Table 4).
- **Race.** With an Asian race chosen in the Patient Profile, the liver's metabolism other than to noresketamine is 64% slower. Because extraction is limited by blood flow, plasma clearance falls only to 103 L/h. Noresketamine's clearance is 19% lower. With *Asian: Japanese*, 34% more of each device is absorbed through the nose, so the peak is about 30% higher.
- **Weight and sex** were tested and not retained. The values are scaled by fat-free mass from the library's 70 kg reference man, because the study pooled several countries and printed no height. Volumes take the fat-free-mass ratio and the flows and clearances its 0.75 power. The liver's flow and intrinsic clearance scale together, so its extraction does not change with size.

Doses are entered as esketamine base, as Spravato is labelled.

### Effect site

The effect site peaks **3 minutes** after an intravenous bolus, the same as the library's racemic ketamine. Perez-Ruixo measured no effect, and Sigtermans 2009, which did, did not estimate an equilibration rate: its effects followed the plasma concentration closely. The 3 minutes is an assumption, as it is for ketamine, kept on review in November 2026. The rate is solved on the four-exponential model itself, so the curve drawn peaks at 3 minutes.

### Why esketamine is not drawn with the ketamine model

Esketamine given alone is cleared faster than the S(+)-enantiomer in racemic ketamine, because R(-)-ketamine slows the elimination of S(+)-ketamine when the two are given together. Ihmsen and colleagues measured this in the same volunteers, given each in turn (*Clin Pharmacol Ther* 2001;70:431-438): S(+)-ketamine alone was cleared at 26.3 mL/kg/min, the S(+)-enantiomer within the racemate at 18.5. The library's racemic [ketamine](help:drugs/ketamine), Ihmsen's racemic model, is cleared at 62 L/h at 70 kg, against esketamine's 109. So at steady state the racemic model would predict esketamine concentrations about 1.75 times too high for a given infusion rate.

### Noresketamine

[Noresketamine](help:drugs/noresketamine), formed in the liver, is drawn on a row of its own.

### Typical concentrations

No band is drawn: no therapeutic concentration range is established. After 28, 56 and 84 mg nasally, the typical peaks are about 44, 73 and 101 ng/mL (0.044 to 0.101 mcg/mL), 36 to 44 minutes after the first device. Noresketamine peaks at about 100 minutes.

### Where to be careful

- The intravenous part of the model rests on one study of 18 subjects given 28 mg; nearly all the data are nasal.
- Intravenous esketamine has no US prescribing information. The Spravato label gives a mean intravenous clearance of about 89 L/h, an average of individual values, against this model's typical 109 L/h.
- The Visualizer does not draw this drug, because it has no box for the hepatic compartment.
- Target-controlled infusion is not offered, by design: it is not how esketamine is given. Boluses, infusions and the nasal spray are.
- No study has measured esketamine pharmacokinetics in pregnancy.
