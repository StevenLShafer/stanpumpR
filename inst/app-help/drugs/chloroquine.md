### The model

Chloroquine is taken by mouth to treat malaria caused by chloroquine-sensitive parasites, chiefly *Plasmodium vivax*, to prevent malaria where it is still sensitive, and for extraintestinal amebiasis. This is the model of Abd-Rahman and colleagues (*Clin Pharmacol Ther* 2020;108:1055-1066). It was fitted to 24 healthy adults in Brisbane, 13 men and 11 women, who were deliberately infected with blood-stage *P. vivax* and then given the standard 3-day course. Chloroquine was measured in plasma and in whole blood at 13 times over 20 days, and each matrix was fitted on its own.

The model has two compartments, with first-order absorption (the whole-blood fit):

- clearance 8.96 L/h;
- central volume 560 L, peripheral volume 1230 L, intercompartmental clearance 38.5 L/h;
- absorption rate 0.574 /h.

These are apparent values (divided by the bioavailability, which the oral data cannot separate). No covariate was found: age, sex and weight were tested.

### Read this before using the curve

**The concentrations are in whole blood.** Chloroquine concentrates in blood cells, and in this study whole-blood levels were about six times plasma levels. Do not compare the curve with a level measured in plasma or serum. Whole blood was chosen because the World Health Organization recommends it for measuring chloroquine, because the paper's measure of parasite killing is a whole-blood value, and because the library's [hydroxychloroquine](help:drugs/hydroxychloroquine) is also in whole blood.

**The 3-day course is right. Months of prophylaxis are not.** Sampling ended at 20 days, so the model sees the drug's distribution and a middle phase, with a half-life of 154 hours (the paper's own median is 156 hours). Chloroquine's terminal half-life is one to two months. So over a treatment course and the weeks after it the curve is the cohort's, but with weekly prophylaxis over months it settles too soon and too low, and after the last dose it falls too fast.

For the paper's own course the model gives a first peak of 802 ng/mL at 4.0 hours (the paper's median time to peak is also 4.0 hours) and an area under the curve of 541 µmol·h/L (the paper's median is 509).

**The subjects were healthy.** They had a small, induced infection treated early. Patients with clinical malaria, and children, were not studied.

### Why this source

The largest chloroquine model is Höglund and colleagues' (*Malar J* 2016;15:129), in 75 patients with vivax malaria on the Thai-Myanmar border. Its dose basis (phosphate or base), its matrix (plasma or whole blood) and part of its parameter table cannot be settled from the paper. Abd-Rahman's paper states each, so the program uses it.

### Doses

Doses are entered as labelled in the United States, in mg of **chloroquine phosphate**. A 500 mg tablet holds 300 mg of chloroquine base. The paper gives its doses as the base (phosphate × 0.62), so the model converts each dose, and the concentrations plotted are of the base, as the assay measures it.

The label's adult doses, as the phosphate:

- treatment of malaria: 1000 mg, then 500 mg 6 to 8 hours later and 500 mg on each of the next two days;
- prophylaxis: 500 mg once a week on the same day, starting two weeks before exposure where possible and continued for eight weeks after leaving the endemic area;
- extraintestinal amebiasis: 1000 mg a day for two days, then 500 mg a day for two to three weeks.

**Children are dosed in base.** The label doses children in mg of chloroquine **base** per kg (10 mg base/kg, then 5 mg base/kg at 6, 24 and 36 hours). No per-kg unit is offered, because a per-kg unit of the phosphate would be read as the label's base. To enter a child's dose, convert it to mg of the phosphate: mg of base per kg × weight ÷ 0.62, the factor the model uses (the label's 300 mg of base in a 500 mg tablet rounds it to 0.6). For example, 10 mg base/kg for a 20 kg child is 200 mg of base, entered as 323 mg of the phosphate.

Only the oral route is offered.

### Covariates

With [the scaling switch](help:models/fat-free-mass) on, the clearances and volumes are scaled to the patient's fat-free mass from the typical patient of the paper's cohort (73 kg, 176 cm, 26 years old, a little over half men). With the switch off, every patient receives the published values.

The model has no term for renal or hepatic function. Slightly more than half of what appears in urine is unchanged chloroquine, and the label warns that the drug can accumulate in renal or hepatic disease, without giving a number.

### Pregnancy

Not applied. A population model of Papua New Guinean women (Salman and colleagues, *Int J Antimicrob Agents* 2017;50:542-551) found a 16% higher clearance and a 24% lower bioavailability in pregnancy, which together would give about two thirds of the non-pregnant exposure, and suggested a dose a third higher. A smaller study on the Thai-Myanmar border (Lee and colleagues, *Eur J Clin Pharmacol* 2008;64:987-992) found no significant difference in whole blood. Only the abstracts have been read.

### No band

No therapeutic range is established. The paper's model of parasite killing has a whole-blood EC50 of about 90 ng/mL, taken from earlier work, but that is a parameter of the model, not a reference range. Chloroquine resistance, common in *P. falciparum* and present in some *P. vivax*, makes any concentration target local.

### What is not plotted

Concentration only, in ng/mL of chloroquine base in whole blood. No effect is drawn, and neither is the active metabolite desethylchloroquine, which the paper also fitted.
