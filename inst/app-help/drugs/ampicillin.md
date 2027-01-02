### The model

Ampicillin's parameters come from the population model of Reeder and colleagues (*Antimicrob Agents Chemother* 2023;67:e01248-22, doi 10.1128/aac.01248-22). It was fitted to 476 plasma samples from 40 adults undergoing prolonged surgery, 95% of them head and neck surgery, at the University of Iowa. They were 29 men and 11 women, with a median age of 64 years (29 to 90), a median weight of 79.7 kg (46.4 to 140.9), and a median Cockcroft-Gault creatinine clearance of 93.4 mL/min (37.0 to 210.2). Five of the 40 had chronic systolic heart failure. Each received 3 g of ampicillin-sulbactam before incision and 3 g every two hours thereafter, each over about 15 minutes.

Ampicillin and sulbactam were modelled separately, each with two compartments and its own parameters. Only ampicillin is drawn here. For ampicillin:

- **Clearance:** 10.1 L/h × (creatinine clearance / 93.4 mL/min)^0.75, and × 0.475 with heart failure.
- **Central volume:** 12.7 L × (body surface area / 1.96 m²)^1.69.
- **Intercompartmental clearance and peripheral volume:** 8.24 L/h and 6.42 L, with no covariate in the source.

The creatinine clearance is Cockcroft-Gault, as the source and the UNASYN label both compute it, from the Patient Profile's **Serum creatinine**; a blank field means an assumed normal creatinine for age and sex.

### Heart failure

The Patient Profile's **Heart failure** field lowers clearance by 52.5%, which is the source's own estimate: its Table 2 fits `CL × (1 + θ × HF)` with θ of −0.525. The *direction* is what the source establishes, and it establishes it properly — the term survived forward addition at p < 0.05 and backward elimination at p < 0.001, and the authors report that creatinine clearance and heart failure together explained 23.3% of the between-patient variability in clearance.

The *size* is a different matter. It rests on the 5 patients of 40 who had heart failure, and its relative standard error is 16%. Treat a halved clearance as the shape of the effect rather than as a precise figure. The 52.5% is also the figure **before** the clearance floor described below, which attenuates it at a low creatinine clearance. The source graded no severity of heart failure, so neither does stanpumpR: the field is a yes or no.

### The body surface area

The source centres the central volume on a body surface area of 1.96 m² and **does not print the formula it used**. stanpumpR uses Mosteller, as it does elsewhere. At the cohort's own median weight and height (79.7 kg, 175.2 cm) Mosteller gives 1.97 m² against the printed median of 1.96, and DuBois gives 1.95, so the two differ by under 2% in the central volume and nothing here turns on the choice. The assumption is stanpumpR's, not the source's.

### The lowest clearance

Clearance in proportion to the creatinine clearance would fall toward zero as renal function does, and the source studied no patient below 37 mL/min. The UNASYN label gives the half-life by creatinine clearance: 1 hour at 30 mL/min or more, 5 hours at 15 to 29, and 9 hours at 5 to 14. Nine hours on this model's total volume of distribution (19.1 L) is a clearance of 1.47 L/h, which this model keeps as its lowest. Two routes agree on that figure: the label also says 75 to 85% of ampicillin is excreted unchanged in the urine, which leaves 1.5 to 2.5 L/h of non-renal clearance. The floor is applied **after** the heart-failure multiplier, so where it binds depends on that field: at a creatinine clearance of about 7 mL/min without heart failure, and about 19 mL/min with it. Above those it changes nothing. That order is deliberate — the floor stands for the non-renal clearance the label's 75 to 85% urinary recovery leaves, and heart failure does not abolish a non-renal route — but it does mean the heart-failure effect is attenuated at a low creatinine clearance: at 10 mL/min the field lowers clearance from 1.89 to 1.47 L/h, 22% rather than 52.5%. The label gives no heart-failure data at any renal function, so neither order can be sourced. The label gives no half-life below 5 mL/min.

### Checks

Neither of these was used in the fit.

**The label's peak.** The label says that after a 15-minute infusion of 2000 mg of ampicillin with 1000 mg of sulbactam, peak ampicillin levels range from 109 to 150 mcg/mL, reached at the end of the infusion. This model, at the source's median patient given 3 g of Unasyn over 15 minutes, peaks at **134.0 mcg/mL**, at the end of the infusion: the middle of the label's range, and a second population's measurement. Entered as a bolus the same dose peaks at 160, above the label's range, which is why Unasyn is offered the 15-minute infusion both the label and the source use.

**The source's own conclusion.** The authors conclude that redosing every 4 hours or sooner reaches the 2 mg/L breakpoint "in all populations" even at the strict target of 100% of the interval above the MIC, and that the 2-hourly redosing in the ASHP guidelines is too conservative. Simulated here in their median patient, 3 g over 15 minutes, the free trough before the fourth dose is:

| Interval | Free trough before the fourth dose | Above 2 mg/L? |
|---|---|---|
| Every 2 hours | 37.1 mg/L | yes |
| Every 4 hours | 10.9 mg/L | yes |
| Every 6 hours | 3.87 mg/L | yes |
| Every 8 hours | 1.47 mg/L | no |

The median patient clears the target at 6-hourly dosing while the source asks for 4-hourly, which is the difference between one typical patient and a target met in 90% of the population. Ticking **Probability of target attainment** in Graph Options computes the population version: over a 24-hour run the 95% share is held throughout on 4-hourly doses and fails after about 4½ hours on 8-hourly ones.

**The half-life.** The label gives about 1 hour in healthy volunteers. This model gives 1.29 hours at a 35-year-old, 70-kg man with a normal creatinine — a little longer, as parameters fitted in patients with a median age of 64 would give.

**Below the studied range.** At a creatinine clearance of 10 mL/min this model's terminal half-life is 7.2 hours against the label's 9, and at 20 mL/min it is 4.4 against the label's 5. Both are of the right order and a little fast. This is an extrapolation below the 37 mL/min the source studied.

### The MIC line and the band

The threshold line is free ampicillin at **2 mg/L**, which is the source's own figure rather than a breakpoint table's. Its discussion singles that MIC out as covering "the anticipated breakpoint values of most pathogens commonly seen in head and neck surgery (e.g., *Streptococcus* species and *Staphylococcus* species)", and states its conclusion at it. The same discussion names what it does not cover: Enterobacterales and several other organisms need more, and the source's Table 3 gives the higher breakpoints each regimen reaches. EUCAST's own ampicillin breakpoint is 2 mg/L for *Enterococcus* and for streptococci of groups A, B, C and G.

The line is drawn at **2.4 mg/L of total ampicillin**, using the free fraction of 0.82 that the source's own Monte Carlo simulations used. The UNASYN label disagrees with that number: it says ampicillin is "approximately 28% reversibly bound to human serum protein", a free fraction of 0.72, which would put the line at 2.8 mg/L instead. The source's value is used because the 2 mg/L figure is the source's, computed at that free fraction, so pairing the two keeps the line meaning what the source's conclusion means. Which to prefer is an open question for Steven L. Shafer, recorded in `R/drugs_ampicillin.R`; the difference is 14% in where one line sits and nothing else.

There is no shaded band. No MBC source for ampicillin has been read, and the source's own target is a time above the MIC rather than a range on the curve.

### The product

Ampicillin is given here as **Unasyn**, dosed in grams of the pair as the label and the source dose it: "UNASYN 1.5 g (ampicillin 1 g and sulbactam 0.5 g) to 3 g (ampicillin 2 g and sulbactam 1 g)". Two thirds of the weight entered is ampicillin. The grams on the label are ampicillin and sulbactam themselves, not their sodium salts, so a dose is entered as prescribed.

Sulbactam is not drawn, which is a limitation of this model rather than a statement that sulbactam is inert: the UNASYN label says it "possesses little useful antibacterial activity **except against the Neisseriaceae**". Here it is present to protect ampicillin from beta-lactamases, and the source declined to compute target attainment for it on that reasoning, so nothing on these panels speaks to whatever sulbactam itself contributes. Plain ampicillin, which is also a marketed product, is not offered as a drug of its own; whether it should be is an open question recorded in `R/drugs_ampicillin.R`.

### What this model is not

It was fitted in adults undergoing prolonged surgery, and it is offered at every age. The label states that in children "the pharmacokinetics of ampicillin and sulbactam in pediatric patients receiving UNASYN are similar to those observed in adults", with a half-life of about 1 hour, which supports offering it, but no pediatric model was fitted. The population was predominantly head and neck surgery, and the 2 mg/L line reflects that; a different operation has different pathogens.
