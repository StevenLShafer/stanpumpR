### The model

Caffeine for adults has two routes in stanpumpR, each from a study that gave caffeine that way. Each dose is handled by the model fitted to its route, and when both are given the concentrations are added.

**By mouth** the model is from Csajka and colleagues (*Br J Clin Pharmacol* 2005;59:335-345), who modeled caffeine on its own before modeling ephedrine. Twenty-four healthy adults, 14 women and 10 men aged 22 to 39 years and weighing 52 to 91.5 kg, took caffeine by mouth: 8 of them as two capsules of a herbal supplement (175 mg of caffeine by assay) and 16 as 200 mg of pharmaceutical caffeine, alone and with ephedrine. Caffeine was measured in 417 plasma samples from 30 minutes to 18 hours. One compartment with first-order absorption described the data; a second compartment did not improve the fit.

- apparent clearance (CL/F) = 0.083 L/min (5.0 L/h)
- apparent volume (V/F) = 38.6 L
- absorption rate constant ka = 0.064 /min (3.8 /h), with no lag after the pharmaceutical caffeine

The half-life these give is 5.4 hours. The authors compare it with half-lives of 5.2 to 6.8 hours and oral clearances of 3.9 to 5.6 L/h in earlier studies. Ephedrine did not change caffeine's disposition. The parameters are apparent (divided by the bioavailability), because that study gave no intravenous caffeine.

**By vein** the model is from Lammers and colleagues (*Clin Pharmacokinet* 2017;56:1231-1244), the study the library's metoprolol also comes from. Twelve healthy men, median 23 years old, 186 cm and 80 kg, were given caffeine 50 mg intravenously and 100 mg by mouth, with four other probe drugs, after an overnight fast. Blood was sampled from 2 minutes to 9 hours after the intravenous dose. One compartment fitted best, even with that early sampling:

- clearance = 6.67 L/h (0.111 L/min)
- volume = 50.5 L (0.63 L/kg, about total body water)
- oral bioavailability 0.97: caffeine by mouth is completely absorbed

The half-life is 5.2 hours. A 36-hour fast raised the clearance by 17%; that is not applied, the overnight fast being the state of a patient before surgery. stanpumpR does not use this study's oral arm. Its first oral sample was at 1 hour, so it could not estimate how fast caffeine is absorbed and fixed that rate, while Csajka's study estimated it in twice as many subjects, women among them.

The two studies' clearances differ by about a fifth for the same patient, well within the variability between people that each study found (about 35%). So a patient given caffeine both ways has each dose eliminated at its own study's rate.

### Dose

By mouth, enter caffeine as **mg PO**, the milligrams of caffeine on the label of a tablet or a beverage (caffeine itself, the base). A 200 mg tablet of NoDoz or Vivarin is 200 mg PO. **mg/kg PO**, **qd**, **bid**, **tid**, **qid** and **q4h** are offered too.

By vein, enter whichever form is given; stanpumpR converts it to caffeine:

- **mg**, **mg/kg**, **mg/hr** and **mg/kg/hr** are caffeine itself.
- **mg caffeine and sodium benzoate** is the US injection for adults, ordered by the weight of the pair: each mL holds 250 mg of caffeine and sodium benzoate, 125 mg of it caffeine. So 500 mg caffeine and sodium benzoate is 250 mg of caffeine. Its label says to give it by slow intravenous injection, and that the product has not been approved by the FDA.
- **mg citrate** and **mg/kg citrate** are caffeine citrate, which is half caffeine (20 mg of caffeine citrate is 10 mg of caffeine). It is the form given to premature infants (see [caffeine in preterm neonates](help:drugs/caffeineNeonatal)).

The oral study does not say plainly which form its doses were. Its Methods call the 200 mg "caffeine sulphate" and its Results call it "caffeine citrate". stanpumpR reads them as caffeine. The herbal dose was assayed as caffeine and was fitted together with the 200 mg, and a citrate dose read as caffeine would have made the herbal product look about twice as available, which it did not. The volume, 0.5 to 0.7 L/kg over the subjects' weights, is caffeine's familiar volume of total body water. And a study neither model saw (next section) measured an oral exposure within 14% of what this reading predicts; the citrate reading would predict 2.3 times it.

### Checked against a study neither model saw

Blanchard and Sawers (*Eur J Clin Pharmacol* 1983;24:93-98) gave ten young men, averaging 79.5 kg, caffeine 5 mg/kg both ways a week apart: by vein as caffeine and sodium benzoate injection infused over 30 minutes, and by mouth in 200 mL of water. Neither model was fitted to their data. For their average man and dose:

| | Measured (Blanchard and Sawers) | stanpumpR |
|---|---|---|
| Area under the curve by vein | 4214 mcg·min/mL | 3576 (15% lower) |
| Area under the curve by mouth | 4188 mcg·min/mL | 4789 (14% higher) |
| Peak by mouth | 10.0 mcg/mL at 30 minutes | 9.1 mcg/mL at 55 minutes |

Their men fall between the two studies stanpumpR uses, each within 15%, far inside the 35 to 38% by which people differ in either study. Caffeine dissolved in water was absorbed faster than in the oral study.

Five of their ten intravenous curves, sampled every 5 minutes during the infusion of about 390 mg, needed two compartments. So caffeine does distribute in some people over the first minutes, which the one-compartment model, fitted to a 50 mg dose, could not separate. After a large dose given quickly, the first minutes may be higher than drawn.

### What the model leaves out

- **Oral contraceptives** lowered caffeine's clearance by 54% in the oral study (0.038 L/min, a half-life of 11.7 hours). The Patient Profile has no field for them, so the curve is for a woman not taking them.
- **Smoking** roughly doubles caffeine's clearance (Seng 2009, from its abstract). The curve is for a nonsmoker.
- **Pregnancy** lengthens caffeine's half-life two- to threefold by the third trimester (Knutti 1981 and 1982, from their abstracts). That has not been read in a full text with clearances, so it is not applied.
- **Liver disease** and drugs that inhibit CYP1A2, such as fluvoxamine and ciprofloxacin, slow caffeine's elimination. Large doses may saturate it (Kaplan 1997, from its abstract: lower clearance after 500 mg than after 250 mg). The model is linear and includes none of these.
- **Age.** The subjects were 19 to 39 years old. The model is for adults and should not be used for infants. Caffeine clearance is very low at birth and matures over the first months.

### Body size

Neither study found a size covariate. The oral study printed only the ranges of its subjects' weights and ages, with no means, so its values belong to the 70 kg, 170 cm, 35-year-old reference man. The intravenous study printed its subjects' medians, so its values belong to its 80 kg, 186 cm, 23-year-old man. Both are scaled from there by fat-free mass. With **Adjust weight to fat-free mass** unticked they are the published values for everyone.

### The band

None. No therapeutic range is established for caffeine in adults. The AGNP guideline (Hart 2026) has no caffeine range. Adult caffeine by mouth is sold over the counter, without prescribing information, and the label of the injection states no range. The 5 to 20 mg/L window drawn for premature infants is for apnea of prematurity.
