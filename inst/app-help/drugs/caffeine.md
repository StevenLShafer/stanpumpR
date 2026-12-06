### The model

Caffeine in adults comes from Csajka and colleagues (*Br J Clin Pharmacol* 2005;59:335-345), who modeled caffeine on its own before modeling ephedrine. Twenty-four healthy adults, 14 women and 10 men aged 22 to 39 years and weighing 52 to 91.5 kg, took caffeine by mouth: 8 of them as two capsules of a herbal supplement (175 mg of caffeine by assay) and 16 as 200 mg of pharmaceutical caffeine, alone and with ephedrine. Caffeine was measured in 417 plasma samples from 30 minutes to 18 hours. One compartment with first-order absorption described the data; a second compartment did not improve the fit.

- apparent clearance (CL/F) = 0.083 L/min (5.0 L/h)
- apparent volume (V/F) = 38.6 L
- absorption rate constant ka = 0.064 /min (3.8 /h), with no lag after the pharmaceutical caffeine

The half-life these give is 5.4 hours. The authors compare it with half-lives of 5.2 to 6.8 hours and oral clearances of 3.9 to 5.6 L/h in earlier studies. Ephedrine did not change caffeine's disposition.

The parameters are apparent (divided by the bioavailability), because the study gave no intravenous caffeine. Studies that gave caffeine both ways (Blanchard and Sawers 1983; Newton 1981, read as abstracts) report that oral caffeine is completely absorbed, so the apparent values should be close to the true ones.

### Dose

Enter caffeine as **mg PO**, the milligrams of caffeine on the label of a tablet or a beverage (caffeine itself, the base). A 200 mg tablet of NoDoz or Vivarin is 200 mg PO. **mg/kg PO**, **qd**, **bid**, **tid**, **qid** and **q4h** are offered too. Caffeine citrate is half caffeine. It is the form given to premature infants (see [caffeine in preterm neonates](help:drugs/caffeineNeonatal)), so enter 200 mg of caffeine citrate as 100 mg PO.

The source does not say plainly which form its doses were. Its Methods call the 200 mg "caffeine sulphate" and its Results call it "caffeine citrate". stanpumpR reads them as caffeine for three reasons. The herbal dose was assayed as caffeine and was fitted together with the 200 mg. A citrate dose read as caffeine would have made the herbal product look about twice as available, and it was not. And the volume, 0.5 to 0.7 L/kg over the subjects' weights, is caffeine's familiar volume of total body water.

### Only by mouth

There is no intravenous caffeine for adults in stanpumpR yet. A model fitted only to oral data cannot show how caffeine distributes in the first minutes after an intravenous dose, so it is not offered intravenously. Blanchard and Sawers (*Eur J Clin Pharmacol* 1983;24:93-98) gave the same ten young men caffeine intravenously and by mouth. Their paper is the source for the intravenous route, and it has been requested. Caffeine for premature infants is intravenous: [caffeine in preterm neonates](help:drugs/caffeineNeonatal).

### What the model leaves out

- **Oral contraceptives** lowered caffeine's clearance by 54% in this study (0.038 L/min, a half-life of 11.7 hours). The Patient Profile has no field for them, so the curve is for a woman not taking them.
- **Smoking** roughly doubles caffeine's clearance (Seng 2009, from its abstract). The curve is for a nonsmoker.
- **Pregnancy** lengthens caffeine's half-life two- to threefold by the third trimester (Knutti 1981 and 1982, from their abstracts). That has not been read in a full text with clearances, so it is not applied.
- **Liver disease** and drugs that inhibit CYP1A2, such as fluvoxamine and ciprofloxacin, slow caffeine's elimination. Large doses may saturate it (Kaplan 1997, from its abstract: lower clearance after 500 mg than after 250 mg). The model is linear and includes none of these.
- **Age.** The study's subjects were 22 to 39 years old. The model is for adults and should not be used for infants. Caffeine clearance is very low at birth and matures over the first months.

### Body size

The study tested no size covariate and printed only the ranges of its subjects' weights and ages, with no means. So the values belong to the 70 kg, 170 cm, 35-year-old reference man and are scaled by fat-free mass. With **Adjust weight to fat-free mass** unticked they are the published values for everyone.

### The band

None. No therapeutic range is established for caffeine in adults. The AGNP guideline (Hart 2026) has no caffeine range, and adult caffeine has no prescription label. The 5 to 20 mg/L window drawn for premature infants is for apnea of prematurity.
