### The model

Caffeine is one compartment, the same body for every route, and it spans the preterm neonate to the adult. How the body handles caffeine once it is in the blood comes from a study that gave caffeine by vein. How fast it is absorbed by mouth comes from a second study. The clearance then matures with age, from six more studies.

**The body: Lammers and colleagues** (*Clin Pharmacokinet* 2017;56:1231-1244), the study the library's metoprolol also comes from. Twelve healthy men, median 23 years old, 186 cm and 80 kg, were given caffeine 50 mg intravenously and 100 mg by mouth, with four other probe drugs, after an overnight fast. Blood was sampled from 2 minutes to 9 hours after the intravenous dose. One compartment fitted best, even with that early sampling:

- clearance = 6.67 L/h (0.111 L/min)
- volume = 50.5 L (0.63 L/kg, about total body water)
- bioavailability by mouth = 0.97: caffeine by mouth is completely absorbed

The half-life is 5.2 hours. A 36-hour fast raised the clearance by 17%; that is not applied, the overnight fast being the state of a patient before surgery.

**Absorption: Csajka and colleagues** (*Br J Clin Pharmacol* 2005;59:335-345). Twenty-four healthy adults, 14 women and 10 men aged 22 to 39 years, took caffeine by mouth, sampled from 30 minutes to 18 hours: absorption rate constant ka = 0.064 /min (3.8 /h), with no lag. Lammers' study could not estimate it, its first sample by mouth being at 1 hour, and fixed it instead.

**One body for both routes.** stanpumpR keeps the body measured by vein for every route unless that badly distorts another route. By mouth, caffeine in this model gives 81% of the exposure and 86% of the peak of Csajka's own oral model, at the same time: a difference between the two studies of the size by which people differ in either (35 to 38%).

### Clearance matures with age

An adult's caffeine clearance is not a newborn's. CYP1A2, which clears almost all of it, is barely
active at birth and matures over the first months, so the clearance above is multiplied by a factor
that rises with **postmenstrual age** -- the gestational age at birth plus the age since:

> M = PMA^5.41 / (60.1^5.41 + PMA^5.41), with PMA in weeks

It is 1 for an adult to nine figures, so nothing an adult is given changed when it was added, and it
is always between 0 and 1, so no patient is given a clearance of zero or an impossible one. Enter
**Gestational age at birth** in the Patient Profile; left blank it is a term birth, 40 weeks.

| patient | factor |
|---|---:|
| 24-week preterm, at birth | 0.007 |
| 28-week preterm, 2 weeks old | 0.023 |
| term newborn | 0.10 |
| term, 2 months | 0.24 |
| term, 6 months | 0.62 |
| term, 1 year | 0.91 |
| 2 years and older | 0.99 and above |

**Where the two numbers come from.** No published model spans neonates to adults, so they are
re-estimated across six studies of 275 infants, each simulated only inside the ages and weights it
studied: Charles 2008 (110 infants born before 30 weeks), Thomson 1996 (80), Engbers 2021 (39, the
most preterm), Lee 2002 (18, the library's [caffeine in preterm neonates](help:drugs/caffeineNeonatal)),
Pons 1988 (21) and Aranda 1979 (7). The four preterm studies pin the bottom of the curve and none of
them reaches 40 weeks postmenstrual, so the transition is observed only by Pons and Aranda.

**What is weak in it.** Those last two are 28 infants between them carrying the whole transition, and
the midpoint moves from 60 to 85 weeks if Pons is left out. Pons reports no body weights, so a
reference infant's growth curve stands in for them, and its elimination rate comes from three samples
over four hours, where a 30-hour half-life falls by only 9%. Aranda reports no gestational age and
its own table does not cohere. Engbers sits 37% below the factor across its whole range. The studies
disagree among themselves from 0.63 to 1.46 times the fitted curve, which is the spread between
studies and not the factor's own error. Treat an infant's curve as the shape of the maturation rather
than a number to dose on.

Until 2026-12-27 the library also held a separate model fitted in preterm neonates
([caffeine in preterm neonates](help:drugs/caffeineNeonatal), Lee 2002), and a premature neonate was
better served by it. It has been retired, because this model now covers that population: the two
agree to within about 10% where they overlap, having differed 42-fold before the maturation was
added. A saved link that names it opens as caffeine, in the same units and doses, and says so.

**Absorption does not mature.** The absorption rate and bioavailability stay the adult's at every
age, and a preterm neonate's orogastric absorption is slower than that. Caffeine is given to
neonates by vein, which this does not affect.

### Dose

By mouth, enter caffeine as **mg PO**, the milligrams of caffeine on the label of a tablet or a beverage (caffeine itself, the base). A 200 mg tablet of NoDoz or Vivarin is 200 mg PO. **mg/kg PO**, **qd**, **bid**, **tid**, **qid** and **q4h** are offered too.

By vein, enter whichever form is given; stanpumpR converts it to caffeine:

- **mg**, **mg/kg**, **mg/hr** and **mg/kg/hr** are caffeine itself.
- **mg caffeine and sodium benzoate** is the US injection for adults, ordered by the weight of the pair: each mL holds 250 mg of caffeine and sodium benzoate, 125 mg of it caffeine. So 500 mg caffeine and sodium benzoate is 250 mg of caffeine. Its label says to give it by slow intravenous injection, and that the product has not been approved by the FDA.
- **mg citrate** and **mg/kg citrate** are caffeine citrate, which is half caffeine (20 mg of caffeine citrate is 10 mg of caffeine), the form given to premature infants. **mg citrate qd** and **mg/kg citrate qd** give it once daily, which is how the Cafcit regimen runs: 20 mg/kg of caffeine citrate as a loading dose, then 5 mg/kg daily.

### Checked against a study neither source saw

Blanchard and Sawers (*Eur J Clin Pharmacol* 1983;24:93-98) gave ten young men, averaging 79.5 kg, caffeine 5 mg/kg both ways a week apart: by vein as caffeine and sodium benzoate injection infused over 30 minutes, and by mouth in 200 mL of water. Neither study behind the model saw their data. For their average man and dose:

| | Measured (Blanchard and Sawers) | stanpumpR |
|---|---|---|
| Area under the curve by vein | 4214 mcg·min/mL | 3576 (15% lower) |
| Area under the curve by mouth | 4188 mcg·min/mL | 3468 (17% lower) |
| Peak by mouth | 10.0 mcg/mL at 30 minutes | 6.8 mcg/mL at 55 minutes |

Both exposures are within 17%, far inside the 35% by which people's clearance differs. The peak by mouth is lower than they measured, and it is worth saying why, because the reason given here until December 2026 was wrong. It is not that this model's volume is too large. The same authors published a second study that year, in young and elderly men, which printed its subjects' heights, so this model can be scaled to exactly those men: its volume then matches the volume they measured (627 against 613 mL/kg), and the peak by mouth still falls just as far short. A volume that agrees cannot be the cause.

Two things are. Their caffeine was dissolved in water and absorbed much faster than in Csajka's study, which the model takes its absorption rate from. And part of the gap is not absorption at all: even if the whole dose appeared in the blood instantly, this model would reach 7.7 of their 9.1 mcg/mL, because they absorbed slightly more than all of it (their bioavailability was 109%) and their figure is the average of ten curves each fitted separately, which peaks higher than the average curve does. Csajka's own oral model gave 9.1 mcg/mL.

Five of their ten intravenous curves, sampled every 5 minutes during the infusion of about 390 mg, needed two compartments. So caffeine does distribute in some people over the first minutes, which the one-compartment model, fitted to a 50 mg dose, could not separate. After a large dose given quickly, the first minutes may be higher than drawn.

### What the model leaves out

- **Oral contraceptives** lowered caffeine's clearance by 54% in Csajka's study (a half-life of 11.7 hours). The Patient Profile has no field for them, so the curve is for a woman not taking them.
- **Smoking** roughly doubles caffeine's clearance (Seng 2009, from its abstract). The curve is for a nonsmoker.
- **Pregnancy** lengthens caffeine's half-life two- to threefold by the third trimester (Knutti 1981 and 1982, from their abstracts). That has not been read in a full text with clearances, so it is not applied.
- **Liver disease** and drugs that inhibit CYP1A2, such as fluvoxamine and ciprofloxacin, slow caffeine's elimination. Large doses may saturate it (Kaplan 1997, from its abstract: lower clearance after 500 mg than after 250 mg). The model is linear and includes none of these.
- **Age** is no longer left out: the two source studies were of adults aged 19 to 39, and the maturation above carries the clearance down to the preterm neonate. What is still left out is how far that maturation can be trusted in any one infant, which the section above sets out.

### Body size

Lammers' study found no size covariate and printed its subjects' medians, so the clearance and volume belong to its 80 kg, 186 cm, 23-year-old man and are scaled from there by fat-free mass. **Adjust weight to fat-free mass** does nothing for caffeine: the parameters are always scaled that way, so the published values are exactly what Lammers' own 80 kg, 186 cm, 23-year-old man receives, and the reference man takes 5.94 L/h and 43.3 L.

The box is inert here because every alternative made a curve jump or disagree with the evidence. Leaving the unticked path unscaled, as it was until December 2026, handed a preterm neonate the adult study's 50 L where the right figure is under one liter, so the concentration after a dose read some fifty times too low. Scaling it by weight instead moves every adult who is not 70 kg and takes the agreement with Blanchard and Sawers from 0.87 to 0.75 of their measured area. Scaling only below term made the volume leap twenty-five-fold when a gestational age was corrected by half a week. Scaling always has no boundary to jump at, and it keeps the Blanchard agreement because those ten men are that cohort, 79.5 kg against 80 — they receive 6.51 L/h against the published 6.67, and both measured areas come out a little closer than the published values gave.

### The band

Below term postmenstrual age, **5 to 20 mg/L** (shown in whatever concentration units the Drug Library is set to, and replaced by a band typed in there): the conventional window for apnea of prematurity, which the retired preterm model drew, quoted by Lee 2002 and the window its patients' mean concentrations stayed within. It is a band of the library's own, not a published reference range; the Cafcit label establishes none and puts its alert level at 50 mg/L, above which serious toxicity has been reported. At or above term there is no band, because an apnea-of-prematurity target does not belong on an adult's plot. No therapeutic range is established for caffeine in adults: the AGNP guideline (Hart 2026) has no caffeine range, adult caffeine by mouth is sold over the counter without prescribing information, and the label of the injection states no range.
