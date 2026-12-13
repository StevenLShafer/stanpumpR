The four body covariates in the Patient Profile reach the models in fixed units: age in years, weight in kilograms, height in centimetres, and sex. What each model does with them varies from nothing to a great deal. The Patient Profile also holds a serum creatinine, three CYP phenotypes (2D6, 2C19, 2B6), the CYP2C9 diplotype, the VKORC1 and CYP4F2 genotypes, Pregnant, the gestational age at birth, Opioid tolerance and a baseline serum osmolality; each reaches only the models that name it in their signature, as described below (the osmolality is read by [mannitol](help:drugs/mannitol) alone). This page collects the size and maturation functions the models share; each drug's page says which ones it uses.

## Three kinds of model

**No covariates.** Alfentanil, sufentanil, midazolam and oliceridine are fixed sets of parameters for a typical adult. A dose in milligrams produces the same curve in every patient. Dosing per kilogram makes the amount scale with weight, but that is an assumption of the user, not of the model.

**Linear weight scaling.** Etomidate, ketamine, lidocaine, morphine, pethidine, hydromorphone and naloxone take V1 (or every parameter) proportional to weight, with the rate constants fixed. Volumes and clearances then both scale linearly with weight. This is how the original papers reported them.

**Allometric and covariate models.** Methadone (Henthorn and Kharasch) scales only its deep peripheral volume, to weight to the power 1.23. Fentanyl (Bae 2020) scales its volumes to weight to the power 1.23 and its clearances to the power 0.313, both estimated. Dexmedetomidine (Morse 2020, above one year) scales its volumes on normal fat mass and its clearances on fat-free mass to the 0.75 power, with a maturation of clearance in postmenstrual age. Propofol (Eleveld) and remifentanil (Eleveld, and Kim for obesity) use allometric scaling together with age, sex and maturation terms; remimazolam (Eleveld) uses allometric scaling with age and sex terms but no maturation.

These three kinds describe the models as published, which is what stanpumpR runs with *Adjust weight to fat-free mass* unticked. By default the box is ticked and most of them, the fixed-parameter models included, are rescaled to the patient's fat-free mass, as described at the end of this page and in [Scaling to fat-free mass](help:models/fat-free-mass).

## Allometric scaling

Metabolic rate, and hence clearance, scales across body sizes not with weight but approximately with weight to the three-quarter power, while volumes scale linearly:

```
CL = CL_70 × (weight / 70)^0.75
V  = V_70  × (weight / 70)
```

A 35 kg patient has half the volume of a 70 kg one but 59 per cent of the clearance, so a per-kilogram bolus gives the same initial concentration, but a per-kilogram infusion reaches a steady state about 16 per cent lower (0.5/0.59): relatively too little. This is the main reason children appear to need more drug per kilogram.

## Body mass index, lean body mass and fat-free mass

Several models reason about size through a measure of lean tissue rather than total weight.

**BMI** = weight / (height/100)². Remifentanil switches models at BMI 30.

**Lean body mass (James, 1976).** Used by the Schnider propofol model and the Minto remifentanil model, which run beside the library's Eleveld models when *Minto / Schnider* is ticked under Graph Options ([The Minto and Schnider models](help:models/minto-schnider)):

```
men:   LBM = 1.10 weight - 128 (weight/height)²
women: LBM = 1.07 weight - 148 (weight/height)²
```

The James equation is a **parabola**. At a given height it is a quadratic in weight that opens downward: written as LBM = weight × (1.10 − 0.0128 × BMI) for a man, or (1.07 − 0.0148 × BMI) for a woman, it rises with weight ever more slowly, peaks at a BMI of 43.0 in men and 36.1 in women whatever the height, then falls, and is zero at twice that BMI (85.9 and 72.3). Past the peak a heavier patient is credited with less lean tissue, an artifact of the equation that Bouillon and Shafer described in 1998. It is why the pumps limit the Schnider and Minto models to a BMI below 42 in men and 35 in women, just short of the peak.

stanpumpR keeps James in the Schnider and Minto models deliberately, so that they behave as the pumps that run them do, failure in the obese included: the scenario [Obesity: why the Schnider and Minto models fail at the extremes of weight](scenario:james-lean-body-mass) shows it. Everywhere else it uses the Al-Sallami fat-free mass (below), which rises with weight at every weight; Aoyama's oral [meloxicam](help:drugs/meloxicam) model, published with James, takes Al-Sallami in its place.

**Fat-free mass (Al-Sallami, 2015).** Used by the Eleveld propofol and remifentanil models, and by the fat-free-mass scaling applied to most other models (below). It is well behaved in obesity and includes a maturation term for children:

```
men:   FFM = [0.88 + 0.12 / (1 + (age/13.4)^-12.7)] × 42.92 × weight / (30.93 + BMI)
women: FFM = [1.11 - 0.11 / (1 + (age/7.1)^-1.1)]   × 37.99 × weight / (35.98 + BMI)
```

The Kim remifentanil model for obesity uses the Janmahasatian fat-free mass instead.

## Age and maturation

**Maturation** describes the rise of clearance from birth to adult values. The Eleveld propofol model uses a sigmoid in post-menstrual age, with half-maximal clearance at about 42 weeks post-menstrual age; the model does not read the Patient Profile's **Gestational age at birth** (only the models that model maturation in postmenstrual age do, such as [dobutamineNeonatal](help:drugs/dobutamineNeonatal); [Cautions](help:cautions) lists them), so it takes post-menstrual age as 40 weeks plus the age entered. Intercompartmental clearance to the slow compartment matures separately. Tramadol (Allegaert) matures each clearance pathway on its own sigmoid in post-menstrual age, taken the same way: its own clearance and its formation of desmetramadol reach half the adult value at about 39 to 40 weeks, and desmetramadol's elimination follows glomerular filtration, half at 47.7 weeks.

**Ageing** describes the decline in adults. The Eleveld propofol model reduces V2, V3 and clearance exponentially with age (the V3 and clearance terms are those Eleveld estimated with opioids co-administered, which the app always applies); remifentanil's volumes and clearances decline with age; remimazolam's V3 grows with age. Two neuromuscular blockers carry an age effect: vecuronium's, because the model supplying its kinetics had none, is taken from a second study (Rupp's published elderly ratios, falling volumes and clearances between ages 40 and 70); cisatracurium's comes from the same source as its kinetics (Sorooshian), whose own age effect is a 37% larger peripheral volume between 50 and 65. Each also shifts its time to peak effect across the same span. The adult dexmedetomidine, Minto-era and fixed-parameter models have no age term. [The age and propofol scenario](scenario:age-and-propofol) shows how large the effect is.

## Sex

Eleveld's propofol model gives women a higher clearance than men (2.10 against 1.79 L/min at reference size); Eleveld's remifentanil model increases clearance and V2 in women between puberty and the menopause; remimazolam's clearance and V3 are larger in women. Several of the later models carry a sex term of their own (citalopram, duloxetine, fluoxetine and lacosamide among them), as each drug's page says. Elsewhere sex enters only through lean or fat-free mass.

## CYP2D6, CYP2C19, CYP2C9 and CYP2B6

**CYP2D6 phenotype** is now a live covariate: it scales the formation of the active metabolites of codeine, tramadol, hydrocodone and oxycodone, the apparent clearance of risperidone, aripiprazole and haloperidol (for risperidone and aripiprazole, the clearance that forms their active metabolites), metoprolol's clearance and oral bioavailability, the fall of flecainide's metabolic clearance with age after 55 or 60 (Doki 2012), and amitriptyline's clearance by pathways other than its conversion to nortriptyline (Koh 2018). See [Active metabolites](help:models/metabolites).

**CYP2C19 phenotype** is read by escitalopram and citalopram, whose published clearances differ by phenotype, and by [voriconazole](help:drugs/voriconazole), whose saturable elimination falls further over the first days of treatment in poor and intermediate metabolisers. Amitriptyline reads it too: a poor metaboliser converts it to nortriptyline at about a quarter of the normal rate (Koh 2018). So does [pantoprazole](help:drugs/pantoprazole), whose source separated only poor metabolisers, with 93% lower clearance, from everyone else (Knebel 2011). And [clopidogrel](help:drugs/clopidogrel) reads it for the share of its clearance that forms the active H4 thiol metabolite, which its source found 45% lower in carriers of CYP2C19*2 (Danielak 2017); intermediate metabolisers are given that factor, and poor metabolisers, whom it did not study, a third of normal, from the Plavix label. The field offers the five terms the genotyping laboratories report (poor, intermediate, normal, rapid, ultrarapid). Neither source estimated all five, so each drug's page says which of its groups each phenotype is given. See [Antidepressant models and their limits](help:models/antidepressants).

**CYP2C9 diplotype** (`*1/*1`, the reference, to `*3/*3`) is read by [phenytoin](help:drugs/phenytoin), whose maximal elimination rate it scales through the CPIC activity score, by the oral [meloxicam](help:drugs/meloxicam) model, whose clearance falls with each `*2` or `*3` allele, and by the vitamin-K antagonists [warfarin](help:drugs/warfarin), [fluindione](help:drugs/fluindione) and [acenocoumarol](help:drugs/acenocoumarol), whose clearance is lower in a `*3` carrier (warfarin's source estimated only `*1/*3`). [Glimepiride](help:drugs/glimepiride) reads it for `*1/*3` alone, the one variant its source fitted (clearance 1.15 against 1.84 L/h); every other diplotype is drawn as `*1/*1`.

**CYP2B6 phenotype** is read by [methadone](help:drugs/methadone). CYP2B6 catalyses the N-demethylation that accounts for most of methadone's clearance, and the multipliers come from Kharasch and colleagues (*Anesthesiology* 2015;123:1142-1153), who measured clearance in cohorts of volunteers chosen for their genotype. The effect is larger on S(+)- than on R(-)-methadone, as every source finds, and it is applied to non-renal clearance only, because that study found renal clearance unchanged by genotype. [The methadone genotype scenario](scenario:methadone-cyp2b6) shows why a difference in clearance is nearly invisible after one dose and obvious at steady state. It is also read by [nevirapine](help:drugs/nevirapine), whose model (Schipani and colleagues, *J Antimicrob Chemother* 2011;66:1332-1339) lowers clearance by 0.5 L/h in an intermediate metaboliser (516G>T heterozygote) and 1.3 L/h in a poor one (516T>T); rapid and ultrarapid metabolisers take the normal clearance. And it is read by [efavirenz](help:drugs/efavirenz), whose model (Csajka and colleagues, *Clin Pharmacol Ther* 2003;73:20-30) did not test CYP2B6: an intermediate metaboliser takes Vucicevic 2025's clearance ratio for the 516G>T heterozygote, 0.636, and a poor one that ratio squared, 0.404, extrapolated because Vucicevic had no homozygotes; rapid and ultrarapid metabolisers take Csajka's clearance.

**Pregnant** applies the changes of late pregnancy to every drug whose change has been measured, each from its own source (the 2016 review of Ansari, Carvalho, Shafer and Flood for the first eight), and the 50% rise in glomerular filtration to the renal terms of the drugs cleared mostly by filtration, when the creatinine is left blank. It changes nothing else. See [Pregnancy](help:models/pregnancy). Methadone reads both that flag and the CYP2B6 phenotype, and its page says why a pregnant reduced-function metaboliser is the softest corner of that model.

## Renal function

**Serum creatinine** is a live, optional covariate: the models with a renal term (the drugs that read it, through Cockcroft-Gault, CKD-EPI, MDRD or bedside Schwartz as each source fitted) estimate renal function from it. [Cautions](help:cautions) keeps the list. Left blank, it is an **assumed normal creatinine** for the patient's age and sex, which represents the decline of renal function with age but not renal impairment. In adults the assumed value is 0.9 mg/dL in men and 0.8 in women. In children it is the median of healthy children of the same age and sex: Boer's reference values under one year, about 0.25 mg/dL from the second month (higher in the first weeks, while the mother's creatinine clears); from two years, the values of the European Kidney Function Consortium (Pottel), 0.35 at five, 0.5 at ten, and 0.8 in boys and 0.7 in girls at seventeen; between one and two, a smooth join of the two. At 18 it steps up to the adult value.

Cockcroft-Gault and CKD-EPI were developed in adults, and given a child's own creatinine they overestimate renal function: a healthy five-year-old boy of 20 kg at his normal 0.35 mg/dL has a Cockcroft-Gault clearance of 106 mL/min, about twice the normal GFR for his size. So the models built on those equations read a child's creatinine against the normal for age: divided by it, and multiplied by the adult value, after the age-adjusted creatinine of Björk and colleagues. A child at the normal creatinine for age gets the renal function the equation gives at an adult's normal creatinine and the child's own age and size. At twice the normal for age, the Cockcroft-Gault estimate halves and the CKD-EPI estimate (gentamicin, oxycodone and intravenous meloxicam) falls to about 0.43 of it. Pregabalin is the exception: its source estimated children's renal function from their own creatinine, with the Schwartz equation under 13 and Cockcroft-Gault from 13, so pregabalin uses a child's creatinine as it is.

## Fat-free mass as the default scaling

Most of the models above describe a 70 kg adult and scaled, if at all, with total body weight. By default stanpumpR now rescales them to the patient's fat-free mass instead, because clearance tracks lean tissue rather than fat. The switch, and the list of which models it affects, is on its own page: [Scaling to fat-free mass](help:models/fat-free-mass).

## References

James WPT. *Research on Obesity.* London: HMSO, 1976.

Bouillon T, Shafer SL. Does size matter? *Anesthesiology* 1998;89:557-560.

Al-Sallami HS, Goulding A, Grant A, Taylor R, Holford N, Duffull SB. Prediction of fat-free mass in children. *Clin Pharmacokinet* 2015;54:1169-1178.

Janmahasatian S, Duffull SB, Ash S, Ward LC, Byrne NM, Green B. Quantification of lean bodyweight. *Clin Pharmacokinet* 2005;44:1051-1065.

Anderson BJ, Holford NHG. Mechanism-based concepts of size and maturity in pharmacokinetics. *Annu Rev Pharmacol Toxicol* 2008;48:303-332.

Boer DP, de Rijke YB, Hop WC, Cransberg K, Dorresteijn EM. Reference values for serum creatinine in children younger than 1 year of age. *Pediatr Nephrol* 2010;25:2107-2113.

Pottel H, Björk J, Courbebaisse M, et al. Development and validation of a modified full age spectrum creatinine-based equation to estimate glomerular filtration rate: a cross-sectional analysis of pooled data. *Ann Intern Med* 2021;174:183-191.

Björk J, Nyman U, Larsson A, Delanaye P, Pottel H. Estimation of the glomerular filtration rate in children and young adults by means of the CKD-EPI equation with age-adjusted creatinine values. *Kidney Int* 2021;99:940-947.
