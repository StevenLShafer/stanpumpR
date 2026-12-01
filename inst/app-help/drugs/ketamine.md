### The model

Ketamine's parameters are from Ihmsen, Geisslinger and Schuttler (*Clin Pharmacol Ther* 2001;70:431-438), the racemic column of their Table II. Ten healthy young men, aged 21 to 34 years and weighing 79 ± 11 kg, received racemic ketamine and S(+)-ketamine on two occasions at least a fortnight apart, double-blind. A computer-controlled pump raised the target concentration linearly in two cycles, and **arterial** blood was sampled every three minutes from the opposite arm. The model is a population fit in NONMEM; the paper notes that a three-compartment model could be estimated for the populations but not for the individual subjects.

Its values are per kilogram: a central volume of 0.21 L/kg, a clearance of 14.8 mL/kg/min (0.89 L/kg/h, 1.04 L/min at 70 kg), a steady-state volume of 2.18 L/kg and half-lives of 2.9, 24.4 and 196 minutes.

This replaced Domino and colleagues' 1984 study (*Clin Pharmacol Ther* 36:645-653) on 30 November 2026. The reason is the sampling site: the brain, liver and kidneys all see arterial blood, and stanpumpR prefers an arterial source where one exists. Ihmsen argues the same point himself, that it is "the arterial rather than venous blood that is cleared of drug". Domino drew venous blood, which is the whole of the reason. Diazepam is **not** part of it, although an earlier version of this page said it was: Domino ran a diazepam arm and a placebo arm, and the model replaced here had been fitted to the *placebo* arm, so no diazepam ever entered its data. Ihmsen's volunteers had only glycopyrronium 0.2 mg, to reduce hypersalivation. That is a narrower statement than it may look: an antimuscarinic does blunt ketamine's hypersalivation, so the two are not free of each other — what matters here is that nothing is reported of any effect of glycopyrronium on ketamine's *disposition*, whereas diazepam is reported to prolong its half-lives.

**Dose basis.** Ihmsen states none, giving only his syringe concentrations, so the approved product governs: KETALAR is labelled in milligrams of ketamine *base* ("10 mg ketamine base, equivalent to 11.53 mg ketamine hydrochloride"). Doses are entered as labelled, with no conversion — unchanged by the move to Ihmsen.

#### What the two studies agree and disagree about

They agree on the parameter that is a measurement of something physiological: clearance is 14.8 mL/kg/min here, against Domino's own measured 14.1 and 13.2 for the model fitted to his concentrations. Everything else is a mathematical construct that carries the marks of how each study was done, and should not be read as an anatomical volume, nor reconciled across sources.

Two constructs differ sharply, each in the direction its design predicts. The central volume is 0.21 L/kg here against Domino's 0.058, more than threefold, because a slowly rising infusion sampled every three minutes cannot resolve an initial mixing volume at all, where a bolus can. And the terminal half-life is this model's weakest parameter: Ihmsen's assay could not read below 40 ng/mL and sampling stopped 180 minutes after the second infusion, barely one terminal half-life of observation, while Domino followed the drug to 24 hours and measured 8 ng/mL there. An insensitive assay can only shorten a terminal half-life, never lengthen it.

Simulated against Domino's measured means after 2.2 mg/kg, this model is within 20% from 20 to 60 minutes, about twice as high at 3 to 5 minutes, and about a fifth of the 24-hour value. See *Where to be careful*.

### Covariates

Size only. By default, with *Adjust weight to fat-free mass* ticked, the volumes scale with the patient's fat-free mass relative to the 70 kg, 170 cm reference man and the clearances with that ratio to the 0.75 power, so height, age and sex enter through fat-free mass ([fat-free-mass scaling](help:models/fat-free-mass)). Ihmsen's model is published per kilogram of total body weight, with fixed rate constants: unticking the box restores exactly that, scaling the volumes and clearances linearly with weight. Because the source normalised its own values by weight, they are not re-anchored at the study's cohort the way a model of fixed values would be.

### Effect site

The time to peak effect is 3 minutes. It is an assumption, and it did not change when the model did. Ihmsen measured the electroencephalographic effect and fitted a half-maximal concentration to **plasma**, with no effect compartment, so the paper supplies no equilibration rate; Domino measured no effect at all. The rate constant linking plasma to the effect site is solved from this 3 minutes on the disposition above, so it did move with the model.

### Typical concentrations

The shaded band, 0.1 to 0.16 mcg/mL, is an **analgesic** threshold for sub-anesthetic ketamine: "the ketamine analgesic effect persists for steady-state plasma concentrations superior to 100–160 ng/ml" (Mion and Villevieille, *CNS Neurosci Ther* 2013;19:370-380, citing Clements and colleagues, *J Pharm Sci* 1982;71:539-542). In Clements' volunteers the pain threshold in an ischaemic exercise test rose consistently above 160 ng/mL and not below 80, and the mean concentration was 186 ng/mL when pain was none or mild against 101 ng/mL when it was moderate or severe, so the band spans the transition into analgesia. The same review puts impaired memory at 70 ng/mL, nystagmus at about 200 and psychedelic effects from as low as 50. Anesthetic concentrations are an order of magnitude higher, around 1 to 2 mcg/mL. The default recovery threshold is 0.1 mcg/mL. See [the ketamine infusion scenario](scenario:ketamine-infusion). The AGNP consensus guidelines' 2026 update (Hart and colleagues, *Pharmacopsychiatry* 2026;59:166-295, Table 5) gives 0.06 to 0.41 mcg/mL immediately after an infusion of 0.5 mg/kg over 40 minutes, for depression; it is not drawn, since this band is for analgesia.

### Where to be careful

**A long infusion is where this model is least supported.** Its terminal half-life rests on three hours of observation after the drug was stopped, with an assay that could not read below 40 ng/mL, so the tail is the part of the curve the data constrain least. Against Domino's 24-hour measurements it predicts about a fifth of the concentration. For an anaesthetic given over minutes to hours that hardly matters; for the days-long sub-anaesthetic infusions used in chronic pain, treat the late concentrations as uncertain and read the clearance rather than the tail.

Norketamine, an active metabolite with about a third of ketamine's potency that accumulates during infusions, is not modelled.

The S-enantiomer, used alone in many countries, is a drug of its own here ([esketamine](help:drugs/esketamine)) and is cleared faster. Ihmsen measured both in the same ten men: S(+)-ketamine given alone cleared at 26.3 mL/kg/min against the racemate's 14.8, because R(-)-ketamine inhibits the elimination of S(+)-ketamine, and within the racemate the S(+) enantiomer cleared at only 18.5.

Ihmsen's volunteers were ten young healthy men, all between 60 and 100 kg. There is no woman, no child, no elderly or ill patient in the source, and no covariate but size.
