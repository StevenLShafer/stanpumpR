### What is plotted

The curve is the plasma concentration of trazodone, in ng/mL. Its active metabolite, m-chlorophenylpiperazine (mCPP), is not plotted.

### The model

The model is the human population model of Laura Oggianu and colleagues at Angelini, the company that developed trazodone, published in the Supporting Information (Table S2) of a paper on trazodone and gabapentin in pain (*Clin Transl Sci* 2023;16:606-617, doi [10.1111/cts.13472](https://doi.org/10.1111/cts.13472)). It was fitted to a phase I study of 23 healthy volunteers aged 22 to 54 who took, fasting and a week apart, a 50 mg tablet and 30, 60 and 90 mg of the 6% oral drops.

It has two compartments, with first-order absorption at 3.30 /h after a lag of 4.7 minutes. The apparent clearance (CL/F) is 9.86 L/h, the central volume 50.8 L, the peripheral volume 76.9 L and the intercompartmental clearance 31.6 L/h. These are apparent oral parameters, so only oral doses are offered. The formulation was tested and not kept: the tablet and the drops are absorbed alike. No other covariate was tested.

### Why this model

It is the only population model of trazodone in adults whose parameters are published. It reproduces the same study's mean peaks and areas, which a later paper by the same group reports (Oggianu 2020, *CPT Pharmacometrics Syst Pharmacol* 9:77-86): after 50 mg, for the reference man (70 kg, 170 cm, 35 years), a peak of 635 ng/mL at 0.7 hours and an area to 48 hours of 4900 ng·h/mL, against 692 and 4970 observed.

### What to keep in mind

- **A curve assumes every dose was taken.** The source's volunteers took each dose fasting and under supervision; a patient taking trazodone at home may miss doses and reach less than the curve shows ([cautions](help:cautions)).
- **Healthy volunteers, single doses.** At 100 mg three times daily for a week the model's daily area, 30,400 ng·h/mL, is 5% below that of an unpublished study in healthy adults, and its peak, 2090 ng/mL, is a third below; trazodone may accumulate more than a single-dose model predicts.
- **The terminal half-life is 10 hours**, with a fast phase of 0.6 hours.
- **Food** delays the peak to about 2 hours and may increase the amount absorbed (label); the volunteers were fasting.
- **Interacting drugs.** Trazodone is cleared by CYP3A4: strong inhibitors (ketoconazole, itraconazole, clarithromycin) raise and strong inducers (rifampin, carbamazepine, phenytoin) lower its concentrations (label), which the model does not represent.
- **mCPP**, the active metabolite, is formed by CYP3A4 and is not carried.

### Body size

The published parameters have no size covariate, and the source gives no weights, heights or sexes for its volunteers (the study is unpublished). With [the scaling switch](help:models/fat-free-mass) on, the parameters are taken as the 70 kg reference man's and scaled by fat-free mass from him; with it off they are the published values for everyone.

### Dose

Trazodone tablets are labelled as trazodone hydrochloride, which is what the source dosed. Doses are entered as labelled, and the curve is trazodone.

### The band

The band is the therapeutic reference range of the AGNP consensus guideline, 650 to 1500 ng/mL of trazodone in serum 12 hours after a dose, for depression (Hart 2026, *Pharmacopsychiatry* 59:166-295, Table 5, doi [10.1055/a-2860-7861](https://doi.org/10.1055/a-2860-7861)); its laboratory alert level is 3000 ng/mL. The typical value is the midpoint. Trazodone given at low doses for sleep is not meant to reach it.
