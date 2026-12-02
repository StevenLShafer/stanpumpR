### Research model — not for clinical dosing

This is a research and teaching model of plasma concentration, listed with the anticoagulants as an antiplatelet drug. It is **not** validated clinical decision support: a simulated concentration is not a measure of platelet inhibition, a bleeding risk, or a safe time to operate or to place a neuraxial block. Those decisions follow published perioperative interval guidance, not a simulated curve. Clopidogrel's effect lasts for the life of the platelets it reaches, about a week, long after the drug and H4 have gone.

### The model

Clopidogrel (Plavix) is a prodrug. Most of an oral dose is hydrolysed by esterases to an inactive carboxylic acid. A small share is oxidised by cytochrome P450 enzymes, mostly CYP2C19, to the active thiol metabolite [H4](help:drugs/clopidogrelH4). H4 binds irreversibly to the platelet P2Y12 receptor and is drawn on its own panel.

The model comes from Danielak and colleagues (*Eur J Clin Pharmacol* 2017, doi 10.1007/s00228-017-2334-z). They studied 63 Polish patients awaiting elective coronarography or PCI, on 75 mg daily for at least a week. The patients were 42 men and 21 women, aged 65 on average and weighing 79 kg; most were taking a statin and a proton pump inhibitor (mostly pantoprazole). The model has one compartment for clopidogrel and one for H4, and every parameter is apparent (oral data only):

- **Clopidogrel:** absorption 0.592 per hour, clearance 14,500 L/h, volume 7,660 L.
- **Formation of H4:** 4.5% of clopidogrel's clearance forms H4.
- **H4:** clearance 252 L/h, volume 4.89 L (see its page).

The paper's Figure 1 labels the two branches of clopidogrel's clearance the other way round. Its text and its AUC equation define FM as the share converted to H4. Read that way, the model reproduces the paper's own H4 exposure (13.4 against 13.6 ng·h/mL), so stanpumpR follows the text.

The curves are plasma clopidogrel and H4, in ng/mL. H4 was measured as the mass equivalent of clopidogrel, so its curve is in clopidogrel equivalents; H4 by its own molecular weight would read about 11% higher.

### CYP2C19

Danielak found one covariate: carrying a CYP2C19*2 allele cut the share forming H4 by 45%. stanpumpR reads it from the Patient Profile's **CYP 2C19** field:

- **Intermediate:** the share forming H4 falls to 0.55 of normal, Danielak's value.
- **Poor:** the share forming H4 falls to a third of normal, from the label.
- **Normal, rapid or ultrarapid:** no change. Danielak tested *17 and did not keep it.

Every carrier in the study was *1/*2, and no poor metaboliser was studied. The poor metaboliser's third comes from the Plavix label's Table 3: in ten healthy poor metabolisers, peak H4 was 0.31 to 0.39 of the normal metabolisers' after loading doses of 300 and 600 mg and on day 5 of 75 and 150 mg daily. The label's intermediate metabolisers had 0.72 to 0.95 of normal, higher than Danielak's 0.55; the model keeps Danielak's fitted value.

### Body size

No size covariate was kept. When [the scaling switch](help:models/fat-free-mass) is on, the volumes and clearances scale by fat-free mass, anchored at Danielak's patients: men of 82.3 kg and women of 73.5 kg, aged 65. The absorption rate and the share forming H4 are not scaled.

### The label disagrees about the peak

The Plavix label (Table 3) gives the peak H4 in healthy normal metabolisers as 13 ng/mL on day 5 of 75 mg daily, and 32 ng/mL after a 300 mg loading dose. This model gives about 4.7 and 18.7 ng/mL, with the peak at about 55 minutes; the label says 30 to 60 minutes. The model's exposure matches its source's measured AUC, and the label prints no AUC to compare.

Several things could explain the gap. Danielak's patients were older and mostly on a proton pump inhibitor. Their absorption was sampled sparsely, so the absorption rate is not well determined. And H4 is not dose-proportional: the label says four times the dose gives 2.0 times the peak and 2.7 times the AUC, which a linear model fitted at 75 mg cannot carry. Treat the H4 peak as a likely underestimate. stanpumpR shows the source's model and states the difference; it does not adjust a parameter to hide it.

### What is not modelled

The platelet effect. H4 inhibits each platelet it binds for that platelet's life, about 7 to 10 days, so the effect outlasts H4's half-hour half-life by days. That needs a platelet-turnover model, which stanpumpR does not have. There is no band.

The curves also assume every dose was taken (see [Cautions](help:cautions)).
