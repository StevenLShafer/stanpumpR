### The model

Lamivudine's parameters come from the population model of Bouazza and colleagues (*Antimicrob Agents Chemother* 2011;55:3498-3504, doi 10.1128/AAC.01622-10). It was fitted to 2,106 plasma concentrations from therapeutic drug monitoring of 580 children in Paris, aged 2 days to 18 years (median 7.4) and weighing 1 to 84 kg (median 23). They took tablets or oral solution, to treat HIV-1 or, as newborns, to prevent transmission from their mothers. The model has two compartments and first-order absorption, with apparent (oral) parameters, each standardised to 70 kg:

- **Clearance:** CL/F 31 L/h × (weight / 70)<sup>0.75</sup> × a maturation of postmenstrual age, PMA<sup>3.02</sup> / (59<sup>3.02</sup> + PMA<sup>3.02</sup>).
- **Central volume:** Vc/F 76.4 L × weight / 70.
- **Intercompartmental clearance:** Q/F 5.83 L/h × (weight / 70)<sup>0.75</sup>.
- **Peripheral volume:** Vp/F 129 L × weight / 70.
- **Absorption:** ka 0.432 /h, with no lag.

Postmenstrual age is the gestational age at birth plus the age since birth, in weeks. Clearance reaches half its adult value for size at 59 weeks. stanpumpR reads the Patient Profile's **Gestational age at birth**; left blank, a term birth of 40 weeks is assumed, as the source did when it was not known. At a term birth the maturation is 24% at birth, 58% at 6 months, 79% at 1 year, 94% at 2 years and 99% by 4 years, so a preterm newborn is drawn with a much lower clearance. Tablet and solution did not differ.

### Who it covers

Children from birth to 18 years. An adult is an extrapolation of the children's model by weight alone, with the maturation complete. The source's adult limit, 31 L/h at 70 kg, agrees with the adult values it quotes (29.6 and 26.7 L/h) and with the Epivir label's apparent clearance of 464 mL/min (27.8 L/h) in adults with normal renal function.

### Renal function is not in the model

About 70% of lamivudine leaves unchanged in the urine, by filtration and active secretion, and the Epivir label reduces the dose from a creatinine clearance below 50 mL/min. The source had no creatinine and fitted no renal term, and stanpumpR does not invent one. The curve is therefore that of a patient whose renal function is normal for age. In renal impairment it is too low: in the label's Table 7, apparent clearance falls from 464 mL/min at a creatinine clearance of 111 mL/min to 114 at 28 and 36 at 6.

### Checks

- The label gives an AUC(0-12) of 5.53 mcg·h/mL (geometric mean) in 12 adults on 150 mg twice daily. The model's 70 kg adult gives 4.84, 12% lower.
- The source's own Table 2 gives children of 1 to 11 years on 4 mg/kg twice daily a median AUC(0-24) of 12.5 mg·h/L. The model's 20 kg, 6-year-old child gives 13.3.

### Dose

Lamivudine is not a salt: the tablets and the oral solution contain lamivudine, and the source dosed in mg of lamivudine. Doses are entered as labelled. Adults take 300 mg a day, as 150 mg twice daily or 300 mg once daily. Children 3 months or older may take the oral solution at 5 mg/kg twice daily or 10 mg/kg once daily, to at most 300 mg a day, or scored tablets by weight band from 14 kg. Epivir-HBV, a lower dose for hepatitis B, is the same drug.

### Body size

Weight acts on every disposition parameter by fixed allometric powers, 0.75 for the clearances and 1 for the volumes. With [the scaling switch](help:models/fat-free-mass) on, it is the pharmacokinetic weight; with it off, total body weight.

### Pregnancy

With **Pregnant** ticked, clearance is multiplied by 1.22. In a population analysis of 228 women, Benaboud and colleagues (*Antimicrob Agents Chemother* 2012;56:776-782) found apparent clearance 22% higher in pregnant women than in non-pregnant women. The Epivir label calls the pharmacokinetics in pregnancy similar to those in non-pregnant adults. That statement rests on 36 women studied in 1998, and the later and larger analysis is used here.

### Not modelled

- **Lamivudine triphosphate**, the active form inside cells. Its half-life is much longer than that of plasma lamivudine.
- **Food**, which slows absorption without changing the AUC (label: time to peak 0.9 hours fasting, 3.2 hours with a meal).
- **Sorbitol.** Solutions containing sorbitol, such as abacavir oral solution, lower a child's lamivudine exposure (label).

### No band

No therapeutic concentration range is established. The source found no relation between concentration and efficacy in children, and chose doses to match the adult AUC(0-24) of 8.9 to 16.6 mg·h/L after 300 mg once daily. That is an exposure target, not a range of concentrations, and is not drawn.
