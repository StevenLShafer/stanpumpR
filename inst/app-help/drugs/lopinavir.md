Lopinavir is an HIV-1 protease inhibitor. It is given only with ritonavir, as [Kaletra](help:drugs/Kaletra), so it is entered in the dose table as Kaletra, in mg of lopinavir.

### The model
The model comes from Schipani and colleagues (*Antivir Ther* 2012;17:861-868, doi 10.3851/IMP2095). They studied 375 adults with HIV from the Liverpool therapeutic drug monitoring registry, all taking lopinavir/ritonavir 400/100 mg tablets and all with an undetectable viral load: 82% men, aged 19 to 66 years (median 40), weighing 45 to 117 kg (median 72). Samples were taken at random times after a dose.

The model has one compartment with first-order absorption. Its parameters are apparent (divided by the unknown bioavailability), and ritonavir's boosting is inside them:

- **Absorption:** ka 0.20 /h, no lag.
- **Clearance:** CL/F 5.67 L/h at 72 kg, plus 0.0457 L/h for each kg above 72 (less for each kg below).
- **Volume:** V/F 45.5 L.

The paper does not write out its final clearance equation. Its Methods give weight as an additive term about the median and the genotype as additive shifts, and the model uses them that way, on Steven L. Shafer's decision of 2026-12-01.

### SLCO1B1
Schipani found lopinavir clearance 14% lower in carriers of one SLCO1B1 521C allele (a liver uptake transporter) and 37% lower in carriers of two. stanpumpR has no SLCO1B1 field, so the curve is for the common 521TT genotype, 78% of Schipani's patients.

### Body size
Weight is Schipani's own covariate on clearance, used at the weights studied, 45 to 117 kg. Below 45 kg the clearance is the 45 kg value scaled by weight to the power 0.75, since nobody lighter was studied. When [the scaling switch](help:models/fat-free-mass) is on, the weight used is the pharmacokinetic weight, and the volume scales by fat-free mass, anchored at Schipani's patients. The curve for a child is an extrapolation.

### Checks
At steady state on 400 mg twice daily, with the scaling switch off, the model gives an AUC over 12 hours of 70.5 mcg·h/mL, a peak of 6.7 mcg/mL and a trough of 4.4 mcg/mL. The label's 19 patients had an AUC of 92.6 ± 36.7, a peak of 9.8 ± 3.7 and a trough of 5.5 ± 2.7 mcg/mL. The AUC and trough are within one standard deviation. Schipani had few samples in the absorption phase, so the peak is the least certain number. The model's half-life is 5.6 hours; the label gives 6.9 ± 2.2.

### Therapeutic range
No band is drawn. A trough of 1 mg/L is a proposed minimum for patients new to protease inhibitors (and 5.7 mg/L has been proposed for salvage therapy), from a therapeutic drug monitoring guideline (La Porte 2006) that has not yet been read here. Schipani calls the 1 mg/L "alleged".

### Not modelled
SLCO1B1 genotype, drug interactions (enzyme inducers were excluded from the study), and food (a meal raises the tablet's AUC 19%, the label says).
