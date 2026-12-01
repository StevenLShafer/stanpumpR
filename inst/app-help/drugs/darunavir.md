### The model

The model comes from Stillemans and colleagues (*Eur J Clin Pharmacol* 2021;77:607-616, doi 10.1007/s00228-020-03036-2). They first built the model in 127 adults with HIV in Brussels (*Clin Pharmacokinet* 2021;60:177-189, doi 10.1007/s40262-020-00920-z), most taking 800 mg once daily boosted with cobicistat. They then tested it in 164 patients taking darunavir boosted with ritonavir, and refitted it to both groups together, 240 patients (51 were in both). stanpumpR uses that combined fit.

The model has one compartment with first-order absorption. Its parameters are apparent (divided by the unknown bioavailability):

- **Absorption:** ka 0.724 /h.
- **Clearance:** CL/F 12.4 L/h in a man whose CYP3A5 is functional, 15.1% lower in women, and 12.6% lower without functional CYP3A5 (below).
- **Volume:** V/F 147 L.

The curve is total darunavir in plasma. About 95% is bound to protein, mainly alpha-1 acid glycoprotein.

### Boosted darunavir

Darunavir is always taken with a booster, ritonavir (Prezista with Norvir) or cobicistat (Prezcobix, Symtuza). The booster blocks the CYP3A enzyme that clears darunavir. The label reports that ritonavir raises its bioavailability from 37% to 82% and lowers its intravenous clearance from 32.8 to 5.9 L/h.

So this is a model of boosted darunavir. A dose is mg of darunavir taken with its booster, and the model is the same for both boosters: the combined fit moved clearance by only 2% when the ritonavir patients were added. The booster's own concentration is not plotted, and darunavir taken without a booster is not modelled.

### Covariates

- **Sex** is applied.
- **CYP3A5** has no Patient Profile field. It is held at *3/*3, the genotype without functional CYP3A5, which is the commonest in the source (46%) and in people of European ancestry. A patient with functional CYP3A5 (\*1/\*1 or \*1/\*3, more common in people of African ancestry) clears darunavir about 14% faster.
- **SLCO3A1** (a transporter gene variant on the volume) is held at the common genotype, GG.

So a man's clearance is 10.8 L/h and a woman's 9.2 L/h.

### Body size

The source found no effect of weight, so its clearance and volume are scaled by fat-free mass when [the scaling switch](help:models/fat-free-mass) is on. The scaling is anchored at the source's typical patients (73 kg, 48 to 55 years), who get the published values; the clearance is anchored at the typical patient of the patient's own sex, because the source's sex term already holds the difference between the sexes.

Children are an extrapolation from these adults. The label doses children from 3 years and 10 kg by weight. Tsirizani 2024 modelled 59 African children; that model is not used here.

### Checks

These checks use 800 mg once daily at steady state, with [the scaling switch](help:models/fat-free-mass) off:

| | This model | Source |
|---|---|---|
| AUC over 24 h, man (mcg·h/mL) | 73.8 | median 76.2 (Stillemans, simulated) |
| AUC over 24 h, woman (mcg·h/mL) | 86.9 | |
| AUC over 24 h, label, with ritonavir (mcg·h/mL) | | median 87.9 and 87.8 in two trials |
| Half-life (h) | 9.4 | about 15 (label) |

The label's trials sampled more densely, and ritonavir boosts a little more than cobicistat. The one-compartment model, fitted mostly to single samples, has a shorter half-life than the label's.

### Dose

Doses are entered in mg of darunavir, as labelled, always with the booster:

- **Adults without darunavir resistance substitutions:** 800 mg once daily with ritonavir 100 mg (Prezista) or cobicistat 150 mg (Prezcobix), with food.
- **Treatment-experienced adults with at least one darunavir resistance substitution, or whose baseline resistance is not known:** 600 mg twice daily with ritonavir 100 mg.
- **In pregnancy:** 600 mg twice daily with ritonavir 100 mg. The label allows 800 mg once daily to continue in a patient already stable and virologically suppressed on it before pregnancy, if a change to twice daily might compromise tolerability or adherence.
- **Children from 3 years and 10 kg:** by weight band, as the label's tables give.

Darunavir exposure rises less than in proportion to the dose, because of its binding to alpha-1 acid glycoprotein. The model is linear and was fitted mostly at 800 mg once daily, so it predicts too little exposure at 600 mg twice daily.

### What is not modelled

The following are not modelled:

- **Unbound darunavir:** the curve is total.
- **Food:** the label reports about 40% more exposure with food, and darunavir is labelled to be taken with food.
- **Interactions:** CYP3A inducers lower darunavir; darunavir and its booster raise many other drugs.
- **Pregnancy:** total exposure is lower in the third trimester by a ratio that depends on the regimen and the booster (see Pregnancy below), so nothing is applied when **Pregnant** is ticked.

### A curve assumes every dose was taken

The model was fitted to samples drawn at routine visits, timed from the dose the patient reported. A patient who misses or delays doses will have less exposure than the curve shows. See [A curve assumes the drug was taken](help:cautions).

### What is not plotted

No band is drawn. Stillemans compared troughs with 0.055 mcg/mL, the concentration that inhibits wild-type virus by half after correction for protein binding, with 0.55 mcg/mL for resistant virus, and with 2 mcg/mL, a trough recommended for treatment-experienced patients. They found no relation between exposure and viral load, CD4 count or adverse events. These are proposed trough targets, not a therapeutic range.
