### The model

The model comes from Fauchet and colleagues (*Br J Clin Pharmacol* 2014;78:1387-1396, doi 10.1111/bcp.12459). They studied 195 women with HIV in Paris, aged 16 to 59 years and weighing 41 to 110 kg:

- **In labour (74 women):** zidovudine intravenously, 2 mg/kg over the first hour of labour and then 1 mg/kg/h until delivery.
- **Pregnant (56 women) and not pregnant (89):** 250 or 300 mg twice daily by mouth.

Because the same women received the drug both by mouth and intravenously, the clearance and volume are absolute, and the oral bioavailability was estimated. The model has one compartment with first-order absorption:

- **Clearance:** 131 L/h.
- **Volume:** 188 L.
- **Oral bioavailability:** 56%.
- **Absorption:** ka 2.86 /h, fixed at Panhard 2007's estimate.

The half-life is 1 hour. The curve is zidovudine in plasma.

### Pregnancy and labour

Fauchet tested pregnancy (by trimester and by gestational age), labour, age and weight on clearance and volume, and none changed them. Pregnant women, women in labour and women who are not pregnant therefore share one set of parameters. The model is used unchanged whether or not **Pregnant** is ticked.

The source also modelled cord blood, which reached 1.28 times the mother's concentration at steady state. The fetal concentration is not plotted.

### Body size

The source found no effect of weight, so its clearance and volume are scaled by fat-free mass when [the scaling switch](help:models/fat-free-mass) is on. The scaling is anchored at the source's typical woman (72 kg, 164 cm, 33 years), who gets the published values.

Children are an extrapolation from these adults. Fauchet's 2013 model of 247 children aged 0.15 to 18 years was fitted to oral doses only, so it cannot describe the intravenous drug, and it is not used. No model here covers neonates.

### Checks

| | This model | Source |
|---|---|---|
| 300 mg twice daily, AUC over 24 h (mcg·h/mL) | 2.56 | median 2.77 not pregnant, 2.50 pregnant |
| Half-life (h) | 0.99 | median 1 |
| Labour infusion at 72 kg, plateau (mcg/mL) | 0.55 | about 0.55 (Figure 3A) |

Against the Retrovir label (adults, section 12.3):

- **Clearance:** 1.82 L/h/kg at 72 kg, against the label's 1.6 ± 0.6.
- **Bioavailability:** 56%, against 64 ± 10%.
- **Volume:** 2.6 L/kg, against 1.6 ± 0.6. The label's studies sampled for a shorter time, and a volume depends on how a study is done more than a clearance does.

### Dose

Doses are entered in mg of zidovudine, as labelled:

- **Adults:** 300 mg twice daily, or 200 mg three times daily, by mouth.
- **In labour:** 2 mg/kg intravenously over 1 hour, then 1 mg/kg/h until the cord is clamped. Enter these as three rates: 2 mg/kg/hr at the start of labour, 1 mg/kg/hr an hour later, and 0 mg/kg/hr when the cord is clamped (or use **Stop** on the plot), or the infusion runs on to the end of the plot.
- **Children from 4 weeks:** by weight band: 12 mg/kg twice daily from 4 to under 9 kg, 9 mg/kg twice daily from 9 to under 30 kg, and 300 mg twice daily from 30 kg.

Fauchet's simulations found that the labour infusion gave the fetus more exposure than needed. They proposed halving it (1 mg/kg/h for 1 hour, then 0.5 mg/kg/h), or giving 300 mg by mouth every 5 hours during labour. These are proposals, not the label's dose.

### What is not modelled

The following are not modelled:

- **The active moiety:** intracellular zidovudine triphosphate.
- **The glucuronide.**
- **Renal impairment:** the label lowers the dose below a creatinine clearance of 15 mL/min.
- **Interactions:** for example, Panhard 2007 found clearance 2.24 times higher with nelfinavir than with indinavir.

### A curve assumes every dose was taken

See [A curve assumes the drug was taken](help:cautions).

### What is not plotted

There is no therapeutic range for plasma zidovudine. Fauchet compared exposures with two areas under the curve over 24 hours:

- **3 to 5 mcg·h/mL:** the exposure usually aimed for.
- **Above 8.4 mcg·h/mL:** associated with anaemia in infants.

These are exposures, not concentrations, so no band is drawn.
