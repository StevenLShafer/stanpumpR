### The model

This is the adults' candidate of [basiliximab](help:drugs/basiliximab), the model stanpumpR chooses for adults after kidney transplantation (20-69 years). It comes from the Simulect label's means for that group: Vss 8.6 L, terminal half-life 7.2 days and clearance 41 mL/h, with a central volume of 2.82 L from the 7.1 mg/L peak after 20 mg. These close two compartments exactly: V2 5.78 L and an intercompartmental clearance of 106 mL/h. The page for [basiliximab](help:drugs/basiliximab) explains the derivation, the receptor-saturation threshold of 0.2 mcg/mL, and what is not modelled.

### Body size

The label's means carry no size term, so they belong to the group's typical patient and are scaled from there by fat-free mass. The anchor is stanpumpR's 70 kg reference man, because the label prints no adult demographics. With the fat-free-mass switch off, the label's values are used for every patient.

### Pregnancy

No basiliximab concentrations have been measured in pregnancy, and nothing is applied.
