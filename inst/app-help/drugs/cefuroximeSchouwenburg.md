### The model

Schouwenburg and colleagues (2026, *Clin Pharmacokinet* 65:97-108) pooled three Dutch paediatric intensive care studies of 45 critically ill children. The children were term neonates to 16.8 years old (median 1.07 years) and weighed 2.8 to 70 kg. The model has two compartments, every parameter scaled allometrically by weight about 70 kg:

- CL = 5.29 L/h × (weight/70)^0.75 × (eGFR/81.3)^0.754 × (postnatal age/391 days)^0.0869
- V1 = 5.02 L and V2 = 12.3 L, both in proportion to weight
- Q = 27.9 L/h × (weight/70)^0.75

The eGFR is the bedside Schwartz equation (0.413 × height / serum creatinine) on the child's own creatinine. A blank serum creatinine is taken as normal for the child's age and sex.

### When stanpumpR uses it

This is one of [three cefuroxime models](help:drugs/cefuroxime). stanpumpR uses it for children up to 16.8 years.

### Choices stanpumpR made

The postnatal-age term is zero at birth, so the age is held at 1 day or more. The eGFR is held at 1 mL/min/1.73 m² or more, as the adults' model's renal function is. Both are recommendations awaiting Steven Shafer's decision. The study included only term neonates, so a preterm infant's curve is an extrapolation.
