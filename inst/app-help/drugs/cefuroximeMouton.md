### The model

Mouton and colleagues (2025, *Br J Clin Pharmacol*, doi 10.1002/bcp.70144) studied 20 adults in intensive care, aged 29 to 86 years (median 69) and weighing 55 to 120 kg. They were given 750 or 1500 mg every 8 hours, and six samples were drawn over one dosing interval. The model has two compartments. Clearance is 8.0 L/h × eGFR / 93, with the eGFR the MDRD equation converted to the patient's own body-surface area (mL/min, not per 1.73 m²). The volumes scale with Janmahasatian's fat-free mass about 58.2 kg: V1 6.3 L and V2 14.3 L in proportion, and Q 26.5 L/h to the power 0.75.

### When stanpumpR uses it

This is one of [three cefuroxime models](help:drugs/cefuroxime). stanpumpR uses it for adults outside the ranges of Alqahtani's larger study: older than 80 years or heavier than 111.8 kg.

### Choices stanpumpR made

The supplement multiplies the MDRD eGFR by BSA/1.73 without naming the BSA formula; stanpumpR uses Du Bois. The fat-free mass terms are the source's own, computed from total weight whether or not **Adjust weight to fat-free mass** is ticked. A blank serum creatinine is taken as normal for the patient's age and sex.
