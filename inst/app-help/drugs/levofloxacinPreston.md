### The model

Preston and colleagues (1998, *Antimicrob Agents Chemother* 42:1098-1104) studied 272 adults treated with intravenous levofloxacin for community-acquired infection of the lungs, skin or urinary tract. Their mean age was 47 years and mean weight 78 kg; 60% were men, 60% Caucasian, 29% Black and 10% Hispanic. Patients with a creatinine clearance below 20 mL/min were excluded.

The model has two compartments: V1 0.836 L per kg of body weight, and the rate constants Kcp 0.487 /h and Kpc 0.647 /h, so the peripheral volume and the intercompartmental clearance follow V1. Clearance is the paper's demographic model, validated in 100 patients it was not fitted to:

CL = 5.945 + race term + 0.070 × creatinine clearance − 0.032 × age (L/h)

with the creatinine clearance by Cockcroft-Gault. A blank serum creatinine is taken as normal for the patient's age and sex: 0.9 mg/dL in men and 0.8 in women from 18 years. For a 17-year-old, the age-adjusted normal is put on the adult scale before Cockcroft-Gault, as for every adult renal equation. An entered creatinine is put on that scale the same way.

### When stanpumpR uses it

This is one of [two levofloxacin models](help:drugs/levofloxacin). stanpumpR uses it for adults, and for a 17-year-old.

### Choices stanpumpR made

**Race.** The paper fitted a term for each race. stanpumpR holds it at the study's own mix, −1.381 L/h, so every patient gets the curve of the study's population. Applying the patient's race would move clearance by up to 1.8 L/h; the drug's label says race did not affect clearance. This awaits Steven Shafer's decision.

**The demographic model, not the mean.** The paper's population mean clearance, 9.27 L/h, carries no renal function. The demographic model does, and gives 8.8 L/h at the study's mean creatinine clearance and age.

### A check from another study

Roberts and colleagues (2016, *Antimicrob Agents Chemother* 60:1459) studied 35 adults, half of them critically ill: clearance 8.66 L/h on average, 7.49 L/h at the median, at a creatinine clearance of 70 mL/min and ages of 61 to 70. This model gives 7.4 L/h at 70 mL/min and 65 years. For a 70 kg, 35-year-old man with normal creatinine it gives 11.4 L/h (190 mL/min), within the label's 144 to 226 mL/min in healthy volunteers.
