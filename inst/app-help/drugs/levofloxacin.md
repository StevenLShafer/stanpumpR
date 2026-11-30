### One name, the model chosen for the patient

stanpumpR holds 2 published models of levofloxacin. You do not choose between them: stanpumpR picks the model whose study population best matches the patient you entered (a rule of Steven Shafer's, 9 November 2026). The References panel under the plot names the model in use.

| Model | Source | Studied in |
|---|---|---|
| [levofloxacinTao](help:drugs/levofloxacinTao) | Tao 2026 | 191 Chinese children with severe Mycoplasma pneumonia, 0.16-16 years |
| [levofloxacinPreston](help:drugs/levofloxacinPreston) | Preston 1998 | 272 adults with serious community-acquired infection, 18 years and over |

**The rule.** Among the models whose studied age and weight ranges include the patient, the one fitted to more patients is chosen, then the newer. If none includes the patient, the one whose ranges are nearest is chosen.

**What that means for levofloxacin.** Children up to 16 get Tao's model and adults from 18 get Preston's. A 17-year-old is one year from each range; neither paper printed a weight range, so the larger study, Preston's, is chosen.

### Doses

Doses are in mg of levofloxacin, as the injection is labelled. The label gives 250 to 750 mg intravenously over 60 to 90 minutes once a day, so a dose is usually entered as a rate (500 mg/hr at 0, then 0 mg/hr at 60), each day's dose its own pair of rows. A bolus and the repeating units (mg qd, mg bid) are offered too.

### Threshold, no band

The threshold line is free levofloxacin at 2 mg/L, the top of the European breakpoint (EUCAST) for *Streptococcus pneumoniae* treated at the high dose, the respiratory pathogen levofloxacin is given for. Levofloxacin is 24 to 38% bound to plasma protein, so the line is drawn at 2.9 mg/L of total drug. Levofloxacin's effect follows its exposure, the free area under the curve over a day divided by the MIC (80 or more), so it has no range on the curve; no band is drawn ([Antibiotics](help:models/antibiotics)).

### Pregnancy

Levofloxacin is cleared mainly unchanged by the kidney. Sawe and colleagues (2025) found pregnancy raised its clearance by 38% in women treated for tuberculosis; Hughes and colleagues (2025) saw a rise in the second trimester but not the third. With **Pregnant** ticked and the serum creatinine left blank, the adult model raises the renal function by half, which raises the clearance of the reference woman by 33%.
