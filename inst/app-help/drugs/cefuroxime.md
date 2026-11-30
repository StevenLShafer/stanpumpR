### One name, the model chosen for the patient

stanpumpR holds 3 published models of cefuroxime. You do not choose between them: stanpumpR picks the model whose study population best matches the patient you entered (a rule of Steven Shafer's, 9 November 2026). The References panel under the plot names the model in use.

| Model | Source | Studied in |
|---|---|---|
| [cefuroximeSchouwenburg](help:drugs/cefuroximeSchouwenburg) | Schouwenburg 2026 | 45 critically ill Dutch term neonates and children, 0-16.8 years, 2.8-70 kg |
| [cefuroximeAlqahtani](help:drugs/cefuroximeAlqahtani) | Alqahtani 2018 | 78 adults having coronary artery bypass surgery, 18-80 years, 41-111.8 kg, arterial samples |
| [cefuroximeMouton](help:drugs/cefuroximeMouton) | Mouton 2025 | 20 critically ill adults, 29-86 years, 55-120 kg |

**The rule.** Among the models whose studied age and weight ranges include the patient, the one fitted to more patients is chosen, then the newer. If none includes the patient, the one whose ranges are nearest is chosen.

**What that means for cefuroxime.** Adults within 18-80 years and 41-111.8 kg get Alqahtani's model, the largest study and the only one sampled from an artery. Adults older than 80 or heavier than 111.8 kg get Mouton's critically ill adults. Children up to 16.8 years get Schouwenburg's model.

### Doses

Doses are in mg of cefuroxime, as cefuroxime sodium for injection is labelled. Give a bolus (mg), or a short infusion as a rate and a 0 rate when it stops. A dose can repeat on its own: 1500 mg bid, or 750 mg tid.

### Threshold, no band

The threshold line is free cefuroxime at 4 mg/L, the EUCAST epidemiological cut-off of *Staphylococcus aureus*. Cefuroxime is about half bound to plasma protein, so the line is drawn at 8 mg/L of total drug. Cefuroxime kills in proportion to the time the free concentration stays above the MIC (Alqahtani's target is 65% of the dosing interval), so the line matters more than any peak. No band is drawn: no source for cefuroxime's bactericidal concentrations has been read ([Antibiotics](help:models/antibiotics)).

### Pregnancy

Philipson and Stiernstedt gave 750 mg intravenously to the same seven women in late pregnancy and again outside it. Clearance was 15.5 L/h at term against 11.9 L/h outside pregnancy, 1.30 times higher. Cefuroxime is cleared by the kidney. With **Pregnant** ticked and the serum creatinine left blank, the adult models raise the renal function by half. That makes Alqahtani's clearance 1.26 times higher and Mouton's 1.5 times higher.
