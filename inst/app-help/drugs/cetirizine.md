### One name, the model chosen for the patient

stanpumpR holds 2 models of cetirizine. You do not choose between them: stanpumpR picks the model whose study population best matches the patient you entered (a rule of Steven Shafer's, 9 November 2026). The References panel under the plot names the model in use.

| Model | Source | Studied in |
|---|---|---|
| [cetirizinePitsiu](help:drugs/cetirizinePitsiu) | Pitsiu 2004 | 112 children taking oral cetirizine, 0.5-12 years |
| [cetirizineFDA](help:drugs/cetirizineFDA) | Derived from the FDA review of intravenous cetirizine (NDA 211415) | 24 healthy adults given 10 mg intravenously and as a tablet |

**The rule.** Among the models whose studied age and weight ranges include the patient, the one fitted to more patients is chosen, then the newer. If none includes the patient, the one whose ranges are nearest is chosen.

**What that means for cetirizine.** Children to 15 years get Pitsiu's model and patients from 16 the adult model. Between 12 and 18 the nearer range wins. At 15 both are three years away, and Pitsiu's, the larger study, is chosen unless the child weighs more than 53 kg, the heaviest it studied.

No adult population model of cetirizine has been published. The adult model is derived from one study's intravenous and oral exposures, as its page explains.

### Doses

Doses are in mg of cetirizine hydrochloride, as every US product is labelled. Oral doses are tablets, chewables or syrup (**mg PO**, **mg PO qd**, **mg PO bid**). An intravenous injection (Quzyttir, 10 mg over 1 to 2 minutes) is entered as a bolus in **mg**.

### No band, no effect site

Cetirizine has no therapeutic range, and the curve is the plasma concentration: its effect on the skin's response to histamine lags the plasma, and no equilibration rate has been published for it.

### What the curves leave out

- **The kidneys.** About half of each dose leaves unchanged in the urine. Neither model has a renal term. The label reports clearance unchanged in mild renal impairment (creatinine clearance 42-77 mL/min) and 70% lower in moderate impairment (11-31 mL/min) and on haemodialysis, so in such a patient cetirizine accumulates well above these curves.
- **Age.** The label's 16 subjects of mean age 77 had 40% lower clearance than 14 of mean age 53, which it puts down to their kidneys.
- **The liver.** Clearance was 40% lower in chronic liver disease.
- **Food.** A meal leaves the amount absorbed unchanged but delays the peak by 1.7 hours and lowers it by 23%.
