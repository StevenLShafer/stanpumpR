### One name, the model chosen for the patient

stanpumpR holds 2 published models of baloxavir. You do not choose between them: stanpumpR picks the model whose study population best matches the patient you entered (a rule of Steven Shafer's, 9 November 2026). The References panel under the plot names the model in use.

| Model | Source | Studied in |
|---|---|---|
| [baloxavirKoshimichi](help:drugs/baloxavirKoshimichi) | Koshimichi 2020 | 1827 healthy subjects and patients with influenza, 12-85 years, 36-217 kg |
| [baloxavirRetout](help:drugs/baloxavirRetout) | Retout 2026 | 1795 patients with influenza and their household contacts, 1 year and over |

**The rule.** Among the models whose studied age and weight ranges include the patient, the one fitted to more patients is chosen, then the newer. If none includes the patient, the one whose ranges are nearest is chosen.

**What that means for baloxavir.** Both studies include adolescents and adults, and Koshimichi's is the larger, so it is chosen for a patient within the ranges it studied: 12 to 85 years and 36.0 to 217.3 kg. Outside either range Retout's model is chosen: children under 12, and also a patient over 85 years, under 36 kg or over 217.3 kg. Retout studied no child under 1 year, so an infant's curve is an extrapolation. The two models agree for adults: for a 70 kg non-Asian adult given 40 mg, the AUC is 3660 ng·h/mL with Koshimichi's and 3630 with Retout's.

### What is plotted

Baloxavir marboxil is a prodrug that is almost completely converted to baloxavir (baloxavir acid), the active drug. The curve is plasma baloxavir in ng/mL, and doses are entered in mg of baloxavir marboxil, as Xofluza is labelled. Both models' parameters are apparent (divided by the bioavailability).

Baloxavir has a long half-life, about 79 hours (label). A single dose treats influenza, so the curve is followed over days.

### Doses

The label gives a single oral dose to patients 5 years and older: under 20 kg, 2 mg/kg of the suspension from bottles (or one 30 mg packet from 15 to under 20 kg); 40 mg from 20 to under 80 kg; and 80 mg from 80 kg. Xofluza is not indicated under 5 years, because of more treatment-emergent resistance; the model's curve for a child of 1 to 4 years describes exposure only. Enter it as `2 mg/kg PO` or `40 mg PO` at time 0. Food lowers the peak by 48% and the AUC by 36%; neither model includes it.

### Race

Both studies found that Asian patients have about twice the exposure of non-Asian patients of the same weight. Enter the patient's **Race** in the Patient Profile; any Asian category takes the sources' Asian factors. The default (not entered) is non-Asian.

### Checks

These checks have [the scaling switch](help:models/fat-free-mass) off:

| Patient and dose | This model | Source |
|---|---|---|
| Non-Asian man, 70 kg, 40 mg | AUC 3660 ng·h/mL | Retout's adult model, 3630; the label's Table 5 (healthy adults and adolescents, race not given), 5520 |
| Japanese man, 60 kg, 40 mg | AUC about 7450 | Retout Table 3 (Asian patients under 80 kg, CAPSTONE-1), mean 6350 |
| Child 5-11 years, 17 kg, 2 mg/kg | AUC about 6000 | label Table 7, mean 5830 |
| Child 5-11 years, 35 kg, 40 mg | AUC about 5000 | label Table 7, mean 4360 |

### What is not plotted

No band is drawn. The sources relate the response to the concentration 24 hours after the dose (Koshimichi: shorter symptoms from 20 ng/mL) or, for prophylaxis, 240 hours after it (Retout). These are targets for choosing a dose, not an established therapeutic range.

### Pregnancy

No pharmacokinetics of baloxavir in pregnancy have been published.
