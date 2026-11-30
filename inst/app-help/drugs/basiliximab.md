### One name, the model chosen for the patient

stanpumpR holds three models of basiliximab (Simulect), one for each age group the Simulect label describes. You do not choose between them: stanpumpR picks the one whose population best matches the patient you entered (a rule of Steven Shafer's, 9 November 2026). The References panel under the plot names the model in use.

| Model | Studied in |
|---|---|
| [basiliximabChildren](help:drugs/basiliximabChildren) | 25 children 1-11 years, 9-37 kg, after kidney transplantation |
| [basiliximabAdolescents](help:drugs/basiliximabAdolescents) | 14 adolescents 12-16 years after kidney transplantation |
| [basiliximabAdults](help:drugs/basiliximabAdults) | adults 20-69 years after kidney transplantation |

**What that means for basiliximab.** Children up to about 11 years get the children's model, 12 to 18 years the adolescents', and 19 and over the adults'. The label says the adolescents' disposition is similar to the adults'.

### Where the models come from

The papers behind the label (Kovarik 1999 and 2001, Mentré 1999) are not yet in stanpumpR's archive. So each model is built from the label's own means, on Steven Shafer's decision of 30 November 2026, as alteplase and Kcentra were. The label gives each group's volume at steady state, terminal half-life and clearance. For adults it also gives the peak after 20 mg over 30 minutes, 7.1 mg/L, so the central volume is 20 mg / 7.1 mg/L = 2.8 L, about the plasma volume, as for most antibodies. These four numbers fix a two-compartment model exactly. The label prints no peak for children or adolescents, so their central volume is the same share of their volume at steady state as the adults', 33%.

| | Vss (L) | Half-life (days) | Clearance (mL/h) | Central volume (L) |
|---|---|---|---|---|
| Adults | 8.6 | 7.2 | 41 | 2.82 |
| Children 1-11 years | 4.8 | 9.5 | 17 | 1.57 |
| Adolescents 12-16 years | 7.8 | 9.1 | 31 | 2.55 |

In Kovarik's population analysis of 169 adult kidney recipients (*Transplantation* 1999, abstract), clearance was 36.7 mL/h, the volume 8.0 L and the half-life 7.4 days. That clearance agrees with the label's within 11%.

### Receptor saturation

The interleukin-2 receptor alpha chain (CD25) on T cells stays fully bound while basiliximab is above 0.2 mcg/mL. That concentration is drawn as the drug's threshold, so its time until threshold is how long the receptor stays blocked. The label gives 36 ± 14 days in adults on ciclosporin and steroids, and the same in children. With two 20 mg doses, the adult model stays above 0.2 mcg/mL for about 31 days, and a 6-year-old given two 10 mg doses for about 39. It is a receptor-saturation level, not a therapeutic range: in Kovarik's patients, longer saturation did not mean fewer rejections.

### Other medicines

Adding azathioprine or mycophenolate mofetil to ciclosporin and steroids lowered basiliximab's clearance by 22% and 51% on average, and receptor saturation lasted 50 and 59 days. stanpumpR does not apply this (Steven Shafer's decision of 30 November 2026). The models describe a patient on ciclosporin and steroids, so with mycophenolate the curve and the time until threshold may run short.

### Body size

The label's means carry no size term. Its studies found no clinically relevant effect of weight or sex in adults, nor of age, weight or body surface area in children. Each model's values therefore belong to its own group's typical patient, and are scaled from there by fat-free mass. The label prints no demographics. The adults' model is anchored at stanpumpR's 70 kg reference man. The children's model is anchored at a 6-year-old boy and girl, and the adolescents' at a 14-year-old boy and girl. Their sizes are the mean height and BMI of US children of those ages in 1998, when Simulect was approved (NCD Risk Factor Collaboration, *Lancet* 2020): about 120 cm and 24 kg at 6, and 164 cm and 61 kg at 14.

### Product and doses

Simulect, 20 mg within 2 hours before kidney transplantation and 20 mg on day 4, each over 20 to 30 minutes or as a bolus; below 35 kg, 10 mg each. Doses are entered in `mg` as a bolus, or in `mg/hr` as an infusion: 20 mg over 30 minutes is `40 mg/hr` from its start, then `0 mg/hr` half an hour later.

### What is not plotted

Serum concentration only, in mcg/mL, with the 0.2 mcg/mL receptor-saturation threshold. No therapeutic range is established, and there is no band.
