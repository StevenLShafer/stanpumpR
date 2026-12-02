### The model

Kang and colleagues (2020, *Br J Clin Pharmacol* 86:2274-2285, doi [10.1111/bcp.14330](https://doi.org/10.1111/bcp.14330)) fitted the same model separately to three studies, all comparing Humira with the biosimilar adalimumab-adbm (Cyltezo). stanpumpR uses their phase 3 study: 644 adults with rheumatoid arthritis, all taking methotrexate, given 40 mg every other week for 48 weeks. Their mean age was 53, their mean weight 73 to 77 kg (38 to 139 kg), and more than four in five were women. The two products did not differ (clearance ratio 1.02), so the model serves Humira and its biosimilars alike.

The model has two compartments, on the apparent scale. Each injection fills an absorption depot at a constant rate over 2.8 hours, and the depot empties slowly into the blood:

- apparent clearance 0.0244 L/h × (weight/70)^0.75 × 0.560 × (albumin / 43 g/L)^−0.693, for a patient without antidrug antibodies;
- apparent central volume 2.96 L × weight/70, peripheral volume 4.27 L × weight/70, distribution clearance 0.0766 L/h × (weight/70)^0.75;
- absorption rate 0.0117 per hour (a half-time of 2.5 days).

For a 70 kg patient on 40 mg every other week, the steady-state trough is 7.0 mcg/mL and the elimination half-life 16 days. The Humira label gives mean troughs of 8 to 9 mcg/mL in rheumatoid arthritis with methotrexate, about 5 mcg/mL without it, and a half-life of about 2 weeks (10 to 20 days).

### What to keep in mind

- **Antidrug antibodies.** The curve is for a patient without them, as 95% of the study's patients were at the start; Steven Shafer chose this on 2026-12-01. Antibodies appeared in 55% of patients over 48 weeks. At the paper's reference titre of 16 clearance is 1.8 times higher, and the trough about half. Higher titres raise clearance further. The Patient Profile has no field for antibodies.
- **Methotrexate.** Every patient in the study took it, and it lowers adalimumab's clearance (the label: by 29% after one dose and 44% with repeated doses). Without methotrexate, as in most patients with Crohn's disease, ulcerative colitis, psoriasis or hidradenitis, the curve may run high. The label's mean troughs differ by indication (about 5 mcg/mL in rheumatoid arthritis without methotrexate, 8 in ulcerative colitis), and a single patient can sit well above or below them.
- **Serum albumin**, from the Patient Profile, on clearance: adalimumab and albumin are both recycled by the neonatal Fc receptor. A blank field is the reference 43 g/L (4.3 g/dL). An entry is held within the 32 to 52 g/L the study included. At 35 g/L the clearance is 15% higher.
- **CRP and rheumatoid factor** also raised clearance slightly in the study. They are held at the model's reference, 3 mg/L and 47 IU/mL.
- **Weight**, on every clearance and volume, as fitted. With the fat-free-mass switch on, the weight in these terms is the pharmacokinetic weight.
- **Adherence.** The curve assumes every dose was taken as entered; a patient at home may take less ([cautions](help:cautions)).
- **Children** were not studied. The label's troughs in juvenile arthritis (6 to 11 mcg/mL on 20 or 40 mg every other week) are the only check.

### Product and doses

Humira and its biosimilars, `mg SC` with the schedules `qwk` and `q2wk`. The usual adult dose for rheumatoid arthritis is `40 mg SC q2wk`. In adults, induction for Crohn's disease, ulcerative colitis and hidradenitis is 160 mg on day 1 and 80 mg on day 15. From day 29 the label gives 40 mg every other week in Crohn's disease and ulcerative colitis, and 40 mg weekly or 80 mg every other week in hidradenitis. Enter that as `160 mg SC` at 0, `80 mg SC` at 2 weeks, and `40 mg SC q2wk` (or, in hidradenitis, `40 mg SC qwk` or `80 mg SC q2wk`) at 4 weeks. In children the dose depends on weight and indication (the label's section 2): in Crohn's disease a child of at least 40 kg takes the adult regimen, and one of 17 to under 40 kg takes 80 mg, 40 mg and then 20 mg every other week.

### What is not plotted

Concentration only, in mcg/mL. No TNF neutralisation or disease activity is drawn, and no band. Trough targets have been proposed for inflammatory bowel disease, but they are for that indication and are not drawn.
