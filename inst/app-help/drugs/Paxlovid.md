### One product, one drug drawn

Paxlovid is nirmatrelvir co-packaged with ritonavir, for COVID-19. The standard dose is **300 mg of nirmatrelvir (two 150-mg tablets) with 100 mg of ritonavir (one tablet)**, twice daily for 5 days. The dose is reduced in renal impairment (see *The regimen*).

Enter Paxlovid in the dose table in mg of nirmatrelvir, as it is prescribed (for example `300 mg PO bid` at time 0, and `0 mg PO bid` at 120 hours to end the 5-day course; without the 0 the schedule continues to the end of the plot). stanpumpR draws [nirmatrelvir](help:drugs/nirmatrelvir).

Ritonavir is not drawn. It is there to block the liver enzyme (CYP3A4) that would otherwise clear most of the nirmatrelvir. Steven L. Shafer decided on 2026-11-24 that Paxlovid shows nirmatrelvir only. Every patient in the source study took ritonavir with each dose, so its effect is already part of the nirmatrelvir model.

Clicking the nirmatrelvir panel opens the dose dialog for Paxlovid, because Paxlovid is what the dose table holds.

### The regimen

The label (revised 2/2026) gives these doses for adults:

| Patient | Dose of nirmatrelvir (with 100 mg ritonavir) |
|---|---|
| eGFR 60 mL/min or more | 300 mg twice daily for 5 days |
| Moderate renal impairment (eGFR 30 to under 60) | 150 mg twice daily for 5 days |
| Severe renal impairment (eGFR under 30), dialysis included | 300 mg on day 1, then 150 mg once daily for 4 days |

To enter the severe-impairment regimen, enter `300 mg PO` at time 0, `150 mg PO qd` at 24 hours and `0 mg PO qd` at 120 hours. On a day of hemodialysis the label gives the dose after the session (footnote to its Table 1). The model does not remove drug by dialysis, so the curve on a dialysis day is not the patient's.

The label says the optimal dose has not been established in children (section 8.4). Use in children from 12 years and 40 kg has been under a separate Emergency Use Authorization, not the label. The model was fitted in adults only.

### Interactions

Ritonavir inhibits CYP3A strongly. Many drugs taken with Paxlovid reach much higher concentrations, and some are contraindicated. stanpumpR does not model these interactions, nor the effect of other drugs on nirmatrelvir. Check the label's interaction tables before prescribing.
