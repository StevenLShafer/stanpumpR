### One product, four factors drawn

Kcentra is a four-factor prothrombin complex concentrate (Beriplex P/N outside the United States). It carries the four vitamin K-dependent clotting factors, II, VII, IX and X, and the anticoagulant proteins C and S. It is approved for the urgent reversal of a vitamin K antagonist such as warfarin in an adult who is bleeding or needs urgent surgery.

The label doses Kcentra in **units of factor IX**. Enter it in the dose table in `IU/kg` or `IU` of factor IX, as it is ordered, or as a rate (`IU/kg/hr`, `IU/hr`) for an infusion. stanpumpR draws each factor in its own panel, from its own kinetics: [factor II](help:drugs/factorII), [factor VII](help:drugs/factorVII), [factor IX](help:drugs/factorIX) and [factor X](help:drugs/factorX). Each panel is the patient's own activity plus the activity infused, in IU/dL (% of normal). Proteins C and S are not drawn (Steven L. Shafer, 2026-11-29).

Each IU of factor IX carries the other factors in the ratios of Table 1 of Ostermann 2007, three batches of Beriplex P/N measured in IU/mL: 1.07 IU of factor II, 0.56 IU of factor VII and 1.40 IU of factor X (Shafer, 2026-11-29). The label gives wide ranges per 500 units of factor IX (factor II 380 to 800 units, factor VII 200 to 500, factor X 500 to 1020); a vial's own potencies are printed on it.

Clicking a factor's panel opens the dose dialog for Kcentra, because Kcentra is what the dose table holds.

### Enter the patient's own levels

Each factor has a baseline field in the Patient Profile (**Factor II**, **Factor VII**, **Factor IX** and **Factor X baseline**, IU/dL), shown while Kcentra is in the dose table. A blank field is 100 IU/dL, normal activity, the healthy volunteers of the source. A patient taking warfarin has much lower levels, often 10 to 40 IU/dL, which should be entered when they are measured. The Factor IX field is shared with ALPROLIX, whose blank is a severe haemophiliac's 0.5 IU/dL; each model's blank is its own source's.

### The regimen

The label doses Kcentra once, by the pre-treatment INR and body weight, with vitamin K given at the same time:

| Pre-treatment INR | 2 to below 4 | 4 to 6 | above 6 |
|---|---|---|---|
| Dose (units of factor IX per kg) | 25 | 35 | 50 |
| Maximum dose (units of factor IX) | 2500 | 3500 | 5000 |

The dose is by body weight up to 100 kg. It is infused at about 3 units/kg/min, up to about 210 units/min, so 25 units/kg is a little over 8 minutes; to enter it as an infusion, enter `180 IU/kg/hr` at its start and `0 IU/kg/hr` when it ends. Repeat dosing has not been established and is not recommended.

### What the curves do not show

The INR, which is what Kcentra is dosed to, is not drawn: no model links these factor levels to the INR. Nor is the vitamin K antagonist still acting, the factors used up in a bleeding patient (the source's volunteers were not bleeding), or the vitamin K that restores the patient's own production over the following hours.
