## What to look for

A 50-year-old, 70 kg, 175 cm man is a kidney-transplant recipient on **reduced-exposure cyclosporine**, taking **everolimus 1 mg twice a day** (`mg PO bid`). The *Time units* are **days**, and the plot runs for four weeks. Everolimus is plotted in ng/mL in whole blood.

Everolimus is a trough-guided drug, dosed twice a day to a **whole-blood trough** (the concentration about twelve hours after a dose, just before the next). The Zortress label's recommended range, for a transplant patient on **reduced-exposure cyclosporine or tacrolimus**, is **3 to 8 ng/mL** by a specific (LC/MS/MS) assay -- the band this patient belongs to and the band the plot draws. (A calcineurin-inhibitor-free regimen targets higher, about 6 to 10 ng/mL by consensus; Afinitor, the oncology product, gives no range.)

The library's model is the **Afinitor oncology population**, in which the patients took **no calcineurin inhibitor**. Cyclosporine inhibits everolimus's clearance (CYP3A4 and P-glycoprotein) and raises its exposure about 1.7-fold: the Zortress label reports CL/F 8.8 L/h for transplant patients on cyclosporine against 14.8 L/h in the model. So a transplant patient on reduced-exposure cyclosporine clears everolimus about **0.6 times** the model, and the same milligrams reach a higher trough than the model alone would predict. This is the mirror of the sirolimus scenario, where cyclosporine had been *withdrawn* and larger doses were needed.

A week after the dose was set, one trough is drawn, about twelve hours after the previous dose, as everolimus is monitored (a single C0). It is **9.5 ng/mL** -- above the 3 to 8 ng/mL band. The scenario puts it in the **Therapeutic Drug Monitoring** panel.

- **The update** reads that one trough as a clearance **0.57 times the model's** -- close to the 0.6 the Zortress label implies for a patient on cyclosporine (CL/F 8.8 against 14.8 L/h). The cyclosporine interaction, which the oncology model does not carry, shows up in the fitted clearance.
- The line named *everolimus (population)* in the legend is the model's typical patient, with no cyclosporine, whose trough on 1 mg twice a day settles near 4 ng/mL; the measured trough of 9.5 ng/mL is plotted well above it, and the individualized line -- the slower clearance of a patient on cyclosporine -- is drawn up toward it, passing just below the point (near 7, since a fit does not pass exactly through a single level).

## Suggest a schedule from the levels

Open **Suggest a schedule...** under the measurement. Everolimus's range is drawn, so the target and the way it is read are filled in for you -- **Target read as** is already **Trough before each dose**, with a **Target** of 5.5 and a band of **3** to **8** ng/mL:

- leave **Start** at 7 days, the next dose after the level, the **Dose unit** at `mg PO bid`, and **Time between levels** at 1 week;
- set **Maintenance from** to **7** and **Reach the target by** to **7**, the start; set **hold it to** to **28**, the end of the plot;
- leave **Round doses to** at **0.25** (everolimus tablets come in 0.25 mg steps).

**Suggest** gives **0.75 mg twice a day from day 7**.

- Every trough from the reach-by time to day 28 is in the band: the schedule holds the trough at 100% of the window inside 3 to 8.
- Its highest trough is 7.01 ng/mL, under the upper edge.
- At steady state the trough is in proportion to the dose. Lowering from 1 mg to 0.75 mg twice a day -- three-quarters the dose -- brings the trough from about 9.5 toward about 7 ng/mL, within the band.

## Try next

- Tick **Suggest when to take the next level** under the schedule. It proposes a trough on **day 13** -- just before a dose, before the dose can next change at **day 14** -- where the schedule predicts about **6 ng/mL**, the trough a draw would find, in time to adjust the dose if it is wrong. This is a sample rule, explained on [Suggest a schedule](help:models/tdm-schedule).
- The band is the **reduced-exposure cyclosporine or tacrolimus** range, 3 to 8 ng/mL; a calcineurin-inhibitor-free regimen targets higher (about 6 to 10 ng/mL). Both are for a **specific** assay (LC/MS/MS); older immunoassays, which also measure everolimus's metabolites, read higher, so a trough is only as good as the assay it was drawn for.
- Everolimus's clearance also falls with age and is higher in Black patients (the Zortress label), neither carried by the model, and cyclosporine is not the only interacting drug -- ketoconazole raised the exposure fifteen-fold. Before lowering a dose for a high trough, check that the sample was a true trough: a level drawn too soon after a dose reads higher than the trough.

## Background

Everolimus's model is the FDA reviewer's population model from NDA 22-334 (Afinitor): two compartments with first-order oral absorption, apparent oral parameters, whole blood, in patients with advanced solid tumours and no calcineurin inhibitor. [Everolimus](help:drugs/everolimus) gives it and the source of the band. [Suggest a schedule](help:models/tdm-schedule) explains how the schedule is fitted and rounded, and how a trough is read. [Bayesian updating](help:models/bayesian) explains what the update estimates.

This is a teaching scenario, not a dosing protocol. Everolimus targets vary with the time after transplantation, the assay, the organ and the co-medication (cyclosporine raises everolimus levels, so the dose is lower than a calcineurin-inhibitor-free regimen needs), and the dose is set by the transplant center's protocol.
