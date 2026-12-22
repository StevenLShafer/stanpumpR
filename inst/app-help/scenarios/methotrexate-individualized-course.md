## What to look for

A 5-year-old, 18 kg, 110 cm boy with B-lineage acute lymphoblastic leukemia starts a course of **high-dose methotrexate, 1500 mg/m² infused over 24 hours**: 62.5 mg/m²/hr from 0, which the plot shows to its end at 24 hours. This is the conventional dose of St. Jude's Total Therapy Study XII, which Evans and colleagues reported in 1998.

Each child in that study had methotrexate drawn at 1 and 6 hours after the start of the infusion. In the individualized arm, the child's clearance was estimated from those two levels with a Bayesian algorithm. If the course's predicted exposure fell outside the target range, the infusion rate was changed at 8 hours to bring it to 800 µM·hour.

The exposure was the **area under the curve (AUC) of the course**. The paper does not say over what time the area was taken; the scenario, and the tool, take it from the start of the infusion until the drug is gone. The range was **580 to 950 µM·hour**, the 50th to 90th percentile of children on the conventional dose. The aim, when a dose was changed, was **800 µM·hour**. Children with B-lineage ALL whose dose was individualized fared better: continuous complete remission at five years was 76%, against 66% on the conventional dose.

This boy's levels are **8.0 µM at 1 hour and 18 µM at 6 hours**. The scenario puts them in the **Therapeutic Drug Monitoring** panel as 3.64 and 8.18 mcg/mL, since methotrexate is plotted in mcg/mL (1 µM = 0.4544 mcg/mL).
- The model's typical child of his size would be at 8.6 and 23.5 µM. His lower 6-hour level says he clears methotrexate faster than the model expects.
- The update puts his clearance at **1.21 times the model's**: 106 mL/min/m², against the model's 87 for a child his size. Evans's 1998 cohort averaged 103 mL/min/m², with a coefficient of variation of 26%.
- On the conventional dose, that clearance gives an AUC of about **521 µM·hour**, below the range. In the 1998 study this boy's rate would have been raised at 8 hours.

## Suggest the rate at 8 hours

Open **Suggest a schedule...** under the measurements and enter:
- **Start** 8, and **Maintenance from** 8: one new rate from 8 hours, as Evans changed it.
- **Dose unit** mg/m2/hr.
- **Target read as** *Area under the curve of the course*, **Area from** 0: the area counts the first 8 hours at the conventional rate too.
- **Target** 363.6, **band bottom** 263.6, **band top** 431.7. These are 800, 580 and 950 µM·hour in mcg/mL·hour (times 0.4544). The tool reads an area in the plot's units times hours.
- **Hold it to** 24, and tick **A course**: the infusion stops at 24 hours, and nothing runs on after it. (A dose table that already ends in a stop ticks the box by itself. This one has none, since the plot ends at 24 hours.)
- **Round doses to** 2.5.

**Suggest** gives **112.5 mg/m²/hr from 8 hours, stopped at 24 hours**. The course's area is 363 mcg/mL·hour, which is 799 µM·hour, and the course's total is 2300 mg/m². Evans's individualized doses had a median of 1992 mg/m² (5th to 95th percentile, 1301 to 3088).

**Apply** writes the new rate into the dose table at 8 hours, and a stop at 24 hours. The plot then shows the concentration rising after 8 hours to about 39 µM by the end of the infusion.

## Try next

- Move **Within-patient variability** from 23% to 5%, then suggest again. Each level now counts for more against the model. The update puts his clearance at 1.37 times the model's, close to the 1.4 that made these levels, and the rate at 132.5 mg/m²/hr. With two early levels and a 23% variability the update keeps much of the model's own clearance, which is why it found only 1.21.
- Change the levels to those of a slower child, **4.09 and 13.6 mcg/mL** (9.0 and 30 µM). The update puts his clearance at 0.85 times the model's, and the conventional dose gives about 746 µM·hour. That is inside the range, so the 1998 protocol left the dose alone. The tool always aims at the target, and suggests lowering the rate to 70 mg/m²/hr to reach 800. Whether to change a dose that is already in range is the clinician's choice.
- The 1998 paper limited the increase in the dose of teniposide and cytarabine to 50% of the previous course's (its Results say "each drug"). It does not say whether methotrexate's change at 8 hours was capped. The course the tool suggests for this boy, 2300 mg/m², is 53% more than 1500. To hold the course to 50% more, 2250 mg/m², set **Largest dose** to 109: the tool then gives 107.5 mg/m²/hr, a course of 2220 mg/m², and an area of 351 mcg/mL·hour (772 µM·hour), inside the range.
- Evans never lowered the rate below one that would hold 20 µM at steady state, 25% above the 16 µM that the 1986 study tied to relapse. The tool has no smallest dose. To apply that floor, work out the rate from the clearance the update gives: 20 µM is 9.09 mcg/mL, and the rate is that concentration times the clearance. For this boy's 106 mL/min/m², it is about 58 mg/m²/hr.

## Background

The 1986 study (108 children with standard-risk ALL) gave every child the same dose: 200 mg/m² as a bolus, then 800 mg/m² over 24 hours. Their steady-state levels ranged from 9.3 to 25.4 µM. Children below 16 µM were about three times as likely to relapse during therapy. The 1998 trial, which individualized the dose, was based in part on that finding.

How the dose was individualized:
- In the 1998 trial, Evans estimated clearance with a two-compartment model and a Bayesian algorithm. stanpumpR uses the library's model for children, Taylor 2023 (the MTXPK.org model, three compartments). Its typical clearance for this boy, 87 mL/min/m², is close to the 1986 cohort's mean of 78.4 mL/min/m² and below the 1998 cohort's 103.
- The 1998 paper does not say whether the 24-hour infusion began with a loading dose. The scenario gives it as a constant rate.

[Suggest a schedule](help:models/tdm-schedule) explains the area under the curve of a course and the other targets. [Bayesian updating](help:models/bayesian) explains what the update estimates. Leucovorin rescue is not modelled, nor is the hydration and urine alkalinization given with high-dose methotrexate. Evans also measured methotrexate at 23 and 42 hours; the paper does not say what those levels were used for, and the scenario leaves them out. This is a teaching scenario, not a dosing protocol.

Evans WE, Crom WR, Abromowitch M, et al. Clinical pharmacodynamics of high-dose methotrexate in acute lymphocytic leukemia: identification of a relation between concentration and effect. *N Engl J Med* 1986;314:471-477 ([doi 10.1056/NEJM198602203140803](https://doi.org/10.1056/NEJM198602203140803)).

Evans WE, Relling MV, Rodman JH, Crom WR, Boyett JM, Pui CH. Conventional compared with individualized chemotherapy for childhood acute lymphoblastic leukemia. *N Engl J Med* 1998;338:499-505 ([doi 10.1056/NEJM199802193380803](https://doi.org/10.1056/NEJM199802193380803)).
