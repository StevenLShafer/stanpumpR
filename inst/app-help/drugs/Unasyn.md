### One product, one drug drawn

Unasyn is ampicillin and sulbactam. The label names each dose by the combined weight: **3 g of Unasyn is 2 g of ampicillin and 1 g of sulbactam**, and 1.5 g is 1 g with 0.5 g. Enter Unasyn in the dose table in that weight (`g`, `mg/kg`, a rate such as `g/hr`, or the 15-minute infusion below), as it is ordered. stanpumpR draws its active component, [ampicillin](help:drugs/ampicillin), at two thirds of each dose.

The grams on the label are ampicillin and sulbactam themselves, not their sodium salts — "Each 1.5 g vial contains ampicillin 1 g and sulbactam 0.5 g (equivalent to 1.063 g ampicillin sodium and 0.547 g sulbactam sodium)" — so a dose is entered as prescribed, with no conversion.

Sulbactam is not drawn. It is a beta-lactamase inhibitor, given here to protect ampicillin from beta-lactamases, and the source of the ampicillin model declined to compute target attainment for it: "Because sulbactam itself has no antimicrobial effect and its function is to provide extended bacterial coverage against bacteria resistant to ampicillin alone, it is challenging to set up a target attainment." Steven L. Shafer decided on 2026-11-24 that a component of a combination product that only changes the efficacy or exposure of the other is not drawn.

That quotation is the source's rationale for *this* calculation, not a general fact about the drug, and leaving sulbactam undrawn is a limitation of this model. The UNASYN label is more careful than the quotation: "Although sulbactam alone possesses little useful antibacterial activity **except against the Neisseriaceae**, whole organism studies have shown that sulbactam restores ampicillin activity against beta-lactamase producing strains." So sulbactam is not inert, and nothing on the ampicillin panel or its target-attainment panel speaks to whatever it contributes.

Clicking the ampicillin panel opens the dose dialog for Unasyn, because Unasyn is what the dose table holds.

### Give it over fifteen minutes

Both the label and the source give Unasyn as a 15-minute infusion, and the dose units include `g over 15 min` and its repeats (`g over 15 min q4h`, `qid`, `tid`), which is one row per dose rather than a rate and its zero. Use them. Entered as a bolus instead, a 3 g dose peaks at about 160 mcg/mL of ampicillin against the label's stated 109 to 150, the whole difference being the fifteen minutes. The peak is not what matters for a beta-lactam — the target is the time the concentration stays above the MIC — but a peak above the label's range looks wrong, and need not.

### The regimen

The label's adult dose is **1.5 g to 3 g every six hours**, to a maximum of 4 g of sulbactam a day (that is, 12 g of Unasyn). For surgical prophylaxis the relevant question is how often to redose during a long operation, and the source of this model addressed exactly that:

| Interval | What the source found |
|---|---|
| Every 2 hours | The ASHP guidelines' recommendation, which the authors conclude is "likely too conservative" |
| Every 4 hours | Reaches the 2 mg/L breakpoint in all populations, even at the strict 100%-of-interval target |
| Every 8 hours | Reaches only a low breakpoint at the strict target |

Their recommendation is **every 4 hours**. Enter it as `3 g over 15 min q4h`. See [ampicillin](help:drugs/ampicillin) for how closely stanpumpR reproduces that finding, and tick **Probability of target attainment** in Graph Options to see it computed over the population rather than for one typical patient.

The label reduces the frequency with renal function: every 6 to 8 hours at a creatinine clearance of 30 mL/min or more, every 12 hours at 15 to 29, and every 24 hours at 5 to 14.

### Set the creatinine and the heart failure

Ampicillin's clearance depends on the Cockcroft-Gault creatinine clearance and on heart failure, so enter the Patient Profile's **Serum creatinine** and **Heart failure**. A blank creatinine means an assumed normal value for age and sex. Heart failure lowers clearance by half, which is a large effect fitted in 5 patients — see [ampicillin](help:drugs/ampicillin) for what that figure rests on.
