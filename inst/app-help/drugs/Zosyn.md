### One product, one drug drawn

Zosyn is piperacillin and tazobactam. The label names each dose by the combined weight: **4.5 g of Zosyn is 4 g of piperacillin and 0.5 g of tazobactam**. Enter Zosyn in the dose table in that weight (`g`, `mg/kg`, or a rate such as `g/hr`), as it is ordered. stanpumpR draws its active component, [piperacillin](help:drugs/piperacillin), at eight ninths of each dose. Steven L. Shafer named the product on 2026-11-18: "Call it Zosyn," and "The PK should be labelled piperacillin."

Tazobactam is not drawn. It is a beta-lactamase inhibitor that protects piperacillin from some bacterial enzymes and has no useful antibacterial effect of its own. Steven L. Shafer decided on 2026-11-24 that a component of a combination product that only changes the efficacy or exposure of the other is not drawn.

Clicking the piperacillin panel opens the dose dialog for Zosyn, because Zosyn is what the dose table holds.

### The regimen

The label gives every dose as an infusion over 30 minutes:

| Indication | Adults | Children 2 months to 9 months | Children over 9 months, up to 40 kg |
|---|---|---|---|
| Nosocomial pneumonia (with an aminoglycoside) | 4.5 g every 6 hours | 90 mg/kg every 6 hours | 112.5 mg/kg every 6 hours |
| Other indications (appendicitis and peritonitis in children) | 3.375 g every 6 hours | 90 mg/kg every 8 hours | 112.5 mg/kg every 8 hours |

The children's doses are for normal renal function; the label says that the dosage in children with renal impairment has not been determined. A child over 40 kg with normal renal function receives the adult dose. To enter a 30-minute infusion of 4.5 g, enter `9 g/hr` at its start and `0 g/hr` half an hour later, and repeat every 6 hours. The label lowers the adult dose when the creatinine clearance is 40 mL/min or less (for example 2.25 g every 6 hours from 20 to 40 mL/min in the other indications), and gives doses for hemodialysis and CAPD. Extended (4-hour) and continuous infusions, common in practice, are entered as rates in the same way.
