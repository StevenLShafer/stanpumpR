### One product, three drugs

Biktarvy tablets contain **50 mg of bictegravir, 200 mg of emtricitabine and 25 mg of tenofovir alafenamide** (TAF). You enter Biktarvy in the dose table in tablets: `tablet PO`, or `tablet PO qd` for the daily dose. stanpumpR then simulates and draws the three components separately, each with its own model and in its own panel:

- [bictegravir](help:drugs/bictegravir);
- [emtricitabine](help:drugs/emtricitabine);
- [tenofovir alafenamide](help:drugs/tenofovirAlafenamide), drawn with the [tenofovir](help:drugs/tenofovir) it forms.

All three are drawn because all three are active. Clicking a component's panel opens the dose dialog for Biktarvy, because Biktarvy is what the dose table holds.

### The dose

Adults and children weighing at least 25 kg take one 50/200/25 mg tablet once daily, with or without food. Children weighing 14 to less than 25 kg take one 30/120/15 mg tablet, which is 0.6 of the adult tablet, component for component. Enter it as 0.6 tablet.

### Renal function

Emtricitabine and tenofovir are cleared by the kidneys, so their curves follow the Patient Profile's serum creatinine. The label does not recommend Biktarvy at a creatinine clearance of 15 to below 30 mL/min, nor below 15 mL/min in patients not on chronic haemodialysis. Each component's page describes its renal term and its limits.

### A curve assumes every dose was taken

Biktarvy is taken at home every day, and patients miss doses: see [A curve assumes the drug was taken](help:cautions).

### Pregnancy

The models apply what was measured for each component in the third trimester. Bictegravir's clearance roughly doubles (Powis 2025). TAF's bioavailability falls slightly. Emtricitabine's clearance follows the rise in filtration, and tenofovir's rises 13%, both only while the serum creatinine is left blank: a creatinine measured in pregnancy already carries the change.
