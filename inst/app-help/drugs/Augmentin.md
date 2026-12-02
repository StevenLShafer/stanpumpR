### One product, one drug drawn

Augmentin is amoxicillin with clavulanate potassium, taken by mouth. Adults take **500/125 mg every 12 or 8 hours, or 875/125 mg every 12 hours**. Children are dosed in mg/kg of amoxicillin.

Enter Augmentin in the dose table in mg of amoxicillin, as it is prescribed (for example `875 mg PO bid`). stanpumpR draws [amoxicillin](help:drugs/amoxicillin), with the library's own amoxicillin model, the one used for amoxicillin alone.

Clavulanate is not drawn. It has almost no antibacterial effect of its own; it protects amoxicillin from the beta-lactamases some bacteria make. Steven L. Shafer decided on 2026-11-23 that clavulanate, which is never given alone, is not a drug in stanpumpR.

Clicking the amoxicillin panel opens the dose dialog for Augmentin when Augmentin is what the dose table holds. If amoxicillin is also entered on its own, the two are drawn as one amoxicillin curve.

### How it compares with the label

The label (USAntibiotics, NDA 050575) gives amoxicillin's area under the curve over a day as 53.5 mcg·h/mL on 875/125 mg every 12 hours in 14 healthy adults, taken with a light meal. The amoxicillin model gives 62.4 for a 70 kg man, 17% higher, and a peak of 11.0 mcg/mL against the label's 11.6; it was fitted in adults with and without obesity, mostly women.

Not offered: Augmentin ES-600, a high-dose suspension for children, and Augmentin XR, an extended-release tablet, whose absorption differs from the tablets'.
