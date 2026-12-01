### One product, one drug drawn
Kaletra is lopinavir co-formulated with ritonavir, for HIV-1 infection. It comes as tablets of 200 mg lopinavir with 50 mg ritonavir (and 100/25 mg) and as an oral solution of 80/20 mg per mL.

Enter Kaletra in the dose table in mg of lopinavir, as it is prescribed (for example `400 mg PO bid`). stanpumpR draws [lopinavir](help:drugs/lopinavir).

Ritonavir is not drawn. It is there to block the liver enzyme (CYP3A) that would otherwise clear most of the lopinavir. Every patient in the source study took ritonavir with each dose, so its effect is already part of the lopinavir model. This follows the rule Steven L. Shafer gave for Paxlovid on 2026-11-24.

Clicking the lopinavir panel opens the dose dialog for Kaletra, because Kaletra is what the dose table holds.

### The regimen
The label (revised 7/2026) gives these doses for adults:

| Regimen | Dose of lopinavir (with ritonavir) |
|---|---|
| Twice daily | 400 mg (with 100 mg) twice daily |
| Once daily | 800 mg (with 200 mg) once daily |
| With efavirenz, nevirapine or nelfinavir | 500 mg tablets (520 mg solution) twice daily |

The model was fitted to the tablets. The oral solution is entered the same way and drawn with the tablets' model, but it is not the same product: a meal raises the solution's AUC 130%, against 19% for the tablets (label, 12.3).

Once-daily dosing is not recommended with three or more lopinavir resistance substitutions, with carbamazepine, phenobarbital or phenytoin, with efavirenz, nevirapine or nelfinavir, in children under 18 or in pregnancy. Children are dosed by body surface area or weight; the model was fitted in adults only.

### Interactions
Ritonavir inhibits CYP3A strongly, and lopinavir/ritonavir interacts with many drugs. stanpumpR does not model these interactions, nor the effect of other drugs on lopinavir. Check the label's interaction tables before prescribing.
