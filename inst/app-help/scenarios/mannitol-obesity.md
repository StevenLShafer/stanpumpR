## What to look for

A 50-year-old woman, 165 cm tall and weighing 120 kg (a body mass index of 44), is given **mannitol 1 g/kg of her actual weight over 30 minutes**: 120 g, 600 mL of the 20% solution. Her osmolality before mannitol was 290 mOsm/kg. The *Time units* are hours and the plot runs for eight.

- The predicted osmolality peaks at **313 mOsm/kg**, **23 above the baseline**. The plasma mannitol under that peak is 42 mmol/L (about 760 mg/dL).
- A **60 kg woman of the same height and age**, given the same gram per kilogram (60 g), peaks 16.5 above her baseline. The dose per kilogram is the same and the peak is **40% higher** in the heavier woman.
- The reason is where mannitol goes. It stays in the extracellular fluid, which follows lean tissue and not fat. The model scales its volumes to **fat-free mass**: 57.6 kg in this patient and 39.7 kg in the 60 kg woman. Doubling the weight added 45% to the lean tissue, and to the volume mannitol distributes in (26.0 L against 17.9 L), while the dose doubled.
- The difference lasts. Two hours after the start she is 9.2 mOsm/kg above her baseline where the 60 kg woman is 6.6, and at four hours 6.2 against 4.6.

## Try next

- **Change the Weight** in the Patient Profile to **60** kg. The dose becomes 60 g and the peak 306.5, 16.5 above the baseline. Change it back to 120.
- **Find the dose that matches.** Change the units of the dose to **g over 30 min** and the dose to **85**. The peak is again 16.5 above the baseline, the 60 kg woman's. Eighty-five grams is 0.71 g per kilogram of her actual weight, and 1.5 g per kilogram of her fat-free mass, which is what the 60 kg woman's 60 g was of hers.
- **Give one bag.** A patient much above 100 kg is often simply given one 500 mL bag of the 20% solution, 100 g, whatever the weight. Enter **100** in g over 30 min: the peak is 309.4, 19.4 above the baseline. That is 0.83 g per kilogram of her actual weight. The bag caps the overdose without removing it: she still peaks above the 60 kg woman's 16.5. Then set the Sex to male, the Height to **180** and the Weight to **105**: in that man the same bag peaks 15.8 above the baseline, close to the 16.6 that 1 g/kg of his actual weight would give him. One bag is about a gram per kilogram for a large man. A short, obese woman gets fewer grams per kilogram of her actual weight from it, and a larger rise all the same. Set the patient back to female, 165 cm and 120 kg before going on.
- **Dose by ideal body weight.** Her ideal body weight is about 57 kg (Devine's formula). Enter **60** in g over 30 min: the peak is 11.6 above the baseline, below the 60 kg woman's 16.5. She has more lean tissue than a 60 kg woman of her height, so a dose by ideal body weight is smaller than her lean tissue calls for.
- **Repeat the dose.** Change the units back to **g/kg over 30 min qid** with a dose of 1 and the *Time units* to days. Every peak and every trough is higher than the lighter woman's by about the same 40%.

## Background

- The kinetics are the library's [mannitol](help:drugs/mannitol) (Kaneda and colleagues, *J Clin Pharmacol* 2010;50:536-543). Kaneda's patients included some who were obese, though the study was not designed for morbid obesity, and weight was a covariate of one of the model's volumes. From simulations with their model the authors concluded that dosing by body weight alone "can be a relative overdose in patients with morbid obesity, leading to greater than expected plasma mannitol concentrations and serum osmolality", and advised frequent osmolality checks when repeated doses are given to obese patients.
- **The scaling to fat-free mass is stanpumpR's own**, applied to every volume and distribution clearance of the model, with fat-free mass from the equation of Al-Sallami and colleagues. It points the same way as Kaneda's conclusion. It has not been checked against measurements in morbidly obese patients.
- Elimination follows the creatinine clearance, which stanpumpR also computes on the fat-free-mass weight. The model's clearance of mannitol is 75 mL/min in this patient and 51 mL/min in the 60 kg woman. See [Mannitol with reduced renal function](help:scenarios/mannitol-reduced-renal-function).
- With **Adjust weight to fat-free mass** unticked the model's volumes are the published ones for every patient, whatever the size.
- This is a research and teaching model. A predicted osmolality is **not** a dose recommendation, and mannitol is titrated to the intracranial pressure or the brain's bulk, which are observed.

## The mannitol scenarios

<!-- generated: mannitol-scenarios -->
