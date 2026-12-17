## Units used outside the United States

Graph Options' first box, **Units used outside the United States**, shows the units most of the world uses in place of the United States'. It changes only what is **shown**, and what a field asks you to type: no model, no parameter and no simulation changes, and the number already in a field is converted at the same moment, so ticking the box does not change the patient.

| Quantity | United States | Elsewhere | 
|---|---|---|
| Partial pressure (PaO2, end-tidal and arterial CO2, barometric pressure) | mmHg | **kPa**: 1 mmHg = 0.133322 kPa, so 40 mmHg is 5.3 kPa and 100 mmHg is 13.3 kPa |
| A concentration in mcg/mL | mcg/mL | **mg/L** — the same number |
| A concentration in ng/mL | ng/mL | **µg/L** — the same number |
| A concentration in pg/mL | pg/mL | **ng/L** — the same number |
| An insulin or vasopressin concentration | mcU/mL | **mU/L** — the same number |
| Serum creatinine | mg/dL | **µmol/L**: × 88.4, so 0.9 mg/dL is 80 µmol/L |
| Serum albumin | g/dL | **g/L**: × 10 |
| Hemoglobin | g/dL | **g/L**: × 10 |
| Fibrinogen | mg/dL | **g/L**: ÷ 100 |
| Bicarbonate | mEq/L | **mmol/L** — the same number for a monovalent ion |
| Serum osmolality | mOsm/kg | **mmol/kg** — the same number |

Where the two differ only in how they are written — mcg/mL and mg/L, ng/mL and µg/L, mEq/L and mmol/L of bicarbonate — the curve and its axis do not move: only the label changes. "mc" for micro is a United States convention; laboratories elsewhere write µ.

**A molar concentration** needs the drug's molecular weight. A molar unit is shown for a drug where two things are both true: the weight was read in a source that says which moiety it belongs to (a label very often states the **salt's** weight, and the plotted analyte is usually the base), and there is published evidence the drug is reported in molar units somewhere. The rule is the same for every drug, whatever its category. Today that is 70 drugs:

- **The antiseizure drugs**, in µmol/L, the unit of the ILAE's guideline (Patsalos 2008): phenytoin, valproate, carbamazepine, phenobarbital, ethosuximide, lamotrigine, levetiracetam, topiramate, zonisamide, tiagabine, clonazepam, eslicarbazepine, cenobamate, lacosamide, gabapentin and pregabalin.
- **The drugs of the AGNP's guideline** (Hart 2026), which says that laboratories report them in mass or molar units: the antidepressants, antipsychotics, benzodiazepines, stimulants, and the opioids buprenorphine, methadone, morphine and diamorphine, with their active metabolites, in nmol/L; levodopa in µmol/L.
- **Methotrexate, paclitaxel, quinidine and chloroquine**, in µmol/L, each from a source that prints it so. Methotrexate is the one whose concentration is molar in United States practice too.

Ketamine and oxycodone are reported molar as well, but keep their mass unit for now: both take a target-controlled infusion target in the dose table, which is typed in the drug's own unit and is not converted. Suggest Dosing's targets are typed in the unit its dialog names, and converted.

Every other drug keeps its mass unit, written mg/L or µg/L. That is the right answer, not a gap: mg/L is what a laboratory outside the United States reports for propofol. Each drug's own page gives its unit.

What the box does **not** convert: the dose table (a dose is prescribed in mass everywhere), the Drug Library and Drug Thresholds dialogs, the exported workbook and slide deck, and the Simulation and TCI APIs, whose unit names are a published contract. For a drug whose unit was only relabelled those agree with the plot anyway, the number being the same; for a molar drug they do not, and the Drug Thresholds dialog says its thresholds are in each drug's own unit.

It reaches the gas panels and their shaded bands, the hovers, the Visualizer and its graphs, the [anesthesia machine screen](help:gas-engine-r), the measured levels of a [Bayesian update](help:models/bayesian) and the target of a [suggested schedule](help:models/tdm-schedule). A saved Visualizer run file always keeps mmHg and g/dL, so a run opens correctly whichever way the box is set. [GasEngineR](help:gas-engine-r) and TDMEngineR have the same box in their own panels, since neither has Graph Options. A shared link carries the setting; a new session starts with it unticked.

A note on hemoglobin: g/L is used in most of the world, and **mmol/L** in the Netherlands, Denmark and Sweden (15 g/dL is 9.3 mmol/L). stanpumpR shows g/L.

## Patient covariates

| Quantity | Entered as | Used internally | Conversion |
|---|---|---|---|
| Age | years or months | years | 1 month = 1/12 year |
| Weight | kg or lb | kg | 1 lb = 0.453592 kg |
| Height | in or cm | cm | 1 in = 2.54 cm |

Weight in pounds and height in inches have their own toggles beside the fields, so a clinician outside the United States simply leaves them in kg and cm; the Graph Options box does not touch them.

## Concentrations

Each drug is plotted in the concentration units given in the drug library: **mcg/mL** (micrograms per millilitre, equal to mg/L) or **ng/mL** (nanograms per millilitre, equal to mcg/L); exenatide and lixisenatide, whose concentrations are a thousand times lower, are in **pg/mL** (picograms per millilitre, equal to ng/L). The inhaled agents are in **per cent of one atmosphere**, and MAC equivalents are dimensionless. Mannitol is plotted as the serum osmolality it produces, in **mOsm/kg**; calcium and magnesium sulfate as the rise in serum concentration, in **mmol/L**; the heparins as an activity, in **IU/mL**, or (heparin on bypass) as the activated clotting time in seconds; and warfarin, fluindione and acenocoumarol as the **INR**. The insulins and vasopressin, dosed in units, are plotted in **mcU/mL** (microunits per millilitre, equal to mU/L; about 6 pmol/L of human insulin). Each drug's page gives its unit; broadly:

| Drugs | Plotted in |
|---|---|
| propofol, ketamine, midazolam, etomidate, remimazolam, morphine, pethidine, methadone, rocuronium, sugammadex, the local anesthetics, the antibiotics, hydrocortisone, methylprednisolone, amiodarone, and the oral analgesics and antiseizure drugs other than celecoxib and tiagabine | mcg/mL |
| remifentanil, fentanyl, alfentanil, sufentanil, hydromorphone, oxycodone, codeine, hydrocodone, oxymorphone, buprenorphine, tramadol, oliceridine, dexmedetomidine, the benzodiazepines other than midazolam and remimazolam, zolpidem, neostigmine, glycopyrrolate, vecuronium, cisatracurium, naloxone, oxytocin, dexamethasone, prednisolone, prednisone, and the antidepressants, antipsychotics, stimulants and antiemetics; semaglutide, tirzepatide, liraglutide, empagliflozin, ertugliflozin, glyburide, linagliptin and vildagliptin | ng/mL |
| metformin | mcg/mL |
| exenatide, lixisenatide | pg/mL |
| the insulins, vasopressin | mcU/mL |
| heparin, enoxaparin | IU/mL |
| calcium, magnesium sulfate | mmol/L |
| warfarin, fluindione, acenocoumarol | INR |
| heparin on bypass (heparinCPB) | ACT, seconds |

Internally, doses of a drug plotted in mcg/mL are converted to milligrams, doses of one plotted in ng/mL to micrograms, doses of one plotted in pg/mL to nanograms, and insulin units to milliunits before simulation; volumes are in litres, so concentration comes out in the plotted unit.

## Dose units

| Family | Units | Meaning |
|---|---|---|
| Bolus | g, mg, mcg, ng; and each per kg; g/m2, mg/m2, mcg/m2 | An amount at that time |
| Infusion | g/min, g/hr, mg/min, mg/hr, mcg/min, mcg/hr; and per kg; mg/kg/day; g/m2/hr, mg/m2/hr, mg/m2/day, mcg/m2/hr | A rate from that time |
| Per body surface area | mg/m2, mg/m2/hr, mg/m2/day, mg/m2 PO, U/m2 and the like | A dose per square metre of body surface area, as most chemotherapy is labelled; multiplied by the patient's Mosteller body surface area |
| Oral | g PO, mg PO, mcg PO; and each per kg; mg/m2 PO | An oral dose at that time |
| Oral form | mg PO tablet, liquid, ER, DR or XR; and per kg | An oral dose of that product, with its own absorption where the drug's forms differ; see [absorption](help:models/absorption) |
| Oral rate | mg/day PO | A daily oral dose spread evenly over each day, from that time until the drug's next rate row (amiodarone; see [its page](help:drugs/amiodarone)) |
| Enteral infusion | mg/hr PO | A rate into the gut, absorbed by the drug's oral absorption model, from that time until the drug's next mg/hr PO row (the levodopa intestinal gels) |
| Sublingual | mg SL, mcg SL; and each per kg | A dose under the tongue at that time (buprenorphine) |
| Intramuscular | the same with IM | |
| Intranasal | the same with IN | |
| Regional anesthesia | g RA, mg RA, mcg RA; and each per kg | An injection into tissue, absorbed from a depot (the local anesthetics) |
| Perineural infusion | mg/hr RA | A rate into the tissue depot, from that time until the drug's next mg/hr RA row |
| Subcutaneous | mg SC, mcg SC; and each per kg | An injection under the skin, absorbed from a depot (the incretin peptides) |
| Insulin | U SC, U/kg SC | Units of that insulin preparation, injected under the skin; a unit is a potency unit of the product, not a mass |
| Insulin pump | U/hr SC | A rate into the subcutaneous depot, from that time until the drug's next U/hr SC row (insulin lispro only); see [absorption](help:models/absorption) |
| Phenytoin equivalents | mg PE, mg PE IM, mg PE/min; and per kg | Fosphenytoin, prescribed in phenytoin sodium equivalents (see [phenytoin](help:drugs/phenytoin)) |
| Target | Plasma target, Effect site target | A target concentration in the plotted unit; see [Target-controlled infusion](help:tci) |
| Scheduled | a bolus, PO (including the oral forms), SL, IM, IN or SC unit followed by qd, bid, tid, qid or q4h, or an SC unit followed by qwk | Repeated every 24, 12, 8, 6 or 4 hours, or every week; see [The dose table](help:dose-table) |
| Gas flow | L/min | A flowmeter setting, or the ventilation set on a ventilator without fresh gas compensation |
| Ventilation | L/min (FGC) | The ventilation set on a ventilator with fresh gas compensation, which delivers what is set; the ventilation row's default (see [Inhaled anesthetics](help:inhaled-agents)) |
| Vaporizer | % | A vaporizer setting |

Which of these a given drug offers is set in the drug library and shown on its page. Per-kilogram units use the weight in the Patient Profile. Per-m2 units use the body surface area computed from the Patient Profile's weight and height by Mosteller's formula, sqrt(weight in kg x height in cm / 3600), so a 70 kg, 170 cm patient has 1.82 m2 and 400 mg/m2 is 727 mg. Like per-kilogram doses, they use total body weight whether or not **Adjust weight to fat-free mass** is ticked.

Some conversions that come up:

- 1 mg/kg/hr = 16.67 mcg/kg/min
- 100 mcg/kg/min of propofol in a 70 kg patient = 7 mg/min = 420 mg/hr
- 0.1 mcg/kg/min of remifentanil in a 70 kg patient = 7 mcg/min = 420 mcg/hr
- 400 mg/day PO of amiodarone = 16.7 mg/hr = 0.278 mg/min, given continuously
- 2400 mg/m2 of fluorouracil over 46 hours = 52.2 mg/m2/hr = 1252 mg/m2/day, which in a patient of 1.82 m2 is 95 mg/hr

## Time

The calculation works in minutes. Times are entered and displayed in the **Time units** chosen in the Time panel (minutes, hours, days or weeks), and the dose table also accepts `HH:MM`. Max time runs from five minutes up to 24 hours in minutes or hours, 365 days in days, and 52 weeks in weeks. Infusion rates stay per minute or per hour whatever the time unit. See [Time display](help:time-display).

## Rate constants and half-lives

Rate constants are per minute. The half-life of any first-order process is ln(2)/k = 0.693/k. The drug pages tabulate the half-lives of the three disposition phases and of effect-site equilibration.

## Volumes and clearances

Volumes in litres, clearances in litres per minute. Papers that report clearances in mL/min, L/h or L/day (amiodarone) are converted in the drug file; the conversion is noted there.
