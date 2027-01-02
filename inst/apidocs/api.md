# stanpumpR Simulation API

The stanpumpR Simulation API is an HTTP service for pharmacokinetic simulation.
You send it three things:

- a dose table
- the patient's covariates
- how long to simulate

It returns the predicted plasma and effect-site concentration of every drug
over that time. The results come back as JSON, CSV, Excel (xlsx) or XML, so
any language or tool can read them.

The predictions come from the same pharmacokinetic and pharmacodynamic models
as the stanpumpR web application at [stanpumpr.io](https://stanpumpr.io), with
the app's default settings (the antiseizure drug interactions on; see
`options`). The models are covariate-adjusted models drawn from the published
literature, and they cover more than 100 drugs. They are not all of one
structure: most are linear one-, two- or three-compartment models solved in
closed form, a few are solved numerically (saturable, Michaelis-Menten
elimination or absorption) or by matrix exponential (transit-chain
absorption). Each drug's structure, source and population are on its page in
the app's Help tab. They include
intravenous anesthetics and sedatives, opioids, neuromuscular blocking and
reversal agents, local anesthetics, oral analgesics, antibiotics,
corticosteroids, antiemetics, antiseizure drugs, antidepressants,
antipsychotics and stimulants. `GET /drugs` returns the current list.

> **Intended use.** stanpumpR is an advisory simulator, intended to make
> pharmacokinetics accessible to facilitate perioperative patient care,
> teaching and research. It does not control drug delivery, and it has not been
> reviewed or cleared by any regulatory agency. Its predictions are
> population-typical values for a patient with the given covariates: they do
> not account for an individual's variability, and how they apply to a patient
> is a matter of clinical judgement by the health care provider. A system that
> displays them should present them as model predictions, not measurements.

---

## At a glance

| Topic | Summary |
|---|---|
| Style | REST over HTTP. Requests are JSON. Each request is independent. |
| Endpoints | `POST /simulate`, `GET /drugs`, `GET /health` |
| Also served | The TCI API at `/tci/v1`, the [gas engine and therapeutic drug monitoring](#the-gas-engine-and-therapeutic-drug-monitoring) at `/gas/v1` and `/tdm/v1`, and the digest cards at `/digests/v1`, when the service is started with `run_apis()` |
| Response formats | JSON (default), CSV, Excel (xlsx), XML |
| State | Stateless. The server stores nothing between requests. |
| Patient data | No identifiers are needed: a request needs only weight, height, age and sex, plus optional laboratory and pharmacogenetic covariates. The service does not refuse an extra field (it is named in `warnings`), so a caller must leave identifiers out. |
| Units | Times can be sent in minutes, hours, days or weeks, and weight, height and age in common units. Every response is in minutes, kg, cm and years. |
| Versioning | `apiVersion` is `"1"`. Within version 1, fields are only added, never changed or removed. The version governs the shape of requests and responses, not the predictions: the models are revised as the literature advances, so a result is tied to a model build by `meta.build` (see [Running the service](#running-the-service)). |
| Source | Open source (MIT): [github.com/StevenLShafer/stanpumpR](https://github.com/StevenLShafer/stanpumpR) |

---

## Base URL

The API is part of the stanpumpR R package. It runs wherever the package's
service is hosted:

- on a server you operate
- on Posit Connect
- in a Docker container

The service's public addresses are `https://api.stanpumpR.io`,
`https://api.GasEngineR.io` and `https://api.TDMEngineR.io`. Each serves every
API in this document, and each address's `/health` reports the version and
the commit of the code that is running. This documentation is published at stanpumpr.io/api.

In this document, `{BASE_URL}` stands for the address of the server you use,
for example `https://api.example.org`. To run a server on your own computer,
see [Running the service](#running-the-service). Its address is
`http://127.0.0.1:8000`.

---

## Quick start

This request gives a 70 kg, 170 cm, 50-year-old man a 100 mcg bolus of
fentanyl. It returns the plasma and effect-site concentrations every 5 minutes
for 10 minutes.

```bash
curl -X POST "{BASE_URL}/simulate" \
     -H "Content-Type: application/json" \
     -d '{
           "patient":  {"weight": 70, "height": 170, "age": 50, "sex": "male"},
           "duration": 10,
           "doses":    [{"drug": "fentanyl", "time": 0, "dose": 100, "units": "mcg"}],
           "output":   {"interval": 5}
         }'
```

The response (JSON):

```json
{
  "meta": {
    "apiVersion": "1",
    "stanpumpRVersion": "0.0.1.9002",
    "build": "f0fe568de3e4074020e138bcef7a86225c8213bd",
    "generated": "2026-10-12T22:44:35Z",
    "timeUnit": "minutes",
    "duration": 10,
    "grid": "requested",
    "antiseizureInteractions": true,
    "reference": "https://stanpumpr.io"
  },
  "patient": {
    "weight": 70, "weightUnit": "kg", "height": 170, "heightUnit": "cm",
    "age": 50, "ageUnit": "years", "sex": "male", "pregnant": false, "pulmonaryHypertension": false, "heartFailure": false, "infection": "none", "race": "notEntered", "ethnicity": "notEntered", "adjustToFFM": true,
    "osmolality": 280, "creatinine": null, "gestationalAge": null, "albumin": null, "ast": null,
    "cyp2d6": "normal", "cyp2c19": "normal", "cyp2c9": "*1/*1", "cyp2b6": "normal",
    "vkorc1": "AA", "cyp4f2": "CC", "opioidTolerance": "none", "factorVIIIBaseline": null, "factorIXBaseline": null, "factorIIBaseline": null, "factorVIIBaseline": null, "factorXBaseline": null, "fibrinogenBaseline": null, "igGBaseline": null, "antithrombinBaseline": null, "vonWillebrandFactorBaseline": null
  },
  "drugs": [
    {
      "Drug": "fentanyl", "Dosed": true, "ConcentrationUnits": "ng/mL", "MEAC": 0.6,
      "PeakPlasma": 9.900982777, "TimePeakPlasma": 0,
      "PeakEffectSite": 2.407713106, "TimePeakEffectSite": 3.667123731,
      "RecoveryThreshold": 0.6
    }
  ],
  "doses": [
    {"Drug": "fentanyl", "Time": 0, "Dose": 100, "Units": "mcg", "Simulated": true}
  ],
  "events": [],
  "timeseries": [
    {"Drug": "fentanyl", "Time": 0,  "Plasma": 9.900982777,  "EffectSite": 0,           "ConcentrationUnits": "ng/mL"},
    {"Drug": "fentanyl", "Time": 5,  "Plasma": 1.641898948,  "EffectSite": 2.299320861, "ConcentrationUnits": "ng/mL"},
    {"Drug": "fentanyl", "Time": 10, "Plasma": 0.8582458204, "EffectSite": 1.51788589,  "ConcentrationUnits": "ng/mL"}
  ],
  "warnings": []
}
```

The same request from Python, with the time series returned as CSV:

```python
import io, requests, pandas as pd

request = {
    "patient":  {"weight": 70, "height": 170, "age": 50, "sex": "male"},
    "duration": 10,
    "doses":    [{"drug": "fentanyl", "time": 0, "dose": 100, "units": "mcg"}],
    "output":   {"interval": 5},
}
r = requests.post("{BASE_URL}/simulate", params={"format": "csv"}, json=request)
r.raise_for_status()
df = pd.read_csv(io.StringIO(r.text))   # columns: Drug, Time, Plasma, EffectSite, ConcentrationUnits
```

---

## Endpoints

| Method | Path | Returns |
|---|---|---|
| `POST` | `/simulate` | A simulation (see [The request](#the-request) and [The response](#the-response)). Query parameters: `format` (`json`, `csv`, `xlsx`, `xml`) and `layout` (`long`, `wide`). |
| `GET` | `/drugs` | The drugs a request can dose. For each drug: its category, its concentration units and the dose units it accepts (`Units`, always an array in JSON; comma-separated in CSV). An active metabolite that cannot be dosed itself, such as `desmetramadol`, is not listed; it appears in a result as a `drugs` row with `Dosed` false. Where the library holds several published models of one drug, only the drug is listed (for example `etoposide`); the model is chosen for the patient, and a request naming one of the models (`etoposideKroghMadsen`) is refused. `?format=csv` returns CSV. `?allowIllicitDrugs=true` adds the opt-in illicit-drug research models. |
| `GET` | `/health` | `{"status": "ok", "apiVersion": "1", "stanpumpRVersion": "...", "build": "<commit>"}` (`build` is `null` when the installation did not record its commit) |
| `GET` | `/__docs__/` | Plumber's interactive (Swagger) page, only when the service was started with `run_api(docs = TRUE)`. It can try the endpoints but does not specify them: this guide is the specification. |

### Choosing the response format

The first of these that is present sets the format:

1. the `format` query parameter (`/simulate?format=csv`)
2. `output.format` in the request body
3. the `Accept` header: `application/json`, `text/csv`, `application/xml`, or
   `application/vnd.openxmlformats-officedocument.spreadsheetml.sheet` for xlsx.
   The header is read as HTTP defines it: a type is matched whatever its
   case, by itself, then by `type/*`, then by `*/*`; the format with the
   highest `q` is used (of equals, one named exactly before one a wildcard
   allows, and JSON first among those), and `q=0` refuses a format. A header
   that names nothing the service has is answered in JSON; one that refuses
   every format the service has is answered 406

If none is given, the response is JSON. The layout (`long` or `wide`) follows
the same rule: the `layout` query parameter comes first, then `output.layout`
in the body. A `format` or `layout` at the top level of the body is not one of
these: it is ignored and named in `warnings`.

---

## The request

A request is a JSON object, sent as `application/json` (another declared
media type is refused with 415). Field names ignore case and any `_`, space or
`.`, so `weightUnit`, `weight_unit` and `WeightUnit` are the same field. A
field given more than once, in any of those spellings, is refused (400), so
the service can never pick one of two values. A field the service does not
know is ignored and named in the response's `warnings`, at every level (the
request, `patient`, `output`, `options` and the columns of `events`), so a
misspelt covariate is not defaulted in silence. The columns of `doses` are
stricter: one the service does not read (a `stopTime` on an infusion, say) is
refused (400), because ignoring it would simulate a different regimen from the
one the client meant. Set `options.unknownDoseFields` to `"warn"` to have such
a column ignored and named in `warnings` instead. `patient`, `output` and `options` must be JSON objects, and
every value, including each cell of `doses` and `events`, a single value (not
an empty array or an object); anything else is refused (400). A number is a
JSON number or a string that reads as one; `true` or `false` where a number
belongs (an age, a dose, a time, a measured concentration) is refused (400),
never read as 1 or 0. The rule against a field given twice holds inside every
object of the request: a row of `doses`, one drug's entry in `pkMultipliers`,
one run of the gas engine. There, a key written twice in the same spelling is
refused, whatever a query parameter says.

```jsonc
{
  "patient": {
    "weight": 70,            // required
    "height": 170,           // required
    "age": 50,               // required
    "sex": "male",           // required: "male" | "female"
    "pregnant": false,       // late-pregnancy kinetics for the drugs that read it (default false);
                             //   true needs sex "female"
    "pulmonaryHypertension": false, // the PAH population for sildenafil and tadalafil (default false)
    "heartFailure": false,           // chronic systolic heart failure, for ampicillin (default false)
    "infection": "none",     // none (default) | cUTI | cIAI | pneumonia | pneumoniaVentilated | other
    "race": "notEntered",    // notEntered (default) | white | black | asianChinese | asianJapanese |
                             //   asianSouth | asianOther | other
    "ethnicity": "notEntered", // notEntered (default) | hispanic | notHispanic
    "weightUnit": "kg",      // "kg" (default) | "lb"
    "heightUnit": "cm",      // "cm" (default) | "in"
    "ageUnit": "years",      // "years" (default) | "months"
    "adjustToFFM": true,     // scale each model to fat-free mass (default) rather than total weight
    "creatinine": null,      // serum creatinine, mg/dL; omit or null for the normal value for age and sex
    "gestationalAge": null,  // gestational age at birth, weeks; omit or null for a term birth (neonatal models)
    "albumin": null,         // serum albumin, g/dL; omit or null for each model's reference (methotrexate)
    "ast": null,             // serum AST, U/L; omit or null for each model's reference (epirubicin)
    "osmolality": 280,       // baseline serum osmolality, mOsm/kg (read only by mannitol)
    "cyp2d6": "normal",      // poor | intermediate | normal | ultrarapid
    "cyp2c19": "normal",     // poor | intermediate | normal | rapid | ultrarapid
    "cyp2c9": "*1/*1",       // *1/*1 | *1/*2 | *1/*3 | *2/*2 | *2/*3 | *3/*3
    "cyp2b6": "normal",      // poor | intermediate | normal | rapid | ultrarapid
    "vkorc1": "AA",          // GG | GA | AA
    "cyp4f2": "CC",          // CC | CT | TT
    "opioidTolerance": "none", // none | mild | somewhat | high: raises each opioid's MEAC and recovery threshold
    "factorVIIIBaseline": 0.5, // IU/dL, the patient's own factor VIII; omit or null for the model's source population (factorVIII)
    "factorIXBaseline": 0.5,  // IU/dL, the patient's own factor IX; omit or null for the model's source population (eftrenonacogAlfa, Kcentra's factorIX)
    "factorIIBaseline": 30,   // IU/dL, the patient's own factor II; omit or null for 100 (Kcentra's factorII)
    "factorVIIBaseline": 20,  // IU/dL, the patient's own factor VII; omit or null for 100 (Kcentra's factorVII)
    "factorXBaseline": 25,    // IU/dL, the patient's own factor X; omit or null for 100 (Kcentra's factorX)
    "fibrinogenBaseline": 250, // mg/dL, the patient's own plasma fibrinogen; omit or null for the model's source population (fibrinogen)
    "igGBaseline": 10,        // g/L, the patient's own serum IgG; omit or null for the model's source population (immunoglobulin)
    "antithrombinBaseline": 60, // IU/dL, the patient's own antithrombin activity; omit or null for the model's source population (antithrombin)
    "vonWillebrandFactorBaseline": 0.5 // IU/dL, the patient's own VWF:RCo; omit or null for the model's source population (vonicogAlfa, humateP)
  },

  "duration": 6,             // required: length of the simulation, in timeUnit
  "timeUnit": "hours",       // minutes (default) | hours | days | weeks
                             // applies to duration, dose and event times, and output.interval / output.times

  "doses": [                 // required: one row per dose or rate change
    {"drug": "propofol", "time": 0,      "dose": 2,   "units": "mg/kg"},
    {"drug": "propofol", "time": 0,      "dose": 100, "units": "mcg/kg/min"},
    {"drug": "propofol", "time": 1,      "dose": 0,   "units": "mcg/kg/min"},
    {"drug": "fentanyl", "time": "1:30", "dose": 50,  "units": "mcg"}
  ],

  "events": [                // optional: clinical events; some change the pharmacokinetics
    {"time": 0.5, "event": "Intubation"}
  ],

  "output": {                // optional
    "interval": 0.25,        // grid step in timeUnit, or "native" (see "The time grid")
    "times": [0, 0.5, 1, 2], // or explicit times (at least one); overrides interval
    "recovery": false,       // add a Recovery column: minutes until the drug falls below its threshold
    "format": "json",        // json | csv | xlsx | xml
    "layout": "long"         // csv and xlsx: long | wide
  },

  "options": {
    "allowIllicitDrugs": false,      // allow the opt-in "Illicit drugs" research models
    "antiseizureInteractions": true, // apply the interactions among the antiseizure drugs (default true, as in the app)
    "unknownDoseFields": "reject"    // a dose column the service does not read: "reject" (default, 400) | "warn"
  },

  "pkMultipliers": {         // optional: this patient's own pharmacokinetics (see below)
    "propofol": {"V1": 0.5, "CL1": 1.5}
  }
}
```

### Patient covariates

| Field | Required | Allowed values |
|---|---|---|
| `weight` | yes | 0.1–500 kg (after conversion from `lb`) |
| `height` | yes | 20–250 cm (after conversion from `in`) |
| `age` | yes | 0–90 years (after conversion from `months`) |
| `sex` | yes | `male`, `female` |
| `pregnant` | no | `false` (default) or `true`, which needs `sex` `female`. Only the drugs with a late-pregnancy model read it. |
| `pulmonaryHypertension` | no | `false` (default) or `true`: the patient has pulmonary arterial hypertension. Only the drugs given both for PAH and for something else read it, `sildenafil` and `tadalafil`, which then use their PAH population's pharmacokinetics (slower clearance); `false` gives the population of their other use (erectile dysfunction, healthy volunteers). |
| `heartFailure` | no | `false` (default) or `true`: the patient has chronic systolic heart failure. Only `ampicillin` reads it, lowering clearance by 52.5% (Reeder 2023, fitted in 5 of 40 patients, so the direction is better established than the size). |
| `infection` | no | `none` (default), `cUTI` (complicated urinary tract infection), `cIAI` (complicated intra-abdominal infection), `pneumonia` (not ventilated), `pneumoniaVentilated` (mechanically ventilated) or `other`. Only the antibiotic models fitted separately in each kind of infection read it; none does yet. `none` gives the healthy volunteers' pharmacokinetics. |
| `race` | no | `notEntered` (default), `white`, `black` (Black or African American), `asianChinese`, `asianJapanese`, `asianSouth` (South Asian), `asianOther` (other East or Southeast Asian) or `other` (another race, or more than one). Only the models whose source fitted a race term read it, each mapping the categories its source fitted; `notEntered` gives each model's own reference group. |
| `ethnicity` | no | `notEntered` (default), `hispanic` (Hispanic or Latino) or `notHispanic`, asked separately from race. Only the models whose source fitted a Hispanic or Latino term read it; `notEntered` gives each model's own reference group. |
| `creatinine` | no | 0.2–15 mg/dL. If it is omitted, each renally cleared model assumes the normal value for the patient's age and sex. |
| `gestationalAge` | no | 22–44 weeks, the gestational age at birth. If it is omitted, the birth is taken as at term (40 weeks). Only the neonatal models (`dobutamineNeonatal`) read it, with the age, as the postmenstrual age. |
| `albumin` | no | 0.5–6 g/dL, the serum albumin. If it is omitted, each model that reads it holds its own reference value. Only the models with an albumin term read it, among them `methotrexate`, whose adult model (Ibarra 2023) takes clearance × (albumin/4)^0.594 and whose children's model (Taylor 2023) the severe-hypoalbuminaemia factors on Q2 and Q3 at 2.5 g/dL or less. |
| `ast` | no | 1–5000 U/L, the serum aspartate aminotransferase. If it is omitted, each model that reads it holds its own reference value (a normal AST, 20 U/L). Only the models with an AST term read it: `epirubicin` (Ralph 2003), whose clearance falls with the logarithm of the AST, the AST held within the 7–815 U/L the study covered. |
| `osmolality` | no | 200–400 mOsm/kg. The default is 280. |
| `cyp2d6`, `cyp2c19`, `cyp2c9`, `cyp2b6` | no | The values listed above. The default is the normal phenotype (`*1/*1` for CYP2C9). Only the models that use a phenotype read it. |
| `vkorc1` | no | The VKORC1 -1639G>A genotype, read by the three vitamin-K antagonists: `warfarin`, `fluindione` and `acenocoumarol`. Unlike the phenotypes above, the default is chosen for sensitivity rather than for frequency: `AA` is the genotype that gives the **largest** INR rise, so that an unentered genotype errs toward underdosing. Pass the patient's own genotype when it is known. |
| `cyp4f2` | no | The CYP4F2 rs2108622 genotype, read by `warfarin` alone. Its default, `CC`, is that model's most sensitive genotype, by the same rule as `vkorc1`. |
| `factorVIIIBaseline` | no | 0–300 IU/dL, the patient's own factor VIII activity (% of normal). A factor concentrate is reported as the patient's own activity plus the infused, so the `Plasma` of `factorVIII` and `efmoroctocogAlfa` includes it. If it is omitted, 0.5 IU/dL is used, a chosen default within the model's source population (severe haemophilia A, below 1 IU/dL). `factorVIII` and `efmoroctocogAlfa` (Eloctate) read it. |
| `factorIXBaseline` | no | 0–300 IU/dL, the patient's own factor IX activity (% of normal), added to the infused activity of `eftrenonacogAlfa` (Alprolix) and of `factorIX`, the factor IX of `Kcentra`. If it is omitted, each model's source population's is used: for `eftrenonacogAlfa` 0.5 IU/dL, a chosen default within severe haemophilia B (below 1 IU/dL); for `factorIX` 100 IU/dL, the healthy volunteers Kcentra's source studied. |
| `factorIIBaseline`, `factorVIIBaseline`, `factorXBaseline` | no | 0–300 IU/dL, the patient's own factor II, VII or X activity (% of normal), added to the activity `Kcentra` (four-factor prothrombin complex concentrate, dosed in IU of factor IX) infuses, reported as the drugs `factorII`, `factorVII` and `factorX`. If omitted, 100 IU/dL, normal activity, the healthy volunteers of the source; a patient taking warfarin has much lower levels, which should be entered. |
| `fibrinogenBaseline` | no | 0–1500 mg/dL, the patient's own plasma fibrinogen (Clauss), added to the fibrinogen infused by `fibrinogen` (the fibrinogen concentrates). If it is omitted, the model's source population's is used: afibrinogenaemia, 0 mg/dL. A bleeding surgical or obstetric patient's measured level should be entered. Only `fibrinogen` reads it. |
| `igGBaseline` | no | 0–60 g/L, the patient's own serum IgG, added to the IgG infused by `immunoglobulin` (intravenous immunoglobulin). If it is omitted, the model's source population's is used: Guillain-Barré syndrome, 10.3 g/L (15.9 × 0.65). Only `immunoglobulin` reads it. |
| `antithrombinBaseline` | no | 0–300 IU/dL, the patient's own antithrombin activity (% of normal), added to the activity infused by `antithrombin` (Thrombate III), whose volume of distribution also depends on it. If it is omitted, the model's source population's is used: children given antithrombin concentrate, 60 IU/dL. It is also added to the activity of `antithrombinAlfa` (ATryn), whose blank is 44.7 IU/dL (hereditary deficiency) and whose volume does not depend on it. |
| `vonWillebrandFactorBaseline` | no | 0–300 IU/dL, the patient's own von Willebrand factor ristocetin cofactor activity (VWF:RCo, % of normal), added to the activity infused by `vonicogAlfa` (Vonvendi) or `humateP` (Humate-P). The total also drives the factor VIII that VWF protects, which is returned as the drug `factorVIIIvwf`. If it is omitted, the model's source population's is used: type 3 von Willebrand disease, 0.5 IU/dL. `vonicogAlfa` and `humateP` (Humate-P) read it. |
| `opioidTolerance` | no | `none` (default), `mild`, `somewhat` or `high`: multiplies each opioid's MEAC, and the recovery threshold of an opioid with a MEAC, by 1, 1.5, 2 or 3, as the app's Patient Profile does. It does not change any concentration. |
| `adjustToFFM` | no | `true` (default) or `false` |

### The dose table

`doses` can be an array of row objects, as in the example above. It can also
be an object of equal-length columns:
`{"drug": [...], "time": [...], "dose": [...], "units": [...]}`.

- **Drug.** Use the drug's name as it appears in `GET /drugs` (for example
  `propofol`, `fentanyl`, `remifentanil`). An active metabolite that cannot
  be dosed itself (`desmetramadol`, `enalaprilat`, which `GET /drugs` does
  not list) is refused (400); dose its parent instead. So is one of the
  published models of a drug the library chooses between (`etoposideKroghMadsen`):
  dose the drug (`etoposide`), and the model is chosen for the patient.
- **Units.** Each drug accepts only its own units, which `GET /drugs` lists.
  Every dose needs one: a missing, empty or `null` unit is refused (400).
  - A **bolus** is a mass (`mg`, `mcg/kg`).
  - An **infusion** is a rate (`mcg/kg/min`, `mg/hr`). It runs until the next
    rate for the same drug. Send a rate of 0 to stop it.
  - **Extravascular doses** carry their route: oral (`mg PO`), sublingual
    (`mg SL`), intramuscular (`mg IM`), intranasal (`mcg IN`), subcutaneous
    (`mg SC`, `IU SC`, `U SC`, and the insulin pump rate `U/hr SC`) and
    regional anesthesia (`mg RA`).
  - **Activity and salt units.** The heparins are dosed in IU and the insulins
    and vasopressin in units (`U`); calcium's units name the salt
    (`g chloride`, `mg/min gluconate`).
- **Scheduled doses.** A unit ending in `qd`, `bid`, `tid`, `qid` or `q4h`
  (`mg PO bid`) repeats the dose until the end of the simulation; the oral
  antiseizure drugs also take `qam` and `qpm` (independent morning and evening
  slots), and the subcutaneous units `qwk` (weekly, `mg SC qwk`). A scheduled
  dose of 0 stops the sequence.
- **Target-controlled infusion.** The units `Plasma target` and
  `Effect site target` ask for a target-controlled infusion (Shafer & Gregg,
  1992). `dose` is then the target concentration, in the drug's concentration
  units. The infusion rates the controller computes are returned in `doses`.
  Targets are accepted only when the simulation lasts a week or less.
- **Time.** A time is a number in `timeUnit` (a string holding a number is
  read as that number, an exponent included), or an elapsed time written
  `"H:MM"`, read as H hours plus MM minutes whatever `timeUnit` is: `"1:60"`
  is 120 minutes and `"99:99"` is 6,039, and either part may be left out
  (`":30"`, `"1:"`). A dose exactly at `duration` is given, as one at time 0
  is, so the last value of the series includes it. Doses after `duration` are
  ignored: the response warns about them and marks them `Simulated: false` in
  `doses`.

### Events

`events` is optional, with the same two shapes as `doses` and the columns
`time` and `event`. The event names are: `Start`, `Timeout`, `Induction`,
`Intubation`, `Extubation`, `Emergence`, `End`, `CPB Start`, `CPB36`, `CPB35`,
`CPB34`, `CPB33`, `CPB32`, `CPB31`, `CPB End`, `Clamp On`, `Clamp Off`,
`Tourniquet On`, `Tourniquet Off` and `Other`. Today only the cardiopulmonary
bypass events change a model: dexmedetomidine's model for infants (a year old
or younger) switches its parameters at `CPB Start`, at each bypass temperature
(`CPB36` to `CPB31`, degrees Celsius) and at `CPB End`. Every other event is a
label, returned in `events` and changing no prediction.

### A patient whose pharmacokinetics differ from the model's

`pkMultipliers` is optional. It gives, for a drug the request doses, the
patient's own pharmacokinetics as multiples of the population model's: any of
`V1`, `V2`, `V3`, `CL1`, `CL2` and `CL3`, each a number from 0.05 to 20, a
parameter left out being the model's. The effect-site rate constant ke0 is
solved again from the model's time to peak effect on the patient's
disposition, as it is for every patient: the time to peak effect is a
clinical observation, and it anchors the equilibration of plasma and effect
site. A drug whose model gives ke0 itself keeps that ke0.

A `Plasma target` or `Effect site target` row is still planned on the
population model, as a real pump's is: the infusion schedule is the one the
pump would give, and the concentrations returned are what that schedule
produces in this patient. That is the question of how far a target-controlled
infusion strays when the patient differs from the model the pump runs on. A
study of many patients sends one request for each set of multipliers.

The multipliers apply only to a drug whose model is a plain mammillary model.
A drug with saturable elimination, a transit chain, parallel systems, a
biliary store, an active metabolite it forms, parameters that change with the
dose or during a course, or a clotting-time output is refused with a 400. That
is about the drug's own published model. The antiseizure interactions
(`options.antiseizureInteractions`) are applied on top of any model, so
carbamazepine, whose model is a plain one and whose induction of its own
clearance is one of those interactions, takes multipliers; the interaction
then acts on the patient's clearance as multiplied. The
multipliers applied are returned in `meta.pkMultipliers` (as text in XML and in
the workbook's About sheet).

### Limits

| Item | Limit |
|---|---|
| Dose rows | 500 |
| Repeats the scheduled doses expand to over `duration` | 8,000 (a `q4h` row over a year is 2,190) |
| Events | 100 |
| Duration | more than 0, up to 365 days |
| Rows per drug in the time series | 20,000, on a requested grid and on the native one |
| Rows in the whole time series, every drug and metabolite | 500,000 |
| Request body | 1 MB, however the service is started. Send it with a `Content-Length` header: a service you run yourself refuses a chunked body (`Transfer-Encoding: chunked`) with 413 however small it is. The public service sits behind a proxy that may send a chunked body on with its length, in which case it is read. |

A request over a limit is refused before it is simulated where the limit can
be known in advance (400); the native grid and the rows a metabolite adds are
known only afterwards, and a result over the limit is then refused with 422.

`POST /simulate` does not simulate the inhaled anesthetics and refuses a dose of
one (400); they are the gas engine's, at [`POST /gas/v1/simulate`](#the-gas-engine-and-therapeutic-drug-monitoring).

---

## The response

What each format carries differs — see [Formats](#formats) below: JSON and XML
carry the whole response described in this section, CSV carries only the time
series, and xlsx spreads the same parts across its sheets. All times are in
**minutes**, weight is in kg, height in cm and age in years, whatever units
the request used.

| Part | Contents |
|---|---|
| `meta` | `apiVersion`, `stanpumpRVersion`, `build` (the commit the service was built from, or `null`), `generated` (UTC time stamp), `timeUnit` (`"minutes"`), `duration` (minutes), `grid` (`"requested"` or `"native"`), `antiseizureInteractions` (whether the interactions were applied), `pkMultipliers` (the multipliers applied, by drug; absent without them) |
| `patient` | The covariates as simulated, after unit conversion and defaults. `creatinine`, `gestationalAge`, `albumin` and `ast` are `null` when the request left them out: each renal model then assumes the normal serum creatinine for the patient's age and sex (0.9 mg/dL for an adult man, 0.8 for a woman), the neonatal models a term birth (40 weeks), the albumin models their own reference albumin, and the AST models a normal AST; `factorVIIIBaseline` is `null` when left out, and factor VIII then takes its source population's baseline |
| `drugs` | One row per drug, described below |
| `doses` | The full dose sequence simulated, described below |
| `events` | The events, with times in minutes |
| `timeseries` | The concentrations over time, described below |
| `warnings` | Notes about the simulation, such as ignored doses |

Each row of `drugs` has these columns:

- `Drug`
- `Dosed`: `false` for an active metabolite that was formed but not given
  directly, such as desmetramadol from tramadol
- `ConcentrationUnits`
- `MEAC`: the minimum effective analgesic concentration, or `null` if the drug
  has none
- `PeakPlasma` and `TimePeakPlasma`
- `PeakEffectSite` and `TimePeakEffectSite`: the largest value on the drug's
  own simulated time line (with the output times on it), which is dense after
  every dose however long the simulation is. It is a sampled maximum: an
  output time that falls closer to the true peak can raise it slightly (by
  0.13% for a fentanyl bolus with an output time at the exact peak)
- `RecoveryThreshold`: the concentration `Recovery` counts down to, in
  `ConcentrationUnits` (for an opioid, after `opioidTolerance`), or `null` if
  the drug has none

`doses` lists the rows you sent, plus two kinds of rows the server generated:

- the infusion rates computed for each concentration target
- the repeats of each scheduled dose

Each row has `Drug`, `Time`, `Dose`, `Units` and `Simulated`, which is `false`
for a row after `duration`, which the simulation ignored.

A combination product is the exception to "the rows you sent": it is
simulated and returned as its components, so a row of `Kcentra` in IU comes
back as four rows, `factorII`, `factorVII`, `factorIX` and `factorX`, each
with its own amount, and no row named `Kcentra`. Match such a response to the
request by time, not by the product's name.

Each row of `timeseries` has `Drug`, `Time`, `Plasma`, `EffectSite` and
`ConcentrationUnits`, plus `Recovery` if you requested it.

A few values need explaining:

- The plasma and effect-site concentrations of a drug are in the same units,
  given by `ConcentrationUnits` (for example `ng/mL`, `mcg/mL`).
- `EffectSite` is `null` (empty in CSV and XML) for a prodrug that has no
  effect site of its own. Tramadol is one: its effect appears in the
  `desmetramadol` rows.
- `Recovery` is the time, in minutes, until the drug's concentration falls
  below `RecoveryThreshold` if all delivery stopped at that moment: the
  effect-site concentration for a drug with an effect site, the plasma
  concentration for one without. It is `null` where it could not be computed.
- For mannitol, `Plasma` is the serum osmolality in mOsm/kg.
- For calcium, `Plasma` is the rise in ionized calcium above the patient's
  baseline, in mmol/L (`ConcentrationUnits` is `mmol/L`). Its dose units name
  the salt (`g chloride`, `mg/min gluconate`); a request with a bare `g` is
  refused.

### The time grid

By default, every drug is reported on one regular grid. The step is the
smallest of 0.1, 0.25, 0.5, 1, 2, 5, 10, 15, 30 or 60 minutes (and so on) that
keeps each drug to 1000 steps (1001 rows, both ends included) or fewer. That
gives these steps:

- 0.1 minute for a simulation of up to 100 minutes
- 1 minute for up to about 16 hours

Set `output.interval` or `output.times` to choose your own times. The
`output.times` are returned sorted, with duplicates removed, so match the rows
by `Time` rather than by their position in the request.

The values at the requested times are calculated at those exact times, not
interpolated between other points. With `output.interval = "native"`, the
response instead uses each drug's own adaptive time grid. That grid is dense
after every dose, but its times differ from drug to drug.

### Formats

- **JSON** contains the whole response. Each table is an array of row objects,
  and missing values are `null`.
- **CSV** contains the time series only, as one table.
  - With `layout=long` (the default) there is one row per drug and time.
  - With `layout=wide` there is one row per time and one column per drug and
    site (`propofol Plasma`, `propofol EffectSite`, ...). The wide layout needs
    a common time grid, so it can't be combined with `"native"`.
  - JSON and XML always carry the long time series; `layout` does not apply
    to them.
- **xlsx** is a workbook with these sheets:
  - *Time Series* (long or wide)
  - *Drugs*
  - *Doses*
  - *Events*, if there are any
  - *Patient*
  - *About*, which holds `meta` and the warnings
- **XML** contains the whole response, with one element per row and the
  columns as attributes:

  ```xml
  <stanpumpR>
    <meta apiVersion="1" timeUnit="minutes" duration="10" .../>
    <patient weight="70" weightUnit="kg" .../>
    <drugs><drug Drug="fentanyl" ConcentrationUnits="ng/mL" MEAC="0.6" .../></drugs>
    <doses><dose Drug="fentanyl" Time="0" Dose="100" Units="mcg" Simulated="true"/></doses>
    <events/>
    <timeseries><point Drug="fentanyl" Time="0" Plasma="9.900982777" EffectSite="0" .../></timeseries>
    <warnings/>
  </stanpumpR>
  ```

---

## Errors

An error response from the service has a JSON body of the form
`{"error": "..."}`, whatever format was requested (except the first 413
below). The public service is reached through a proxy, which answers some
malformed requests itself before the service sees them (a `GET` sent with a
body, a body past the transport's own limit): those answers are not JSON, so
a client should treat a response that is not JSON as a transport error.

| Status | Meaning |
|---|---|
| 400 | The request is invalid. The message names the field and, for a table, the row. For example: ``"`doses` row 3: 'mg PO' is not a unit of propofol. Its units are: mg, mg/kg, ..."`` |
| 400 | `format` or `layout` is given more than once in the query string. |
| 400 | The body holds an escaped NUL character (`\u0000`). No field takes one, and a string is never read as the text before it. Under `/tci/v1` this is `INVALID_JSON`. |
| 400 | A cell of a table (`doses`, `events`, `levels`) is an array or an object, as in `"Dose": [100]`; a cell is one value. An element of `output.times` that is `true`, `false` or an array is refused the same way. |
| 400 | The query string cannot be decoded (it holds `%00`). Under `/tci/v1`, whose error codes are a closed list, this is a 500 `INTERNAL`. |
| 404 | No such path (`{"error": "No such endpoint; ..."}`), or, in the digest API, no card of that name. |
| 405 | The path exists, with another method. The `Allow` header names the method it takes. |
| 406 | The `Accept` header refuses every format the service has. |
| 413 | The body is larger than 1 MB, or was sent chunked (see Limits). Where every API is served together (`run_apis()`, the public service) it is JSON, `{"error": "The request body is over 1 MB."}`; from the Simulation API served alone (`run_api()`) it comes from the HTTP server before the service reads the request, as the plain text `Maximum upload size exceeded`. |
| 413 | (JSON) The response would be larger than the service can deliver. The public service delivers at most 30 MB; ask for fewer output times, fewer drugs or a shorter duration, or split the request. A service you run yourself has no such limit unless it sets `STANPUMPR_API_MAX_RESPONSE_BYTES`. |
| 415 | The body was declared as something other than `application/json`. |
| 422 | The request is valid, but a drug model could not simulate it, or the result is larger than the service returns (see Limits). The message includes the model's own error text, which can be specific to the patient or dose (not a generic message). |
| 422 | The request took longer than the service gives one request, and was stopped. The public service gives 55 seconds; ask for a shorter duration, fewer drugs, doses, runs or levels, or a larger step. A service you run yourself has no limit unless you set `STANPUMPR_API_MAX_SECONDS`. Not under `/tci/v1`. |
| 500 | A server error the service did not expect and could not attribute to the request. Details are written to the server log, not sent to the client. |

---

## The gas engine and therapeutic drug monitoring

The service started with `run_apis()` (see [Running the service](#running-the-service))
also serves two further APIs, and the [TCI API](https://github.com/StevenLShafer/stanpumpR/blob/master/docs/tci-api.md)
at `/tci/v1`. Each is versioned on its own; within a version, fields are only
added. Both take a JSON body and return JSON; `?format=csv` returns the time
series alone as CSV. Errors have the shape described under [Errors](#errors).

### The gas engine: `/gas/v1`

| Method | Path | Purpose |
|---|---|---|
| `POST` | `/gas/v1/simulate` | Run the gas engine once, or once per element of `runs` |
| `GET` | `/gas/v1/gases` | The settings a request may give and the units of each |
| `GET` | `/gas/v1/parameters` | The model parameters and whole-run settings a request may give |
| `GET` | `/gas/v1/health` | Liveness, with the build |

It is the engine stanpumpR and GasEngineR run, with the circle system, the
shunt, carbon dioxide and the oxygen stores as the app has them.

```json
{
  "patient": {"weight": 70, "height": 170, "age": 50, "sex": "male"},
  "duration": 60,
  "doses": [
    {"Drug": "ventilation", "Time": 0, "Dose": 6.2, "Units": "L/min (FGC)"},
    {"Drug": "oxygen", "Time": 0, "Dose": 2, "Units": "L/min"},
    {"Drug": "sevoflurane", "Time": 0, "Dose": 2, "Units": "%"},
    {"Drug": "sevoflurane", "Time": 45, "Dose": 0, "Units": "%"}
  ],
  "output": {"interval": 1},
  "settings": {"temperature": 36},
  "runs": [{}, {"lambda_blood.sevoflurane": 0.6}, {"Q_cardiac": 3.5, "altitude": 1600}]
}
```

- `doses` are the machine's settings as the app's dose table holds them, with
  times in minutes. The request is run as given: the rules the app applies to
  a dose table (air added at the start, a minimum ventilation) are not
  applied, so a request needs its own ventilation and fresh gas.
- `duration` is in minutes, 720 at most. `output` takes `interval` (a number
  of minutes; there is no `"native"` grid here) or `times`; 2,000 times at
  most. With neither, the series is every minute. `output.format`, `layout` and `recovery` are the
  Simulation API's and are not read here; `?format=csv` is how to ask for CSV.
- `settings` are one value each for the whole run. Each has the app's default
  when it is left out:

  | Setting | Unit | Default |
  |---|---|---|
  | `temperature` | °C | 37 |
  | `altitude` | m | 0 |
  | `haemoglobin` | g/dL | 15 |
  | `shunt` | fraction of cardiac output | 0.10 (0.50 with `endobronchial`) |
  | `endobronchial` | true or false | false |
  | `ieRatio` | the expiratory part to one of inspiration: 1, 1.5, 2, 3 or 4 | 2 (an I:E of 1:2) |
  | `metabolism` | multiple of normal oxygen consumption | 1 |
  | `respiratoryQuotient` | carbon dioxide produced per oxygen consumed | 0.8 |
  | `bicarbonate` | mEq/L | 24 |
  | `deadSpace` | fraction of each breath | 0.30 |
  | `cardiacOutput` | L/min, 0.01 to 100; takes the place of the model's cardiac output | the model's, from the patient |
  | `step` | minutes, the engine's step | `duration` ÷ 601 |

  Physiology events are not offered in version 1.
- `parameters` replace the model's own values: the body's volumes
  (`V_alveolar`, `V_brain`, `V_muscle`, `V_fat`, L), its cardiac output
  (`Q_cardiac`, L/min) and the share each tissue group takes (`f_brain`,
  `f_muscle`, `f_fat`: all three together, summing to 1), the oxygen
  consumption (`VO2`, L/min STPD), the dead space (`deadSpace`, a fraction),
  and each gas's `lambda_blood`, `tg_brain`, `tg_muscle`, `tg_fat` and
  `MAC40` (per cent), named `"<coefficient>.<gas>"`. `GET /gas/v1/parameters`
  lists them. A volume, a flow, the oxygen consumption or a coefficient is taken
  within 100 times the model's own value for the patient, either way; one
  outside that fails its run.
- The names inside `settings`, `parameters` and a run are exact, as
  `/gas/v1/parameters` spells them (`temperature`, not `Temperature`): the
  rule that a field name ignores case and separators is for the request's own
  fields and the columns of `doses`. A name it does not list is refused.
- `deadSpace` is one number, a setting and a parameter at once: give it in
  `settings` or in `parameters`, not both (400). `cardiacOutput` takes the
  place of the model's `Q_cardiac`, so a run that would have both is refused
  (400) rather than run at the setting with its `Q_cardiac` unused.
- `runs` is an array of objects, each holding the parameters and settings of
  one run, which take the place of the request's own. Without it there is one
  run; `{}` is a run with nothing changed. An empty array, a `null` among the
  runs, or a `null` value inside one is refused (400). A request may ask for 500 runs, for 50,000 rows of answer (runs × times read), and for 15,000 steps of the engine over
  all of them. The engine advances each interval between two changes of
  setting (two rows of `doses` at different times) on its own, in steps that
  start at 0.01 minute and grow by a tenth to `step`; where no `step` is given
  it is `duration` ÷ 601, whatever the duration. So a run with every row at
  time 0 costs about 640 steps at the default step, and each later change of
  setting adds a few dozen: 23 such runs, or about 140 one-hour runs at a
  `step` of 1 minute. At a constant setting that step differs from the
  default by under 0.1% of each value; in the minutes after a change of
  setting, where a value is small and moving fast, the difference has been
  seen at 0.5% of the value (0.001 percentage points of sevoflurane). A
  request past the limit is refused with the count.
- Every run is run to `duration`, whichever times are read, so a value does
  not depend on which other times were asked for.
- A field in a `doses` row other than Drug, Time, Dose and Units is refused.

The response has `meta`, `patient`, `doses`, `timeseries`, `errors` and
`warnings`. `timeseries` has one row per run and time: `run`, `Time`, each
given gas's `<gas>.alveolar` and `<gas>.brain` partial pressure and
`oxygen.alveolar` (the engine's unit: per cent, where 100 per cent is 713
mmHg, the dry gas of a standard atmosphere at 37 °C, so 1 per cent is 7.13
mmHg), `MAC`, `PETCO2`, `PaCO2`, `PaO2` (mmHg)
and `SaO2` (per cent). Values after unsustainable hypoxia are null. A run that
fails has null values and a row in `errors` (`run`, `message`); if every run
fails the response is a 422. `meta.units.partialPressure` says the same scale
(100% is 713 mmHg, not 760). The CSV holds the time series alone, a failed
run's values blank: it cannot carry `errors`, so ask for JSON where a run may
fail.

### Therapeutic drug monitoring: `/tdm/v1`

| Method | Path | Purpose |
|---|---|---|
| `POST` | `/tdm/v1/fit` | The patient's own clearance and volume of one drug, from measured concentrations |
| `POST` | `/tdm/v1/attainment` | [The probability of target attainment](#the-probability-of-target-attainment): the share of patients like this one above a target at each time, and when that share falls below 95% |
| `POST` | `/tdm/v1/schedule` | [Suggest a schedule](#suggest-a-schedule): the fit, then a dose schedule that holds a target for the patient the levels found |
| `GET` | `/tdm/v1/drugs` | The drugs, their dose units and concentration units; `TDMEngineR` marks those TDMEngineR's page offers, and `Attainment` those `/tdm/v1/attainment` can compute |
| `GET` | `/tdm/v1/health` | Liveness, with the build |

It is the Bayesian update of stanpumpR's Therapeutic Drug Monitoring panel
and of TDMEngineR: the maximum a posteriori clearance and volume, as
multiples of the published model's, at normal physiology.

```json
{
  "patient": {"weight": 70, "height": 170, "age": 50, "sex": "male", "creatinine": 1.4},
  "timeUnit": "hours",
  "duration": 48,
  "doses": [
    {"Drug": "vancomycin", "Time": 0, "Dose": 1000, "Units": "mg"},
    {"Drug": "vancomycin", "Time": 12, "Dose": 1000, "Units": "mg"}
  ],
  "levels": [
    {"Time": 11.5, "Concentration": 14},
    {"Time": 23, "Concentration": 22}
  ],
  "variability": {"clearance": 35, "volume": 35, "residual": 23},
  "output": {"interval": 1}
}
```

- `patient`, `doses`, `duration` and `timeUnit` are the
  [simulation request's](#the-request), with `doses` of one drug and
  `duration` of at most 365 days. A field in a `doses` row other than Drug,
  Time, Dose and Units is refused (there is no `options.unknownDoseFields`).
  A dose after `duration` is ignored and named in `warnings`; one exactly at
  `duration` is given. The response has no `doses` table. `doses` has 500
  rows at most and the body is 1 MB at most, as for the Simulation API.
- `output` takes `interval` (a number in `timeUnit`; there is no `"native"`
  grid here) or `times`, 20,000 times at most. With neither, the series is
  the Simulation API's default grid for the duration, 1,001 times at most. `output.format`, `layout` and `recovery` are not
  read (they are named in `warnings`); `?format=csv` is how to ask for CSV.
- `drug` is optional: the drug's name, which must be the one `doses` names.
- One drug, and one the fit can take: not a combination product (Kcentra,
  Coartem), not a drug that is only a metabolite, not an inhaled agent, and
  not a drug of the Simulation API's opt-in Illicit drugs category (there is
  no option here to allow one). `GET /tdm/v1/drugs` lists what it takes.
- `levels` are the measured concentrations, in the units the drug is plotted
  in (`drug.ConcentrationUnits` in the response; the INR for warfarin, the
  activated clotting time in seconds for `heparinCPB`, whose label is `ACT`),
  at times in `timeUnit`. Each is a number above 0; 500 at most. A level at
  or before the first dose, or after `duration`, is set aside and named in
  `warnings`; one exactly at `duration` is used.
  **Mannitol is the exception.** Its curve is the serum osmolality, but its
  level is its **osmolar gap** in mOsm/kg: the measured osmolality less
  (2 x sodium + glucose/18 + BUN/2.8), with sodium in mmol/L and glucose and
  urea nitrogen in mg/dL. Most of a change in osmolality during osmotherapy
  is sodium, which the gap leaves out. A gap from before the first dose is
  used, as a measurement of the patient's own gap without mannitol, and a
  level above 200 is taken for an osmolality and set aside. The response's
  `drug` then has `LevelBasis` (`"osmolar gap, mOsm/kg"`) and `BaselineGap`
  (the patient's own gap, as estimated), and the `Individual` and
  `Population` beside each level are predicted gaps, while `timeseries`
  remains the osmolality. Both predictions stand on the same `BaselineGap`,
  the patient's own: `Population` is the population model's mannitol added
  to this patient's gap, not to a population gap, so it moves with the
  levels as `BaselineGap` does, and `Population` less `BaselineGap` does
  not. Until 2026-12-26 a level of mannitol was read as
  its osmolality, which could not move the estimate; this correction is the
  one change of meaning made within version 1.
- `variability` is optional: the between-patient CV of clearance and of
  volume and the within-patient (residual) CV, in per cent, each from 1 to
  200. The defaults are 35, 35 and 23.

The response has `estimate` (`updated`, `clearance`, `volume`, `levelsUsed`),
`levels` (each with the concentration the `Individual` and the `Population`
model predict at its time), and `timeseries` with a `Model` column:
`individual` (present only when the estimate was updated) and `population`.
Without levels the response is the population model and `estimate.updated`
is false. The estimate describes the patient the levels found; it is not a
dose recommendation.

- Times in the response are minutes, whatever `timeUnit` was.
- `timeseries` rows are `Drug`, `Model`, `Time`, `Plasma`, `EffectSite` (null
  for a drug with no effect site) and `ConcentrationUnits`. A drug that forms
  a metabolite the library also models returns both (codeine and morphine),
  each in its own units, so match a row by `Drug`, `Model` and `Time`.
- `levels` are returned in order of `Time`, not in the order sent, so match a
  level by its `Time`.
- A level that was set aside is still listed in `levels`. Its `Individual` is
  null when no estimate was made, and both predictions are null for a level
  after `duration`.
- Each factor is searched between a twentieth of the model's value and 20
  times it. An estimate held at either end is named in `warnings`: check the
  levels and their units.
- `patient` echoes the weight, height, age and sex the fit used, in kg, cm
  and years; the optional covariates are applied but not echoed.
  `meta.variability` holds the three CVs used.

### The probability of target attainment

`POST /tdm/v1/attainment` answers the question a redose interval is chosen
by: for a patient, a regimen and a target concentration, **what share of
patients like this one are at or above the target at each time, and when does
that share fall below 95%?** It is the calculation behind the app's
*Probability of target attainment* panel and its redose prompt
(`targetAttainment()` in R), and the same sampled patients.

```json
{
  "patient": {"weight": 70, "height": 170, "age": 40, "sex": "male", "creatinine": 0.9},
  "timeUnit": "hours",
  "duration": 8,
  "doses": [
    {"Drug": "cefazolin", "Time": 0, "Dose": 2000, "Units": "mg"},
    {"Drug": "cefazolin", "Time": 4, "Dose": 2000, "Units": "mg"}
  ],
  "output": {"interval": 1}
}
```

**A drug given only as a combination product.** This endpoint, alone among
the three, accepts a combination product's rows and answers about **one drawn
component** of it, because the probability of target attainment is of one drug
whatever it was dosed as. A drug drawn only as a component has no dose units
of its own, so the product's rows are the only way to give it: `ampicillin` is
given as `Unasyn`, two thirds of whose weight it is. Name the component in
`drug`, or leave `drug` out and the component is read from the expanded rows.

```json
{
  "drug": "ampicillin",
  "doses": [
    {"Drug": "Unasyn", "Time": 0, "Dose": 3, "Units": "g over 15 min"},
    {"Drug": "Unasyn", "Time": 4, "Dose": 3, "Units": "g over 15 min"}
  ]
}
```

Naming the **product** in `drug` is refused: a product has no model, no
threshold and no variability row, so it cannot be computed rather than being
computed wrongly. Naming a drug the product is not drawn as is refused too,
and the message says what it is drawn as. `POST /tdm/v1/fit` and
`POST /tdm/v1/schedule` still refuse a product: those are of one drug **as
dosed**, and a product names two moieties of which only one is modelled.

**What the number is, and is not.** Every response says these four things,
in `attainment`, `crossing` and `caveats`, because a caller acting on the
number needs them:

1. **It is a priori.** The patient's covariates and the drug's published
   between-patient variability go in, and no measured concentration does.
   It does not combine with an individualized fit: a patient whose
   parameters were found from levels is no longer a draw from the
   population, and sampling the published variability about the fitted
   patient would overstate the spread. A request with `levels` or
   `pkMultipliers` is therefore **refused** (400, with that reason), not
   computed without them; `/tdm/v1/fit` gives the individualized curve.
2. **Every probability is a little optimistic.** Between-occasion
   variability is not included, because almost no source publishes it. For
   the request above a 20% between-occasion CV on clearance would lower the
   share before the second dose by about five points. The residual error of
   a measurement is deliberately not included: it does not change the
   patient's true concentration.
3. **Each parameter is sampled on its own, unless the drug's source prints
   a covariance.** Most sources print the variability of each parameter and
   no covariance between them, and for those drugs each parameter is sampled
   alone, so part of the spread is that assumption and not the drug. This
   is not an optimism: a correlation moves the share up or down by its sign.
   For the request above a correlation of 0.7
   between clearance and central volume would raise the share before the
   second dose by about six points, and one of -0.7 would lower it by about
   five. Where a covariance has been read in the drug's source, the two
   parameters are sampled together with it: gentamicin's clearance and
   central volume are, at a correlation of 0.67. The response says which
   was done for the drug asked about: `correlations` lists each pair sampled
   together (`Parameters`, `Correlation`, `Covariance`, `Source`, `PMID`)
   and is empty when there is none, `attainment.parameterCorrelation` is
   `"as published"` or `"not included"`, and the third of the `caveats`
   says it in a sentence.
4. **The crossing time is far noisier than the probability**, the share
   being nearly flat where it crosses. It is rounded down to 5 minutes and
   must not be reported to the minute. `crossing.earliest` and
   `crossing.latest` say how well the samples place it.

The request:

- `patient`, `doses`, `duration` and `timeUnit` are as for the fit: one
  drug, at most 365 days, a `doses` field other than Drug, Time, Dose and
  Units refused. There are no `events`.
- **The drug** must be one whose published between-patient variability has
  been read in its source: `GET /tdm/v1/drugs` marks them (`Attainment`;
  cefazolin, cefepime, tobramycin and amikacin on 2026-12-27). Any other
  drug is refused (400) and the message says why. No generic variability is
  ever put in a drug's place, which is the difference from the fit, whose
  prior is generic.
- **The target**, one of:
  - `target`, a concentration on the drug's plotted curve, in
    `drug.ConcentrationUnits`;
  - `mic`, for an antibiotic: the MIC as **free** drug in mg/L, which the
    service puts on the plotted curve as it does the drug's own threshold
    (unchanged where the curve is unbound drug, divided by the free
    fraction where it is total drug: 8 mg/L is 10 on cefepime's curve);
  - neither: the drug's own threshold, for an antibiotic free drug at the
    MIC of its main organism, which `target` in the response names.
- `probability` is the share to hold, from 0.5 to 0.99; 0.95 if omitted.
- `samples` is the number of patients sampled, a whole number from 100 to
  1,000; **400 if omitted, the app's own number**. See *Time and error*
  below. `samples` x the doses given (the rows, and what scheduled rows
  repeat to over `duration`) is 100,000 at most.
- `seed` is the random seed, a whole number; omitted, it is the app's, so
  the same request always returns the same answer and the patients sampled
  are those of the app's panel.
- `output` takes `interval` or `times`, as the fit's does, 2,000 times at
  most.

The response:

```json
{
  "drug": {"Drug": "cefazolin", "ConcentrationUnits": "mcg/mL"},
  "target": {"value": 2, "units": "mcg/mL", "basis": "threshold", "mic": 2,
             "organism": "Staphylococcus aureus, methicillin-susceptible (MSSA)", "plotted": "unbound"},
  "variability": [
    {"Parameter": "CL1", "CV": 25.6, "LogSD": 0.252, "Source": "Komatsu 2024 Table 3 (version corrected 30 May 2024)", "PMID": 38771029},
    {"Parameter": "V1", "CV": 44.2, "LogSD": 0.422, "Source": "...", "PMID": 38771029}
  ],
  "correlations": [],
  "attainment": {"basis": "a priori", "measuredConcentrations": "not used",
                 "betweenOccasionVariability": "not included", "parameterCorrelation": "not included",
                 "residualError": "not included", "bias": "optimistic",
                 "probability": 0.95, "samples": 400, "seed": 20261217,
                 "standardError": 0.0109, "intervalLevel": 0.95},
  "crossing": {"status": "falls", "time": 195, "earliest": 170, "latest": 205,
               "roundedDownTo": 5, "step": 5},
  "caveats": ["A priori: ...", "A little optimistic: ...", "Each parameter is sampled on its own: ...",
              "The crossing time is far noisier ..."],
  "timeseries": [
    {"Time": 180, "Probability": 0.9625, "ProbabilityLow": 0.9391, "ProbabilityHigh": 0.9771,
     "P05": 2.18, "P50": 5.05, "P95": 8.11},
    {"Time": 240, "Probability": 1, "ProbabilityLow": 0.9905, "ProbabilityHigh": 1,
     "P05": 30.1, "P50": 55.9, "P95": 106}
  ],
  "warnings": []
}
```

- Times are minutes, whatever `timeUnit` was.
- `timeseries`: `Probability` is the share of the sampled patients at or
  above the target (0 to 1); `ProbabilityLow` and `ProbabilityHigh` are its
  95% Monte-Carlo interval (Wilson's score interval for that many samples);
  `P05`, `P50` and `P95` are the 5th, 50th and 95th percentiles of the
  sampled concentrations. `?format=csv` returns this table alone.
- `crossing.status` is `"falls"` (the share reaches `probability` and then
  falls below it), `"held"` (it reaches it and holds it to the end of the
  run) or `"never reached"`. Only `"falls"` has times; the others have
  `null`.
- `crossing.time` is the first time the share is below `probability` after
  first reaching it, which is where a redose belongs, **rounded down to 5
  minutes**. It is looked for every `crossing.step` minutes (5; more for a
  run longer than 6.9 days, which `step` then says) whatever times
  `output` asks for, so the share fell below `probability` at some time in
  the `step` minutes before the time it is first found below. **The instant
  before each dose is looked at as well** (0.01 minute before it): a dose's
  own time is read after the dose, so the lowest share of a regimen of
  boluses, the one just before a redose, is at no time a regular grid
  holds, and a shortfall that the redose ends is a shortfall, not `"held"`.
- `crossing.earliest` and `crossing.latest` are the ends of the stretch of
  time about the crossing in which the Monte-Carlo interval of the share
  includes `probability`: there the samples cannot say on which side of it
  the true share lies, so they cannot place the crossing more closely.
- `target.basis` is `"target"`, `"mic"` or `"threshold"`; `target.value` is
  always on the plotted curve.
- `variability` is what was sampled: each parameter's published
  between-patient variability as a coefficient of variation in per cent and
  as the standard deviation of its logarithm, with its source.
- `attainment.standardError` is the standard error of a share equal to
  `probability` at this number of samples, as a fraction (0.0109 is 1.1
  points of a per cent).

**Time and error.** A sampled patient is one simulation, about 0.008 s for
the request above and a little more for a longer regimen (0.016 s for
ninety doses over thirty days; the number of output times hardly matters),
so the request is answered in line: there is no job to poll and nothing is
kept between requests. The number of samples sets both the time and the
Monte-Carlo error, and the error is in the response beside every number it
qualifies. For the request above:

| `samples` | Time, about | Standard error at 95% | `crossing.time` (`earliest` to `latest`), minutes |
|---|---|---|---|
| 100 | 0.9 s | 2.2 points | 215 (110 to 225) |
| 200 | 1.5 s | 1.5 points | 190 (155 to 210) |
| 400 (default) | 3 s | 1.1 points | 195 (170 to 205) |
| 1,000 | 8.5 s | 0.7 points | 205 (195 to 205) |

Fewer than 100 samples are not taken: with every one of *n* sampled patients
above the target, the lower bound of the share is *n* / (*n* + 3.84), which
passes 95% only from 73 patients. A request that would take longer than the
service gives one request is stopped (422).

The probability is a statement about patients like this one under a
published model. It is advisory, like everything stanpumpR computes; it is
not a dosing instruction, and how it applies to a patient is a matter of
clinical judgement.

### Suggest a schedule

`POST /tdm/v1/schedule` is TDMEngineR's *Suggest a schedule* in one request:
the fit of `/tdm/v1/fit`, and then a dose schedule from a start time on that
holds a target, for the patient the measured levels found (with no level
used, the model's typical patient). It is the same fit and the same schedule
engine as the page and as stanpumpR's dialog (`tdmSchedule()` in R).

The request is the fit's, with one more object, `schedule`, which may be
left out altogether:

```json
{
  "patient": {"weight": 70, "height": 170, "age": 60, "sex": "male"},
  "timeUnit": "days",
  "duration": 182,
  "doses": [
    {"Drug": "amiodarone", "Time": 0, "Dose": 1200, "Units": "mg/day PO"},
    {"Drug": "amiodarone", "Time": 14, "Dose": 800, "Units": "mg/day PO"},
    {"Drug": "amiodarone", "Time": 28, "Dose": 600, "Units": "mg/day PO"},
    {"Drug": "amiodarone", "Time": 56, "Dose": 400, "Units": "mg/day PO"}
  ],
  "levels": [{"Time": 28, "Concentration": 2.8}],
  "schedule": {"step": 100, "changeMiss": 2, "nextLevel": true}
}
```

**What the schedule is, and is not.** Every response says these in
`caveats`:

1. **It is for the most likely patient.** The fit gives the single most
   probable clearance and volume, and the schedule is computed for that
   patient with no uncertainty. The next level is what corrects it.
2. **Doses are rounded to a step**, not to the strengths the product is
   supplied in.
3. **It is advisory**: a suggested schedule for a clinician to judge, not a
   prescription. stanpumpR does not control drug delivery and has not been
   reviewed or cleared by any regulatory agency.

**The rules behind the schedule are provisional.** How the schedule is
chosen (what a change of dose costs, how the doses are rounded, where the
next level is placed) is the first version of stanpumpR's own rules and
will be revised; rounding to a step will become rounding to the strengths a
product comes in. What this version fixes is the shape of the request and
the response and what each field means. The same request may return a
better schedule after such a revision, as it returns a different curve
after a model is corrected. `meta.build` says which code answered.

The request:

- `patient`, `doses`, `levels`, `duration`, `timeUnit` and `variability`
  are the fit's, with the same limits, and one difference: **a dose after
  `duration` is refused** (400), where the fit ignores it with a warning. A
  schedule keeps the doses before its start and replaces the ones from it,
  so every dose it is given has to be inside the simulation; raise
  `duration` to include the dose, or leave it out. There is no `output`:
  the response carries the schedule's own series.
- **The drug** must be one whose concentration is in proportion to its dose
  and that has a rate unit or a repeated-dose unit to be scheduled in.
  Refused (400, with the reason): a drug with saturable elimination or
  dose-dependent absorption, a drug plotted as an INR or a clotting time
  (warfarin, `heparinCPB`), an osmotic agent (mannitol), and a drug that
  induces its own clearance (carbamazepine, 422). Warfarin and phenytoin
  can be fitted by `/tdm/v1/fit` and not yet scheduled.
- **The doses at or after `schedule.start` are the plan the schedule
  replaces**; those before it are kept. The schedule may not start before
  the last level, nor change a dose given at the last level's time.
- `schedule`: every field is optional, and one left out takes the default
  the page's dialog would show for this drug, these doses and these levels.
  The defaults follow what the request does give: with a `start`, `units`
  or `levelEvery` of its own, the reach-by and hold-to times, the
  maintenance and the dose step are worked out from it. A field `schedule`
  does not take is **refused** (400), not ignored, because it would change
  what is prescribed without saying so. Times are in `timeUnit`.

| Field | Meaning | Default |
|---|---|---|
| `start` | When the schedule starts | The last level (the next dose after it, for a repeated dose); with no level, the latest dose |
| `units` | The dose unit the schedule is written in: one of the drug's rate units or repeated-dose units (`mg/day PO`, `mg/hr`, `mg PO bid`) | The unit of the drug's latest dose it can be scheduled in |
| `levelEvery` | The time between levels. The dose changes only where a level is drawn. A repeated dose takes the nearest whole number of its doses | 12 hours for an intravenous unit, a week for an oral one, and never less than a repeated dose's interval |
| `maintenance` | When the last dose of the schedule, the maintenance, starts | About midway between the reach-by and hold-to times, and no more than 15 levels after the start |
| `reachBy` | When the target should be reached. An `"auc"` target, one number read at the course's end, has none: the response then gives the start | Three levels after the start, counted in the time between levels as it is used (a level every 18 hours of a dose given twice a day is a level a day, so three days) |
| `holdTo` | The time the target is held to | `duration`, or four levels after `reachBy` if later |
| `course` | `true` for a course that ends: the drug is stopped at `holdTo` and no steady state is judged | `true` where the doses already end in a stop, which then also gives `holdTo` (the stop's time) and, where `units` is left out, the unit |
| `step` | The step doses are rounded to, in the dose unit; `0` for no rounding | 2.5 in the place below the first digit of the dose in force in that unit (25 for 400 mg/day); **no rounding where no dose has been given in that unit**, so give one |
| `maxDose` | The largest dose allowed | None |
| `changeMiss` | Fewer changes or closer to the target: the steady miss, in per cent of the target, that a change of dose must be worth. From 1 (closer) to 20 (fewer changes) | 5 |
| `nextLevel` | `true` to be told when to take the next level | `false` |
| `target` | An object, below | The drug's therapeutic range, where one is drawn; otherwise the target recorded for the drug, where one is (vancomycin's area under the curve over 24 hours) |

- `schedule.target`:
  - `metric` is what the target is read as: `"concentration"` (at every
    time), `"trough"` (before each dose), `"after"` (a stated time after
    each dose, `after`, in `timeUnit`), `"average"` (over each dosing
    interval), `"auc24"` (a maintenance regimen's area under the curve over
    24 hours at steady state) or `"auc"` (the area under the curve of a
    course, which needs `course` true; `from` is the time the course's area
    starts).
  - `value` is the target, and `lower` and `upper` the band it should stay
    in, in the drug's plotted units (times hours for the two areas). A drug
    with no therapeutic range drawn and no target recorded in its place has
    no default and needs `value`.
  - **The range gives these only for the reading the range itself is.** A
    target is a number and what it is read as, together: tacrolimus's range,
    4 to 11 ng/mL, is a range for troughs, and is no band for an area over
    24 hours nor for the whole curve. So with `metric` left out, or the same
    as the range's (for `"after"`, at the range's own time after the dose),
    `value`, `lower` and `upper` default to the range's; with any other
    `metric`, `value` is required (400 without it) and a bound left out is
    no bound (`null` in the response), the schedule then being judged by its
    distance from `value` alone. The response's `schedule.target` shows what
    was used.
  - **A recorded target answers a request that gives no `value`.** Some
    drugs are dosed to what a concentration range cannot carry, and have no
    range drawn. Vancomycin is the first: its recorded target is an area
    under the curve over 24 hours of 500, in a band of 400 to 600 (its
    plotted units times hours, which is mg·h/L; the 2020 consensus
    guideline, at a minimum inhibitory concentration of 1 mg/L). With no
    `value`, and `metric` left out or `"auc24"`, that is the target, and
    a bound left out is the recorded one. Until 2027-01-01 such a request
    was refused for want of a `value`, so this adds an answer. **A request
    that gives its own `value` is read exactly as it was before the target
    was recorded**: `metric` left out is `"concentration"`, and a bound
    left out is no bound, so `{"value": 20}` is still a concentration of
    20 and `{"metric": "auc24", "value": 350}` still has no band.

The response:

```json
{
  "estimate": {"updated": true, "clearance": 0.808, "volume": 0.782, "levelsUsed": 1},
  "schedule": {"start": 40320, "units": "mg/day PO", "levelEvery": 10080, "maintenance": 171360,
               "reachBy": 70560, "holdTo": 262080, "course": false, "step": 100, "maxDose": null,
               "changeMiss": 2,
               "target": {"metric": "concentration", "value": 1.5, "lower": 1, "upper": 2.5, "units": "mcg/mL"}},
  "rows": [
    {"Drug": "amiodarone", "Time": 40320, "Dose": 0, "Units": "mg/day PO"},
    {"Drug": "amiodarone", "Time": 60480, "Dose": 300, "Units": "mg/day PO"}
  ],
  "doses": [
    {"Drug": "amiodarone", "Time": 0, "Dose": 1200, "Units": "mg/day PO"},
    {"Drug": "amiodarone", "Time": 20160, "Dose": 800, "Units": "mg/day PO"},
    {"Drug": "amiodarone", "Time": 40320, "Dose": 0, "Units": "mg/day PO"},
    {"Drug": "amiodarone", "Time": 60480, "Dose": 300, "Units": "mg/day PO"}
  ],
  "summary": {"inBand": 1, "highest": 1.75, "steady": 1.59, "steadyTime": 525600,
              "halfLife": 78267, "courseEnds": null, "replaced": 2},
  "nextLevel": {"time": 48960, "value": 1.07, "rule": "beforeChange", "change": 50400, "dose": 0},
  "notes": ["The maintenance is judged at 1 year, still short of its steady state."],
  "caveats": ["For the most likely patient: ...", "Doses are rounded to a step ...", "Advisory: ..."],
  "warnings": []
}
```

- Times are minutes, whatever `timeUnit` was.
- `estimate` is the fit's: which patient the schedule is for.
  `estimate.updated` false means no level was used and the schedule is the
  typical patient's.
- `schedule` is every entry as it was used, the defaults filled in.
- `rows` are the dose rows the schedule writes: a stop of anything running
  at the start that it replaces, then each dose where it changes (equal
  neighbors joined), and for a course its stop. `doses` is the request's
  dose table with the schedule in it, ready to send to `/simulate` or back
  to `/tdm/v1/fit` with the next level. `summary.replaced` is how many of
  the request's rows the schedule took the place of.
- `segments` has one row per time the dose could change: `Dose`, as
  rounded, and `Unrounded`, the dose before rounding.
- `summary.inBand` is the share (0 to 1) of the target's readings between
  `reachBy` and `holdTo` that lie in the band; `highest` is its highest
  reading from the start on; `steady` is the maintenance's reading at
  `steadyTime`, five half-lives after it starts (or at one year where that
  is sooner, which `notes` then says), or `null` for a course;
  `halfLife` is the terminal half-life in minutes.
- `metric` (`Time`, `Value`) is the target's reading as simulated, to
  `holdTo`. `timeseries` (`Time`, `Concentration`) is the concentration the
  schedule predicts, from time 0; `?format=csv` returns it alone.
- `nextLevel` is `null` unless asked for. Its `time` is when to draw the
  level and `value` what the schedule predicts it will read; `rule` is
  `"beforeChange"` (the last reading in time to change the dose at
  `change`), `"steady"` or `"holdTo"`.
- `notes` are the engine's remarks on this schedule, for example that the
  rounding is the closest found in the time allowed rather than proven the
  closest.

What the engine itself refuses is a 422 whose message gives its reason:
for example a start before the last level, a maintenance before the start,
a band whose top is below the target, or more than 16 times at which the
dose may change (the times from `start` to `maintenance`, one every
`levelEvery`). The fit and the search each have a time limit; a typical
request takes two to five seconds.

---

### The digest cards: `/digests/v1`

A digest is a short evidence card for one paper stanpumpR's models were built
from or checked against: what was studied, the model and its parameters as
printed, how they compare with stanpumpR's model, and the questions still
open. The cards hold facts and paraphrase, never a copy of the paper.

| Method | Path | Purpose |
|---|---|---|
| `GET` | `/digests/v1/search` | Search the cards |
| `GET` | `/digests/v1/cards/{id}` | One card |
| `GET` | `/digests/v1/drugs` | The drugs the cards name, with the number of cards a search for each finds (a drug the cards spell two ways is one drug) |
| `GET` | `/digests/v1/kinds` | The kinds of card and the verification statuses, with their numbers |
| `GET` | `/digests/v1/health` | Status, the number of cards, whether their text is searchable, and when the index was built |

Every request is a `GET` with no body. Every response the service makes
under `/digests/v1` is JSON and carries `notice`, an error included (beside
its `error`): a card that does not exist, a path that is not an endpoint, a
wrong method. Only an answer the proxy in front of the public service makes
by itself (see [Errors](#errors)) has none:

> These digests were written by Claude, an AI model made by Anthropic, for the
> stanpumpR project. We have endeavored to be careful in creating them, but
> most have not been reviewed by Steven L. Shafer or by another large language
> model. We cannot guarantee the accuracy of the data extracted from the
> papers, and we cannot guarantee the accuracy of the original papers either.
> A digest points to its paper; it does not replace reading it.

**Search parameters**, all optional:

| Parameter | Meaning |
|---|---|
| `q` | Words, separated by spaces (at most 10 different words and 200 characters; more is refused, 400). A card must contain every one; case is ignored. The words are looked for in the citation, title, drugs and identifiers, and in the card's text where `fullText` is true |
| `drug` | A drug's name as stanpumpR spells it (`propofol`); only cards whose header lists it. Case and spaces are ignored (`nitrous oxide` is `nitrousOxide`) |
| `kind` | Usually one of `pk-model`, `pkpd-model`, `pd-study`, `clinical-trial`, `review`, `label`, `methods`, `guideline`, `meac/analgesia`, `other`. The list is open: a card may name another kind, and `/digests/v1/kinds` lists every kind in use |
| `verification` | How the card's numbers compared with stanpumpR's model: `matches`, `discrepancy`, `partly-verified`, `verified`, or `not-applicable` for a paper no model is built from |
| `pmid` | A PubMed identifier, up to 12 digits; that paper's cards (its supplements have cards of their own) |
| `limit` | Results to return, 1 to 100; 20 by default |
| `offset` | Results to pass over, for paging, 0 to 1,000,000; 0 by default |

With no parameter the search returns every card, 20 at a time. An unknown
parameter is ignored and named in `warnings`. A parameter given twice, a
value longer than 200 characters, a `q` of more than 10 different words, or a `pmid`, `limit` or `offset` that does
not read as a number in its range is refused (400).

**The search response**: `notice`, `total` (cards matched), `offset`, `limit`,
`fullText`, `indexBuilt`, `warnings` and `results`, an array, best match
first (a word in the title counts most, then the citation, drugs and
identifiers, then the text; ties in citation order). Each result has `card`
(its name, such as `PMID_1001354`), `pmid`, `doi`, `citation`, `title`,
`kind`, `drugs` (an array), `verification`, `openQuestions` (their number),
`snippet` (the text around the first word found, empty without a `q` or
without the text) and `url`, the card on GitHub.

**A card**: `{id}` is the card's name, in any case, or a PubMed identifier,
which gives the paper's own card. A name longer than 150 characters, or with
a character a card's name cannot have, is refused (400). The response has
`notice`, `indexBuilt`, the search result's fields but `snippet`,
and `sourceRead` (what of the paper was read), `digestBy`, `checkedAgainst`
(the stanpumpR commit its comparison was made against), `openQuestions` (an
array of the questions themselves, each tagged with its kind, such as
`[source]` or `[decision]`), `openQuestionCount` and `text`, the card's body
in Markdown. An unknown card is a `404`.

`fullText` is false on a server that holds only the catalog the package ships
(a local `run_apis()`): the search then reads the citation, title, drugs and
identifiers only, and a card's `text`, `openQuestions`, `sourceRead`,
`digestBy` and `checkedAgainst` are null. The catalog is rebuilt weekly, so
it can be up to a week behind the cards. A server with no index at all
answers `503`. From R, `digestSearch()` and `digestCard()` do the same.

## Running the service

The service is part of the stanpumpR R package. Install the package and the
`plumber` package, then start the server:

```r
if (.Platform$OS.type == "windows") {
  # Windows: the ready-made package (x64 and ARM), rebuilt on every change
  zip <- file.path(tempdir(), "stanpumpR.zip")
  download.file("https://github.com/StevenLShafer/stanpumpR/releases/download/windows-binary/stanpumpR.zip",
                zip, mode = "wb")
  install.packages(zip, repos = NULL, type = "win.binary")
} else {
  # macOS or Linux: from GitHub
  install.packages("remotes")
  remotes::install_github("StevenLShafer/stanpumpR")
}

install.packages("plumber")
stanpumpR::run_api(host = "127.0.0.1", port = 8000)
```

On Windows, use the ready-made package rather than installing from source: on
Windows 11, Smart App Control can stop a source install with nothing but
`lazy loading failed`. The
[release page](https://github.com/StevenLShafer/stanpumpR/releases/tag/windows-binary)
lists the CRAN packages stanpumpR needs.

The service is defined in `inst/plumber/plumber.R` in the package, so it can
also be hosted with `plumber::pr()` on Posit Connect or in a Docker image
(`rstudio/plumber`).

`stanpumpR::run_apis()` serves this API together with the TCI API
(`/tci/v1`), the gas engine's (`/gas/v1`), therapeutic drug monitoring's
(`/tdm/v1`) and the digest cards (`/digests/v1`) from one process. The public service runs that router in a
container on Google Cloud Run, built from `deploy/cloudrun/Dockerfile` in the
repository, and any host that runs a container can serve it the same way.
The repository's root `plumber.R` is the same router for a host that
publishes a plumber API from a git repository, such as Posit Connect (Posit
Connect Cloud publishes no R content but Shiny apps, so it cannot).

`run_api()` accepts connections from the local computer only. Pass
`host = "0.0.0.0"` to accept connections from other machines. Before you
expose the service, put it behind a reverse proxy that provides TLS and
authentication.

The service itself limits what one request may ask for (see Limits) but not
how many requests arrive or how long they run. The largest permitted requests
take seconds of computation each (a year of several scheduled drugs with
`output.recovery` true, for example), and a native-grid request is refused for
its size only after it has been simulated. So the deployment should set a
request rate, a timeout, a number of concurrent workers and a memory limit.

The installation commands above follow the latest code, which changes as the
models are revised. A deployment that must give the same answer tomorrow as
today should install one commit (`remotes::install_github("StevenLShafer/stanpumpR@<commit>")`
with a locked set of dependencies), check that `/health` reports that commit as
`build`, and keep each request with its response.

---

## Using the API from R

R users don't need the HTTP service. They can call the same functions
directly:

```r
library(stanpumpR)

result <- apiSimulate(list(
  patient  = list(weight = 70, height = 170, age = 50, sex = "male"),
  duration = 2, timeUnit = "hours",
  doses = data.frame(
    Drug  = c("propofol", "propofol",   "propofol",   "remifentanil"),
    Time  = c(0,          0,            1,            0),
    Dose  = c(2,          100,          0,            0.15),
    Units = c("mg/kg",    "mcg/kg/min", "mcg/kg/min", "mcg/kg/min")
  ),
  output = list(interval = 1/60)              # one row per minute
))

head(result$timeseries)                       # Drug, Time, Plasma, EffectSite, ConcentrationUnits
result$drugs                                  # one row per drug: units, MEAC, peaks
apiWriteResult(result, "simulation.xlsx")     # or .csv, .json, .xml
```

| Function | Purpose |
|---|---|
| `apiSimulate(request)` | Takes a request as a list (the same fields as the JSON) and returns the response as a list of data frames |
| `apiFormatResult(result, format, layout)` | Serializes the result as JSON, CSV, xlsx or XML |
| `apiWriteResult(result, path)` | Writes the result to a file. The file extension picks the format. |
| `apiDrugCatalog()` | Returns the table that `GET /drugs` sends |
| `run_api()` | Starts the HTTP service |

---

## Questions and source code

stanpumpR is open source under the MIT license. The source code, issue tracker
and contact details for the maintainer are at
[github.com/StevenLShafer/stanpumpR](https://github.com/StevenLShafer/stanpumpR).
