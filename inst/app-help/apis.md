## What they are

stanpumpR has five web APIs, so that another program can ask for what the apps compute without using a browser. Four take a request as JSON and return JSON; the fifth, the digest cards, is read with `GET` requests and returns JSON. None needs a patient identifier, and the server keeps nothing between requests.

| API | Path | What it returns |
|---|---|---|
| Simulation | `/simulate` | The plasma and effect-site concentrations of every drug in a dose table, as stanpumpR plots them |
| Gas engine | `/gas/v1/simulate` | The inhaled agents, oxygen, carbon dioxide, MAC and saturation, as stanpumpR and GasEngineR compute them, for one run or many |
| Therapeutic drug monitoring | `/tdm/v1/fit`, `/tdm/v1/schedule`, `/tdm/v1/attainment` | The patient's own clearance and volume of one drug from measured concentrations, and a dose schedule that holds a target for that patient, as TDMEngineR and the Therapeutic Drug Monitoring panel compute them; and, before any level is measured, the probability that a regimen keeps patients like this one above a target, as the app's *Probability of target attainment* panel computes it |
| TCI | `/tci/v1/drugs/{drug}/rate` | The next infusion rate for a target-controlled infusion pump |
| Digests | `/digests/v1/search` | The evidence cards for the papers stanpumpR's models were built from or checked against, searched by word, drug or kind |

All five are served together by one service.

## The addresses

The service has three addresses, one beside each app. Every one of them serves all five APIs, so a program may use whichever it was given:

| Address | Beside | Its own API |
|---|---|---|
| `https://api.stanpumpR.io` | stanpumpR | `https://api.stanpumpR.io/simulate` and `https://api.stanpumpR.io/tci/v1` |
| `https://api.GasEngineR.io` | GasEngineR | `https://api.GasEngineR.io/gas/v1/simulate` |
| `https://api.TDMEngineR.io` | TDMEngineR | `https://api.TDMEngineR.io/tdm/v1/fit`, `/tdm/v1/schedule` and `/tdm/v1/attainment` |

The three addresses are in service (since 2026-12-25). `https://api.stanpumpR.io/health` answers with the version and the commit of the code that is running. You can also run the service yourself (see *Running the service* below), which on your own computer is at `http://127.0.0.1:8000`.

In the table below `{BASE_URL}` is any of the three addresses, or your own server's.

| Method | Address | Purpose |
|---|---|---|
| `GET` | `{BASE_URL}/` | The Simulation API's guide as a web page |
| `POST` | `{BASE_URL}/simulate` | Simulate a dose table for one patient |
| `GET` | `{BASE_URL}/drugs` | The drugs the Simulation API takes, and the units of each |
| `GET` | `{BASE_URL}/health` | Is the service running, and which build |
| `POST` | `{BASE_URL}/gas/v1/simulate` | Run the gas engine |
| `GET` | `{BASE_URL}/gas/v1/gases` | The machine's settings and their units |
| `GET` | `{BASE_URL}/gas/v1/parameters` | The model parameters and settings a request may change |
| `GET` | `{BASE_URL}/gas/v1/health` | Is the gas API running |
| `POST` | `{BASE_URL}/tdm/v1/fit` | Fit one drug to measured concentrations |
| `POST` | `{BASE_URL}/tdm/v1/schedule` | Suggest a schedule: fit one drug to measured concentrations, then the doses that hold a target for that patient |
| `POST` | `{BASE_URL}/tdm/v1/attainment` | The probability of target attainment: the share of patients like this one above a target at each time, and when it falls below 95% |
| `GET` | `{BASE_URL}/tdm/v1/drugs` | The drugs, their dose units and concentration units, and which of them each endpoint takes |
| `GET` | `{BASE_URL}/tdm/v1/health` | Is the TDM API running |
| `GET` | `{BASE_URL}/digests/v1/search?q=...` | Search the digest cards |
| `GET` | `{BASE_URL}/digests/v1/cards/{id}` | One card, by its name or its paper's PubMed identifier |
| `GET` | `{BASE_URL}/digests/v1/drugs` | The drugs the cards name, with the number of cards for each |
| `GET` | `{BASE_URL}/digests/v1/kinds` | The kinds of card and the verification statuses, with their numbers |
| `GET` | `{BASE_URL}/digests/v1/health` | Is the digest API running, and how many cards it holds |
| `POST` | `{BASE_URL}/tci/v1/drugs/{drug}/rate` | The next rate for a TCI pump |
| `GET` | `{BASE_URL}/tci/v1/drugs/{drug}/model` | The drug's model for a patient |
| `GET` | `{BASE_URL}/tci/v1/drugs` | The drugs the TCI API takes |
| `GET` | `{BASE_URL}/tci/v1/health` | Is the TCI API running |
| `GET` | `{BASE_URL}/tci/v1/openapi.json` | The TCI API's OpenAPI document |

## The documentation

The full documentation of the Simulation, gas engine, therapeutic drug monitoring and digest APIs (every field, the limits and the error messages) is one web page:

**[stanpumpr.io/api](https://stanpumpr.io/api)**

The TCI API has its own reference: [docs/tci-api.md](https://github.com/StevenLShafer/stanpumpR/blob/master/docs/tci-api.md), summarized under [The TCI API](help:tci-api).

## A first request

With the service running on your own computer, this asks the gas engine for ten minutes of 2% sevoflurane:

```
curl -X POST http://127.0.0.1:8000/gas/v1/simulate -H "Content-Type: application/json" -d '{
  "patient": {"weight": 70, "height": 170, "age": 50, "sex": "male"},
  "duration": 10,
  "doses": [
    {"Drug": "ventilation", "Time": 0, "Dose": 6.2, "Units": "L/min (FGC)"},
    {"Drug": "oxygen", "Time": 0, "Dose": 6, "Units": "L/min"},
    {"Drug": "sevoflurane", "Time": 0, "Dose": 2, "Units": "%"}
  ],
  "output": {"interval": 5}
}'
```

and this fits vancomycin to two measured concentrations:

```
curl -X POST http://127.0.0.1:8000/tdm/v1/fit -H "Content-Type: application/json" -d '{
  "patient": {"weight": 70, "height": 170, "age": 50, "sex": "male"},
  "timeUnit": "hours",
  "duration": 48,
  "doses": [
    {"Drug": "vancomycin", "Time": 0, "Dose": 1000, "Units": "mg"},
    {"Drug": "vancomycin", "Time": 12, "Dose": 1000, "Units": "mg"}
  ],
  "levels": [
    {"Time": 11.5, "Concentration": 14},
    {"Time": 23, "Concentration": 22}
  ]
}'
```

The answer's `estimate` gives the patient's clearance and volume as multiples of the published model's. It describes the patient the measured concentrations found. It is not a dose recommendation.

Sent to `/tdm/v1/schedule` with one more object, the same request also returns a dose schedule for that patient, as TDMEngineR's *Suggest a schedule* does. Vancomycin has no therapeutic range drawn. Its target is recorded in a range's place, an area under the curve of 500 mg·h/L over 24 hours in a band of 400 to 600, and is the default; it is written out here, with doses twice a day rounded to 250 mg.

```
  "schedule": {"units": "mg bid", "step": 250,
               "target": {"metric": "auc24", "value": 500, "lower": 400, "upper": 600}}
```

The answer's `rows` are the doses to give: 500 mg twice a day from 24 hours, for a patient the two levels found to clear vancomycin at 0.43 of the model's rate. Every entry of the page's dialog can be given in `schedule`, and one left out takes the dialog's default, which for a drug with a therapeutic range drawn, or a target recorded in its place, includes the target. It takes the drugs whose concentration is in proportion to the dose and that are given by infusion or as a repeated dose. The schedule is for the most likely patient, it is rounded to a step and not to tablet strengths, and it is a suggestion for a clinician to judge, not a prescription; each answer says so.

And this asks how long 2 g of cefazolin, given again at four hours, keeps patients like this one above the drug's threshold:

```
curl -X POST http://127.0.0.1:8000/tdm/v1/attainment -H "Content-Type: application/json" -d '{
  "patient": {"weight": 70, "height": 170, "age": 40, "sex": "male", "creatinine": 0.9},
  "timeUnit": "hours",
  "duration": 8,
  "doses": [
    {"Drug": "cefazolin", "Time": 0, "Dose": 2000, "Units": "mg"},
    {"Drug": "cefazolin", "Time": 4, "Dose": 2000, "Units": "mg"}
  ]
}'
```

The answer's `timeseries` gives, at each time, the share of 400 sampled patients at or above the target, and `crossing` the time that share falls below 95%: 195 minutes here, so by the second dose at four hours about one patient in seven is below it. Four things about that number are in every answer. It is computed before any level is measured, from the drug's published between-patient variability, and cannot be combined with a fit to levels. It is a little optimistic, because variability from one day to the next in the same patient is not in it. Each parameter is varied on its own unless the drug's paper prints how two of them vary together, which most do not; that could move the number a few points either way, and the answer says which was done (gentamicin's clearance and volume are varied together). And the crossing time is much less certain than the share, so it is rounded down to five minutes and comes with the earliest and latest times the samples allow (170 and 205 minutes here). It takes only the drugs whose variability has been read in its source, which `GET /tdm/v1/drugs` marks.

## Running the service

The service is part of the stanpumpR R package. With the package and the `plumber` package installed:

```r
stanpumpR::run_apis(host = "127.0.0.1", port = 8000)
```

serves all five at `http://127.0.0.1:8000`. Before exposing it to other machines, put it behind TLS and authentication. The public service runs the same router in a container on Google Cloud Run, built from `deploy/cloudrun/Dockerfile` in the repository; any host that runs a container can serve it the same way. (Posit Connect Cloud, where the three apps run, publishes no R content but Shiny apps, so it cannot host an API.)

## From R

R users do not need the web service: `apiSimulate()`, `apiGasSimulate()` and `apiTdmFit()` take the same request as a list and return the same result as data frames, and `tciNextRate()` is the TCI API's. See [Driving the engine from R](help:scripting).

## Intended use

The APIs return what the apps show: predictions from published models, for teaching, research and to facilitate perioperative patient care. They do not control drug delivery and have not been reviewed or cleared by any regulatory agency. How a prediction applies to a patient is a matter of clinical judgement.

## The digests

A digest is a short evidence card for one paper: what was studied, the model and its parameters as the paper prints them, how they compare with stanpumpR's own model, and any question still open. There are several thousand, one for each paper stanpumpR's models were built from or checked against. They hold facts and paraphrase, never a copy of the paper.

```
curl "{BASE_URL}/digests/v1/search?q=clearance+obesity&drug=propofol&kind=pk-model"
curl "{BASE_URL}/digests/v1/cards/1001354"
```

A search returns the cards that contain every word, best match first, each with its citation, drugs, kind, verification status, number of open questions, a snippet and a link to the card. `drug`, `kind`, `verification` and `pmid` narrow it; `limit` (up to 100) and `offset` page through it. A card comes back whole, open questions included.

Every response carries this notice:

> These digests were written by Claude, an AI model made by Anthropic, for the stanpumpR project. We have endeavored to be careful in creating them, but most have not been reviewed by Steven L. Shafer or by another large language model. We cannot guarantee the accuracy of the data extracted from the papers, and we cannot guarantee the accuracy of the original papers either. A digest points to its paper; it does not replace reading it.

Each drug's page in this Help tab lists the digests that name it, under *Papers read for this drug*. That list is rebuilt weekly.
