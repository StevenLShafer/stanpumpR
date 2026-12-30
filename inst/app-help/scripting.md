The simulation engine can be driven from R without the app, for research, for batch simulations, or for checking a result. A limited set of functions is exported.

## Installing as a library

On Windows, install the ready-made package, which is rebuilt from the current version of stanpumpR on every change (one file for x64 and ARM; use the current R release):

```r
zip <- file.path(tempdir(), "stanpumpR.zip")
download.file("https://github.com/StevenLShafer/stanpumpR/releases/download/windows-binary/stanpumpR.zip",
              zip, mode = "wb")
install.packages(zip, repos = NULL, type = "win.binary")
library(stanpumpR)
```

Installing from source on Windows can stop with only `ERROR: lazy loading failed`: Windows 11's Smart App Control has blocked a DLL during the build because it could not verify where the DLL came from. The ready-made package needs no build step. Its [release page](https://github.com/StevenLShafer/stanpumpR/releases/tag/windows-binary) lists the CRAN packages it needs, if any are missing.

On macOS or Linux, install from GitHub:

```r
# install.packages("remotes")
remotes::install_github("StevenLShafer/stanpumpR")
library(stanpumpR)
```

## One drug

`getDrugPK()` turns a drug name and covariates into the full parameter set; `simCpCe()` simulates a dose table with it.

```r
doseTable <- data.frame(
  Drug  = c("remifentanil", "remifentanil", "remifentanil"),
  Time  = c(0, 0, 30),
  Dose  = c(60, 0.15, 0),
  Units = c("mcg", "mcg/kg/min", "mcg/kg/min")
)
eventTable <- data.frame(Time = double(), Event = character())

PK <- getDrugPK(
  drug = "remifentanil",
  weight = 70, height = 170, age = 50, sex = "male",
  getDrugDefaults("remifentanil")
)

out <- simCpCe(doseTable, eventTable, PK, maximum = 60, plotRecovery = FALSE)
results <- out$results
head(results[results$Site %in% c("Plasma", "Effect Site"), ])
```

`PK$PK$default` holds the volumes, clearances, rate constants, eigenvalues and ke0; `PK$tPeak` and `PK$reference` the time to peak effect and the citation.

`getDrugPK()` also takes the covariates of the Patient Profile, each passed only to the models that use it: `creatinine` (serum creatinine in mg/dL; the default, `NULL`, is an assumed normal value for the patient's age and sex), `cyp2d6` (`"poor"`, `"intermediate"`, `"normal"`, the default, or `"ultrarapid"`), `cyp2c19` (the same, with `"rapid"`) and `cyp2c9` (a genotype from `"*1/*1"`, the default, to `"*3/*3"`), `cyp2b6` (methadone's phenotype), `vkorc1` (the vitamin-K antagonists' genotype) and `cyp4f2` (warfarin's, in the Xue model), `pregnant` (`TRUE` for late pregnancy), `gestationalAge` (weeks at birth; `NULL` is term), `albumin` (serum albumin in g/dL, read by the methotrexate models; `NULL` is each model's reference), `infection` (`"none"`, the default, `"cUTI"`, `"cIAI"`, `"pneumonia"`, `"pneumoniaVentilated"` or `"other"`, read by the antibiotic models with an infection term), `race` (`"notEntered"`, the default and each model's own reference group, `"white"`, `"black"`, `"asianChinese"`, `"asianJapanese"`, `"asianSouth"`, `"asianOther"` or `"other"`) and `ethnicity` (`"notEntered"`, `"hispanic"` or `"notHispanic"`), each read by the models whose source fitted such a term, `osmolality` (mannitol's baseline) and `adjustToFFM` (`TRUE` scales the models to fat-free mass; see [Scaling to fat-free mass](help:models/fat-free-mass)). `simulateDrugsWithCovariates()` takes the same arguments, plus `antiseizureInteractions`.

`PK$endCe` is the drug's recovery threshold from the library, the value the [Drug Thresholds](help:drug-library) dialog edits in the app. With `plotRecovery = TRUE`, `simCpCe()` reports at each time how long the effect site would take to fall to it if all delivery stopped there: the `Recovery` column of `out$equiSpace`, and `out$max$Recovery`. Set `PK$endCe` before calling `simCpCe()` to time a different concentration; zero means no threshold, and the times are then all zero.

## Several drugs

`simulateDrugsWithCovariates()` loops over the drugs in a dose table:

```r
out <- simulateDrugsWithCovariates(doseTable, eventTable,
                                   weight = 70, height = 170, age = 50, sex = "male",
                                   maximum = 60, plotRecovery = FALSE)
names(out)          # one element per drug
out$remifentanil$results
```

The result for each drug is a tidy table of `Time`, `Site` (Plasma, Effect Site, and the normalised and recovery series) and `Y`, plus `equiSpace`, the curves on an even grid, and `max`, the peaks. A drug with *Plasma target* or *Effect site target* rows also has `tci`, the infusion schedule, and one with scheduled doses has `scheduled`, their repeats.

## The inhaled agents

```r
gasTable <- data.frame(
  Drug  = c("oxygen", "sevoflurane", "ventilation"),
  Time  = c(0, 0, 0),
  Dose  = c(6, 2, 6),
  Units = c("L/min", "%", "L/min")
)
sim <- simulateGases(gasTable, weight = 70, age = 40, maximum = 60)
```

`getGasProperties()` returns the parameter table, `macForAge()` the age-adjusted MAC, and `gasRecoveryTime()` and `macRecoveryTime()` the time until threshold.

### Your own parameters, and a population

`simulateGases(parameters =)` replaces the model's own values with yours: the body's volumes (`V_alveolar`, `V_brain`, `V_muscle`, `V_fat`, L), the cardiac output (`Q_cardiac`, L/min) and the share each tissue group takes (`f_brain`, `f_muscle`, `f_fat`, all three, summing to 1), the oxygen consumption (`VO2`, L/min STPD), the dead space (`deadSpace`, a fraction of each breath), and each gas's blood:gas and tissue:gas coefficients and MAC at age 40, at 37 °C (`lambda_blood.sevoflurane`, `tg_brain.sevoflurane`, `tg_muscle.sevoflurane`, `tg_fat.sevoflurane`, `MAC40.sevoflurane`, and the same for the other agents). `gasParameterNames()` lists them all. A volume, a flow, the oxygen consumption or a coefficient is taken within 100 times the model's own value for the patient, either way; one outside that is refused. Temperature, hematocrit, the cardiac output slider and physiology events then move your values as they move the library's.

`simulateGasesBatch()` runs a population: one run for each row of a table whose columns are the patient's (`weight`, `age`, `height`, `sex`, `temperature`, ...) and the parameters you vary, all read at the same times and returned as one table, with each gas's end-tidal and brain partial pressure, the summed MAC, the end-tidal and arterial carbon dioxide and the arterial oxygen tension and saturation. This is the kind of study Richard Epstein and Frank Dexter ran through GasMan's API.

```r
n <- 1000
population <- data.frame(
  weight = 70,
  lambda_blood.sevoflurane = 0.74 * exp(rnorm(n, 0, 0.25)),
  tg_fat.sevoflurane = 34 * exp(rnorm(n, 0, 0.25)),
  check.names = FALSE
)
gasTable <- data.frame(
  Drug  = c("ventilation", "oxygen", "air", "sevoflurane"),
  Time  = 0,
  Dose  = c(6.2, 2, 4.2, 2),
  Units = c("L/min (FGC)", "L/min", "L/min", "%")
)
result <- simulateGasesBatch(gasTable, population, times = c(5, 15, 30, 60), step = 1)
```

A run of an hour takes about 1.5 seconds at the engine's default step and about 0.25 seconds with `step = 1` (minutes), which changes the results by less than 0.1 per cent; 100,000 runs at that step are about 7 hours on one core. The runs are independent, so `parallel::mclapply()` over blocks of rows divides that by the number of cores. A row whose values the engine cannot run returns NA, its error in `attr(result, "errors")`, and the others go on.

## The probability of staying above a target

`targetAttainment()` answers a question a single curve cannot: not "what does this patient's concentration do", but "what share of patients like this one stay above the target". It samples the drug's own published between-patient variability and runs an ordinary simulation for each sample.

```r
dose <- data.frame(Drug = "cefazolin", Time = c(0, 240), Dose = 2000, Units = "mg")
pta <- targetAttainment(dose, data.frame(Time = numeric(0), Event = character(0)),
                        weight = 70, height = 170, age = 40, sex = "male",
                        maximum = 480, drug = "cefazolin", target = 2,
                        creatinine = 0.9)
targetAttainmentShortfall(pta)   # the first time fewer than 95% are still above it
```

It returns the probability at each time with the 5th, 50th and 95th percentiles of the concentration. `targetAttainmentShortfall()` gives the first time the probability falls below 95% after first reaching it, which is where a redose belongs.

With no `times` given, the times are 200 even steps from 0 to `maximum` and, for each dose, its own time and the instant before it (0.01 minute). A dose's own time is read after the dose, so the lowest probability of a regimen of boluses, the one just before a redose, is at none of the even steps unless one happens to fall there. If you pass `times` of your own, the result holds those times and no others, and `targetAttainmentShortfall()` reads only what the result holds: include each dose's time and the instant before it if a shortfall that a redose ends must not be missed.

Three things to know before using it.

- **It uses no measured concentration.** This is the *a priori* probability, from the patient's covariates and the published model, which is what a clinician choosing a prophylactic redose interval actually has. Fitting a measured level is a different calculation (Therapeutic Drug Monitoring).
- **It needs the drug's published variability, and most drugs do not yet have it.** `targetAttainmentProblem(drug)` says why a drug cannot be computed. Only a value read in its own source is used; `inst/extdata/pkVariability.csv` records them, and cefazolin's came from Table 3 of Komatsu 2024.
- **It is a little optimistic**, because almost no paper publishes between-occasion variability, so the only spread it can include is between patients. It deliberately leaves out the residual error, which is the error of a *measurement* and does not change whether the patient's true concentration is above the MIC.

One sample costs about 0.009 seconds for a two-compartment drug over an eight-hour plot, so the default 400 take three to four seconds. The crossing time is much noisier than the probability, because near the crossing the probability curve is nearly flat: the same cefazolin regimen gave 183, 215, 191 and 195 minutes at 50, 100, 200 and 400 samples, so report it rounded, not to the minute.

The app draws the same calculation as a panel under the drug: Graph Options -> **Probability of target attainment**, which also says above the plot when a redose is needed. There the target is the drug's own threshold, the one *Time until threshold* uses, so an isolate's own MIC set under **Settings -> Drug Thresholds** moves it. See [Antibiotics: the MIC line and the MBC band](help:models/antibiotics).

To put it on a plot of your own, pass `simulate`: a function of the parameter multipliers that returns the drug's concentration at `times` through whatever path you already use. The app passes one so that the panel is computed from the PK the plot draws rather than from a model re-derived beside it.

## The drug library

`getDrugDefaultsGlobal()` returns the library as a data frame; `getDrugDefaults(drug)` one row.

## Vignettes

Two vignettes walk through these calls with plots: `vignette("stanpumpR-single-PK")` and `vignette("stanpumpR-multi-PK")`.

## Units

Doses are converted using the drug's concentration units from the library: a drug plotted in mcg/mL has its doses converted to mg, one plotted in ng/mL to mcg, one in pg/mL to ng, insulin and vasopressin units to milliunits, and mannitol, plotted as serum osmolality, to mOsm; an activity (IU/mL) is dosed in IU, and calcium and magnesium sulfate through their molecular weights to mmol. Times are minutes. Weight is kilograms, height centimetres, age years.

## The simulation window

`maximum` is the end of the simulation, and the result covers 0 to `maximum` and nothing else. A dose exactly at `maximum` is given, as one at time 0 is, so the last value of the series includes it. A dose after `maximum` is ignored, since it cannot change anything inside the window, and so are the repeats of a scheduled dose and the target changes of a TCI row that fall there. The returned series stop at `maximum`, and `max` (the peaks) and the normalised series are taken over the window, so a large dose after it no longer shrinks the curves before it. A dose given before `maximum` is simulated in full, including an oral dose whose absorption only starts after it. Choose `maximum` long enough to take in every dose you want simulated: the app does this for you, lengthening the plot to the last dose or event.

## The simulation API

`apiSimulate(request)` takes the patient, the dose table and the duration as one list, the shape of a JSON request, and returns the plasma and effect-site concentrations of every drug as tidy tables (`timeseries`, one row per drug and time, and `drugs`, one row per drug with its peaks):

```r
result <- apiSimulate(list(
  patient  = list(weight = 70, height = 170, age = 50, sex = "male"),
  duration = 2, timeUnit = "hours",
  doses = data.frame(
    Drug  = c("propofol", "propofol", "propofol",   "remifentanil"),
    Time  = c(0,          0,          1,            0),
    Dose  = c(2,          100,        0,            0.15),
    Units = c("mg/kg",    "mcg/kg/min", "mcg/kg/min", "mcg/kg/min")
  ),
  output = list(interval = 1/60)        # one row per minute, in hours
))
head(result$timeseries)
apiWriteResult(result, "simulation.xlsx")   # or .csv, .json, .xml
```

Unlike `simCpCe()`, it takes times in the unit named by `timeUnit`. It runs `simulateDrugsWithCovariates()`, so its numbers are the app's. `apiFormatResult()` returns the result as JSON, CSV, Excel or XML, `apiDrugCatalog()` lists the drugs it can simulate, and `run_api()` serves it over HTTP (`POST /simulate`) for other languages; like the TCI API it needs `plumber`. The request and every option are documented at [stanpumpr.io/api](https://stanpumpr.io/api) and summarised under [The Simulation API](help:simulation-api).

## The TCI API

`tciNextRate(request)` is the computation behind [The TCI API](help:tci-api), the stateless web service that hands a real TCI pump its next rate. It is exported and needs no server: pass it a request body parsed with `jsonlite::fromJSON(txt, simplifyVector = FALSE)` and it returns the response as a list, so a logged request from a pump can be replayed and checked here. `tciApiDrugs()` lists the drugs the API offers, `tciApiModel()` resolves the model for a patient, and `tciApiRouter()` and `run_tci_api()` wrap them in a `plumber` router (`plumber` is an optional dependency, not loaded by the app).

## What is not exported

The Shiny server, the plotting code and Suggest Dosing are internal. They can be reached with `stanpumpR:::` or `devtools::load_all()`, with no promise of a stable interface.
