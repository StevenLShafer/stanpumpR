stanpumpR predicts drug concentrations. You describe a patient and a dosing regimen, and it plots the plasma and effect-site concentrations those doses would be expected to produce, using pharmacokinetic models grounded in the peer-reviewed literature, with documented derivations, extrapolations and provisional assumptions where the literature itself leaves a gap (a route, a covariate or a parameter the source study did not measure). It is meant to make pharmacokinetics accessible: for patient care, for teaching, and for research.

**stanpumpR does not control drug delivery and does not measure anything.** Every curve is a model's prediction for a typical patient with the covariates you entered, unless you enter concentrations measured in the patient, which [Bayesian updating](help:models/bayesian) uses to adjust the drug's model to them. Real patients vary, sometimes a great deal, around those predictions. Please read [Cautions](help:cautions) once.

## Where to start

- **New here?** Take [the five-minute tour](help:quick-start). It covers everything you need to produce your first simulation.
- **Teaching or learning?** The [teaching scenarios](help:scenarios/index) are complete simulations, each making one pharmacokinetic point. Open one and press *Load* to put it in the simulator.
- **Which model is this?** Every drug has a page under [Drug library](help:drugs/index) recording the model the program actually computes: its parameters at reference patients, its citation, its units, and notes on where it came from and where it should not be trusted.
- **Where does a number come from?** Most papers behind the models have an evidence card in [the paper digests](https://github.com/StevenLShafer/stanpumpR/tree/master/papers/digests), one file per paper, most named by the paper's PubMed ID (`PMID_30185446.md`). Each card records the paper's model, its parameters and covariates as printed, and how stanpumpR uses them. The papers themselves are copyrighted and are not posted. GitHub lists only the first 1,000 files of the folder, so to find a paper, add its file name to the address or press **t** on the repository page and type the PMID.
- **How does it work?** [Models and methods](help:models/overview) explains the three-compartment model, the effect site, the interaction surface, the inhaled-gas engine, and the rest.

## What is on the screen

| Region | What it does | Help page |
|---|---|---|
| Left sidebar | Patient covariates, graph options, additional plots, time settings, dose-table options, measured concentrations (Bayesian updating), export (download or email); the arrow at its top collapses it | [Patient profile](help:patient-profile), [Graph options](help:graph-options), [Bayesian updating](help:models/bayesian) |
| Plot | Predicted concentrations; hover, click and double-click act on it; *Add new drug* below it | [Reading the plot](help:reading-the-plot) |
| Dose table | Where you describe the regimen, in a panel at the right that its arrow collapses | [The dose table](help:dose-table) |
| Time panel (left sidebar) | Time units (minutes to weeks), Max time and Min time, elapsed or clock time | [Time display](help:time-display) |
| References | The citation for every drug being simulated | [Bibliography](help:references) |
| Settings menu | The editable drug library and recovery thresholds | [Drug Library and Drug Thresholds](help:drug-library) |

## A note on scope

The library holds anesthetic and analgesic drugs, the inhaled anesthetics, local anesthetics, and perioperative antibiotics, corticosteroids, antiemetics and reversal agents, along with drugs taken over days to months: antidepressants, antipsychotics, stimulants, antiseizure drugs, antidiabetic drugs, anticoagulants and antihypertensives (as concentrations or clotting outputs only), the vasoactive and resuscitation drugs of intensive care, the Parkinson disease drugs, and amiodarone. Research models of drugs of abuse (diamorphine, carfentanil, cocaine, methamphetamine, LSD, psilocybin, MDMA and GHB) are hidden unless **Show illicit drugs**, in the *Dose table* panel of the left sidebar, is ticked; see [Research models of drugs of abuse](help:models/illicit-drugs). See [All drugs](help:drugs/index). A few features are visible but not yet active; see [In development](help:in-development) for an honest list of what is done and what is not.

stanpumpR is a collaborative research project. If you would like to add a drug, a data set or an algorithm, see [Contributing](help:contributing).
