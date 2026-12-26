## What it is

The Simulation API lets another program run a stanpumpR simulation without using this app. It is a web service: a program sends it a dose table, the patient's covariates and how long to simulate, and gets back the predicted plasma and effect-site concentrations of every drug, as JSON, CSV, Excel or XML. The numbers are the ones this app plots, from the same models and with the app's defaults (the antiseizure drug interactions on, no opioid tolerance), each of which a request can change.

It is meant for programs written by other people: an electronic health record, a research pipeline, a teaching tool, a spreadsheet. A request does not need a patient identifier: the documented fields are weight, height, age, sex and any optional laboratory or pharmacogenetic covariates, and the server keeps nothing between requests. That is not a guarantee that a request contains no identifier — the API does not reject an extra, undocumented field a caller chooses to send outside the dose table (it is reported back as an unknown-field warning, not refused; an unknown column in the dose table is refused) — so an integrator who wires the API into a system that passes along a record number is responsible for not doing so, and for securing its own transport and logs.

A request can also describe a patient whose pharmacokinetics differ from the model's, as multiples of the model's volumes and clearances. A target-controlled infusion is still planned on the population model, as a pump's is, so the result shows how far the infusion strays in that patient (Richard Epstein's question of December 2026).

## The documentation

The full documentation, written for whoever will call the API, is a web page:

**[stanpumpr.io/api](https://stanpumpr.io/api)**

It covers the endpoints, the request and response formats, the limits, the error messages and how to run the service. Send that address to anyone who wants to integrate with stanpumpR.

## From R

The same simulation is available from R without the web service: `apiSimulate()` takes the request as a list and returns the result as data frames, and `apiWriteResult()` saves it as a CSV, Excel, JSON or XML file. See [Driving the engine from R](help:scripting).

## Related

[The APIs and their addresses](help:apis) lists every API and its address: this one, the TCI API, the gas engine's, therapeutic drug monitoring's and the digest cards'.

The [TCI API](help:tci-api) is a separate service for pump controllers: it returns the next infusion rate for a target-controlled infusion, rather than a whole simulation.
