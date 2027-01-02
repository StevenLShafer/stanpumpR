# -----------------------------------------------------------------------------
# Teaching scenarios: a registry of simulations the help can load into the app
# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code (Claude Fable 5.1), 2026-10-06, at the request of
# Steven L. Shafer.  Verified by tests/testthat/test-help-scenarios.R, which
# checks every scenario against the drug library (drug names, units, limits)
# and runs each one through the simulation engine.
#
# A scenario is a patient, a dose table, an optional event table, optional
# measured concentrations for the Bayesian update (R/bayesian.R) and the graph
# options that make its point.  Its help page is generated from this registry
# (R/help-drugs.R has the drug pages; helpScenarioPageHTML() below has these)
# and followed by the narrative in inst/app-help/scenarios/<id>.md, which says what
# to look for and what to try next.  "Load into the simulator" on that page
# calls applyHelpScenario(), which sets the inputs and the tables and switches
# to the Simulator tab.
#
# To add a scenario: add a helpScenario() call to helpScenarios() and write
# inst/app-help/scenarios/<id>.md.  The tests insist on both.
# -----------------------------------------------------------------------------

HELP_SCENARIO_GROUPS <- c(
  "Intravenous basics",
  "Opioids",
  "Oral analgesics",
  "Interactions",
  "Special populations",
  "Recovery and emergence",
  "Inhaled anesthetics",
  "Regional anesthesia",
  "Long-term therapy",
  "Therapeutic drug monitoring",
  "Parkinson disease",
  "Perioperative",
  "Seeing the compartments"
)

#' Default graph options for a scenario
#' @noRd
helpScenarioDefaultOptions <- function() {
  list(
    # The Time units the scenario is shown in.  Its dose and event times, and
    # maximum, are minutes whatever the unit; maximum must be one of the
    # unit's Max time choices.
    timeUnits = TIME_UNIT_DEFAULT,
    maximum = 60,
    typical = "Range",
    normalization = NORMALIZE_NONE,
    plasmaLinetype = "blank",
    effectsiteLinetype = "solid",
    addedPlots = character(0),
    showThreshold = FALSE,
    # Each opioid's % MEAC on its own panel (R/meacOverlay.R); not with
    # showThreshold
    showMEAC = FALSE,
    # V2 and V3, or muscle and fat, and the depot, each a panel under its drug's
    # (R/compartments.R); needs normalization none
    showCompartments = FALSE,
    logY = FALSE,
    opioidMacInteraction = FALSE,
    # Run the Schnider propofol and Minto remifentanil models beside the
    # library's (R/alternativeModels.R); needs one of those drugs dosed
    mintoSchnider = FALSE,
    # Run the Hamberg warfarin genotype model beside the library's (Xue);
    # needs warfarin dosed
    hamberg = FALSE,
    # Apply the pharmacokinetic interactions among the antiseizure drugs
    # (R/antiseizureInteractions.R); needs an interacting pair, or
    # carbamazepine, dosed
    antiseizureInteractions = FALSE,
    # The other Graph Options a scenario replaces with the rest (Gemini's
    # round-6 UI audit, P-01: each kept the previous session's value): the
    # tolerance and tachyphylaxis panels (R/pdAdaptation.R), the arterial pH
    # and oxygen saturation of a ventilated run, % effect (R/pdEffect.R), and
    # the buprenorphine / opioid-receptor panels with their two sliders
    # (R/opioidReceptorInteraction.R).  The pH-stat display is always
    # unticked: it is asked for, never loaded.
    showAdaptation = FALSE,
    showBloodGases = FALSE,
    showEffect = FALSE,
    # The probability of target attainment (R/targetAttainment.R), which costs
    # a simulation per sampled patient: never loaded on, so that a scenario
    # about something else cannot make a page take half a minute to draw
    showTargetAttainment = FALSE,
    opioidReceptorInteraction = FALSE,
    opioidSensitivity = OPIOID_SENSITIVITY_DEFAULT,
    buprenorphineOffset = BUPRENORPHINE_OFFSET_DEFAULT,
    # The Bayesian Updating panel's variabilities, coefficients of variation
    # in percent (R/bayesian.R): between patients, of clearance and of volume,
    # and within the patient; read only when the scenario has measured
    # concentrations, but always set, so that a load leaves nothing of the
    # previous session's
    bayesPKVariability = BAYES_PK_VARIABILITY_DEFAULT,
    bayesVolumeVariability = BAYES_VOLUME_VARIABILITY_DEFAULT,
    bayesResidualVariability = BAYES_RESIDUAL_VARIABILITY_DEFAULT
  )
}

#' Build one scenario
#'
#' @param id page id, lower case with hyphens; the narrative is
#'   inst/app-help/scenarios/<id>.md
#' @param title shown in the sidebar and as the page title
#' @param group one of HELP_SCENARIO_GROUPS
#' @param summary one sentence: the point the scenario makes
#' @param age,weight,height,sex the patient (years, kg, cm, "male"/"female")
#' @param creatinine serum creatinine in mg/dL, or NULL for a blank field (the
#'   renal models then assume a normal value for the patient's age and sex)
#' @param osmolality baseline serum osmolality in mOsm/kg (mannitol)
#' @param gestationalAge gestational age at birth in weeks, or NULL for a
#'   blank field (the neonatal models then assume a term birth)
#' @param albumin serum albumin in g/dL, or NULL for a blank field (the
#'   albumin models then hold their own reference value)
#' @param ast serum AST in U/L, or NULL for a blank field (the AST models
#'   then hold their own reference value)
#' @param pregnant is the patient pregnant?  Only for a woman of child-bearing
#'   age (pregnancyPossible()); read by the models R/pregnancy.R lists
#' @param pulmonaryHypertension does the patient have pulmonary arterial
#'   hypertension?  Read only by sildenafil and tadalafil
#'   (R/pulmonaryHypertension.R)
#' @param infection the patient's infection, one of INFECTION_VALUES; read
#'   only by the models with an infection term (R/infection.R)
#' @param race,ethnicity the patient's race (RACE_VALUES) and Hispanic or
#'   Latino ethnicity (ETHNICITY_VALUES); read only by the models with such a
#'   term (R/race.R)
#' @param doses data frame with Drug, Time (minutes), Dose, Units
#' @param events data frame with Time (minutes) and Event, or NULL; a
#'   Settings column (helpEvents() writes it) carries the settings of the
#'   Physiology events, encoded as the event table holds them
#' @param measurements measured concentrations for the Bayesian update: a
#'   data frame with Drug, Time (minutes) and Concentration (in the units of
#'   the drug's plot), or NULL for none (helpMeasurements())
#' @param ... graph options overriding helpScenarioDefaultOptions()
#' @noRd
helpScenario <- function(id, title, group, summary,
                         age = 40, weight = 70, height = 170, sex = SEX_MALE,
                         cyp2d6 = CYP2D6_DEFAULT, adjustToFFM = TRUE,
                         doses, events = NULL, cyp2c19 = CYP2C19_DEFAULT,
                         cyp2c9 = CYP2C9_DEFAULT, vkorc1 = VKORC1_DEFAULT,
                         cyp4f2 = CYP4F2_DEFAULT, cyp2b6 = CYP2B6_DEFAULT,
                         creatinine = NULL,
                         osmolality = OSMOLALITY_DEFAULT, pregnant = FALSE,
                         gestationalAge = NULL, albumin = NULL, ast = NULL,
                         measurements = NULL, pulmonaryHypertension = FALSE,
                         infection = INFECTION_DEFAULT, factorBaselines = list(),
                         race = RACE_DEFAULT, ethnicity = ETHNICITY_DEFAULT, ...) {
  options <- utils::modifyList(helpScenarioDefaultOptions(), list(...))
  doses <- data.frame(
    Drug = as.character(doses$Drug),
    Time = as.numeric(doses$Time),
    Dose = as.numeric(doses$Dose),
    Units = as.character(doses$Units),
    stringsAsFactors = FALSE
  )
  if (!is.null(events)) {
    settings <- events$Settings
    events <- data.frame(Time = as.numeric(events$Time), Event = as.character(events$Event),
                         stringsAsFactors = FALSE)
    # Only a scenario with a physiology event carries the column, so the
    # others' event tables are what they were
    if (!is.null(settings)) events$Settings <- as.character(settings)
  }
  # Always a table, empty when there are none: loading a scenario then clears
  # the previous session's measurements as it replaces everything else
  measurements <- data.frame(
    Drug = as.character(measurements$Drug),
    Time = as.numeric(measurements$Time),
    Concentration = as.numeric(measurements$Concentration),
    stringsAsFactors = FALSE
  )
  list(
    id = id, title = title, group = group, summary = summary,
    # Every Patient Profile field is here, so that loading a scenario leaves
    # nothing of the previous patient behind: a field the scenario does not
    # name is reset to its default (an audit of 2026-10-12 found the creatinine
    # and osmolality of the previous patient surviving a load).
    patient = list(age = age, weight = weight, height = height, sex = sex,
                   cyp2d6 = cyp2d6, cyp2c19 = cyp2c19, cyp2c9 = cyp2c9,
                   vkorc1 = vkorc1, cyp4f2 = cyp4f2, cyp2b6 = cyp2b6,
                   adjustToFFM = adjustToFFM, creatinine = creatinine, osmolality = osmolality,
                   pregnant = pregnant, gestationalAge = gestationalAge,
                   albumin = albumin, ast = ast,
                   pulmonaryHypertension = pulmonaryHypertension,
                   infection = infection,
                   race = race, ethnicity = ethnicity,
                   # The clotting-factor baselines (R/factorBaselines.R): an
                   # empty list leaves every factor's field blank
                   factorBaselines = checkFactorBaselines(factorBaselines)),
    doses = doses, events = events, measurements = measurements, options = options
  )
}

helpDoses <- function(...) {
  # A compact way to write a dose table: rows of c(drug, time, dose, units)
  rows <- list(...)
  data.frame(
    Drug = vapply(rows, `[[`, character(1), 1),
    Time = as.numeric(vapply(rows, `[[`, character(1), 2)),
    Dose = as.numeric(vapply(rows, `[[`, character(1), 3)),
    Units = vapply(rows, `[[`, character(1), 4),
    stringsAsFactors = FALSE
  )
}

# Measured concentrations for the Bayesian update, compactly: rows of
# c(drug, time in minutes, concentration in the units of the drug's plot)
helpMeasurements <- function(...) {
  rows <- list(...)
  data.frame(
    Drug = vapply(rows, `[[`, character(1), 1),
    Time = as.numeric(vapply(rows, `[[`, character(1), 2)),
    Concentration = as.numeric(vapply(rows, `[[`, character(1), 3)),
    stringsAsFactors = FALSE
  )
}

# The mannitol scenarios, in the order they are meant to be read.  One list,
# drawn at the foot of every one of their pages and on the osmolar gap's (the
# generated block "mannitol-scenarios"), so the set cannot drift apart as
# scenarios are added.  (Steven L. Shafer, 2026-12-27: scenarios "for the use
# of stanpumpR in titrating mannitol", to be shared as a set for an expert's
# feedback.)  Eight since 2026-12-30: that expert, Michael M. Todd, asked for
# the dose over 15 minutes, as his own study gave it, and as a bolus.
MANNITOL_SCENARIOS <- c(
  "mannitol-craniotomy-dose",
  "mannitol-fifteen-minutes",
  "mannitol-bolus",
  "mannitol-obesity",
  "mannitol-reduced-renal-function",
  "mannitol-kidney-injury",
  "mannitol-osmolar-gap",
  "mannitol-osmolality-not-mannitol"
)

#' The mannitol scenarios as a numbered Markdown list of links
#' @noRd
helpMannitolScenariosMarkdown <- function() {
  titles <- vapply(MANNITOL_SCENARIOS, function(id) helpScenarioById(id)$title, character(1))
  paste(sprintf("%d. [%s](help:scenarios/%s)", seq_along(titles), titles, MANNITOL_SCENARIOS),
        collapse = "\n")
}

# Events, compactly: rows of c(time in minutes, event).  A physiology event
# (R/physiologyEvents.R) is list(time, "Physiology", settings), the settings
# a named vector of what is off normal from that time, c(cardiac = 0.5), or
# physiologyEventNormal() for a return to normal; they are encoded as the
# event table holds them, so the scenario loads what the Physiology panel's Apply would write.
helpEvents <- function(...) {
  rows <- list(...)
  settings <- vapply(rows, function(r) {
    if (length(r) < 3) "" else physiologyEventEncode(r[[3]])
  }, character(1))
  out <- data.frame(
    Time = as.numeric(vapply(rows, function(r) as.character(r[[1]]), character(1))),
    Event = vapply(rows, function(r) as.character(r[[2]]), character(1)),
    stringsAsFactors = FALSE
  )
  if (any(nzchar(settings))) out$Settings <- settings
  out
}

#' The teaching scenarios
#'
#' Built once per R session: the list is constant, and the help asks for it
#' once per page it renders (every drug page lists the scenarios using it).
#' @returns a list of scenarios, in the order they appear in the help
#' @noRd
helpScenarios <- function() {
  if (is.null(.sprglobals$helpScenarios)) {
    .sprglobals$helpScenarios <- helpScenarioDefinitions()
  }
  .sprglobals$helpScenarios
}

helpScenarioDefinitions <- function() {
  list(
    # --- Intravenous basics --------------------------------------------------
    helpScenario(
      "propofol-bolus",
      "A propofol bolus: plasma versus effect site",
      "Intravenous basics",
      "Why the effect site lags the plasma, and what the time to peak effect means.",
      doses = helpDoses(c("propofol", 0, 2, "mg/kg")),
      maximum = 60, plasmaLinetype = "dashed", typical = "Range"
    ),
    helpScenario(
      "propofol-induction-maintenance",
      "Propofol induction and maintenance infusion",
      "Intravenous basics",
      "A bolus bridges the gap while an infusion climbs towards a steady state it never quite reaches.",
      doses = helpDoses(
        c("propofol", 0, 2, "mg/kg"),
        c("propofol", 0, 150, "mcg/kg/min"),
        c("propofol", 30, 100, "mcg/kg/min"),
        c("propofol", 90, 0, "mcg/kg/min")
      ),
      maximum = 120, plasmaLinetype = "dashed", showThreshold = TRUE
    ),
    # The peripheral compartments drawn under the plasma (R/compartments.R).
    # (Claude Code, 2026-10-19, at the request of Steven L. Shafer.)
    helpScenario(
      "propofol-peripheral-compartments",
      "Propofol: filling and emptying the peripheral compartments",
      "Intravenous basics",
      "A propofol bolus and a one-hour infusion with V2 and V3 drawn under the plasma panel: the rapid compartment follows the plasma, the slow one is still filling when the infusion stops and then holds drug above the plasma.",
      doses = helpDoses(
        c("propofol", 0, 2, "mg/kg"),
        c("propofol", 0, 100, "mcg/kg/min"),
        c("propofol", 60, 0, "mcg/kg/min")
      ),
      maximum = 240, plasmaLinetype = "solid", showCompartments = TRUE
    ),
    helpScenario(
      "methadone-bolus",
      "Methadone: fast onset, very long duration",
      "Intravenous basics",
      "A drug whose effect site equilibrates in minutes but whose elimination takes a day.",
      doses = helpDoses(c("methadone", 0, 10, "mg")),
      maximum = 1440, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "ketamine-infusion",
      "Ketamine: analgesic bolus and infusion",
      "Intravenous basics",
      "Holding a sub-anesthetic analgesic concentration with a small bolus and a low-rate infusion.",
      doses = helpDoses(
        c("ketamine", 0, 0.25, "mg/kg"),
        c("ketamine", 0, 0.12, "mg/kg/hr"),
        c("ketamine", 120, 0, "mg/kg/hr")
      ),
      maximum = 240, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "lidocaine-infusion",
      "Lidocaine infusion for analgesia",
      "Intravenous basics",
      "Staying inside a therapeutic window that has toxicity not far above it.",
      doses = helpDoses(
        c("lidocaine", 0, 100, "mg"),
        c("lidocaine", 0, 100, "mg/hr"),
        c("lidocaine", 240, 0, "mg/hr")
      ),
      maximum = 360, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "remimazolam-sedation",
      "Remimazolam for procedural sedation",
      "Intravenous basics",
      "Titrating a short-acting benzodiazepine with repeated small boluses.",
      doses = helpDoses(
        c("remimazolam", 0, 5, "mg"),
        c("remimazolam", 5, 2.5, "mg"),
        c("remimazolam", 10, 2.5, "mg")
      ),
      maximum = 60, plasmaLinetype = "dashed"
    ),
    # The product label's first 24 hours of intravenous amiodarone: 150 mg
    # over 10 minutes, 360 mg over 6 hours, 540 mg over 18 hours (Claude Code,
    # 2026-10-08, at the request of Steven L. Shafer)
    helpScenario(
      "amiodarone-iv-loading",
      "Amiodarone IV: the label's 24-hour loading infusion",
      "Intravenous basics",
      "A rapid load, a slow load and a maintenance rate: why the concentration dips when the rate is halved.",
      # The switch off, so that the published per-kilogram model applies and
      # the numbers on the page are Korth-Bradley's; with it on the model is
      # re-anchored to the cohort's 78 kg patient (R/drugs_amiodaroneIV.R).
      age = 60, weight = 70, height = 170, sex = SEX_MALE, adjustToFFM = FALSE,
      doses = helpDoses(
        c("amiodaroneIV",   0,  15, "mg/min"),
        c("amiodaroneIV",  10,   1, "mg/min"),
        c("amiodaroneIV", 370, 0.5, "mg/min")
      ),
      timeUnits = "hours", maximum = 1440
    ),
    # The substitution error that prompted Ansari 2025: calcium chloride and
    # calcium gluconate are one drug whose units name the salt, so the reader
    # changes "mg/min chloride" to "mg/min gluconate" and watches the same
    # gram give a third of the rise (Claude Code, 2026-10-13, at the request
    # of Steven L. Shafer)
    helpScenario(
      "calcium-salt-substitution",
      "Calcium chloride is not calcium gluconate",
      "Intravenous basics",
      "1 g of calcium chloride over 10 minutes raises the ionized calcium by 0.4 mmol/L and it halves within half an hour; change the units to gluconate and the same gram gives a third of it.",
      # A typical parturient of Ansari 2025, with the switch off so that the
      # published parameters apply and the plot reproduces the paper
      age = 34, weight = 80, height = 162, sex = SEX_FEMALE, adjustToFFM = FALSE,
      doses = helpDoses(
        c("calcium",  0, 100, "mg/min chloride"),
        c("calcium", 10,   0, "mg/min chloride")
      ),
      maximum = 60, plasmaLinetype = "solid"
    ),

    # --- Opioids -------------------------------------------------------------
    helpScenario(
      "context-sensitive-opioids",
      "Context-sensitive decrement: four opioids",
      "Opioids",
      "Four opioids infused for three hours and stopped: how differently they wear off.",
      doses = helpDoses(
        c("fentanyl", 0, 2, "mcg/kg/hr"),
        c("fentanyl", 180, 0, "mcg/kg/hr"),
        c("alfentanil", 0, 30, "mcg/kg/hr"),
        c("alfentanil", 180, 0, "mcg/kg/hr"),
        c("sufentanil", 0, 0.3, "mcg/kg/hr"),
        c("sufentanil", 180, 0, "mcg/kg/hr"),
        c("remifentanil", 0, 0.2, "mcg/kg/min"),
        c("remifentanil", 180, 0, "mcg/kg/min")
      ),
      maximum = 360, normalization = "Peak effect site", typical = "none"
    ),
    helpScenario(
      "opioid-meac",
      "Opioid potency on one axis: the MEAC panel",
      "Opioids",
      "Morphine, hydromorphone and fentanyl boluses compared as multiples of their analgesic concentrations.",
      doses = helpDoses(
        c("morphine", 0, 10, "mg"),
        c("hydromorphone", 0, 1.5, "mg"),
        c("fentanyl", 0, 100, "mcg")
      ),
      maximum = 240, addedPlots = PLOT_ID_MEAC
    ),
    helpScenario(
      "methadone-cyp2b6",
      "Methadone and CYP2B6: the same dose, two steady states",
      "Opioids",
      "Ten milligrams of oral methadone twice a day for a fortnight in a CYP2B6 poor metaboliser, whose methadone clearance is about a quarter lower than a normal metaboliser's.",
      cyp2b6 = CYP2B6_POOR,
      doses = helpDoses(
        c("methadone", 0, 10, "mg PO bid")
      ),
      # Accumulation over days is the point, so the plot is in days and the
      # plasma line carries it; the effect site lies on top at this scale.
      timeUnits = "days", maximum = 14 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank",
      addedPlots = PLOT_ID_MEAC
    ),
    helpScenario(
      "levodopa-wearing-off",
      "Levodopa: the effect lags the plasma, and wears off",
      "Parkinson disease",
      "One 200 mg carbidopa-levodopa tablet in advanced Parkinson's disease: the plasma peaks at 81 minutes, the motor effect site 39 minutes later, and the effect site stays above its half-maximal concentration for about 3 hours 20 minutes.",
      age = 68, weight = 75, height = 175,
      doses = helpDoses(
        c("levodopa", 0, 200, "mg PO")
      ),
      timeUnits = "hours", maximum = 6 * MINS_PER_HOUR,
      plasmaLinetype = "dashed", showThreshold = TRUE
    ),
    helpScenario(
      "tci-propofol",
      "Target-controlled infusion of propofol",
      "Intravenous basics",
      "An effect-site target of 3 mcg/mL, stepped down to 2 and then off: the pump finds the doses, and the rate panel shows them.",
      doses = helpDoses(
        c("propofol", 0, 3, "Effect site target"),
        c("propofol", 30, 2, "Effect site target"),
        c("propofol", 60, 0, "Effect site target")
      ),
      maximum = 120, plasmaLinetype = "dashed", showThreshold = TRUE
    ),
    # The library's Eleveld models beside the Schnider and Minto models most
    # TCI pumps run (R/alternativeModels.R), in ordinary simulation and under
    # TCI.  (Claude Code, 2026-10-12, at the request of Steven L. Shafer.)
    helpScenario(
      "eleveld-vs-minto-schnider",
      "Eleveld beside Schnider and Minto: propofol and remifentanil",
      "Intravenous basics",
      "The same propofol and remifentanil doses run through the Eleveld models and through the Schnider and Minto models most TCI pumps use, drawn as two lines in each panel.",
      doses = helpDoses(
        c("propofol", 0, 2, "mg/kg"),
        c("propofol", 0, 100, "mcg/kg/min"),
        c("propofol", 60, 0, "mcg/kg/min"),
        c("remifentanil", 0, 1, "mcg/kg"),
        c("remifentanil", 0, 0.2, "mcg/kg/min"),
        c("remifentanil", 60, 0, "mcg/kg/min")
      ),
      maximum = 120, plasmaLinetype = "dashed", mintoSchnider = TRUE
    ),
    helpScenario(
      "tci-eleveld-vs-minto-schnider",
      "TCI: the same targets on Eleveld and on Schnider and Minto",
      "Intravenous basics",
      "Effect-site targets of 3 mcg/mL propofol and 4 ng/mL remifentanil, held for an hour by a pump on each model: each pump hits its own target, and the rate panels show how much drug each thinks that takes.",
      doses = helpDoses(
        c("propofol", 0, 3, "Effect site target"),
        c("propofol", 60, 0, "Effect site target"),
        c("remifentanil", 0, 4, "Effect site target"),
        c("remifentanil", 60, 0, "Effect site target")
      ),
      maximum = 120, plasmaLinetype = "dashed", showThreshold = TRUE,
      mintoSchnider = TRUE
    ),

    # --- Oral analgesics -----------------------------------------------------
    helpScenario(
      "oral-oxycodone",
      "Oral oxycodone: absorption sets the pace",
      "Oral analgesics",
      "Two oral doses six hours apart, with the rise governed by absorption rather than distribution, and the oxymorphone formed from them.",
      doses = helpDoses(
        c("oxycodone", 0, 10, "mg PO"),
        c("oxycodone", 360, 10, "mg PO")
      ),
      maximum = 720, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "codeine-cyp2d6",
      "Codeine: a prodrug, and the CYP2D6 phenotype",
      "Oral analgesics",
      "Sixty milligrams of oral codeine produces a morphine curve; change the CYP 2D6 field and watch it change.",
      doses = helpDoses(
        c("codeine", 0, 60, "mg PO")
      ),
      maximum = 360, plasmaLinetype = "dashed", addedPlots = PLOT_ID_MEAC
    ),
    helpScenario(
      "tramadol-oral",
      "Tramadol and its metabolite desmetramadol",
      "Oral analgesics",
      "An oral dose of tramadol, with the opioid effect carried by the desmetramadol formed from it.",
      doses = helpDoses(
        c("tramadol", 0, 100, "mg PO")
      ),
      maximum = 360, plasmaLinetype = "dashed", addedPlots = PLOT_ID_MEAC
    ),
    # The % MEAC overlay (R/meacOverlay.R): one scale on both panels, so the
    # parent's and the metabolite's shares of the analgesia can be compared
    # at a glance.  (Claude Code, 2026-10-18, at the request of Steven L.
    # Shafer.)
    helpScenario(
      "hydrocodone-hydromorphone-meac",
      "Hydrocodone and hydromorphone: which carries the analgesia?",
      "Oral analgesics",
      "Ten milligrams of oral hydrocodone with each opioid's % MEAC drawn on its own panel, on one scale, so the parent's and the metabolite's shares of the analgesia can be compared directly.",
      doses = helpDoses(
        c("hydrocodone", 0, 10, "mg PO")
      ),
      maximum = 720, showMEAC = TRUE
    ),
    # The amount still in the gut beside the plasma it feeds (R/compartments.R).
    # (Claude Code, 2026-10-19, at the request of Steven L. Shafer.)
    helpScenario(
      "oral-morphine-depot",
      "Oral morphine: emptying the depot",
      "Oral analgesics",
      "Thirty milligrams of oral morphine with its peripheral compartments and its depot drawn under the plasma panel, so the drug still to be absorbed can be read beside the concentration it becomes.",
      doses = helpDoses(
        c("morphine", 0, 30, "mg PO tablet")
      ),
      maximum = 480, plasmaLinetype = "solid", showCompartments = TRUE
    ),
    helpScenario(
      "gabapentin-saturable-absorption",
      "Gabapentin: why 1200 mg is not twice 600 mg",
      "Oral analgesics",
      "Gabapentin's absorption saturates: 600 mg and then, after a washout, 1200 mg by mouth, and the larger dose peaks less than half again as high.",
      doses = helpDoses(
        c("gabapentin", 0, 600, "mg PO"),
        c("gabapentin", 2160, 1200, "mg PO")
      ),
      # Gabapentin has no effect site, so the plasma line carries the curve.
      # Two days is longer than minutes and hours go (24 hours), so in days:
      # the second dose reads 1.5.
      timeUnits = "days", maximum = 2880, plasmaLinetype = "solid"
    ),
    helpScenario(
      "pregabalin-linear-absorption",
      "Pregabalin: twice the dose, twice the concentration",
      "Oral analgesics",
      "Pregabalin 150 mg and then, after a washout, 300 mg by mouth: unlike gabapentin, the larger dose peaks twice as high, and the effect site peaks hours after the plasma.",
      doses = helpDoses(
        c("pregabalin", 0, 150, "mg PO"),
        c("pregabalin", 2160, 300, "mg PO")
      ),
      # Two days, so in days, as for gabapentin: the second dose reads 1.5.
      timeUnits = "days", maximum = 2880, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "acetaminophen-headache",
      "Acetaminophen 500 mg for a headache",
      "Oral analgesics",
      "One 500 mg tablet: the plasma peaks in half an hour, but the effect site peaks nearly two hours after the dose, and only just reaches the lower edge of the band.",
      doses = helpDoses(
        c("acetaminophen", 0, 500, "mg PO")
      ),
      timeUnits = "hours", maximum = 480, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "acetaminophen-arthritis-qid",
      "Acetaminophen 1 g four times a day for arthritis",
      "Oral analgesics",
      "The labelled maximum of 4 g a day: a short half-life against a six-hour interval, so the plasma swings six-fold and the effect site rises and falls with every dose.",
      doses = helpDoses(
        c("acetaminophen", 0, 1000, "mg PO qid")
      ),
      timeUnits = "hours", maximum = 1440, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "ibuprofen-with-acetaminophen",
      "Ibuprofen 400 mg with acetaminophen 1 g",
      "Oral analgesics",
      "Two common tablets taken together and cleared at much the same rate, yet ibuprofen's effect site stays above its threshold for six and a half hours and acetaminophen's for two and a half.",
      doses = helpDoses(
        c("ibuprofen", 0, 400, "mg PO"),
        c("acetaminophen", 0, 1000, "mg PO")
      ),
      timeUnits = "hours", maximum = 720, plasmaLinetype = "dashed",
      showThreshold = TRUE
    ),
    helpScenario(
      "naproxen-twice-daily",
      "Naproxen 500 mg twice a day: three days to a steady state",
      "Oral analgesics",
      "A half-life of nearly a day against a twelve-hour interval: the concentration doubles over three days, and the first night it dips below the analgesic threshold.",
      doses = helpDoses(
        c("naproxen", 0, 500, "mg PO bid")
      ),
      # Naproxen has no effect site, so the plasma line carries the curve.
      # Four days, so in days.
      timeUnits = "days", maximum = 5760, plasmaLinetype = "solid",
      showThreshold = TRUE
    ),

    # --- Interactions --------------------------------------------------------
    helpScenario(
      "tiva-remifentanil-propofol",
      "TIVA: propofol with remifentanil and the interaction panel",
      "Interactions",
      "How a modest opioid concentration lets a much lower propofol concentration block the response to laryngoscopy.",
      doses = helpDoses(
        c("propofol", 0, 1.5, "mg/kg"),
        c("propofol", 0, 120, "mcg/kg/min"),
        c("propofol", 60, 0, "mcg/kg/min"),
        c("remifentanil", 0, 1, "mcg/kg"),
        c("remifentanil", 0, 0.15, "mcg/kg/min"),
        c("remifentanil", 60, 0, "mcg/kg/min")
      ),
      events = helpEvents(c(2, "Intubation"), c(70, "Emergence")),
      maximum = 120, addedPlots = c(PLOT_ID_INTERACTION, PLOT_ID_EVENTS)
    ),
    helpScenario(
      "opioid-mac-interaction",
      "Opioids lower MAC",
      "Interactions",
      "The same sevoflurane concentration counts for more MAC equivalents once remifentanil is on board.",
      doses = helpDoses(
        c("oxygen", 0, 4, "L/min"),
        c("sevoflurane", 0, 1.5, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("remifentanil", 0, 1, "mcg/kg"),
        c("remifentanil", 0, 0.1, "mcg/kg/min")
      ),
      maximum = 60, addedPlots = PLOT_ID_MEAC, opioidMacInteraction = TRUE
    ),
    # The pharmacokinetic interactions among the antiseizure drugs
    # (R/antiseizureInteractions.R), each with the Graph Options box ticked so
    # that the changed drug is drawn beside its own curve without the
    # interaction.  Plasma only: these drugs have no effect site.
    # (Claude Code, 2026-10-24, at the request of Steven L. Shafer.)
    helpScenario(
      "valproate-lamotrigine-inhibition",
      "Antiseizure interactions: valproate doubles lamotrigine",
      "Interactions",
      "Valproate added on day 21 to lamotrigine 100 mg twice daily: glucuronidation is inhibited at once, and lamotrigine climbs over the next two weeks to about twice its level, which is why lamotrigine is started at half the dose beside valproate.",
      doses = helpDoses(
        c("lamotrigine", 0, 100, "mg PO bid"),
        c("valproate", 21 * MINS_PER_DAY, 500, "mg PO DR bid")
      ),
      timeUnits = "days", maximum = 56 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank",
      antiseizureInteractions = TRUE
    ),
    helpScenario(
      "carbamazepine-lamotrigine-deinduction",
      "Antiseizure interactions: stopping carbamazepine raises lamotrigine",
      "Interactions",
      "Lamotrigine with carbamazepine, which induces lamotrigine's glucuronidation; carbamazepine is stopped on day 28 and lamotrigine rises over the next two weeks as the induced enzymes turn over (half-life 3.6 days).",
      doses = helpDoses(
        c("lamotrigine",   0, 200, "mg PO bid"),
        c("carbamazepine", 0, 400, "mg PO bid"),
        c("carbamazepine", 28 * MINS_PER_DAY, 0, "mg PO bid")
      ),
      timeUnits = "days", maximum = 56 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank",
      antiseizureInteractions = TRUE
    ),
    helpScenario(
      "carbamazepine-autoinduction",
      "Carbamazepine induces its own metabolism",
      "Interactions",
      "Carbamazepine 400 mg twice daily from the first dose: the level rises toward the uninduced steady state, then falls over the next two weeks as carbamazepine doubles its own clearance.",
      doses = helpDoses(
        c("carbamazepine", 0, 400, "mg PO bid")
      ),
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank",
      antiseizureInteractions = TRUE
    ),
    helpScenario(
      "phenytoin-valproate-displacement",
      "Antiseizure interactions: phenytoin and valproate change each other",
      "Interactions",
      "Valproate added on day 21 to phenytoin 300 mg a day: valproate displaces phenytoin from albumin, so TOTAL phenytoin falls while the unbound, active phenytoin does not, and phenytoin induces valproate's clearance, so valproate runs below its range.",
      doses = helpDoses(
        c("phenytoin", 0, 300, "mg PO ER qd"),
        c("valproate", 21 * MINS_PER_DAY, 500, "mg PO DR bid")
      ),
      timeUnits = "days", maximum = 56 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank",
      antiseizureInteractions = TRUE
    ),
    helpScenario(
      "carbamazepine-phenytoin-induction",
      "Antiseizure interactions: phenytoin lowers carbamazepine",
      "Interactions",
      "Phenytoin added on day 21 to carbamazepine 400 mg twice daily: carbamazepine's clearance, already doubled by its own induction, rises by another 42% (Graves 1998) over about two weeks.",
      doses = helpDoses(
        c("carbamazepine", 0, 400, "mg PO bid"),
        c("phenytoin", 21 * MINS_PER_DAY, 300, "mg PO ER qd")
      ),
      timeUnits = "days", maximum = 56 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank",
      antiseizureInteractions = TRUE
    ),

    # --- Special populations -------------------------------------------------
    helpScenario(
      "age-and-propofol",
      "Age and propofol: the same dose in a 25-year-old and an 85-year-old",
      "Special populations",
      "Change the age and apply: the Eleveld model shows why the elderly need less.",
      age = 25, weight = 70, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("propofol", 0, 2, "mg/kg"),
        c("propofol", 0, 100, "mcg/kg/min"),
        c("propofol", 60, 0, "mcg/kg/min")
      ),
      maximum = 120
    ),
    helpScenario(
      "child-propofol",
      "Propofol in a five-year-old",
      "Special populations",
      "Children need more propofol per kilogram, and the model says how much more.",
      age = 5, weight = 20, height = 110, sex = SEX_MALE,
      doses = helpDoses(
        c("propofol", 0, 3, "mg/kg"),
        c("propofol", 0, 200, "mcg/kg/min"),
        c("propofol", 60, 0, "mcg/kg/min")
      ),
      maximum = 120
    ),
    helpScenario(
      "dexmedetomidine-loading",
      "Dexmedetomidine: loading dose, then infusion",
      "Special populations",
      "A slowly equilibrating drug given to a 70-year-old: the loading dose, the plateau and the long tail.",
      age = 70, weight = 75, height = 172, sex = SEX_FEMALE,
      doses = helpDoses(
        c("dexmedetomidine", 0, 1, "mcg/kg"),
        c("dexmedetomidine", 0, 0.5, "mcg/kg/hr"),
        c("dexmedetomidine", 120, 0, "mcg/kg/hr")
      ),
      maximum = 240, plasmaLinetype = "dashed", showThreshold = TRUE
    ),
    helpScenario(
      "remifentanil-labour",
      "Remifentanil in labour: the parturient's doubled clearance",
      "Special populations",
      "A remifentanil infusion in a woman at term with Pregnant ticked: her clearance is twice the model's, so the plateau is half as high. Untick Pregnant to compare.",
      age = 30, weight = 80, height = 165, sex = SEX_FEMALE, pregnant = TRUE,
      doses = helpDoses(
        c("remifentanil", 0, 0.1, "mcg/kg/min"),
        c("remifentanil", 60, 0, "mcg/kg/min")
      ),
      maximum = 120, plasmaLinetype = "dashed"
    ),

    # --- Recovery and emergence ----------------------------------------------
    helpScenario(
      "rocuronium-recovery",
      "Rocuronium: intubating dose and time until threshold",
      "Recovery and emergence",
      "Reading the time-until-threshold line as the time to return of neuromuscular function.",
      doses = helpDoses(c("rocuronium", 0, 42, "mg")),
      maximum = 120, showThreshold = TRUE
    ),
    # The companion to context-sensitive-opioids, which normalizes to the peak
    # effect site so that four opioids of very different potency can be compared
    # as one shape -- and which therefore cannot show the time until threshold
    # at all, a threshold being a concentration and the normalized axis not one
    # (help:models/recovery, "Reading it").  This one gives up the comparison to
    # keep the line: two opioids, six hours, nothing normalized.  Written for
    # episode 5 of the video series, which has no other way to show the line
    # climbing through an infusion.
    helpScenario(
      "context-sensitive-threshold",
      "Context-sensitive recovery: the threshold line through a long infusion",
      "Recovery and emergence",
      paste("Fentanyl and remifentanil infused for six hours:",
            "the time until threshold climbs for one of them and not the other."),
      doses = helpDoses(
        c("fentanyl", 0, 2, "mcg/kg/hr"),
        c("fentanyl", 360, 0, "mcg/kg/hr"),
        c("remifentanil", 0, 0.2, "mcg/kg/min"),
        c("remifentanil", 360, 0, "mcg/kg/min")
      ),
      maximum = 720, showThreshold = TRUE
    ),
    helpScenario(
      "naloxone-morphine",
      "Naloxone after morphine: mismatched durations",
      "Recovery and emergence",
      "Naloxone wears off long before the morphine it reversed: the pharmacokinetics of renarcotization.",
      doses = helpDoses(
        c("morphine", 0, 10, "mg"),
        c("naloxone", 60, 400, "mcg")
      ),
      maximum = 240, normalization = "Peak effect site", typical = "none"
    ),
    # The three emergence scenarios (this one, emergence-desflurane and
    # visualizer-sevoflurane-emergence) do not hyperventilate the patient
    # (2026-12-02).  Until then the flow went to 8 L/min with the ventilator
    # left at 6 L/min, which, the fresh gas adding to the breath, took the
    # end-tidal carbon dioxide to 26 mmHg.  Steven L. Shafer, 2026-12-02:
    # "Yes, change the emergence scenario. I'm glad we caught this. It does
    # exactly what I teach residents to not do."  His recipe: "The trick is
    # take two steps. the first step is to adjust ventilation to an end-tidal
    # CO2 of 35, and then adjust the gas flows so there is no rebreathing.
    # (Then, of course, tweak both because fresh gas flow changes also result
    # in small changes in ventilation)."  For a day that was 5.5 L/min set
    # with 2 L/min of oxygen through the case, then 4 L/min set with 6 L/min
    # of oxygen, the ventilator down as the flow went up.  Since 2026-12-03
    # the ventilation row is in its default unit, L/min (FGC), a ventilator
    # with fresh gas compensation (his decision of 2026-12-02), which
    # delivers what is set whatever the flow: 6.2 L/min, the default at 70 kg,
    # through the case and after it, and at 120 minutes only the vaporizer
    # off and the oxygen up to 6 L/min, which rebreathes nothing (it stops at
    # 5.6 L/min) and keeps the end-tidal carbon dioxide at 35.1 mmHg
    # throughout.  The scenario's page says what a machine without the
    # compensation needs.
    #
    # The other gas scenarios are at 6.2 L/min (FGC) too, since 2026-12-03
    # (Steven L. Shafer, that day: "Revise the teaching scenarios so that
    # patients do not have end-tidal CO2 below 35").  For some hours they had
    # been at the ventilation their old "L/min" rows DELIVERED (6 L/min set
    # with 6 L/min of fresh gas was 8.3 L/min, and with 4 L/min, 7.5), which
    # settled the end-tidal carbon dioxide at 27.5 and 30.0 mmHg.  Every
    # scenario's patient is 70 kg at normal temperature and metabolism, so
    # each has the default, which holds 35.1 mmHg; test-help-scenarios.R
    # holds every ventilated scenario to 35.  A scenario for another patient
    # takes the ventilation that settles that patient at 35 or just above.
    helpScenario(
      "emergence-sevoflurane",
      "Emergence from sevoflurane",
      "Recovery and emergence",
      "Two hours of sevoflurane, then the vaporizer off and the flow up, so that nothing is rebreathed, with a ventilator that does not hyperventilate the patient when the flow goes up: how long until 0.1 MAC?",
      doses = helpDoses(
        c("oxygen", 0, 2, "L/min"),
        c("sevoflurane", 0, 2, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("sevoflurane", 120, 0, "%"),
        c("oxygen", 120, 6, "L/min")
      ),
      maximum = 240, showThreshold = TRUE
    ),
    helpScenario(
      "emergence-desflurane",
      "Emergence from desflurane",
      "Recovery and emergence",
      "The same two-hour anesthetic with desflurane, for comparison with sevoflurane.",
      doses = helpDoses(
        c("oxygen", 0, 2, "L/min"),
        c("desflurane", 0, 6, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("desflurane", 120, 0, "%"),
        c("oxygen", 120, 6, "L/min")
      ),
      maximum = 240, showThreshold = TRUE
    ),

    # --- Inhaled anesthetics -------------------------------------------------
    helpScenario(
      "sevoflurane-washin",
      "Sevoflurane wash-in at high, then low, fresh gas flow",
      "Inhaled anesthetics",
      "Alveolar concentration chases inspired concentration, and rebreathing slows it once the flow drops.",
      doses = helpDoses(
        c("oxygen", 0, 6, "L/min"),
        c("sevoflurane", 0, 2, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("oxygen", 15, 1, "L/min")
      ),
      maximum = 60, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "second-gas-effect",
      "The second gas effect: sevoflurane with nitrous oxide",
      "Inhaled anesthetics",
      "Nitrous oxide taken up in bulk concentrates the sevoflurane left behind in the alveolus.",
      doses = helpDoses(
        c("oxygen", 0, 2, "L/min"),
        c("nitrousOxide", 0, 4, "L/min"),
        c("sevoflurane", 0, 2, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)")
      ),
      maximum = 60, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "obesity-fat-free-mass",
      "Obesity: dosing by weight against fat-free mass",
      "Special populations",
      "Per-kilogram boluses of fentanyl and sufentanil in a 120 kg man, with the models scaled to his fat-free mass; untick the box to see total-weight scaling.",
      age = 50, weight = 120, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("fentanyl", 0, 2, "mcg/kg"),
        c("sufentanil", 0, 0.2, "mcg/kg")
      ),
      maximum = 240, plasmaLinetype = "dashed"
    ),
    # Two models fitted in ADULTS, scaled to a child by fat-free mass:
    # ketamine's (Ihmsen 2001, ten men, published per kilogram) and
    # midazolam's (Buhrer 1990, five men, one set of values for every
    # patient).  With the switch off the two published scalings do opposite
    # things with a 20 kg boy, as fentanyl's and sufentanil's do with the
    # 120 kg man above.  Every number its page quotes is recomputed by
    # tests/testthat/test-child-fat-free-mass-scenario.R.  (Claude Code,
    # 2026-12-30, at the request of Steven L. Shafer, for his letter asking
    # the authors of the fat-free mass equations to comment on the scaling.)
    helpScenario(
      "child-fat-free-mass",
      "A five-year-old: adult models scaled to fat-free mass",
      "Special populations",
      "Per-kilogram boluses of ketamine and midazolam in a 20 kg boy, with two models fitted in adults scaled to his fat-free mass; untick the box to see what each published model does with a child.",
      age = 5, weight = 20, height = 110, sex = SEX_MALE,
      doses = helpDoses(
        c("ketamine", 0, 1, "mg/kg"),
        c("midazolam", 0, 0.05, "mg/kg")
      ),
      # The effect-site lines alone: the page quotes them, and the plasma
      # spike of a bolus would set each panel's axis
      maximum = 120
    ),
    # Three scenarios on how body size enters a model: normal fat mass in a
    # model that estimated the share of fat that counts, size and maturation
    # from infancy, and two patients with one fat-free mass.  Each page links
    # the other two and the two fat-free-mass scenarios above.  Every number
    # their pages quote is recomputed by
    # tests/testthat/test-body-size-scenarios.R.
    # (Claude Code, 2027-01-02, at the request of Steven L. Shafer, for the
    # authors of the fat-free mass and normal fat mass methods to try.)
    #
    # Dexmedetomidine's model (Morse 2020) carries normal fat mass itself:
    # its volumes count 0.293 of the fat and its clearance none.  The load
    # is the label's, 1 mcg/kg over 10 minutes, as a rate.
    helpScenario(
      "dexmedetomidine-obesity",
      "Dexmedetomidine in obesity: normal fat mass",
      "Special populations",
      "A per-kilogram load and infusion of dexmedetomidine in a 120 kg man, on a model whose volumes count 29% of his fat and whose clearance counts none of it.",
      age = 40, weight = 120, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("dexmedetomidine", 0, 6, "mcg/kg/hr"),
        c("dexmedetomidine", 10, 0.5, "mcg/kg/hr"),
        c("dexmedetomidine", 240, 0, "mcg/kg/hr")
      ),
      maximum = 480, plasmaLinetype = "dashed"
    ),
    # Busulfan's model (McCune 2014) was fitted from 0.1 to 66 years: normal
    # fat mass to the 0.75 power, then a maturation in postmenstrual age,
    # which reads the Gestational age at birth field.  One dose, the adult's
    # 0.8 mg/kg over two hours.  Plasma only.
    helpScenario(
      "busulfan-size-and-maturation",
      "Busulfan in an infant: size, then maturation",
      "Special populations",
      "One dose of busulfan per kilogram in a six-month-old boy, on a model fitted from infancy to adulthood: clearance follows size to the three-quarter power and then a maturation in postmenstrual age.",
      age = 0.5, weight = 7.9, height = 68, sex = SEX_MALE,
      doses = helpDoses(
        c("busulfan", 0, 0.4, "mg/kg/hr"),
        c("busulfan", 120, 0, "mg/kg/hr")
      ),
      maximum = 480, plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # A woman of 99.2 kg and 170 cm has the reference man's fat-free mass,
    # 54.5 kg (docs/weight-adjustment.md, "Why the reference is a man"), so
    # two models that take the library's size factors give her his curves.
    helpScenario(
      "same-fat-free-mass",
      "One fat-free mass, two patients: a 99 kg woman and a 70 kg man",
      "Special populations",
      "Midazolam 5 mg and sufentanil 10 mcg in a 99.2 kg woman whose fat-free mass is the 70 kg reference man's: the two get the same curves, and a dose per kilogram gives her 42% more drug.",
      age = 35, weight = 99.2, height = 170, sex = SEX_FEMALE,
      doses = helpDoses(
        c("midazolam", 0, 5, "mg"),
        c("sufentanil", 0, 10, "mcg")
      ),
      maximum = 120
    ),
    helpScenario(
      "james-lean-body-mass",
      "Obesity: the James lean body mass in the Schnider and Minto models",
      "Special populations",
      "The same effect-site targets in a 150 kg woman on the library's models (Eleveld's propofol, Kim's remifentanil at this BMI) and on the pumps' Schnider and Minto models, whose James lean body mass is a parabola that falls with weight past a BMI of 36; stanpumpR holds it at the peak.",
      age = 40, weight = 150, height = 160, sex = SEX_FEMALE,
      doses = helpDoses(
        c("propofol", 0, 3, "Effect site target"),
        c("propofol", 60, 0, "Effect site target"),
        c("remifentanil", 0, 4, "Effect site target"),
        c("remifentanil", 60, 0, "Effect site target")
      ),
      maximum = 120, plasmaLinetype = "dashed", showThreshold = TRUE,
      mintoSchnider = TRUE
    ),
    helpScenario(
      "mac-and-age",
      "MAC and age",
      "Inhaled anesthetics",
      "Two per cent sevoflurane is more than one MAC in an 80-year-old; change the age and watch the MAC panel.",
      age = 80, weight = 70, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("oxygen", 0, 6, "L/min"),
        c("sevoflurane", 0, 2, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)")
      ),
      maximum = 60
    ),
    # Six scenarios that exercise the parts of the gas engine the ones above
    # do not (Steven L. Shafer, 2026-12-03: "several teaching scenarios that
    # fully exercise the gas engine"): the circle at low flow, nitrous oxide
    # leaving, and four with physiology events.  Each holds the end-tidal
    # carbon dioxide at 35 mmHg or above over the whole run, and where an
    # event lowers it (the tube, the fall in cardiac output, nitrous oxide
    # washing out) the ventilator is set a little lower from the start, so
    # the patient is never hyperventilated.
    helpScenario(
      "low-flow-anesthesia",
      "Low-flow anesthesia: what the circle gives back",
      "Inhaled anesthetics",
      "Ten minutes at 6 L/min, then 1 L/min and then 0.5 L/min: nine-tenths of each breath is rebreathed, the vaporizer has to be turned up to hold the same end-tidal sevoflurane, and the inspired oxygen drifts down.",
      doses = helpDoses(
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("oxygen", 0, 2, "L/min"),
        c("air", 0, 4, "L/min"),
        c("sevoflurane", 0, 2.5, "%"),
        c("oxygen", 10, 0.5, "L/min"),
        c("air", 10, 0.5, "L/min"),
        c("sevoflurane", 10, 3, "%"),
        c("oxygen", 40, 0.3, "L/min"),
        c("air", 40, 0.2, "L/min"),
        c("sevoflurane", 40, 3.5, "%")
      ),
      maximum = 120, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "diffusion-hypoxia",
      "Diffusion hypoxia: nitrous oxide leaving on room air",
      "Inhaled anesthetics",
      "Desflurane with two-thirds nitrous oxide for 45 minutes, then room air: the nitrous oxide pouring back into the lungs dilutes the oxygen and the carbon dioxide there for the first few minutes.",
      doses = helpDoses(
        c("ventilation", 0, 6, "L/min (FGC)"),
        c("oxygen", 0, 2, "L/min"),
        c("nitrousOxide", 0, 4, "L/min"),
        c("desflurane", 0, 4, "%"),
        c("desflurane", 45, 0, "%"),
        c("nitrousOxide", 45, 0, "L/min"),
        c("oxygen", 45, 0, "L/min"),
        c("air", 45, 8, "L/min")
      ),
      maximum = 60, plasmaLinetype = "dashed"
    ),
    helpScenario(
      "endobronchial-intubation",
      "An endobronchial tube: a shunt that oxygen does not fix",
      "Inhaled anesthetics",
      "The tube slips into one main bronchus at 20 minutes and is pulled back at 30: the saturation falls to 80 per cent on 56 per cent oxygen, the end-tidal carbon dioxide falls while the arterial rises, and the brain's sevoflurane stops rising.",
      doses = helpDoses(
        c("ventilation", 0, 5, "L/min (FGC)"),
        c("oxygen", 0, 1, "L/min"),
        c("air", 0, 1, "L/min"),
        c("sevoflurane", 0, 2, "%")
      ),
      events = helpEvents(
        list(20, PHYSIOLOGY_EVENT_NAME, c(endobronchial = 1)),
        list(30, PHYSIOLOGY_EVENT_NAME, physiologyEventNormal())
      ),
      maximum = 60, plasmaLinetype = "dashed", addedPlots = PLOT_ID_EVENTS
    ),
    helpScenario(
      "low-cardiac-output",
      "Cardiac output halves: the capnogram and the anesthetic",
      "Inhaled anesthetics",
      "Cardiac output falls to half at 40 minutes and recovers at 70: the end-tidal carbon dioxide drops at once, and with less blood carrying sevoflurane away the end-tidal and brain concentrations rise with the vaporizer untouched.",
      doses = helpDoses(
        c("ventilation", 0, 5.2, "L/min (FGC)"),
        c("oxygen", 0, 1, "L/min"),
        c("air", 0, 1, "L/min"),
        c("sevoflurane", 0, 2, "%")
      ),
      events = helpEvents(
        list(40, PHYSIOLOGY_EVENT_NAME, c(cardiac = 0.5)),
        list(70, PHYSIOLOGY_EVENT_NAME, physiologyEventNormal())
      ),
      maximum = 120, plasmaLinetype = "dashed", addedPlots = PLOT_ID_EVENTS
    ),
    helpScenario(
      "desflurane-at-altitude",
      "Desflurane at 3,000 m: the same dial, less anesthetic",
      "Inhaled anesthetics",
      "At 3,000 m the desflurane vaporizer's 6 per cent is 6 per cent of a thinner atmosphere, 0.59 MAC where it is 0.86 at sea level, and the fresh gas needs added oxygen to give what room air gives at sea level.",
      doses = helpDoses(
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("air", 0, 5.3, "L/min"),
        c("oxygen", 0, 0.9, "L/min"),
        c("desflurane", 0, 6, "%")
      ),
      events = helpEvents(
        list(0, PHYSIOLOGY_EVENT_NAME, c(altitude = 3000))
      ),
      maximum = 60, plasmaLinetype = "dashed", addedPlots = PLOT_ID_EVENTS
    ),
    helpScenario(
      "rising-metabolism",
      "Metabolism doubles: carbon dioxide the ventilator did not cause",
      "Inhaled anesthetics",
      "Oxygen consumption and carbon dioxide production double at 30 minutes with the ventilator unchanged; at 40 minutes the vaporizer is turned off, the oxygen up to 10 L/min and the ventilation doubled to match the production.",
      doses = helpDoses(
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("oxygen", 0, 1, "L/min"),
        c("air", 0, 1, "L/min"),
        c("sevoflurane", 0, 2, "%"),
        c("sevoflurane", 40, 0, "%"),
        c("oxygen", 40, 10, "L/min"),
        c("air", 40, 0, "L/min"),
        c("ventilation", 40, 12, "L/min (FGC)")
      ),
      events = helpEvents(
        list(30, PHYSIOLOGY_EVENT_NAME, c(metabolism = 2))
      ),
      maximum = 120, plasmaLinetype = "dashed", addedPlots = PLOT_ID_EVENTS
    ),

    # --- Regional anesthesia -------------------------------------------------
    helpScenario(
      "regional-anesthesia-absorption",
      "Local anesthetics after a nerve block",
      "Regional anesthesia",
      "Lidocaine, bupivacaine and ropivacaine injected into tissue (RA) are absorbed into the circulation over hours, so the systemic peak comes late and its height and timing differ from drug to drug.",
      # 65 years: the ropivacaine disposition is that of patients 61 and over.
      age = 65,
      doses = helpDoses(
        c("lidocaine", 0, 400, "mg RA"),
        c("bupivacaine", 0, 150, "mg RA"),
        c("ropivacaine", 0, 175, "mg RA")
      ),
      # Bupivacaine and ropivacaine have no effect site, so the plasma line
      # carries every curve; lidocaine's effect site is its systemic one.
      timeUnits = "hours", maximum = 720,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    helpScenario(
      "mepivacaine-two-depot-absorption",
      "Mepivacaine: fast and slow absorption from one block",
      "Regional anesthesia",
      "Mepivacaine injected for an axillary block is absorbed through a fast and a slow depot in parallel, so the plasma rises within minutes, holds for an hour and then falls slowly.",
      doses = helpDoses(
        c("mepivacaine", 0, 600, "mg RA")
      ),
      # Mepivacaine has no effect site, so the plasma line carries the curve.
      timeUnits = "hours", maximum = 480,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    helpScenario(
      "lidocaine-intravascular-injection",
      "Lidocaine: a block dose injected into a vein",
      "Regional anesthesia",
      "The 400 mg of lidocaine meant for a nerve block goes into a vein instead: the plasma starts far above anything the block produces, and the effect site passes 5 mcg/mL within 2 minutes.",
      doses = helpDoses(
        # The block dose, given intravenously ("mg") rather than into the
        # tissue ("mg RA"); the narrative switches it back.
        c("lidocaine", 0, 400, "mg")
      ),
      # A log axis keeps the first-minute plasma (57 mcg/mL) from flattening
      # the effect site, which carries the point.
      maximum = 60, plasmaLinetype = "dashed", effectsiteLinetype = "solid",
      logY = TRUE
    ),
    helpScenario(
      "bupivacaine-perineural-infusion",
      "Bupivacaine: a continuous perineural infusion",
      "Regional anesthesia",
      "A 100 mg block followed by a 48-hour catheter infusion of 10 mg/hr: the block sets the peak, the infusion settles at rate / clearance, and the concentration falls within hours of stopping.",
      doses = helpDoses(
        c("bupivacaine", 0, 100, "mg RA"),
        c("bupivacaine", 0, 10, "mg/hr RA"),
        c("bupivacaine", 2880, 0, "mg/hr RA")
      ),
      # Bupivacaine has no effect site, so the plasma line carries the curve.
      # Three days, in days: the infusion stops at 2.
      timeUnits = "days", maximum = 4320,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    helpScenario(
      "ropivacaine-perineural-infusion",
      "Ropivacaine: a continuous perineural infusion",
      "Regional anesthesia",
      "A 150 mg block followed by a 48-hour catheter infusion of 16 mg/hr: slow absorption delays the block's peak to 3 hours, the infusion settles at rate / clearance, and the concentration falls slowly after it stops.",
      # 65 years: the ropivacaine disposition is that of patients 61 and over.
      age = 65,
      doses = helpDoses(
        c("ropivacaine", 0, 150, "mg RA"),
        c("ropivacaine", 0, 16, "mg/hr RA"),
        c("ropivacaine", 2880, 0, "mg/hr RA")
      ),
      # Ropivacaine has no effect site, so the plasma line carries the curve.
      # Three days, in days: the infusion stops at 2.
      timeUnits = "days", maximum = 4320,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    helpScenario(
      "lidocaine-perineural-infusion",
      "Lidocaine: a continuous perineural infusion",
      "Regional anesthesia",
      "A 300 mg block followed by a 48-hour catheter infusion of 100 mg/hr: high clearance needs a high rate for a plateau in the systemic analgesic range, and absorption from the tissue, not elimination, sets how fast it falls after the pump stops.",
      doses = helpDoses(
        c("lidocaine", 0, 300, "mg RA"),
        c("lidocaine", 0, 100, "mg/hr RA"),
        c("lidocaine", 2880, 0, "mg/hr RA")
      ),
      # The scenario is about the systemic plasma concentration; on a plot in
      # days the effect site lies on top of it.  Three days: the infusion
      # stops at 2.
      timeUnits = "days", maximum = 4320,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # --- Long-term therapy ---------------------------------------------------
    helpScenario(
      "amiodarone-pollak-regimen",
      "Amiodarone: Pollak's stepped loading regimen",
      "Long-term therapy",
      "Loading a drug with a huge peripheral volume: a year of amiodarone held inside its window.",
      age = 60, weight = 70, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("amiodarone",      0, 1600, "mg/day PO"),
        c("amiodarone",   2880, 1200, "mg/day PO"),
        c("amiodarone",  10080, 1000, "mg/day PO"),
        c("amiodarone",  20160,  800, "mg/day PO"),
        c("amiodarone",  30240,  600, "mg/day PO"),
        c("amiodarone",  40320,  400, "mg/day PO"),
        c("amiodarone", 129600,  343, "mg/day PO")
      ),
      timeUnits = "days", maximum = 525600
    ),
    helpScenario(
      "amiodarone-label-loading",
      "Amiodarone: the label's high-dose loading regimen",
      "Long-term therapy",
      "A loading dose that is right in the first week overshoots by the third, and a maintenance dose above clearance x target never settles inside the window.",
      age = 60, weight = 70, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("amiodarone",     0, 1600, "mg/day PO"),
        c("amiodarone", 30240,  800, "mg/day PO"),
        c("amiodarone", 73440,  600, "mg/day PO")
      ),
      timeUnits = "days", maximum = 525600
    ),
    helpScenario(
      "amiodarone-washout",
      "Amiodarone: stopping after six months",
      "Long-term therapy",
      "A fast early fall and then months of washout: the context-sensitive decrement of amiodarone.",
      age = 60, weight = 70, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("amiodarone",      0, 1600, "mg/day PO"),
        c("amiodarone",   2880, 1200, "mg/day PO"),
        c("amiodarone",  10080, 1000, "mg/day PO"),
        c("amiodarone",  20160,  800, "mg/day PO"),
        c("amiodarone",  30240,  600, "mg/day PO"),
        c("amiodarone",  40320,  400, "mg/day PO"),
        c("amiodarone", 129600,  343, "mg/day PO"),
        c("amiodarone", 262080,    0, "mg/day PO")
      ),
      timeUnits = "days", maximum = 525600,
      showThreshold = TRUE
    ),
    helpScenario(
      "phenytoin-saturable-metabolism",
      "Phenytoin: three equal dose steps, three unequal steady states",
      "Long-term therapy",
      "Saturable elimination: 200, then 300, then 400 mg of phenytoin a day, where each equal increment raises the steady state further than the one before.",
      doses = helpDoses(
        c("phenytoin",     0, 200, "mg PO ER qd"),
        c("phenytoin", 40320, 300, "mg PO ER qd"),
        c("phenytoin", 80640, 400, "mg PO ER qd")
      ),
      # Phenytoin has no effect site (the plasma line carries the curve), and
      # each dose rate needs weeks to settle: four weeks per step, in days.
      timeUnits = "days", maximum = 91 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Cenobamate split morning/evening, the use the qam/qpm slots were built for:
    # the antiseizure drugs are sedating, so the morning dose is kept small and
    # the larger dose given at night.  50 mg qam and 200 mg qpm are two
    # independent daily slots entered as two rows (a plain qd/bid would replace
    # them both).  Cenobamate is plasma only (the plasma line carries the curve)
    # and its ~60 h half-life takes two weeks to reach steady state.
    # (Claude Code, 2026-10-28, at the request of Steven L. Shafer.)
    helpScenario(
      "cenobamate-split-dosing",
      "Cenobamate: a smaller morning dose and a larger evening dose",
      "Long-term therapy",
      "A split cenobamate regimen entered with the qam and qpm slots: 50 mg every morning and 200 mg every evening, the morning dose kept small because these drugs are sedating and can affect memory while awake. The two slots are independent, so they are two rows; a plain qd/bid would have replaced them both. The long half-life means the daily rhythm rides on a level that climbs for about two weeks.",
      doses = helpDoses(
        c("cenobamate",   0,  50, "mg PO qam"),
        c("cenobamate", 720, 200, "mg PO qpm")
      ),
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Warfarin's INR drawn by the library's Xue model and the Hamberg genotype
    # model together, on a CYP2C9- and VKORC1-sensitive elderly patient, to show
    # why a fixed 5 mg/day start overshoots and how the genotype fields move the
    # Hamberg line.  A research and teaching comparison, not dosing guidance.
    # (Claude Code, 2026-10-17, at the request of Steven L. Shafer.)
    helpScenario(
      "warfarin-hamberg-genotype",
      "Warfarin: how CYP2C9, VKORC1 and age shape the INR",
      "Long-term therapy",
      "A fixed 5 mg/day warfarin start in a 75-year-old who is a slow metaboliser (CYP2C9 *2/*3) and warfarin-sensitive (VKORC1 AA): the library (Xue) and Hamberg (2007) INR lines climb together over eight weeks, and changing the CYP2C9 and VKORC1 fields moves the Hamberg line.",
      age = 75, weight = 75, height = 172, sex = SEX_MALE,
      cyp2c9 = "*2/*3", vkorc1 = "AA",
      doses = helpDoses(
        c("warfarin", 0, 5, "mg PO qd")
      ),
      # The INR is the plotted curve (no effect site); it builds over weeks.
      timeUnits = "days", maximum = 56 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank",
      hamberg = TRUE
    ),
    # The Bayesian update (R/bayesian.R) on warfarin's INR: the genotype is not
    # known, so the model takes the most sensitive VKORC1 (AA, the app's
    # default by Shafer's rule) and predicts an INR heading for 4 on 5 mg/day;
    # the four morning INRs measured run lower, and the update moves the
    # clearance up (x1.45) and the volume (x1.3), bringing the curve down to
    # settle near 2.5 (2.44-2.59 over the last week).  The model's own curve stays beside it as "warfarin
    # (population)".  The step of the help's five-minute tour that shows the
    # Bayesian Updating panel is made from this scenario
    # (data-raw/help-screenshots.js).  A teaching example, not dosing
    # guidance.  (Claude Code, 2026-11-14, at the request of Steven L. Shafer.)
    helpScenario(
      "warfarin-bayesian-inr",
      "Warfarin: updating the model from measured INRs",
      "Long-term therapy",
      "Warfarin 5 mg/day in a man whose genotype is not known, so the model assumes the most sensitive VKORC1 and predicts an INR heading for 4. The INRs measured on days 3, 5, 7 and 10 run lower; the Bayesian update raises the model's clearance to fit them, and the updated INR settles inside the 2-3 target while the model's own prediction stays beside it.",
      age = 62, weight = 82, height = 176, sex = SEX_MALE,
      cyp2c9 = "*1/*1", vkorc1 = "AA",
      doses = helpDoses(
        c("warfarin", 0, 5, "mg PO qd")
      ),
      # Morning INRs, drawn at the time of that day's dose, before it
      measurements = helpMeasurements(
        c("warfarin", 3 * MINS_PER_DAY, 1.3),
        c("warfarin", 5 * MINS_PER_DAY, 1.6),
        c("warfarin", 7 * MINS_PER_DAY, 1.9),
        c("warfarin", 10 * MINS_PER_DAY, 2.2)
      ),
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Amiodarone loaded on a regimen inside the label's ranges (1200 mg/day for
    # two weeks, 800 for two, 600 for four, then 400), with a level at four
    # weeks of 2.8 mg/L, chosen to lie above the therapeutic range (1 to 2.5
    # mg/L; the model's typical patient would be at 1.81).  The update reads it
    # as a clearance and volumes below the model's, and Suggest a schedule,
    # from the day of the level, holds the drug while the concentration falls,
    # then gives the dose that holds it near 1.5 mg/L.  The schedule itself is
    # the user's to suggest, from the page's entries.
    # (Claude Code, 2026-12-13, at the request of Steven L. Shafer.)
    helpScenario(
      "amiodarone-level-taper",
      "Amiodarone: a high level during loading",
      "Therapeutic drug monitoring",
      "A 60-year-old man is loaded with amiodarone: 1200 mg/day for two weeks, then 800. His level at four weeks is 2.8 mg/L, above the range of 1 to 2.5 mg/L, where the model expects 1.8. The update reads it as a slower clearance and smaller volumes than the model's. Suggest a schedule holds the drug for two weeks while the concentration falls, then gives 300 mg/day, which holds it near 1.5 mg/L.",
      age = 60, weight = 70, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("amiodarone",                  0, 1200, "mg/day PO"),
        c("amiodarone", 14 * MINS_PER_DAY,  800, "mg/day PO"),
        c("amiodarone", 28 * MINS_PER_DAY,  600, "mg/day PO"),
        c("amiodarone", 56 * MINS_PER_DAY,  400, "mg/day PO")
      ),
      measurements = helpMeasurements(
        c("amiodarone", 28 * MINS_PER_DAY, 2.8)
      ),
      timeUnits = "days", maximum = 182 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # High-dose methotrexate dosed to its course's area under the curve, as St.
    # Jude's Total XII individualized it (Evans 1998, N Engl J Med 338:499-505,
    # read on the PDF Shafer supplied 2026-12-12): 1500 mg/m2 as a 24-hour
    # infusion, levels at 1 and 6 hours, a Bayesian estimate of clearance, and
    # the rate changed at 8 hours to reach 800 uM x hour (the range 580-950).
    # The child clears methotrexate 1.4 times as fast as the model's typical
    # child (122 against 87 mL/min/m2; Evans's cohort averaged 103, CV 26%),
    # and the levels are that child's at 1 and 6 hours, rounded to two
    # figures in uM (8.0 and 18) and given in mcg/mL (x 0.45444).  The
    # schedule itself is the user's to suggest, from the page's entries.
    # (Claude Code, 2026-12-12, at the request of Steven L. Shafer.)
    helpScenario(
      "methotrexate-individualized-course",
      "High-dose methotrexate: dosing a course to its area under the curve",
      "Therapeutic drug monitoring",
      "A 5-year-old boy with B-lineage ALL starts high-dose methotrexate, 1500 mg/m\u00B2 over 24 hours. His levels at 1 and 6 hours run below the model's, so he clears the drug fast and the standard dose would leave his exposure below the range St. Jude's Total XII targeted. Suggest a schedule raises the infusion at 8 hours so that the course's area under the curve reaches 800 \u00B5M\u00B7hour, as Evans 1998 did.",
      age = 5, weight = 18, height = 110, sex = SEX_MALE,
      # No stop row at 24 hours: in hours the plot ends there, and a dose at
      # the plot's end is refused (helpScenarioCheck()).  The page has the
      # user tick A course, whose Apply writes the stop.
      doses = helpDoses(
        c("methotrexate", 0, 62.5, "mg/m2/hr")
      ),
      measurements = helpMeasurements(
        c("methotrexate", 1 * MINS_PER_HOUR, 3.64),
        c("methotrexate", 6 * MINS_PER_HOUR, 8.18)
      ),
      timeUnits = "hours", maximum = 24 * MINS_PER_HOUR,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Vancomycin dosed empirically at 1000 mg q12h in a man whose two day-2
    # levels show he clears it slower than the model's typical patient, so his
    # area under the curve over 24 hours is above the 400-600 mg*h/L band (the
    # 2020 ASHP/IDSA/PIDS/SIDP consensus, at a minimum inhibitory concentration
    # of 1).  Suggest a schedule, with the target read as the AUC over 24
    # hours, lowers the dose to 750 mg q12h.  The schedule itself is the user's
    # to suggest, from the page's entries.  The first scenario of the AUC24
    # metric (Claude Code, 2026-12-24, at the request of Steven L. Shafer).
    helpScenario(
      "vancomycin-auc-guided",
      "Vancomycin: dosing to the area under the curve",
      "Therapeutic drug monitoring",
      "A 62-year-old man is started on vancomycin 1000 mg q12h for a serious infection. Two levels drawn on the second day, 30.5 and 18.3 mg/L, show he clears it more slowly than the model's typical patient, so his area under the curve over 24 hours is about 680 mg\u00B7h/L, above the 400 to 600 target. Suggest a schedule, with the target read as the AUC over 24 hours, lowers the dose to 750 mg q12h, which holds the AUC near 500.",
      age = 62, weight = 80, height = 178, sex = SEX_MALE,
      doses = helpDoses(
        c("vancomycin", 0, 1000, "mg bid")
      ),
      # A 2-hour and an 11.5-hour level after the fourth dose, as AUC-guided
      # monitoring draws them (day 2, near steady state)
      measurements = helpMeasurements(
        c("vancomycin", 50 * MINS_PER_HOUR, 30.5),
        c("vancomycin", 59.5 * MINS_PER_HOUR, 18.3)
      ),
      timeUnits = "days", maximum = 7 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Extended-interval ("once-daily") gentamicin, to show the peak that only a
    # finite infusion can target (R/finite-infusion.R, [decision 9]): the
    # aminoglycoside is given as a 30-minute infusion, its peak is drawn after
    # the infusion, and a schedule that targets the peak needs the real
    # infusion rather than a bolus.  A septic patient's enlarged volume of
    # distribution lowers the peak, so the dose must rise.
    # (Claude Code, 2026-12-24, at the request of Steven L. Shafer.)
    helpScenario(
      "gentamicin-peak-guided",
      "Gentamicin: dosing to the peak after the infusion",
      "Therapeutic drug monitoring",
      "A 60-year-old man with sepsis is started on gentamicin 400 mg (about 5 mg/kg) as a 30-minute infusion once a day. A peak drawn 30 minutes after the first infusion is only 12 mg/L -- sepsis has enlarged his volume of distribution -- and the trough is 0.6 mg/L. The fit finds a volume about a third above the model's typical patient. Suggest a schedule, with the target read as the concentration one hour after each dose (the peak, drawn after the 30-minute infusion), raises the dose to 450 mg once a day to bring the peak to about 16 mg/L (a peak-to-MIC ratio of 8 at an MIC of 2), the long interval keeping the trough low.",
      age = 60, weight = 80, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("gentamicin", 0, 400, "mg over 30 min qd")
      ),
      # A peak 30 min after the 30-min infusion (1 h after the dose) and a
      # trough before the next dose, as extended-interval monitoring draws them
      measurements = helpMeasurements(
        c("gentamicin", 60, 12.0),
        c("gentamicin", 23.5 * MINS_PER_HOUR, 0.6)
      ),
      timeUnits = "days", maximum = 3 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Tacrolimus after a kidney transplant, dosed to a whole-blood trough: the
    # textbook trough-guided drug, with large between-patient variability
    # (CYP3A5 genotype, interactions), so the starting dose rarely hits the
    # 4-11 ng/mL band and a single trough individualises it.  A slow clearer
    # comes back above the band and the dose is lowered.
    # (Claude Code, 2026-12-24, at the request of Steven L. Shafer.)
    helpScenario(
      "tacrolimus-trough-guided",
      "Tacrolimus: dosing to the trough after a transplant",
      "Therapeutic drug monitoring",
      "A 50-year-old man, five days after a kidney transplant, is on tacrolimus 3 mg twice a day (`mg PO bid`). His trough, drawn twelve hours after the evening dose on the morning of day 5, is 13.7 ng/mL, above the 4 to 11 ng/mL target band: he clears tacrolimus slowly, as a patient on an interacting drug, or at the low-clearance end of the spread, does. The fit reads that one trough as a clearance about 0.69 times the model's typical patient. Suggest a schedule, with the target read as the trough before each dose, lowers the dose to 2 mg twice a day, holding the trough in the band.",
      age = 50, weight = 70, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("tacrolimus", 0, 3, "mg PO bid")
      ),
      # One whole-blood trough, drawn 12 h after the last dose on day 5, as
      # tacrolimus is monitored (a single C0, not a peak-and-trough pair)
      measurements = helpMeasurements(
        c("tacrolimus", 119.5 * MINS_PER_HOUR, 13.7)
      ),
      timeUnits = "days", maximum = 14 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Cyclosporine after a kidney transplant, dosed to a whole-blood trough: a
    # slow clearer (a CYP3A inhibitor, or the low-clearance end) comes back
    # above the 100-200 ng/mL band and the dose is lowered.  The companion to
    # the tacrolimus trough scenario -- the same direction, on a linear
    # three-compartment drug, with cyclosporine's own assay caveat.
    # (Claude Code, 2026-12-25, at the request of Steven L. Shafer.)
    helpScenario(
      "cyclosporine-trough-guided",
      "Cyclosporine: dosing to the trough after a transplant",
      "Therapeutic drug monitoring",
      "A 50-year-old man, five days after a kidney transplant, is on cyclosporine 250 mg twice a day (`mg PO bid`). His whole-blood trough, drawn twelve hours after the evening dose on the morning of day 5, is 260 ng/mL, above the 100 to 200 ng/mL target band: he clears cyclosporine slowly, as a patient on an interacting CYP3A inhibitor (an azole, diltiazem, a macrolide), or at the low-clearance end of the spread, does. The fit reads that one trough as a clearance about 0.73 times the model's typical patient. Suggest a schedule, with the target read as the trough before each dose, lowers the dose to 150 mg twice a day, holding the trough in the band.",
      age = 50, weight = 70, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("cyclosporine", 0, 250, "mg PO bid")
      ),
      # One whole-blood trough, drawn 12 h after the last dose on day 5, as
      # cyclosporine is monitored (a single C0)
      measurements = helpMeasurements(
        c("cyclosporine", 119.5 * MINS_PER_HOUR, 260)
      ),
      timeUnits = "days", maximum = 14 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Sirolimus after a kidney transplant, dosed to a whole-blood trough: the
    # long-half-life, once-daily member of the trough-guided set.  A slow
    # clearer converted to sirolimus with cyclosporine withdrawn comes back
    # above the 12-20 ng/mL post-withdrawal maintenance band, and -- because
    # sirolimus accumulates slowly over its ~60 h half-life -- a day-7 trough
    # only a little above the band is still climbing toward a clear overshoot,
    # so the dose is lowered.
    # (Claude Code, 2026-12-25, at the request of Steven L. Shafer.)
    helpScenario(
      "sirolimus-trough-guided",
      "Sirolimus: dosing to the trough after a transplant",
      "Therapeutic drug monitoring",
      "A 50-year-old man, converted to sirolimus after a kidney transplant with his cyclosporine withdrawn, takes sirolimus 10 mg once a day (`mg PO qd`) with mycophenolate; without cyclosporine to inhibit its clearance he needs more than the familiar 2 mg. A week after the switch his whole-blood trough is 22 ng/mL, above the 12 to 20 ng/mL cyclosporine-withdrawal maintenance band -- and sirolimus's long half-life means it is still accumulating toward about 25 ng/mL at steady state. The fit reads that one trough as a clearance about 0.83 times the model's typical patient. Suggest a schedule, with the target read as the trough before each dose, lowers the dose to 6 mg once a day, holding the steady-state trough in the band.",
      age = 50, weight = 70, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("sirolimus", 0, 10, "mg PO qd")
      ),
      # One whole-blood trough, drawn ~24 h after the previous dose on day 7,
      # as sirolimus is monitored (a single C0)
      measurements = helpMeasurements(
        c("sirolimus", 7 * MINS_PER_DAY - 1, 22)
      ),
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Everolimus after a kidney transplant, dosed to a whole-blood trough: the
    # twice-daily member of the trough-guided set, and the mirror of the
    # sirolimus case.  The patient is on reduced-exposure cyclosporine (the
    # Zortress 3-8 ng/mL band's own population), and cyclosporine inhibits
    # everolimus's clearance -- so the oncology (no-CNI) library model fits at
    # about 0.6x, the measured trough comes back above the band, and the dose
    # is lowered.
    # (Claude Code, 2026-12-25, at the request of Steven L. Shafer.)
    helpScenario(
      "everolimus-trough-guided",
      "Everolimus: dosing to the trough after a transplant",
      "Therapeutic drug monitoring",
      "A 50-year-old man, a kidney-transplant recipient on reduced-exposure cyclosporine, takes everolimus 1 mg twice a day (`mg PO bid`). Cyclosporine inhibits everolimus's clearance and raises its exposure about 1.7-fold, so a transplant patient clears it about 0.6 times the library's oncology (no-cyclosporine) model; this is the mirror of the sirolimus case, where cyclosporine had been withdrawn. A week after the dose was set his whole-blood trough is 9.5 ng/mL, above the 3 to 8 ng/mL band the Zortress label gives for a patient on reduced-exposure cyclosporine. The fit reads that one trough as a clearance about 0.57 times the model's -- close to the 0.6 the label implies for cyclosporine. Suggest a schedule, with the target read as the trough before each dose, lowers the dose to 0.75 mg twice a day, holding the trough in the band.",
      age = 50, weight = 70, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("everolimus", 0, 1, "mg PO bid")
      ),
      # One whole-blood trough, drawn ~12 h after the previous dose on day 7,
      # as everolimus is monitored (a single C0)
      measurements = helpMeasurements(
        c("everolimus", 7 * MINS_PER_DAY - 1, 9.5)
      ),
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # The area-under-the-curve member of the transplant-immunosuppressant set.
    # Mycophenolic acid is monitored by its exposure over a dosing interval
    # (AUC0-12 30-60 mg.h/L with cyclosporine), not by a trough, so the band is
    # none_established and the AUC target is set in the dialog (the auc24 metric
    # = 2x AUC0-12).  On cyclosporine the standard 1 g bid often leaves exposure
    # at the low end of the target; a single plasma level shows a fast-ish
    # clearer at the band's bottom and the dose is raised toward the mid-target.
    # A single MPA level is a weak AUC predictor -- MPA is sampled by
    # limited-sampling AUC in practice -- so the estimate stays near the
    # population, and the page says so.  Realistic transplant covariates
    # (creatinine 1.3, albumin 4.0) keep the raised dose within the range used.
    # (Claude Code, 2026-12-25, at the request of Steven L. Shafer.)
    helpScenario(
      "mycophenolate-auc-guided",
      "Mycophenolate: dosing to the area under the curve after a transplant",
      "Therapeutic drug monitoring",
      "A 50-year-old man, a kidney-transplant recipient on cyclosporine, takes mycophenolate mofetil 1000 mg twice a day (`mg PO mofetil bid`). Mycophenolic acid is dosed to its area under the curve over a dosing interval, not to a trough: the target with cyclosporine is an AUC0-12 of 30 to 60 mg.h/L, which over 24 hours (two doses) is 60 to 120. Cyclosporine blocks the biliary return of MPA's glucuronide and lowers its exposure, so the standard 1 g twice a day often under-doses. A single plasma MPA level drawn 2 h after a dose is 3.6 mg/L; the fit reads it as a clearance about 1.08 times the model's, a fast-ish clearer whose area under the curve over 24 hours on the standard dose is about 61 mg.h/L, at the low end of the 60 to 120 band and below the target of 90. Suggest a schedule, with the target read as the area under the curve over 24 hours (90, band 60 to 120 mg.h/L), raises the dose to 1500 mg twice a day, which brings the area to about 92, near the target. A single level is a weak predictor of an AUC, so the estimate stays near the population; a limited-sampling profile is better.",
      age = 50, weight = 70, height = 175, sex = SEX_MALE,
      creatinine = 1.3, albumin = 4.0,
      doses = helpDoses(
        c("mycophenolate", 0, 1000, "mg PO mofetil bid")
      ),
      # One plasma MPA level, 2 h after the morning dose on day 7: a single
      # pragmatic sample, where MPA is normally sampled at several points
      measurements = helpMeasurements(
        c("mycophenolate", 7 * MINS_PER_DAY + 2 * MINS_PER_HOUR, 3.6)
      ),
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Voriconazole after a stem-cell transplant, dosed to a plasma trough -- a
    # Bayesian trough-fit teaching case WITHOUT Suggest a schedule, the one
    # transplant-antifungal with a drawn trough target (2-6 mg/L).  A CYP2C19
    # intermediate metaboliser on omeprazole runs higher than his genotype
    # predicts, into the band, and the one measured trough overturns the
    # model's underexposure prediction.  No schedule: voriconazole's
    # elimination is saturable (Michaelis-Menten), so superposition fails and
    # the schedule tool is not offered; the clinician titrates by repeat
    # troughs.  Population d7 trough 1.18 mg/L, fit clearance 0.56x, individual
    # d7 trough 2.34 (test-bayesian.R pins these, so a model or update change
    # that moves them fails before the page is wrong).
    # (Claude Code, 2026-12-25, at the request of Steven L. Shafer.)
    helpScenario(
      "voriconazole-trough-bayesian",
      "Voriconazole: updating the model from a measured trough",
      "Therapeutic drug monitoring",
      "A 55-year-old man, after an allogeneic stem-cell transplant and on omeprazole, is treated for invasive aspergillosis with voriconazole 200 mg twice a day (`mg PO bid`). He is a CYP2C19 intermediate metaboliser, so the model predicts a steady-state trough near 1.2 mg/L, below the 2 to 6 mg/L target. But his trough, drawn twelve hours after the evening dose on the morning of day 7, is 3.0 mg/L: omeprazole, a CYP2C19 inhibitor the model does not carry, has slowed his clearance, and the measured trough overturns the model's underexposure prediction. The fit reads that one trough as a clearance about 0.56 times the model's, and the individualized trough settles near 2.3 mg/L, inside the band -- between the population's 1.2 and the measured 3.0, a single level holding the estimate partway. Voriconazole's elimination is saturable, so Suggest a schedule is not offered: a dose change moves the trough more than in proportion, and the clinician titrates by repeat troughs.",
      age = 55, weight = 70, height = 170, sex = SEX_MALE,
      cyp2c19 = CYP2C19_INTERMEDIATE,
      doses = helpDoses(
        c("voriconazole", 0, 200, "mg PO bid")
      ),
      # One plasma trough, drawn 12 h after the day-6 evening dose on the
      # morning of day 7, as voriconazole is monitored (a single pre-dose C0)
      measurements = helpMeasurements(
        c("voriconazole", 7 * MINS_PER_DAY, 3.0)
      ),
      timeUnits = "days", maximum = 14 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Posaconazole after an allogeneic stem-cell transplant, dosed to the
    # prophylaxis trough FLOOR -- the schedule member of the mould-active azole
    # pair with voriconazole.  Posaconazole's library model is the intravenous
    # label derivation (linear two compartments), so unlike voriconazole it IS
    # schedulable; but its target is a one-sided floor, not a window
    # (prophylaxis Cmin above ~0.7 mg/L, with no validated toxicity ceiling),
    # so there is no drawn band (none_established, Shafer 2026-11-26) and the
    # floor is typed into the dialog, as mycophenolate's AUC target is.  A fast
    # clearer's day-7 trough of 0.5 mg/L is below the floor; the fit reads
    # clearance 1.49x, and Suggest a schedule raises the daily dose from 300 to
    # 600 mg (given in practice as 300 mg twice daily, the injection vial being
    # 300 mg) to clear it.  The 300 mg daily dose is modelled as "mg qd" (an
    # instantaneous daily input), trough-identical to the real 90-minute
    # infusion over posaconazole's 27 h half-life.  Population d7 trough
    # 1.10 mg/L, fit clearance 1.49x, the schedule 600 mg/day
    # (test-tdm-schedule-scenarios.R pins these, so a model or update change
    # that moves them fails before the page is wrong).
    # (Claude Code, 2026-12-25, at the request of Steven L. Shafer.)
    helpScenario(
      "posaconazole-trough-guided",
      "Posaconazole: dosing to the prophylaxis trough floor",
      "Therapeutic drug monitoring",
      "A 50-year-old, 70 kg man, after an allogeneic stem-cell transplant and on immunosuppression for graft-versus-host disease, is given posaconazole 300 mg intravenously once a day to prevent invasive fungal disease. Posaconazole is dosed to a trough FLOOR rather than a window: the prophylaxis target is a trough above about 0.7 mg/L, and there is no validated upper limit, so there is no drawn band and the floor is typed into the schedule dialog. His trough, drawn before the dose on the morning of day 7, is 0.5 mg/L -- below the floor. He clears posaconazole faster than the typical patient, who sits near 1.1 mg/L on the same dose; the fit reads that one trough as a clearance about 1.49 times the model's. Suggest a schedule, with the target read as the trough before each dose (typed in, 1.0 mg/L in a band of 0.7 to 3.75), raises the daily dose to 600 mg -- given in practice as 300 mg twice a day, since the injection vial is 300 mg -- which holds the trough near 1.1 mg/L, clear of the floor. The intravenous dose is modelled as a once-daily input; over posaconazole's 27-hour half-life that is indistinguishable at the trough from the 90-minute infusion it is really given as.",
      age = 50, weight = 70, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("posaconazole", 0, 300, "mg qd")
      ),
      # One plasma trough, drawn before the dose on the morning of day 7, as
      # posaconazole is monitored for prophylaxis (a single pre-dose Cmin)
      measurements = helpMeasurements(
        c("posaconazole", 7 * MINS_PER_DAY - 1, 0.5)
      ),
      timeUnits = "days", maximum = 14 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Warfarin in the dangerous direction, the companion of
    # warfarin-bayesian-inr: the INR is inside the target on day 10 and is
    # still rising.  The INRs are the ones Xue 2017's own model gives a patient
    # taking amiodarone (S-warfarin clearance x0.760, R-warfarin x0.872, the
    # source's covariate, which the Patient Profile has no field for), rounded
    # to one decimal: that model settles at an INR of 3.7 on 5 mg a day, the
    # model without amiodarone at 2.4, and the update, from five INRs, at 3.2
    # (clearance x0.79).  Suggest a schedule is not offered for an INR
    # (tdmScheduleDrugProblem()), so the page has the user try 4 mg a day by
    # hand.  test-bayesian.R pins every number the page quotes.
    # (Claude Code, 2027-01-01, at the request of Steven L. Shafer.)
    helpScenario(
      "warfarin-rising-inr",
      "Warfarin: an INR in range that is still rising",
      "Therapeutic drug monitoring",
      "A 68-year-old man with atrial fibrillation is started on warfarin 5 mg a day and on amiodarone, which slows warfarin's clearance and which the model does not know about. His INRs on days 3, 5, 7, 10 and 14 are 1.3, 1.8, 2.2, 2.7 and 3.2: inside the 2 to 3 target on day 10 and past it on day 14. The Bayesian update reads them as a clearance about 0.79 times the model's and shows the INR settling near 3.2, where the model alone settles at 2.4. Suggest a schedule is not offered for warfarin, so a lower dose is tried by hand: 4 mg a day from day 14 brings the fitted INR back to about 2.5.",
      age = 68, weight = 80, height = 175, sex = SEX_MALE,
      cyp2c9 = "*1/*1", vkorc1 = "GA",
      doses = helpDoses(
        c("warfarin", 0, 5, "mg PO qd")
      ),
      # Morning INRs, drawn at the time of that day's dose, before it
      measurements = helpMeasurements(
        c("warfarin", 3 * MINS_PER_DAY, 1.3),
        c("warfarin", 5 * MINS_PER_DAY, 1.8),
        c("warfarin", 7 * MINS_PER_DAY, 2.2),
        c("warfarin", 10 * MINS_PER_DAY, 2.7),
        c("warfarin", 14 * MINS_PER_DAY, 3.2)
      ),
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Phenytoin, the drug whose level is not in proportion to its dose: one
    # level below the range on 300 mg a day, read by the update as a larger
    # Vmax (the update's clearance factor multiplies Vmax and leaves Km), and
    # then the dose step tried by hand, since Suggest a schedule is not
    # offered for saturable elimination.  Raising 300 to 400 mg nearly doubles
    # the fitted level, over about four weeks, and the same step would take
    # the model's typical patient above the range; 500 mg takes this patient
    # past 30 mg/L.  test-bayesian.R pins every number the page quotes.
    # (Claude Code, 2027-01-01, at the request of Steven L. Shafer.)
    helpScenario(
      "phenytoin-level-guided",
      "Phenytoin: a low level, and a dose step that is not in proportion",
      "Therapeutic drug monitoring",
      "A 40-year-old, 70 kg man still has seizures on phenytoin 300 mg a day (extended capsules, `mg PO ER qd`). His level in the third week, twelve hours after a dose, is 8 mg/L: below the 10 to 20 mg/L range, and below the 10.7 mg/L the model predicts. The Bayesian update reads it as a maximum rate of metabolism (Vmax, which the panel calls clearance) about 1.15 times the model's. Phenytoin's elimination saturates, so Suggest a schedule is not offered and the next dose is tried by hand: raising 300 to 400 mg, a third more drug, takes the fitted level from 8.3 to 15.2 mg/L, nearly double, over about four weeks, and 500 mg would take it past 30.",
      age = 40, weight = 70, height = 170, sex = SEX_MALE,
      doses = helpDoses(
        c("phenytoin", 0, 300, "mg PO ER qd")
      ),
      # One level on the morning of day 21, twelve hours after the evening
      # dose, inside the range's sampling time (8 to 12 hours after a dose)
      measurements = helpMeasurements(
        c("phenytoin", 20.5 * MINS_PER_DAY, 8)
      ),
      timeUnits = "days", maximum = 91 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Cenobamate titrated by its label (12.5, 25, 50, 100, 150 and 200 mg a
    # day, two weeks each) in a patient with mild hepatic impairment, which
    # the model does not carry and in which exposure is 1.9 times normal (the
    # EMA assessment report, on the drug's help page).  A trough four weeks
    # into 200 mg a day is 27 mg/L, above the 10 to 25 mg/L range (Hart 2026),
    # where the model's typical patient is at 12.8.  The fit reads it as a
    # clearance 0.61 times the model's, and Suggest a schedule, asked for one
    # dose from the next day, lowers it to 150 mg a day.  Left at its own
    # Maintenance from, the tool cuts the dose to 75 mg a day for two weeks
    # first, which is arithmetic no clinician would follow with an antiseizure
    # drug: the page says so, and it is why the page asks for one dose from
    # the start.
    # test-tdm-schedule-scenarios.R pins every number the page quotes.
    # (Claude Code, 2027-01-01, at the request of Steven L. Shafer.)
    helpScenario(
      "cenobamate-trough-guided",
      "Cenobamate: a trough above the range at the end of titration",
      "Therapeutic drug monitoring",
      "A 45-year-old man with focal seizures and mild liver disease is titrated to cenobamate 200 mg a day over ten weeks, as the label directs. Four weeks later he is drowsy and dizzy, and his trough is 27 mg/L, above the 10 to 25 mg/L range; the model's typical patient would be at 12.8. The fit reads that one trough as a clearance about 0.61 times the model's. Suggest a schedule, asked for one dose from the next day, lowers the dose to 150 mg a day, which settles the trough near 16.5 mg/L.",
      age = 45, weight = 75, height = 175, sex = SEX_MALE,
      doses = helpDoses(
        c("cenobamate", 0, 12.5, "mg PO qd"),
        c("cenobamate", 14 * MINS_PER_DAY, 25, "mg PO qd"),
        c("cenobamate", 28 * MINS_PER_DAY, 50, "mg PO qd"),
        c("cenobamate", 42 * MINS_PER_DAY, 100, "mg PO qd"),
        c("cenobamate", 56 * MINS_PER_DAY, 150, "mg PO qd"),
        c("cenobamate", 70 * MINS_PER_DAY, 200, "mg PO qd")
      ),
      # One trough on the morning of day 98, at the time of that day's dose
      # and before it: 24 hours after the dose before, the range's sampling
      # time, and four weeks into 200 mg a day
      measurements = helpMeasurements(
        c("cenobamate", 98 * MINS_PER_DAY, 27)
      ),
      timeUnits = "days", maximum = 182 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Mannitol's measured level is its osmolar gap (R/osmolarGap.R): a patient
    # whose kidneys clear it at about half the model's rate, seen in two days
    # of trough gaps.  The gaps were generated from the model at 0.45 of its
    # clearance with a patient's own gap of 12 mOsm/kg and an error of 4, and
    # rounded; the first is from before any mannitol.
    # (Claude Code, 2026-12-26, at the request of Steven L. Shafer.)
    helpScenario(
      "mannitol-osmolar-gap",
      "Mannitol: accumulation seen in the osmolar gap",
      "Therapeutic drug monitoring",
      "A 45-year-old, 80 kg man with a severe head injury is given mannitol 1 g/kg over 30 minutes every 6 hours for raised intracranial pressure, eight doses. His osmolar gap, the measured osmolality less (2 x sodium + glucose/18 + BUN/2.8), is 17 mOsm/kg before the first dose and is then drawn before each dose: 20, 30, 35, 38, 37, 45, 40 and, six hours after the eighth dose, 49. The model expects the trough gap to level off near 23. The fit reads the gaps as a clearance about 0.41 times the model's, with the patient's own gap without mannitol near 16: mannitol is accumulating, and the model's line shows what would have been expected. A level of mannitol is entered as its gap, not as the osmolality its own panel plots, most of whose rise during osmotherapy is sodium.",
      age = 45, weight = 80, height = 178, sex = SEX_MALE,
      # Eight doses as two rows: the schedule, and the 0 in its own unit that
      # stops it at 48 hours (sixteen rows of g/kg/hr until the unit existed,
      # 2026-12-26, and over 20 minutes then).
      doses = helpDoses(
        c("mannitol", 0, 1, "g/kg over 30 min qid"),
        c("mannitol", 48 * MINS_PER_HOUR, 0, "g/kg over 30 min qid")
      ),
      measurements = helpMeasurements(
        c("mannitol", 0, 17),
        c("mannitol", 355, 20),
        c("mannitol", 715, 30),
        c("mannitol", 1075, 35),
        c("mannitol", 1435, 38),
        c("mannitol", 1795, 37),
        c("mannitol", 2155, 45),
        c("mannitol", 2515, 40),
        c("mannitol", 2875, 49)
      ),
      timeUnits = "days", maximum = 3 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Five more on titrating mannitol, to be read as a set with
    # mannitol-osmolar-gap above (Steven L. Shafer, 2026-12-27: "Please create
    # several teaching scenarios for the use of stanpumpR in titrating
    # mannitol. I want to share these with Mike Todd and ask for his feedback
    # on what we've built").  One thing each: the dose and how fast it is
    # given; which weight a dose per kilogram means; a reduced renal function
    # known beforehand; the kidneys failing during the course; and a rising
    # osmolality that is not mannitol.  Their baselines are entered (290 and
    # 295 mOsm/kg) because a patient's own is, and the default 280 would put a
    # single dose below the band.  tests/testthat/test-mannitol-scenarios.R
    # holds every number their pages quote.
    # (Claude Code, 2026-12-27, at the request of Steven L. Shafer.)
    helpScenario(
      "mannitol-craniotomy-dose",
      "Mannitol at craniotomy: the dose and the osmotic gradient",
      "Perioperative",
      "A 50-year-old, 70 kg man having a craniotomy is given mannitol 1 g/kg over 30 minutes. The predicted osmolality rises 14 mOsm/kg by the end of the infusion, and half of that rise is gone 50 minutes later, as mannitol leaves the plasma for the rest of the extracellular fluid: the gradient is set by the dose and by how fast it is given, and it is brief.",
      age = 50, weight = 70, height = 170, sex = SEX_MALE, osmolality = 290,
      doses = helpDoses(
        c("mannitol", 0, 1, "g/kg over 30 min")
      ),
      timeUnits = "hours", maximum = 8 * MINS_PER_HOUR,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Two more on how fast the dose is given, after Michael M. Todd's review
    # of the set (2026-12-30): the 15 minutes of Kaneda 2010, whose senior
    # author he is and whose model this is, and a 5-minute bolus, which he
    # teaches as what not to do (a transient fall in blood pressure, as with
    # any hyperosmolar solution given fast).  The same patient and dose as
    # mannitol-craniotomy-dose, so the three plots differ only in the length
    # of the infusion.  In minutes over two hours, where the difference is.
    # (Claude Code, 2026-12-30, at the request of Steven L. Shafer.)
    helpScenario(
      "mannitol-fifteen-minutes",
      "Mannitol over 15 minutes: the same dose, given faster",
      "Perioperative",
      "A 50-year-old, 70 kg man having a craniotomy is given mannitol 1 g/kg over 15 minutes, as the patients of the study behind the model were. The predicted osmolality rises 17 mOsm/kg by the end of the infusion, where the same dose over 30 minutes raises it 14, and an hour after the start the two are within 1 mOsm/kg of each other: how fast a dose is given sets the height of its peak, and little else.",
      age = 50, weight = 70, height = 170, sex = SEX_MALE, osmolality = 290,
      doses = helpDoses(
        c("mannitol", 0, 1, "g/kg over 15 min")
      ),
      maximum = 120,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    helpScenario(
      "mannitol-bolus",
      "Mannitol as a bolus: what giving it fast does",
      "Perioperative",
      "A 50-year-old, 70 kg man is given mannitol 1 g/kg over 5 minutes, a bolus. The predicted osmolality rises 26 mOsm/kg in those five minutes, to 316 mOsm/kg, and half of that rise is gone within ten minutes of the end. The same dose over 30 minutes peaks at 304, and from an hour on the two curves differ by about 1 mOsm/kg or less. A bolus buys a higher, briefer peak, and the plasma osmolality rising 5 mOsm/kg a minute is what lowers the blood pressure when any hyperosmolar solution is given fast. This scenario shows why mannitol is infused; it is not a way to give it.",
      age = 50, weight = 70, height = 170, sex = SEX_MALE, osmolality = 290,
      doses = helpDoses(
        c("mannitol", 0, 1, "g/kg over 5 min")
      ),
      maximum = 120,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    helpScenario(
      "mannitol-obesity",
      "Mannitol in obesity: a gram per kilogram of which weight?",
      "Special populations",
      "A 50-year-old, 120 kg, 165 cm woman is given mannitol 1 g/kg of her actual weight, 120 g. The predicted osmolality rises 23 mOsm/kg, where the same gram per kilogram raises a 60 kg woman's by 16: mannitol stays in the extracellular fluid, which follows lean tissue and not fat, so a dose by total weight is a relative overdose in obesity.",
      age = 50, weight = 120, height = 165, sex = SEX_FEMALE, osmolality = 290,
      doses = helpDoses(
        c("mannitol", 0, 1, "g/kg over 30 min")
      ),
      timeUnits = "hours", maximum = 8 * MINS_PER_HOUR,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    helpScenario(
      "mannitol-reduced-renal-function",
      "Mannitol with reduced renal function: the dose and the interval",
      "Special populations",
      "A 72-year-old, 60 kg woman with a serum creatinine of 2.0 mg/dL is given mannitol 0.5 g/kg every 6 hours. With her creatinine entered the model clears mannitol at 15 mL/min, and the osmolality it leaves at each trough climbs for three days to 14 mOsm/kg above her baseline, where with a normal creatinine it would level off at 4: the same regimen accumulates, and a smaller dose or a longer interval is tried before it is given.",
      age = 72, weight = 60, height = 160, sex = SEX_FEMALE, creatinine = 2.0, osmolality = 290,
      doses = helpDoses(
        c("mannitol", 0, 0.5, "g/kg over 30 min qid")
      ),
      timeUnits = "days", maximum = 3 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # A physiology event on an intravenous drug: the kidneys at a quarter of
    # normal from 24 hours, the regimen unchanged
    helpScenario(
      "mannitol-kidney-injury",
      "Mannitol when the kidneys fail during the course",
      "Special populations",
      "A 45-year-old, 80 kg man is on mannitol 1 g/kg every 6 hours, and at 24 hours his renal function falls to a quarter of normal. Nothing in the dose table changes, and the troughs that had settled 4 mOsm/kg above his baseline climb to 19 above it by 48 hours: the Physiology panel's event shows what an unchanged regimen does once mannitol is no longer cleared.",
      age = 45, weight = 80, height = 178, sex = SEX_MALE, osmolality = 290,
      doses = helpDoses(
        c("mannitol", 0, 1, "g/kg over 30 min qid")
      ),
      events = helpEvents(
        list(24 * MINS_PER_HOUR, PHYSIOLOGY_EVENT_NAME, c(renal = 0.25))
      ),
      timeUnits = "days", maximum = 3 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank", addedPlots = PLOT_ID_EVENTS
    ),
    # The mirror of mannitol-osmolar-gap: the same patient and regimen, and a
    # patient who clears mannitol as the model does.  The gaps were generated
    # from the model at 1.1 times its clearance with a patient's own gap of 8
    # mOsm/kg and an error of 4, and rounded (seed 3); the chemistry on the
    # page was then written so that each measured osmolality less its
    # calculated one is the gap.
    helpScenario(
      "mannitol-osmolality-not-mannitol",
      "Mannitol: the osmolality rises and the gap does not",
      "Therapeutic drug monitoring",
      "A 45-year-old, 80 kg man is given mannitol 1 g/kg every 6 hours for two days. His measured osmolality climbs from 295 to 322 mOsm/kg, past the conventional ceiling of 320, while his osmolar gap at the troughs stays between 10 and 15. The fit reads the gaps as a clearance about the model's own: mannitol is being cleared between doses, and the rise in osmolality is his sodium.",
      age = 45, weight = 80, height = 178, sex = SEX_MALE, osmolality = 295,
      doses = helpDoses(
        c("mannitol", 0, 1, "g/kg over 30 min qid"),
        c("mannitol", 48 * MINS_PER_HOUR, 0, "g/kg over 30 min qid")
      ),
      measurements = helpMeasurements(
        c("mannitol", 0, 4),
        c("mannitol", 715, 12),
        c("mannitol", 1435, 15),
        c("mannitol", 2155, 10),
        c("mannitol", 2875, 15)
      ),
      timeUnits = "days", maximum = 3 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # The two European vitamin-K antagonists (Verstuyft 2012) begun together, to
    # show how different their INR time courses are: fluindione accumulates
    # slowly to a sustained INR while acenocoumarol, which clears fast, swings
    # day to day.  Both are indirect-response INR models.  A research and
    # teaching comparison, not dosing guidance.
    # (Claude Code, 2026-10-18, at the request of Steven L. Shafer.)
    helpScenario(
      "vka-fluindione-acenocoumarol",
      "Fluindione and acenocoumarol: two INR time courses",
      "Long-term therapy",
      "A hypothetical side-by-side comparison of the two 2012 research models (not a treatment plan, and not a combined response): fluindione 20 mg/day and acenocoumarol 4 mg/day, each in its own INR panel, for a CYP2C9 wild-type, VKORC1-sensitive (AA) patient. The slowly cleared fluindione builds to a steady INR near its Table IV value while the fast-clearing acenocoumarol swings between doses. Change the CYP2C9 and VKORC1 fields to see a *3 carrier or a less-sensitive genotype shift both.",
      age = 60, weight = 69, height = 170, sex = SEX_MALE,
      cyp2c9 = "*1/*1", vkorc1 = "AA",
      doses = helpDoses(
        c("fluindione", 0, 20, "mg PO qd"),
        c("acenocoumarol", 0, 4, "mg PO qd")
      ),
      # The INR is the plotted curve (no effect site); it builds over weeks.
      timeUnits = "days", maximum = 28 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Dabigatran etexilate 150 mg twice daily begun on the day of hip-replacement
    # surgery, to show the Trocóniz (2007) post-operative model's defining
    # feature: the doses given on days 0 and 1 are absorbed and cleared slowly
    # (reduced gut motility after surgery), and the day-2-onward doses faster, so
    # the trough-to-peak swings grow once the later, faster absorption takes over.
    # A research and teaching model, not dosing guidance.
    # (Claude Code, 2026-10-20, at the request of Steven L. Shafer.)
    helpScenario(
      "dabigatran-hip-postop",
      "Dabigatran after hip replacement: the first days are different",
      "Perioperative",
      "Dabigatran etexilate 150 mg twice daily started on the day of total hip replacement, in a 66-year-old. The Troc\u00F3niz 2007 model absorbs and clears the day-0 and day-1 doses slowly (post-operative gut), then switches to the faster day-2-to-10 kinetics, so the peaks sharpen and the swings grow after the first day. Raise the serum creatinine to see the later clearance fall.",
      age = 66, weight = 78, height = 172, sex = SEX_MALE,
      doses = helpDoses(
        c("dabigatranHip", 0, 150, "mg PO bid")
      ),
      timeUnits = "days", maximum = 7 * MINS_PER_DAY,
      plasmaLinetype = "solid", effectsiteLinetype = "blank"
    ),
    # Seeing the compartments: runs made to be watched in the Visualizer
    # (R/viewerRun.R, tools/viewer), in its 2D and 3D views, and saved as
    # teaching videos with its Video button. Peripheral compartments is on, so
    # the plot shows the same V2 and V3 the visualizer draws. The numbers on
    # their pages were read from viewerRun() for these doses.
    # (Claude Code, 2026-11-07, at the request of Steven L. Shafer.)
    helpScenario(
      "visualizer-propofol-bolus",
      "Watching a propofol bolus redistribute",
      "Seeing the compartments",
      "Propofol 2 mg/kg as a bolus, made to be watched in the Visualizer: the bolus fills V1 alone, the effect wears off within minutes while most of the dose is still in the body, and the flow between V1 and V2 turns round at the moment their levels cross.",
      doses = helpDoses(
        c("propofol", 0, 140, "mg")
      ),
      maximum = 60, plasmaLinetype = "solid", showCompartments = TRUE
    ),
    helpScenario(
      "visualizer-fentanyl-infusion",
      "Watching a fentanyl infusion come back",
      "Seeing the compartments",
      "Fentanyl 100 mcg and 2 mcg/kg/hr for four hours, then stopped, made to be watched in the Visualizer: nearly half the drug given is in V3 when the pump stops, V3 keeps filling for several minutes, and then most of what leaves the body over the next four hours has first come back from the periphery.",
      doses = helpDoses(
        c("fentanyl", 0, 100, "mcg"),
        c("fentanyl", 0, 2, "mcg/kg/hr"),
        c("fentanyl", 240, 0, "mcg/kg/hr")
      ),
      maximum = 480, plasmaLinetype = "solid", showCompartments = TRUE
    ),
    helpScenario(
      "visualizer-propofol-tci",
      "Watching a TCI pump fill the compartments",
      "Seeing the compartments",
      "A propofol effect-site target of 3 mcg/mL for an hour, made to be watched in the Visualizer: a 10-second loading burst, the pump off while the effect site catches up, then a rate that falls by two fifths as V2 and V3 fill, and a slow V3 still filling after the target is set to zero.",
      doses = helpDoses(
        c("propofol", 0, 3, "Effect site target"),
        c("propofol", 60, 0, "Effect site target")
      ),
      maximum = 120, plasmaLinetype = "solid", showCompartments = TRUE
    ),
    # The inhaled anesthetics in the Visualizer (tools/viewer/src/gas.js and,
    # in 3D, gas3d.js): the agent's partial pressure in the circuit, the lungs, the
    # vessel-rich group, muscle and fat. The numbers on their pages were read
    # from viewerGasRun() for these settings, at the scenarios' 40-year-old,
    # 70 kg man. (Claude Code, 2026-11-09, at the request of Steven L. Shafer.)
    helpScenario(
      "visualizer-sevoflurane-washin",
      "Watching sevoflurane fill the body",
      "Seeing the compartments",
      "Sevoflurane 2.5 per cent at a high fresh gas flow for an hour, made to be watched in the Visualizer: the vessel-rich group catches up with the lungs in minutes, muscle takes hours, and fat, at a level a seventieth of the brain's, comes to hold more agent than the vessel-rich group.",
      doses = helpDoses(
        c("oxygen", 0, 6, "L/min"),
        c("sevoflurane", 0, 2.5, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)")
      ),
      maximum = 60, showCompartments = TRUE
    ),
    helpScenario(
      "visualizer-sevoflurane-overpressure",
      "Watching an overpressure induction, then low flow",
      "Seeing the compartments",
      "Sevoflurane 8 per cent at 6 L/min for three minutes, then 3 per cent at 1 L/min, made to be watched in the Visualizer: the brain overshoots, gives agent back to the blood for twenty minutes, and the inspired level rises above the vaporizer setting while the rebreathed gas is the richer.",
      doses = helpDoses(
        c("oxygen", 0, 6, "L/min"),
        c("sevoflurane", 0, 8, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("oxygen", 3, 1, "L/min"),
        c("sevoflurane", 3, 3, "%")
      ),
      maximum = 60, showCompartments = TRUE
    ),
    helpScenario(
      "visualizer-sevoflurane-emergence",
      "Watching sevoflurane leave the body",
      "Seeing the compartments",
      "Two hours of sevoflurane, then the vaporizer off and the flow up, made to be watched in the Visualizer: the vessel-rich group and muscle give agent back at once, while fat goes on taking it up for more than an hour.",
      doses = helpDoses(
        c("oxygen", 0, 2, "L/min"),
        c("sevoflurane", 0, 2, "%"),
        c("ventilation", 0, 6.2, "L/min (FGC)"),
        c("sevoflurane", 120, 0, "%"),
        c("oxygen", 120, 6, "L/min")
      ),
      maximum = 240, showCompartments = TRUE
    ),
    helpScenario(
      "visualizer-nitrous-oxide",
      "Watching nitrous oxide: an insoluble gas in bulk",
      "Seeing the compartments",
      "Nitrous oxide 4 L/min with oxygen 2 L/min, made to be watched in the Visualizer: the boxes are drawn to scale, the brain reaches the lungs' level in minutes, and the patient takes up litres of the gas.",
      doses = helpDoses(
        c("oxygen", 0, 2, "L/min"),
        c("nitrousOxide", 0, 4, "L/min"),
        c("ventilation", 0, 6.2, "L/min (FGC)")
      ),
      maximum = 60, showCompartments = TRUE
    )
  )
}

helpScenarioIds <- function() {
  vapply(helpScenarios(), `[[`, character(1), "id")
}

helpScenarioById <- function(id) {
  if (!is.character(id) || length(id) != 1 || is.na(id)) return(NULL)
  for (s in helpScenarios()) if (identical(s$id, id)) return(s)
  NULL
}

#' Problems with a scenario definition, as a character vector (empty = fine)
#'
#' Used by the tests, and by applyHelpScenario() as a guard.
#' @noRd
helpScenarioCheck <- function(s, drugDefaults = getDrugDefaultsGlobal(),
                              eventDefaults = getEventDefaults()) {
  problems <- character(0)
  say <- function(...) problems <<- c(problems, paste0(...))

  if (!grepl("^[a-z0-9]+(-[a-z0-9]+)*$", s$id)) say("id is not a lower-case slug: ", s$id)
  if (!nzchar(s$title)) say("title is empty")
  if (!s$group %in% HELP_SCENARIO_GROUPS) say("unknown group: ", s$group)
  if (!nzchar(s$summary)) say("summary is empty")

  p <- s$patient
  if (!is_valid_number(p$age, MIN_AGE, MAX_AGE)) say("age out of range: ", p$age)
  if (!is_valid_number(p$weight, MIN_WEIGHT, MAX_WEIGHT)) say("weight out of range: ", p$weight)
  if (!is_valid_number(p$height, MIN_HEIGHT, MAX_HEIGHT)) say("height out of range: ", p$height)
  if (!p$sex %in% SEX_VALUES) say("invalid sex: ", p$sex)
  if (!p$cyp2d6 %in% CYP2D6_VALUES) say("invalid cyp2d6: ", p$cyp2d6)
  if (!p$cyp2c19 %in% CYP2C19_VALUES) say("invalid cyp2c19: ", p$cyp2c19)
  if (!p$cyp2c9 %in% CYP2C9_VALUES) say("invalid cyp2c9: ", p$cyp2c9)
  if (!p$vkorc1 %in% VKORC1_VALUES) say("invalid vkorc1: ", p$vkorc1)
  if (!p$cyp4f2 %in% CYP4F2_VALUES) say("invalid cyp4f2: ", p$cyp4f2)
  if (!p$cyp2b6 %in% CYP2B6_VALUES) say("invalid cyp2b6: ", p$cyp2b6)
  if (!is.logical(p$adjustToFFM) || length(p$adjustToFFM) != 1) say("adjustToFFM is not a single logical")
  if (!is.logical(p$pregnant) || length(p$pregnant) != 1 || is.na(p$pregnant)) {
    say("pregnant is not a single logical")
  } else if (p$pregnant && !pregnancyPossible(p$age, p$sex)) {
    say("pregnant, but not a woman of ", PREGNANCY_MIN_AGE, " to ", PREGNANCY_MAX_AGE, " years")
  }
  if (!is.logical(p$pulmonaryHypertension) || length(p$pulmonaryHypertension) != 1 ||
      is.na(p$pulmonaryHypertension))
    say("pulmonaryHypertension is not a single logical")
  if (!is.character(p$infection) || length(p$infection) != 1 ||
      !p$infection %in% INFECTION_VALUES)
    say("invalid infection: ", paste(p$infection, collapse = ", "))
  if (!is.character(p$race) || length(p$race) != 1 || !p$race %in% RACE_VALUES)
    say("invalid race: ", paste(p$race, collapse = ", "))
  if (!is.character(p$ethnicity) || length(p$ethnicity) != 1 ||
      !p$ethnicity %in% ETHNICITY_VALUES)
    say("invalid ethnicity: ", paste(p$ethnicity, collapse = ", "))
  if (!is.null(p$creatinine) && !is_valid_number(p$creatinine, MIN_CREATININE, MAX_CREATININE)) {
    say("creatinine out of range: ", p$creatinine)
  }
  if (!is_valid_number(p$osmolality, MIN_OSMOLALITY, MAX_OSMOLALITY)) say("osmolality out of range: ", p$osmolality)
  if (!is.null(p$gestationalAge) &&
      !is_valid_number(p$gestationalAge, MIN_GESTATIONAL_AGE, MAX_GESTATIONAL_AGE))
    say("gestational age out of range: ", p$gestationalAge)
  if (!is.null(p$albumin) &&
      !is_valid_number(p$albumin, MIN_ALBUMIN, MAX_ALBUMIN))
    say("albumin out of range: ", p$albumin)
  if (!is.null(p$ast) &&
      !is_valid_number(p$ast, MIN_AST, MAX_AST))
    say("AST out of range: ", p$ast)

  o <- s$options
  if (!identical(validTimeUnit(o$timeUnits), o$timeUnits)) say("invalid timeUnits: ", o$timeUnits)
  if (!isTRUE(o$maximum %in% MAX_TIMES[[validTimeUnit(o$timeUnits)]]$times)) {
    say("maximum is not one of the Max time choices for ", o$timeUnits, ": ", o$maximum)
  }
  if (!o$typical %in% c("none", "Mid", "Range")) say("invalid typical: ", o$typical)
  if (!o$normalization %in% c(NORMALIZE_NONE, "Peak plasma", "Peak effect site")) say("invalid normalization: ", o$normalization)
  lineTypes <- c("blank", "solid", "dashed", "dotted", "dotdash")
  if (!o$plasmaLinetype %in% lineTypes) say("invalid plasmaLinetype: ", o$plasmaLinetype)
  if (!o$effectsiteLinetype %in% lineTypes) say("invalid effectsiteLinetype: ", o$effectsiteLinetype)
  if (o$plasmaLinetype == "blank" && o$effectsiteLinetype == "blank") say("both lines are blank")
  if (!all(o$addedPlots %in% c(PLOT_ID_MEAC, PLOT_ID_INTERACTION, PLOT_ID_EVENTS))) say("invalid addedPlots")
  if (o$showThreshold && o$normalization != NORMALIZE_NONE) say("showThreshold needs normalization none")
  if (o$showMEAC && o$normalization != NORMALIZE_NONE) say("showMEAC needs normalization none")
  if (o$showMEAC && o$showThreshold) say("showMEAC and showThreshold are mutually exclusive")
  if (o$showCompartments && o$normalization != NORMALIZE_NONE) say("showCompartments needs normalization none")
  if (o$logY && (o$showThreshold || o$showMEAC || any(c(PLOT_ID_EVENTS, PLOT_ID_INTERACTION) %in% o$addedPlots))) {
    say("logY is unavailable with the threshold, % MEAC, events or interaction panels")
  }
  for (name in c("showThreshold", "showMEAC", "showCompartments", "logY", "opioidMacInteraction", "mintoSchnider", "hamberg", "antiseizureInteractions",
                 "showAdaptation", "showBloodGases", "showEffect", "opioidReceptorInteraction")) {
    if (!is.logical(o[[name]]) || length(o[[name]]) != 1) say(name, " is not a single logical")
  }
  # In range and on the slider's step, which the browser would snap to
  onSlider <- function(x, min, max, step)
    is_valid_number(x, min, max) && abs((x - min) / step - round((x - min) / step)) < 1e-9
  if (!onSlider(o$bayesPKVariability, BAYES_PK_VARIABILITY_MIN, BAYES_PK_VARIABILITY_MAX,
                BAYES_PK_VARIABILITY_STEP))
    say("bayesPKVariability out of range or off the slider's step: ", o$bayesPKVariability)
  if (!onSlider(o$bayesVolumeVariability, BAYES_VOLUME_VARIABILITY_MIN,
                BAYES_VOLUME_VARIABILITY_MAX, BAYES_VOLUME_VARIABILITY_STEP))
    say("bayesVolumeVariability out of range or off the slider's step: ",
        o$bayesVolumeVariability)
  if (!onSlider(o$bayesResidualVariability, BAYES_RESIDUAL_VARIABILITY_MIN,
                BAYES_RESIDUAL_VARIABILITY_MAX, BAYES_RESIDUAL_VARIABILITY_STEP))
    say("bayesResidualVariability out of range or off the slider's step: ",
        o$bayesResidualVariability)
  if (!onSlider(o$opioidSensitivity, OPIOID_SENSITIVITY_MIN, OPIOID_SENSITIVITY_MAX, 0.1))
    say("opioidSensitivity out of range or off the slider's step: ", o$opioidSensitivity)
  if (!onSlider(o$buprenorphineOffset, BUPRENORPHINE_OFFSET_MIN, BUPRENORPHINE_OFFSET_MAX, 0.1))
    say("buprenorphineOffset out of range or off the slider's step: ", o$buprenorphineOffset)

  d <- s$doses
  if (!is.data.frame(d) || nrow(d) == 0) {
    say("no doses")
  } else {
    if (!all(c("Drug", "Time", "Dose", "Units") %in% names(d))) say("dose table lacks columns")
    for (i in seq_len(nrow(d))) {
      drug <- d$Drug[i]
      if (!drug %in% drugDefaults$Drug) {
        say("unknown drug: ", drug)
        next
      }
      units <- helpDrugUnits(drugDefaults[drugDefaults$Drug == drug, ][1, ])
      if (!d$Units[i] %in% units) say(drug, ": unit not offered: ", d$Units[i])
      if (!is_valid_number(d$Dose[i], 0, MAX_DOSE_VALUE)) say(drug, ": invalid dose: ", d$Dose[i])
      if (!is_valid_number(d$Time[i], 0, Inf)) say(drug, ": invalid time: ", d$Time[i])
      else if (d$Time[i] >= o$maximum) say(drug, ": dose at ", d$Time[i], " is beyond Max time ", o$maximum)
    }
    gases <- d$Drug[isGasDrug(d$Drug)]
    if (length(gases) > 0 && !"ventilation" %in% d$Drug) say("a gas scenario should set ventilation explicitly")
    # The app's time-units rule: no TCI target rows and no inhaled agents on
    # a plot of more than a week (timeUnitViolation() in R/app_server.R)
    if ((length(gases) > 0 || any(d$Units %in% tciUnits)) &&
        isTRUE(o$maximum > ACUTE_MAX_PLOT_MINUTES)) {
      say("TCI targets and inhaled agents need a Max time of 7 days or less")
    }
    if (PLOT_ID_INTERACTION %in% o$addedPlots) {
      opioids <- drugDefaults$Drug[!is.na(drugDefaults$MEAC) & drugDefaults$MEAC > 0]
      if (!"propofol" %in% d$Drug || !any(d$Drug %in% opioids)) say("the interaction panel needs propofol and an opioid")
    }
    if (isTRUE(o$antiseizureInteractions) &&
        nrow(activeAntiseizureInteractions(unique(d$Drug))) == 0)
      say("antiseizureInteractions needs an interacting pair of antiseizure drugs, or carbamazepine")
    # Each companion box is enabled only while a drug in its group is dosed
    for (group in names(COMPANION_MODEL_GROUPS)) {
      if (!isTRUE(o[[group]])) next
      drugsInGroup <- companionGroupDrugs(group)
      if (!any(d$Drug %in% drugsInGroup)) {
        say(COMPANION_MODEL_GROUPS[[group]]$label, " needs ",
            paste(drugsInGroup, collapse = " or "))
      }
      p <- s$patient
      for (problem in alternativeModelProblems(
        d$Drug[companionModelGroup(d$Drug) %in% group],
        p$weight, p$height, p$age, p$sex, pregnant = isTRUE(p$pregnant),
        cyp2c9 = p$cyp2c9, vkorc1 = p$vkorc1)) say(problem)
    }
  }

  # Measured concentrations: each of a drug the scenario doses above 0, not
  # an inhaled agent (the panel does not offer them), after that drug's first
  # dose above 0 (the update sets earlier ones aside, and a dose of 0 is no
  # dose) and inside the plot
  m <- s$measurements
  if (!is.null(m) && nrow(m) > 0) {
    if (!all(c("Drug", "Time", "Concentration") %in% names(m))) say("measurements lack columns")
    if (nrow(m) > MAX_BAYES_OBSERVATIONS) say("more than ", MAX_BAYES_OBSERVATIONS, " measurements")
    for (i in seq_len(nrow(m))) {
      drug <- m$Drug[i]
      if (!drug %in% d$Drug) {
        say("measurement of a drug the scenario does not dose: ", drug)
        next
      }
      if (isGasDrug(drug)) {
        say("measurement of an inhaled agent, which the Bayesian update does not take: ", drug)
        next
      }
      dosed <- suppressWarnings(as.numeric(d$Dose)) > 0
      firstDose <- suppressWarnings(min(d$Time[d$Drug == drug & dosed %in% TRUE]))
      if (!is_valid_number(m$Concentration[i], 0, MAX_DOSE_VALUE) || m$Concentration[i] <= 0)
        say(drug, ": invalid measured concentration: ", m$Concentration[i])
      # An osmotic agent's level is its osmolar gap (R/osmolarGap.R): no gap
      # is as large as an osmolality, and one from before the first dose is
      # used, as the patient's own gap
      gapLevel <- isOsmolarGapLibraryDrug(drug)
      if (gapLevel && isTRUE(m$Concentration[i] > OSMOLAR_GAP_MAX))
        say(drug, ": a level of ", m$Concentration[i], " is not an osmolar gap (at most ",
            OSMOLAR_GAP_MAX, " mOsm/kg)")
      if (!is.finite(firstDose)) say(drug, ": measured, but never given a dose above 0")
      else if (!is_valid_number(m$Time[i], 0, Inf)) say(drug, ": invalid measurement time: ", m$Time[i])
      else if (m$Time[i] >= o$maximum) say(drug, ": measurement at ", m$Time[i], " is beyond Max time ", o$maximum)
      else if (m$Time[i] <= firstDose && !gapLevel)
        say(drug, ": measurement at ", m$Time[i], " is not after its first dose above 0")
    }
  }

  e <- s$events
  if (!is.null(e)) {
    if (!all(c("Time", "Event") %in% names(e))) say("event table lacks columns")
    for (t in e$Time) {
      if (!is_valid_number(t, 0, Inf)) say("invalid event time: ", t)
      else if (t >= o$maximum) say("event at ", t, " is beyond Max time ", o$maximum)
    }
    bad <- setdiff(e$Event, eventDefaults$Event)
    if (length(bad)) say("unknown events: ", paste(bad, collapse = ", "))
    if (!PLOT_ID_EVENTS %in% o$addedPlots) say("events are given but the Events panel is not shown")
    # A physiology event carries settings the event table can read back, and
    # no other event carries any (physiologyEventsProblem())
    if (PHYSIOLOGY_EVENT_NAME %in% e$Event && is.null(e$Settings)) {
      say("a Physiology event has no settings")
    } else if (!is.null(e$Settings)) {
      problem <- physiologyEventsProblem(eventTableRows(e$Time, e$Event, e$Settings))
      if (!is.null(problem)) say(problem)
      if (anyDuplicated(e$Time[e$Event == PHYSIOLOGY_EVENT_NAME])) say("two Physiology events at one time")
    }
  }

  problems
}

#' The dose table a scenario puts into the app
#'
#' Character columns, as the dose table holds them, with blank rows after the
#' doses so that there is room to type, as doseTableInit has.  The times are
#' written in the scenario's time unit, elapsed (the format applyHelpScenario()
#' records for them).
#' @noRd
# A scenario's target-controlled infusions are written in the standard
# library's concentration units.  In a session whose Drug Library shows a
# drug in the other of mcg and ng, its targets are converted, as the Drug
# Library converts the session's own: loaded as written, propofol's 3 mcg/mL
# ran at 3 ng/mL (Carbon's fourth UI audit, 2026-11-15, H4).  So are its
# measured concentrations (the Bayesian Updating table), which are read in
# the units the drug's plot shows: a propofol level of 2.5 mcg/mL went in as
# 2.5 ng/mL (review of PR #729, 2026-11-16).  Returns the scenario with
# `converted`, the drugs converted, or NULL if a converted target or level
# would pass the dose table's ceiling.
helpScenarioInSessionUnits <- function(s, drugDefaults, standard = getDrugDefaultsGlobal()) {
  s$converted <- character(0)
  factor <- function(drug) {
    from <- standard$Concentration.Units[match(drug, standard$Drug)]
    to <- drugDefaults$Concentration.Units[match(drug, drugDefaults$Drug)]
    if (!isTRUE(from %in% c("mcg", "ng")) || !isTRUE(to %in% c("mcg", "ng")) || from == to) return(NULL)
    mcgPerMlScale(from) / mcgPerMlScale(to)
  }
  pastCeiling <- function(x) any(!is.finite(x) | x > MAX_DOSE_VALUE)
  d <- s$doses
  if (is.data.frame(d) && nrow(d) > 0) {
    rows <- which(isTciUnit(d$Units))
    for (drug in unique(d$Drug[rows])) {
      f <- factor(drug)
      if (is.null(f)) next
      at <- rows[d$Drug[rows] == drug]
      d$Dose[at] <- as.numeric(d$Dose[at]) * f
      if (pastCeiling(d$Dose[at])) return(NULL)
      s$converted <- c(s$converted, drug)
    }
    s$doses <- d
  }
  m <- s$measurements
  if (is.data.frame(m) && nrow(m) > 0) {
    for (drug in unique(m$Drug)) {
      f <- factor(drug)
      if (is.null(f)) next
      at <- m$Drug == drug
      m$Concentration[at] <- as.numeric(m$Concentration[at]) * f
      if (pastCeiling(m$Concentration[at])) return(NULL)
      s$converted <- union(s$converted, drug)
    }
    s$measurements <- m
  }
  s
}

helpScenarioDoseTable <- function(s, blankRows = 3) {
  d <- s$doses
  d <- d[order(d$Time, d$Drug), ]
  dt <- data.frame(
    Drug = d$Drug,
    Time = minutesToDisplayTime(d$Time, s$options$timeUnits),
    Dose = as.character(d$Dose),
    Units = d$Units,
    stringsAsFactors = FALSE
  )
  if (blankRows > 0) {
    blanks <- doseTableNewRow[rep(1, blankRows), ]
    dt <- rbind(dt, blanks)
  }
  rownames(dt) <- NULL
  dt
}

helpScenarioEventTable <- function(s) {
  if (is.null(s$events) || nrow(s$events) == 0) return(eventTableInit)
  if (!is.null(s$events$Settings))
    return(eventTableRows(s$events$Time, s$events$Event, s$events$Settings))
  data.frame(Time = s$events$Time, Event = s$events$Event, stringsAsFactors = FALSE)
}

#' A scenario's physiology events in words, for its page
#'
#' Only what the event sets away from normal, since physiologyEventSummary()
#' lists every setting.
#' @param settings one encoded Settings string
#' @returns one string, "" for an event that is not a physiology event
#' @noRd
helpPhysiologyEventText <- function(settings) {
  if (!nzchar(settings)) return("")
  x <- physiologyEventDecode(settings)
  if (is.null(x)) return(settings)
  normal <- physiologyEventNormal()
  tube <- x[["endobronchial"]] == 1
  mult <- function(v) paste0(signif(v, 3), " times normal")
  parts <- c(
    if (x[["liver"]] != 1) paste("liver function", mult(x[["liver"]])),
    if (x[["renal"]] != 1) paste("kidney function", mult(x[["renal"]])),
    if (x[["cardiac"]] != 1) paste("cardiac output", mult(x[["cardiac"]])),
    if (x[["gi"]] != 1) paste("GI absorption", mult(x[["gi"]])),
    if (x[["temperature"]] != normal[["temperature"]])
      sprintf("body temperature %s \u00b0C", format(x[["temperature"]])),
    if (x[["altitude"]] > 0)
      sprintf("altitude %s m (%.0f mmHg)", format(x[["altitude"]], big.mark = ","),
              barometricPressure(x[["altitude"]])),
    if (tube) sprintf("endobronchial intubation, shunt %s%%", format(round(100 * x[["shunt"]], 1)))
    else if (x[["shunt"]] != gasShuntDefault(FALSE))
      sprintf("shunt %s%%", format(round(100 * x[["shunt"]], 1))),
    if (x[["haemoglobin"]] != normal[["haemoglobin"]])
      sprintf("haemoglobin %s g/dL", format(x[["haemoglobin"]])),
    if (x[["metabolism"]] != normal[["metabolism"]]) paste("metabolism", mult(x[["metabolism"]])),
    if (x[["respiratoryQuotient"]] != normal[["respiratoryQuotient"]])
      sprintf("respiratory quotient %s", format(x[["respiratoryQuotient"]])),
    if (x[["bicarbonate"]] != normal[["bicarbonate"]])
      sprintf("bicarbonate %s mEq/L", format(x[["bicarbonate"]])),
    if (x[["deadSpace"]] != normal[["deadSpace"]])
      sprintf("dead space %s%%", format(round(100 * x[["deadSpace"]])))
  )
  if (!length(parts)) return("Normal physiology")
  out <- paste(parts, collapse = ", ")
  paste0(toupper(substr(out, 1, 1)), substring(out, 2))
}

#' A scenario's gases through the engine, as the app runs them
#'
#' The patient's weight, age, height and sex and the scenario's physiology
#' events; the Physiology panel is at normal, where loading a scenario puts it.
#' The tests of the scenarios and the script that makes their Visualizer
#' pictures (data-raw/help-scenario-visualizers.R) both use it, so each runs
#' what the app would.
#' @param s a scenario
#' @returns simulateGases()'s result, or NULL for a scenario with no gas
#' @noRd
helpScenarioGasRun <- function(s) {
  doses <- s$doses[isGasDrug(s$doses$Drug), , drop = FALSE]
  if (!nrow(doses)) return(NULL)
  events <- physiologyEventsFrom(helpScenarioEventTable(s))
  simulateGases(doses, weight = s$patient$weight, age = s$patient$age,
                maximum = s$options$maximum, height = s$patient$height,
                sex = s$patient$sex, adjustToFFM = s$patient$adjustToFFM,
                physiologyEvents = if (is.null(events) || !nrow(events)) NULL else events)
}

#' Put a scenario into the running app
#'
#' Sets the patient, the graph options, the event table and the dose table.
#' The dose table goes in through doseTable(), so it is applied at once (no
#' draft to confirm) and the undo history starts afresh, exactly as a URL
#' restore does.
#'
#' With `timeApi` (app_server()'s), the time unit, elapsed time and Max time
#' are set through it, and Min time is put back to 0, and the dose table is written together with the format
#' its times are in, so that the app has nothing to convert when the browser
#' reports the new settings.  The order does not matter: it all reaches the
#' browser in one message.
#'
#' @param session the Shiny session
#' @param s a scenario from helpScenarios()
#' @param doseTable,eventTable the app's reactiveVal()s
#' @param timeApi list(setDoseTable, showTimeSettings), or NULL to write the
#'   tables directly (tests)
#' @param restoreMeasurements function(measurements, format) that puts the
#'   scenario's measured concentrations (minutes) into the Bayesian Updating
#'   table, written in `format` (the Bayesian panel's restore, R/bayesian-server.R;
#'   an empty table clears it), or NULL (tests)
#' @noRd
applyHelpScenario <- function(session, s, doseTable, eventTable, timeApi = NULL,
                              restoreMeasurements = NULL) {
  p <- s$patient
  o <- s$options

  updateNumericInput(session, "age", value = p$age)
  updateRadioButtons(session, "ageUnit", selected = as.character(UNIT_YEAR))
  updateNumericInput(session, "weight", value = p$weight)
  updateRadioButtons(session, "weightUnit", selected = as.character(UNIT_KG))
  updateNumericInput(session, "height", value = p$height)
  updateRadioButtons(session, "heightUnit", selected = as.character(UNIT_CM))
  shinyWidgets::updateRadioGroupButtons(session, "sex", selected = p$sex)
  # The control holds "TRUE" / "FALSE"; it is sent even when hidden, so a
  # later patient does not inherit the flag.
  shinyWidgets::updateRadioGroupButtons(session, "pregnant",
                                        selected = if (isTRUE(p$pregnant)) "TRUE" else "FALSE")
  # Likewise Pulmonary hypertension, sent even when hidden
  shinyWidgets::updateRadioGroupButtons(
    session, "pulmonaryHypertension",
    selected = if (isTRUE(p$pulmonaryHypertension)) "TRUE" else "FALSE")
  # And the infection, sent even when hidden
  updateSelectInput(session, "infection", selected = p$infection)
  # And the race and ethnicity, sent even when hidden, so a scenario never
  # keeps the previous patient's
  updateSelectInput(session, "race", selected = p$race)
  updateSelectInput(session, "ethnicity", selected = p$ethnicity)
  updateSelectInput(session, "cyp2d6", selected = p$cyp2d6)
  updateSelectInput(session, "cyp2c19", selected = p$cyp2c19)
  updateSelectInput(session, "cyp2c9", selected = p$cyp2c9)
  updateSelectInput(session, "vkorc1", selected = p$vkorc1)
  updateSelectInput(session, "cyp4f2", selected = p$cyp4f2)
  updateSelectInput(session, "cyp2b6", selected = p$cyp2b6)
  updateCheckboxInput(session, "adjustToFFM", value = p$adjustToFFM)
  # A blank field is the state the renal models read as "assume a normal
  # creatinine".  updateNumericInput() would send NA as the string "NA" and
  # leave the browser to sanitise it, so the blank is sent explicitly.
  # The laboratory fields are written in the unit they are in, which outside
  # the United States is micromol/L and g/L (R/internationalUnits.R): the
  # scenario's own numbers are in the app's units, mg/dL and g/dL
  si <- internationalFromSession(session)
  labWrite <- function(id, value, quantity) {
    shown <- if (is.null(value)) NULL else if (si) labShown(value, quantity, TRUE) else value
    internationalFieldWritten(session, id, shown, si)
    if (is.null(shown)) session$sendInputMessage(id, list(value = ""))
    else updateNumericInput(session, id, value = shown)
  }
  labWrite("creatinine", p$creatinine, "creatinine")
  labWrite("osmolality", p$osmolality, "osmolality")
  # The patient's opioid tolerance and physiology are part of the patient
  # the scenario replaces: a scenario carries neither, so it starts opioid-
  # naive at normal physiology, where both had been kept from before and
  # silently changed every curve, ke0 and MEAC the scenario describes
  # (Carbon's repository audit, 2026-11-18).
  updateSelectInput(session, "opioidTolerance", selected = OPIOID_TOLERANCE_DEFAULT)
  # The Physiology panel shows the physiology in force at time 0, which
  # is the scenario's physiology event at 0 or normal: since 2026-12-04 the
  # panel only stages a change that Apply records as an event
  # (R/physiologyApply.R), and the scenario's events are its physiology.
  # Every control is sent, the haemoglobin too (Devin's review of PR 1022),
  # with the default I:E ratio, which app_server()'s onLoad applies.
  physiologyControlsShow(session, physiologyEventInForce(
    physiologyEventsFrom(helpScenarioEventTable(s)), 0), GAS_IE_DEFAULT)
  updateTextInput(session, "physiologyTime", value = "0")
  # Blank, a term birth, unless the scenario names a gestational age: sent
  # explicitly, as the creatinine is, so a previous patient's does not survive
  if (is.null(p$gestationalAge)) {
    session$sendInputMessage("gestationalAge", list(value = ""))
  } else {
    updateNumericInput(session, "gestationalAge", value = p$gestationalAge)
  }
  # Blank, each model's reference albumin, unless the scenario names one
  labWrite("albumin", p$albumin, "albumin")
  # Blank, each model's reference AST, unless the scenario names one
  if (is.null(p$ast)) {
    session$sendInputMessage("ast", list(value = ""))
  } else {
    updateNumericInput(session, "ast", value = p$ast)
  }
  # Blank, each factor concentrate's source population's baseline, unless the
  # scenario names one (R/factorBaselines.R)
  for (name in names(FACTOR_BASELINE_FIELDS)) {
    # the fibrinogen's is g/L outside the United States; the factors'
    # activities are the same everywhere
    if (name %in% names(INTERNATIONAL_PATIENT_FIELDS)) {
      labWrite(name, p$factorBaselines[[name]], INTERNATIONAL_PATIENT_FIELDS[[name]]$quantity)
    } else if (is.null(p$factorBaselines[[name]])) {
      session$sendInputMessage(name, list(value = ""))
    } else {
      updateNumericInput(session, name, value = p$factorBaselines[[name]])
    }
  }

  if (is.null(timeApi)) {
    updateSliderInput(session, "maximum", value = o$maximum)
    updateSliderInput(session, "minimum", value = 0)
  }
  updateSelectInput(session, "typical", selected = o$typical)
  updateSelectInput(session, "normalization", selected = o$normalization)
  shinyWidgets::updateRadioGroupButtons(session, "plasmaLinetype", selected = o$plasmaLinetype)
  shinyWidgets::updateRadioGroupButtons(session, "effectsiteLinetype", selected = o$effectsiteLinetype)
  updateCheckboxGroupInput(session, "addedPlots", selected = o$addedPlots)
  updateCheckboxInput(session, "showThreshold", value = o$showThreshold)
  updateCheckboxInput(session, "showMEAC", value = o$showMEAC)
  updateCheckboxInput(session, "showCompartments", value = o$showCompartments)
  updateCheckboxInput(session, "logY", value = o$logY)
  updateCheckboxInput(session, "opioidMacInteraction", value = o$opioidMacInteraction)
  updateCheckboxInput(session, "mintoSchnider", value = o$mintoSchnider)
  updateCheckboxInput(session, "hamberg", value = o$hamberg)
  updateCheckboxInput(session, ASM_INTERACTIONS_INPUT, value = o$antiseizureInteractions)
  updateCheckboxInput(session, "showAdaptation", value = o$showAdaptation)
  updateCheckboxInput(session, "showBloodGases", value = o$showBloodGases)
  updateCheckboxInput(session, "phStat", value = FALSE)
  updateCheckboxInput(session, "showEffect", value = o$showEffect)
  updateCheckboxInput(session, OPIOID_RECEPTOR_INPUT, value = o$opioidReceptorInteraction)
  updateSliderInput(session, OPIOID_SENSITIVITY_INPUT, value = o$opioidSensitivity)
  updateSliderInput(session, BUPRENORPHINE_OFFSET_INPUT, value = o$buprenorphineOffset)
  updateSliderInput(session, "bayesPKVariability", value = o$bayesPKVariability)
  updateSliderInput(session, "bayesVolumeVariability", value = o$bayesVolumeVariability)
  updateSliderInput(session, "bayesResidualVariability", value = o$bayesResidualVariability)

  eventTable(helpScenarioEventTable(s))
  if (is.null(timeApi)) {
    updateSelectizeInput(session, "timeMode", selected = "relative")
    doseTable(helpScenarioDoseTable(s))
  } else {
    timeApi$showTimeSettings(o$timeUnits, "relative", o$maximum)
    timeApi$setDoseTable(helpScenarioDoseTable(s), timeFormat(o$timeUnits, "relative"))
  }
  # The measured concentrations, in the format the dose table is now written
  # in; none clears the previous session's
  if (is.function(restoreMeasurements)) {
    measurements <- s$measurements
    if (is.null(measurements)) measurements <- bayesianObservations(NULL)
    restoreMeasurements(measurements, timeFormat(o$timeUnits, "relative"))
  }
  invisible(s)
}

# --- Pages -------------------------------------------------------------------

helpScenarioLoadButton <- function(s) {
  paste0(
    sprintf(
      '<p><a href="#" class="btn btn-primary help-scenario-btn" data-help-scenario="%s">%s Load into the simulator</a>
     <span class="small text-muted help-scenario-hint">Replaces the current patient (every Patient Profile field, and any measured concentrations, replaced by those of the scenario if it has some), doses, events and graph options.</span></p>',
      s$id, as.character(icon("play"))
    ),
    # A link that opens a fresh session on this scenario (R/deep-links.R), for
    # a slide or a syllabus.  Relative, so the browser fills in the app's own
    # address; it opens in a new tab so the session in this one is kept.
    sprintf(
      '<p class="small text-muted help-scenario-link">Link to this scenario: <a href="%s" target="_blank" rel="noopener"><code>%s</code></a> added to the app\'s address opens it straight onto this simulation (right-click, copy link, for the full address; see %s).</p>',
      deepLinkToScenario(s$id), deepLinkToScenario(s$id), helpPageLink("sharing")
    )
  )
}

#' The generated page for one scenario
#' @noRd
helpScenarioPageHTML <- function(id) {
  s <- helpScenarioById(id)
  if (is.null(s)) {
    return(sprintf("<p>There is no scenario called <code>%s</code>.</p>", htmltools::htmlEscape(id)))
  }
  p <- s$patient
  o <- s$options

  patient <- data.frame(
    Age = sprintf("%s years", helpFormatNumber(p$age)),
    Weight = sprintf("%s kg", helpFormatNumber(p$weight)),
    Height = sprintf("%s cm", helpFormatNumber(p$height)),
    Sex = p$sex,
    `CYP 2D6` = tools::toTitleCase(p$cyp2d6),
    `CYP 2C19` = tools::toTitleCase(p$cyp2c19),
    `CYP 2C9` = tools::toTitleCase(p$cyp2c9),
    `CYP 2B6` = tools::toTitleCase(p$cyp2b6),
    VKORC1 = p$vkorc1,
    CYP4F2 = p$cyp4f2,
    `Adjust weight to fat-free mass` = if (isTRUE(p$adjustToFFM)) "on" else "off",
    `Serum creatinine` = if (is.null(p$creatinine)) "blank (normal for age and sex assumed)" else sprintf("%s mg/dL", helpFormatNumber(p$creatinine)),
    `Baseline osmolality` = sprintf("%s mOsm/kg", helpFormatNumber(p$osmolality)),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  # Shown only when set: "Pregnant: no" beside a man's age would be noise.
  if (isTRUE(p$pregnant)) patient$Pregnant <- "yes"
  if (isTRUE(p$pulmonaryHypertension)) patient$`Pulmonary hypertension` <- "yes"
  if (!identical(p$infection, INFECTION_DEFAULT)) patient$Infection <- infectionLabel(p$infection)
  if (!identical(p$race, RACE_DEFAULT)) patient$Race <- raceLabel(p$race)
  if (!identical(p$ethnicity, ETHNICITY_DEFAULT))
    patient$`Hispanic or Latino` <- if (ethnicityIsHispanic(p$ethnicity)) "yes" else "no"
  # Likewise a gestational age, only when the scenario names one
  if (!is.null(p$gestationalAge))
    patient$`Gestational age at birth` <- sprintf("%s weeks", helpFormatNumber(p$gestationalAge))
  # And an albumin, only when the scenario names one
  if (!is.null(p$albumin))
    patient$`Serum albumin` <- sprintf("%s g/dL", helpFormatNumber(p$albumin))
  if (!is.null(p$ast))
    patient$`Serum AST` <- sprintf("%s U/L", helpFormatNumber(p$ast))
  # Times as the dose table will show them: in the scenario's time unit, in
  # full (helpFormatNumber()'s three significant figures would print 30240
  # minutes as 30,200)
  timeHeader <- paste0("Time (", o$timeUnits, ")")
  dosesShown <- s$doses
  dosesShown <- dosesShown[order(dosesShown$Time, dosesShown$Drug), ]
  dosesShown <- data.frame(
    Drug = helpDrugTitle(dosesShown$Drug),
    Time = minutesToDisplayTime(dosesShown$Time, o$timeUnits),
    Dose = helpFormatNumber(dosesShown$Dose, 4),
    Units = dosesShown$Units,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  names(dosesShown)[2] <- timeHeader
  optionRows <- c(
    "Time units" = o$timeUnits,
    "Max time" = maxTimeLabel(o$maximum, o$timeUnits),
    "Show typical" = if (o$typical == "none") "<none>" else o$typical,
    "Normalize to" = if (o$normalization == NORMALIZE_NONE) "<none>" else o$normalization,
    "Plasma line" = o$plasmaLinetype,
    "Effect site line" = o$effectsiteLinetype,
    "Additional plots" = if (length(o$addedPlots)) paste(o$addedPlots, collapse = ", ") else "none",
    "Time until threshold" = if (o$showThreshold) "on" else "off",
    "% MEAC on opioid panels" = if (o$showMEAC) "on" else "off",
    "Peripheral compartments" = if (o$showCompartments) "on" else "off",
    "Log Y axis" = if (o$logY) "on" else "off",
    "Opioid - MAC interaction" = if (o$opioidMacInteraction) "on" else "off",
    "Minto / Schnider" = if (o$mintoSchnider) "on" else "off",
    "Hamberg" = if (o$hamberg) "on" else "off",
    "Antiseizure drug interactions" = if (o$antiseizureInteractions) "on" else "off"
  )
  # The measured concentrations and the variabilities, only when the
  # scenario has measurements (R/bayesian.R)
  measurementsHTML <- ""
  m <- s$measurements
  if (!is.null(m) && nrow(m) > 0) {
    units <- getDrugDefaultsGlobal()$Concentration.Units[match(m$Drug, getDrugDefaultsGlobal()$Drug)]
    shown <- data.frame(
      Drug = helpDrugTitle(m$Drug),
      Time = minutesToDisplayTime(m$Time, o$timeUnits),
      # (an osmotic agent's level is its osmolar gap: R/osmolarGap.R)
      Measured = paste0(helpFormatNumber(m$Concentration, 4), " ", plottedUnitText(units, m$Drug),
                        ifelse(units %in% "mOsm", paste0(", ", osmolarGapUnitsNote()), "")),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    names(shown)[2] <- timeHeader
    measurementsHTML <- helpTableHTML(shown, "Measured concentrations (Bayesian Updating)")
    optionRows <- c(optionRows,
                    "Between-patient variability, clearance" = paste0(o$bayesPKVariability, "%"),
                    "Between-patient variability, volume" = paste0(o$bayesVolumeVariability, "%"),
                    "Within-patient variability" = paste0(o$bayesResidualVariability, "%"))
  }
  optionsTable <- data.frame(Option = names(optionRows), Setting = unname(optionRows),
                             stringsAsFactors = FALSE)
  eventsHTML <- ""
  if (!is.null(s$events) && nrow(s$events) > 0) {
    ev <- data.frame(Time = minutesToDisplayTime(s$events$Time, o$timeUnits), Event = s$events$Event,
                     check.names = FALSE, stringsAsFactors = FALSE)
    # What each physiology event sets, in words
    if (!is.null(s$events$Settings))
      ev$Settings <- vapply(s$events$Settings, helpPhysiologyEventText, character(1), USE.NAMES = FALSE)
    names(ev)[1] <- timeHeader
    eventsHTML <- helpTableHTML(ev, "Events")
  }

  # A scenario's narrative may carry a generated block (the James lean body
  # mass figure in james-lean-body-mass), as the static pages do
  narrative <- helpMarkdownToHTML(helpExpandGenerated(helpReadMarkdown(paste0("scenarios/", id))))

  paste0(
    "<p class='lead'>", htmltools::htmlEscape(s$summary), "</p>",
    helpScenarioLoadButton(s),
    helpH2("The simulation"),
    helpTableHTML(patient, "Patient"),
    helpTableHTML(dosesShown, "Doses"),
    eventsHTML,
    measurementsHTML,
    helpTableHTML(optionsTable, "Graph options"),
    narrative,
    helpH2("See also"),
    "<ul><li>", helpPageLink("scenarios/index", "All scenarios"), "</li>",
    paste0("<li>", vapply(unique(s$doses$Drug), function(d) {
      helpPageLink(paste0("drugs/", d), helpDrugTitle(d))
    }, character(1)), "</li>", collapse = ""),
    "</ul>"
  )
}

#' The scenario index page, grouped
#' @noRd
helpScenarioIndexHTML <- function() {
  scen <- helpScenarios()
  groups <- lapply(HELP_SCENARIO_GROUPS, function(g) {
    inGroup <- Filter(function(s) s$group == g, scen)
    if (length(inGroup) == 0) return("")
    items <- vapply(inGroup, function(s) {
      sprintf(
        '<li class="help-scenario-item"><a href="#" data-help-page="scenarios/%s"><strong>%s</strong></a>
         <div class="help-scenario-summary">%s</div>
         <a href="#" class="btn btn-outline-primary btn-sm help-scenario-btn" data-help-scenario="%s">Load</a></li>',
        s$id, htmltools::htmlEscape(s$title), htmltools::htmlEscape(s$summary), s$id)
    }, character(1))
    paste0(helpH2(g), "<ul class='help-scenario-list'>", paste(items, collapse = ""), "</ul>")
  })
  paste0(
    "<p>Each scenario is a complete simulation: a patient, a dose table and the graph options that ",
    "make its point. Open one to read what to look for, or press <em>Load</em> to put it straight ",
    "into the simulator and explore it yourself. Loading replaces whatever is in the simulator; ",
    "the browser's Back button will not undo it, so copy the URL first if you want to keep what ",
    "you have (see ", helpPageLink("sharing"), ").</p>",
    "<p>The scenarios are meant for teaching, not as dosing recommendations. The doses are ",
    "ordinary ones chosen to show a pharmacokinetic point clearly; see ", helpPageLink("cautions"), ".</p>",
    paste(groups, collapse = "")
  )
}
