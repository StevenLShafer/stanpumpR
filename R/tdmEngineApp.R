# TDMEngineR: the monitoring workflow of stanpumpR on a page of its own
# (Steven L. Shafer, 2026-12-15: "a stand alone program called TDMEngineR
# ... completely aligned with stanpumpR, but can be run as a stand alone
# program ... accessed through https://TDMEngineR.io").  One patient, one
# drug, the doses given, the levels measured, the patient's own
# pharmacokinetics and (phase 2) the schedule.  Design: docs/tdm-engine-r.md.
#
# It is a second app of the package, as GasEngineR is (R/gasEngineApp.R), and
# it has NO pharmacokinetics of its own.  It calls the same functions
# stanpumpR's own Bayesian Updating panel calls -- recalculatePK(),
# bayesianUpdateDrugs(), processdoseTable() and simulationPlot() -- so a
# change to any of them reaches both apps at once, and its tests hold the two
# to the same numbers (test-tdm-engine-app.R).
#
# Phases 1 and 2 are built (docs/tdm-engine-r.md): the page, one drug, the
# patient, the doses, the levels, the Bayesian update and its plot (phase 1),
# and Suggest a schedule on the page (phase 2), which reuses stanpumpR's own
# schedule engine (tdmSchedule(), R/tdm-schedule.R) and its word, plot and
# next-level helpers (R/tdm-schedule-server.R), so the two apps give the same
# schedule.  The links/reload/record (phase 3), the deployment (phase 4) and
# the Laplace band (phase 5) follow in their own pull requests.  The schedule
# shows the prescription, its predicted curve and, if asked, when to take the
# next level; it does not write back into the doses grid (that is phase 3's
# Open in stanpumpR / record).  Rounding to discrete tablet strengths from
# inst/extdata/doseStrengths.csv (decision 6) is phase 2's remaining half,
# generalized in R/tdm-schedule.R for both apps; until then the schedule
# rounds to a step, as stanpumpR's dialog does today.
#
# The page comes in EDITIONS (tdmEngineEdition(), below).  TDMEngineR is the
# default one: any of the drugs with a drawn range.  An edition for one drug
# is the same page and the same server with that drug fixed and its own
# defaults, which is how AmiodaroneR is made (R/amiodaroneApp.R; Steven L.
# Shafer, 2026-12-30: "It will be TDM, but just for amiodarone").  So a
# change to this file reaches every edition, as a change to the engine
# reaches both this page and stanpumpR.
#
# AN EDITION CAN BE ASKED FOR IN THE ADDRESS (the drug link, below; Steven L.
# Shafer, 2026-12-31: "call TDM engine with a drug name, and have it create
# something that looks like the bespoke amiodarone TDM we built ...
# https://TDMEngineR?drug=cefazolim ... If a drug was listed, TDM engine would
# ... start with that drug.  If the drug was not listed, then there would be a
# message to the user").  "?drug=<name>" opens the page as that drug's
# edition: AmiodaroneR's own for amiodarone (tdmEngineDrugEditions()), and for
# any other drug the page offers one made from data (tdmEngineDrugEdition()):
# the drug fixed, its starting priors read from the variability registry
# where it has rows there (tdmEnginePriors()), and its teaching cases as
# examples.  A name the page has not is said, with the nearest it has, and
# never replaced by one.

# ---- Editions ------------------------------------------------------------

# One edition of the page: a named list of what differs between TDMEngineR
# and an app for one drug.  Every field has TDMEngineR's value as its
# default, so tdmEngineEdition() with no arguments IS TDMEngineR, and
# test-tdm-engine-app.R holds the page it draws to that.
#
#   name          the page's <title> and heading.  A deployment is verified by
#                 which app answers (R/standalone-apps.R), so each is its own
#   drug          NULL for a page that offers every eligible drug, or the one
#                 drug of a page that offers no choice
#   intro         the sentences under the heading
#   units, unit   the time units offered (names of TIME_UNITS) and the one the
#                 page opens in
#   lengths       NULL for the app's own plot lengths (tdmEngineOwnLengths():
#                 stanpumpR's MAX_TIMES, ending in days and in weeks at
#                 `longest`), or a list, by unit, of the lengths this
#                 edition's plot may have, minutes.  The longest of each
#                 unit's is `longest` itself, or the edition is refused: a
#                 unit whose plot ends sooner sets aside a level that another
#                 unit fits
#   longest       the latest time a level may have and a target be held to,
#                 minutes (bayesianLongest(), R/bayesian.R)
#   ahead         how far past the last dose or level the plot runs at least,
#                 minutes: 0 for TDMEngineR's own rule, a tenth over.  A drug
#                 that takes months to settle is drawn months ahead, which is
#                 where the page shows the level is going
#   patient       the weight (kg), height (cm) and age (years) the page opens with
#   variability   the three sliders' starting values, CV per cent: clearance,
#                 volume, residual
#   variabilityStep  the sliders' step, per cent: between (the two
#                 between-patient sliders) and residual
#   variabilityNote, doseNote, levelNote  a sentence under the sliders, the
#                 doses grid and the levels grid, or NULL
#   levelUnit     NULL for the unit the drug's panel is titled in
#                 (tdmEngineConcentrationUnit()), or the words the levels grid
#                 asks for a level in
#   band          what the plot shades on the drug's panel, one of
#                 PLOT_TYPICAL_CHOICES: "Range", the therapeutic range from
#                 its lower edge to its upper, which is what TDMEngineR draws,
#                 its introduction says and stanpumpR's own plot opens with;
#                 or "Mid", 5% either side of the typical value.  TDMEngineR
#                 drew "Mid" until 2026-12-30 (Steven L. Shafer's "Fix
#                 TDMEngineR's plot band and level label"): a band a tenth of
#                 the typical value wide where the page promised the range,
#                 and for three of the 77 drugs offered a band partly outside
#                 the range it stood for, their typical value being the
#                 range's edge (heparinCPB's ACT shaded 456 to 504 s against a
#                 range of 480 to 600; humateP and vonicogAlfa 95 to 105 IU/dL
#                 against 50 to 100)
#   scheduleStep  NULL for the schedule's own default dose step, or this
#                 edition's (the size of a tablet's half, say)
#   scheduleLevels  NULL for the schedule's own default time between levels,
#                 or this edition's, minutes (one of TDM_SCHEDULE_LEVEL_TIMES)
#   examples      NULL, or a list of cases the page can load, each a list of
#                 id, label, summary, patient, doses and levels, with times in
#                 minutes (tdmEngineScenarioExample() makes one of a stanpumpR
#                 teaching scenario)
#   about         NULL, or tags shown above the intended-use statement
#   summary       NULL, or function(fit, drug, DT) giving tags shown under the
#                 estimate
tdmEngineEdition <- function(name = "TDMEngineR", drug = NULL,
                             intro = c("Enter the drug, the patient, the doses given and the levels measured. ",
                                       "The plot shows the model's prediction, this patient's, the levels and, ",
                                       "where the drug has one, the therapeutic range."),
                             units = names(TIME_UNITS), unit = "hours",
                             lengths = NULL, longest = BAYES_MAX_TIME, ahead = 0,
                             patient = list(weight = 70, height = 170, age = 40),
                             variability = list(clearance = BAYES_PK_VARIABILITY_DEFAULT,
                                                volume = BAYES_VOLUME_VARIABILITY_DEFAULT,
                                                residual = BAYES_RESIDUAL_VARIABILITY_DEFAULT),
                             variabilityStep = list(between = BAYES_PK_VARIABILITY_STEP,
                                                    residual = BAYES_RESIDUAL_VARIABILITY_STEP),
                             variabilityNote = NULL, doseNote = NULL, levelNote = NULL,
                             levelUnit = NULL, band = "Range", scheduleStep = NULL,
                             scheduleLevels = NULL, examples = NULL, about = NULL,
                             summary = NULL) {
  units <- intersect(names(TIME_UNITS), units)
  stopifnot(is.character(name), length(name) == 1, nzchar(name),
            is.null(drug) || (is.character(drug) && length(drug) == 1 && nzchar(drug)),
            length(units) > 0, isTRUE(unit %in% units),
            is.null(lengths) || all(units %in% names(lengths)),
            # an edition's own lengths end, in every unit, at its longest time:
            # ending sooner in one unit shows less of a case there than in
            # another, and sets aside a level the other fits (Devin's review
            # of PR 1483, where the weekly lengths ended five days early)
            is.null(lengths) || all(vapply(lengths, function(x)
              is.numeric(x) && length(x) > 0 && all(is.finite(x)) &&
                abs(max(x) - bayesianLongest(longest)) < 1e-6, logical(1))),
            is.character(band), length(band) == 1, band %in% PLOT_TYPICAL_CHOICES,
            is.numeric(ahead), length(ahead) == 1, is.finite(ahead), ahead >= 0,
            is.null(summary) || is.function(summary))
  list(name = name, drug = drug, intro = intro, units = units, unit = unit,
       lengths = lengths, longest = bayesianLongest(longest), ahead = ahead, patient = patient,
       variability = variability, variabilityStep = variabilityStep,
       variabilityNote = variabilityNote, doseNote = doseNote, levelNote = levelNote,
       levelUnit = levelUnit, band = band, scheduleStep = scheduleStep,
       scheduleLevels = scheduleLevels,
       examples = examples, about = about, summary = summary)
}

# The plot lengths an edition offers in a unit, minutes: its own, or the
# app's (tdmEngineOwnLengths()) to the edition's longest time
tdmEngineLengths <- function(edition, unit) {
  unit <- validTimeUnit(unit)
  own <- edition$lengths[[unit]]
  if (is.null(own)) tdmEngineOwnLengths(unit, edition$longest) else sort(own)
}

# The app's own plot lengths in a unit, minutes: stanpumpR's (MAX_TIMES), and
# in the units that plot days and weeks ending at the longest time a level may
# have.  stanpumpR's weekly lengths end at 52 weeks, day 364, a day short of
# the year its daily lengths and the update reach (BAYES_MAX_TIME), so until
# 2026-12-30 a level entered for day 365 was fitted while the page was in days
# and set aside, "after the end of the plot (52 weeks)", once it was in weeks,
# and Suggest a schedule refused there a target held to day 365 that it took
# in days (Steven L. Shafer's "Fix three TDMEngineR display and plot-length
# flaws"; the flaw Devin's review of PR 1483 found in AmiodaroneR, five days
# wide there and one here).  The year is one length more, after the 52 weeks:
# a case the 52 weeks hold with a tenth over is drawn as it was.  In days the
# lengths already end at the year and do not change.  Minutes and hours plot
# a day at most, deliberately (the page says to set the times to days), and
# are stanpumpR's own.
tdmEngineOwnLengths <- function(unit, longest = BAYES_MAX_TIME) {
  unit <- validTimeUnit(unit)
  lengths <- MAX_TIMES[[unit]]$times
  if (max(lengths) < MINS_PER_WEEK) return(lengths)
  sort(unique(c(lengths[lengths < longest - 1e-6], longest)))
}

# One of a stanpumpR teaching scenario as a case an edition's page can load:
# the patient, the doses and the measured levels, with times in minutes and
# levels in the drug's own units, as the scenario holds them.  NULL where the
# scenario is not one of `drug` alone, so an edition cannot load another
# drug's case into its page, and NULL where its patient has a covariate the
# page cannot be given (tdmEngineExampleCovariates()), so that no example is
# fitted to another patient than its scenario's.
tdmEngineScenarioExample <- function(id, drug, label = NULL) {
  s <- tryCatch(helpScenarioById(id), error = function(e) NULL)
  if (is.null(s) || nrow(s$doses) == 0 || any(as.character(s$doses$Drug) != drug)) return(NULL)
  covariates <- tdmEngineExampleCovariates(s$patient, drug)
  if (is.null(covariates)) return(NULL)
  levels <- s$measurements[as.character(s$measurements$Drug) == drug, c("Time", "Concentration"),
                           drop = FALSE]
  list(id = id, label = if (is.null(label)) s$title else label, summary = s$summary,
       patient = s$patient[c("weight", "height", "age", "sex", "adjustToFFM")],
       covariates = covariates,
       doses = s$doses[, c("Time", "Dose", "Units"), drop = FALSE],
       levels = levels)
}

# The covariates of a scenario's patient that the drug's model reads
# (tdmEngineCovariates()), as the page's own fields hold them, named by field:
# a choice as its value, pulmonary hypertension as "yes" or "no", Pregnant as
# TRUE or FALSE, and a laboratory field (TDM_EXAMPLE_NUMBER_FIELDS) the
# scenario leaves blank as NA, which empties the page's.  Loading the case
# sets each (tdmEngineServer()), so that the case is fitted to the scenario's
# patient whatever the page held before: voriconazole's teaching case is an
# intermediate CYP2C19 metabolizer, and loaded as the page's default, a normal
# one, it would be another patient.
#
# NULL where the scenario gives a laboratory field a NUMBER.  That number is
# in the model's units and the page's field in whichever units the page is
# showing, and writing it there is not built; such a scenario is not offered
# as an example rather than loaded without its creatinine.
tdmEngineExampleCovariates <- function(patient, drug) {
  out <- list()
  for (field in tdmEngineCovariates(drug)) {
    value <- patient[[field]]
    if (field %in% TDM_EXAMPLE_NUMBER_FIELDS) {
      if (length(value) > 0 && !all(is.na(value))) return(NULL)
      out[[field]] <- NA_real_
    } else if (identical(field, "pregnant")) {
      out[[field]] <- isTRUE(value)
    } else if (identical(field, "pulmonaryHypertension")) {
      out[[field]] <- if (isTRUE(value)) "yes" else "no"
    } else if (is.character(value) && length(value) == 1 && !is.na(value) && nzchar(value)) {
      out[[field]] <- value
    }
  }
  out
}

# The time unit a case needs: `unit`, the one the page is in, where its
# longest plot holds the case's last dose or level, else the first of the
# edition's units whose plot does.  TDMEngineR opens in hours, whose plot
# ends at a day, and a teaching case of a week loaded there had its level set
# aside, "after the end of the plot (1 day)" (seen in a browser, 2026-12-31),
# so loading a case moves the page to the unit it needs.  AmiodaroneR's units
# hold every case it has, and it is never moved.
tdmEngineExampleUnit <- function(example, edition, unit) {
  times <- suppressWarnings(as.numeric(c(example$doses$Time, example$levels$Time)))
  last <- max(times[is.finite(times)], 0)
  holds <- function(u) max(tdmEngineLengths(edition, u)) >= last - 1e-6
  if (unit %in% edition$units && holds(unit)) return(unit)
  for (u in edition$units) if (holds(u)) return(u)
  unit
}

# Every stanpumpR teaching scenario of `drug` alone that carries measured
# levels, as examples for the drug's page: the cases written to teach its
# monitoring.  A scenario added to R/help-scenarios.R joins by itself.
tdmEngineDrugExamples <- function(drug) {
  scenarios <- tryCatch(helpScenarios(), error = function(e) list())
  examples <- list()
  for (s in scenarios) {
    m <- s$measurements
    if (!is.data.frame(m) || nrow(m) == 0 || !any(as.character(m$Drug) == drug)) next
    example <- tdmEngineScenarioExample(s$id, drug)
    if (!is.null(example) && nrow(example$levels) > 0) examples <- c(examples, list(example))
  }
  examples
}

# An example's rows as the page keeps them (tdmEngineServer()'s keptDoses and
# keptLevels): Time in minutes, the dose as the text a grid would hold, the
# level in the drug's own units
tdmEngineExampleRows <- function(example) {
  text <- function(x) format(as.numeric(x), scientific = FALSE, trim = TRUE, drop0trailing = TRUE)
  doses <- data.frame(Time = as.numeric(example$doses$Time),
                      Dose = vapply(example$doses$Dose, text, character(1)),
                      Units = as.character(example$doses$Units), stringsAsFactors = FALSE)
  levels <- if (is.null(example$levels) || nrow(example$levels) == 0) NULL
            else data.frame(Time = as.numeric(example$levels$Time),
                            Concentration = as.numeric(example$levels$Concentration),
                            stringsAsFactors = FALSE)
  list(doses = doses, levels = levels)
}

# ---- Which drugs (decision 2) --------------------------------------------

# The drugs TDMEngineR offers: those with a therapeutic range DRAWN
# (inst/extdata/therapeuticRanges.csv, band_status "drawn" or
# "drawn_on_metabolite"), and those with a dosing target RECORDED in its
# place (inst/extdata/tdmTargets.csv, R/tdmTargets.R), that a user can dose
# and that are offered on their own (visibleDrugNames(): a Category, not a
# model candidate, not illicit).
#
# A drawn range is the schedule's default target (decision 2).  A drug whose
# target a band cannot carry is reached by its recorded target, the "others
# in later" path of that decision: vancomycin, dosed to an area under the
# curve over 24 hours, since 2027-01-01 (Steven L. Shafer, asked what to do
# for vancomycin, which the page did not offer: "Offer it in TDMEngineR").
# Such a drug's panel shades no range (tdmEngineBand()) and the page says
# what it is dosed to (tdmEngineTargetNote()).  Methotrexate's course, whose
# area is typed by the clinician, is still not in this set.  Warfarin and
# phenytoin are in it: their Bayesian update works today, and their schedule
# is greyed until step 2 of the review (decision 4), which phase 2 handles.
tdmEngineDrugChoices <- function(drugDefaults = getDrugDefaultsGlobal()) {
  sort(intersect(union(tdmEngineRangeDrugs(), tdmTargetDrugs()),
                 visibleDrugNames(FALSE, drugDefaults)))
}

# The drugs with a therapeutic range drawn, on their own row or a metabolite's
tdmEngineRangeDrugs <- function() {
  tr <- therapeuticRanges()
  unique(as.character(tr$drug[tr$band_status %in% c("drawn", "drawn_on_metabolite")]))
}

# Is the drug offered through a recorded target alone, with no therapeutic
# range drawn?  (Vancomycin.)
tdmEngineTargetOnly <- function(drug) {
  is.character(drug) && length(drug) == 1 && !is.na(drug) &&
    !drug %in% tdmEngineRangeDrugs() && !is.null(tdmTarget(drug))
}

# What the plot shades on a drug's panel: the edition's band, and nothing for
# a drug offered through a recorded target (tdmEngineTargetOnly()).  The band
# the Drug Library holds for such a drug is not a therapeutic range
# (vancomycin's is free drug at the MBC of the common pathogens), and on a
# monitoring page a shaded band reads as the range to keep a level in.
tdmEngineBand <- function(edition, drug) {
  if (tdmEngineTargetOnly(drug)) "none" else edition$band
}

# What the page says, under the estimate, of a drug offered through a
# recorded target: what the drug is dosed to, with the band in the units the
# page shows and where it was read, that Suggest a schedule starts from it,
# and that no range is shaded.  NULL for every other drug.  `unitText` is the
# drug's concentration unit as the page shows it.
tdmEngineTargetNote <- function(drug, drugDefaults = getDrugDefaultsGlobal(),
                                unitText = tdmEngineConcentrationUnit(drug, drugDefaults)) {
  if (!tdmEngineTargetOnly(drug)) return(NULL)
  target <- tdmScheduleTargetDefault(drug, drugDefaults)
  if (!isTRUE(is.finite(target$value))) return(NULL)
  reading <- names(TDM_SCHEDULE_METRICS)[match(target$metric, TDM_SCHEDULE_METRICS)]
  reading <- paste0(tolower(substr(reading, 1, 1)), substring(reading, 2))
  units <- paste0(unitText, if (target$metric %in% c("auc", "auc24")) " \u00D7 h" else "")
  band <- if (is.finite(target$lower) && is.finite(target$upper))
    paste0(tdmScheduleShown(target$lower), " to ", tdmScheduleShown(target$upper), " ", units)
  else paste0(tdmScheduleShown(target$value), " ", units)
  paste0(drug, " is dosed to its ", reading, ", ", band, " (", target$source,
         "), which Suggest a schedule starts from. No therapeutic range is shaded on the plot: ",
         "the target is not a concentration to keep a level in.")
}

# The unit a level of the drug is entered in, as the levels grid's column
# names it: the unit the drug's panel is titled in (plottedUnitText():
# "mcg/ml", "ng/ml", "IU/dL", and for warfarin "INR", for heparinCPB
# "ACT (s)"), which is also what stanpumpR's own panel asks a measured
# concentration in and what this page's schedule dialog names its target in.
# With the units used outside the United States (R/internationalUnits.R) it
# is that panel's title there: "mg/L", or for a drug reported in molar units
# micromol/L or nmol/L.  One function gives both, so the column and the panel
# cannot name two units for one number.
#
# Until 2026-12-30 the United States' label was the library's own CODE for the
# unit (drugDefaults$Concentration.Units), which is not a unit: the column
# read "Level (mcg)" for a level in mcg/mL, "Level (ng)" for ng/mL,
# "Level (IUdL)" for IU/dL and "Level (mgdL)" for mg/dL (Steven L. Shafer's
# "Fix TDMEngineR's plot band and level label").
tdmEngineConcentrationUnit <- function(drug, drugDefaults = getDrugDefaultsGlobal(),
                                       international = FALSE) {
  u <- as.character(drugDefaults$Concentration.Units[drugDefaults$Drug == drug])
  if (length(u) == 0 || is.na(u[1]) || !nzchar(u[1])) return("concentration")
  internationalConcentration(u[1], drug, isTRUE(international))$label
}

# The drug's dose units (a vector, grouped by route) and the default, as the
# doses grid offers them.  getDrugDefaultsGlobal() has already expanded the
# comma-separated Units column into a vector per drug (drugUnitsExpand()).
tdmEngineDoseUnits <- function(drug, drugDefaults = getDrugDefaultsGlobal()) {
  i <- which(drugDefaults$Drug == drug)
  if (length(i) != 1) return(list(units = character(0), default = ""))
  units <- drugDefaults$Units[[i]]
  if (!is.character(units)) units <- as.character(units)
  default <- as.character(drugDefaults$Default.Units[i])
  if (is.na(default) || !nzchar(default) || !default %in% units)
    default <- if (length(units)) units[1] else ""
  list(units = units, default = default)
}

# ---- The patient's covariate fields --------------------------------------

# The Patient Profile fields TDMEngineR shows for a drug: only those the
# drug's model reads (helpDrugDeclares()), as stanpumpR's relevantFields()
# decides, plus weight, height, age and sex, which every model reads and
# which the page shows always.  Each covariate field's input is built by
# tdmEngineCovariateInput().  osmolality, opioidTolerance and the clotting
# factors are not among the drawn-range drugs' covariates, so phase 1 does
# not build inputs for them; if one is ever needed it is added here.
TDM_COVARIATE_FIELDS <- c("creatinine", "albumin", "ast", "gestationalAge",
                          "cyp2d6", "cyp2c19", "cyp2c9", "cyp2b6", "vkorc1", "cyp4f2",
                          "pulmonaryHypertension", "heartFailure", "infection", "race", "ethnicity",
                          "pregnant")

# The covariate fields a drug's model reads, in TDM_COVARIATE_FIELDS order.
tdmEngineCovariates <- function(drug) {
  Filter(function(arg) helpDrugDeclares(drug, arg), TDM_COVARIATE_FIELDS)
}

# One covariate field's Shiny input, with the id "tdmCov_<field>".  A
# numeric field is left blank (NULL to the model, its assumed-normal value);
# a categorical field opens at its model default.
tdmEngineCovariateInput <- function(field, international = FALSE) {
  id <- paste0("tdmCov_", field)
  label <- if (field %in% names(PATIENT_FIELD_LABELS)) PATIENT_FIELD_LABELS[[field]]
           else if (field == "pregnant") "Pregnant (third trimester)"
           else field
  switch(field,
    # The creatinine and the albumin are asked for in the units the page is
    # set to (R/internationalUnits.R); tdmEnginePatient() reads them back in
    # the units every model reads, mg/dL and g/dL
    creatinine = local({
      f <- internationalPatientField("creatinine", international)
      shiny::numericInput(id, f$label, NA, min = f$min, max = f$max, step = f$step)
    }),
    albumin    = local({
      f <- internationalPatientField("albumin", international)
      shiny::numericInput(id, f$label, NA, min = f$min, max = f$max, step = f$step)
    }),
    ast        = shiny::numericInput(id, "Serum AST (U/L)", NA, min = MIN_AST, max = MAX_AST),
    gestationalAge = shiny::numericInput(id, "Gestational age at birth (weeks)", NA,
                                         min = 20, max = 45),
    cyp2d6  = shiny::selectInput(id, label, CYP2D6_VALUES,  selected = CYP2D6_DEFAULT),
    cyp2c19 = shiny::selectInput(id, label, CYP2C19_VALUES, selected = CYP2C19_DEFAULT),
    cyp2c9  = shiny::selectInput(id, label, CYP2C9_VALUES,  selected = CYP2C9_DEFAULT),
    cyp2b6  = shiny::selectInput(id, label, CYP2B6_VALUES,  selected = CYP2B6_DEFAULT),
    vkorc1  = shiny::selectInput(id, label, VKORC1_VALUES,  selected = VKORC1_DEFAULT),
    cyp4f2  = shiny::selectInput(id, label, CYP4F2_VALUES,  selected = CYP4F2_DEFAULT),
    pulmonaryHypertension = shiny::selectInput(id, label, c(No = "no", Yes = "yes"), selected = "no"),
    heartFailure = shiny::selectInput(id, label, c(No = "no", Yes = "yes"), selected = "no"),
    infection = shiny::selectInput(id, label, INFECTION_LABELS, selected = INFECTION_DEFAULT),
    race      = shiny::selectInput(id, label, RACE_LABELS, selected = RACE_DEFAULT),
    ethnicity = shiny::selectInput(id, label, ETHNICITY_LABELS, selected = ETHNICITY_DEFAULT),
    pregnant  = shiny::checkboxInput(id, label, FALSE),
    NULL)
}

# The patient list recalculatePK() wants, from the page's inputs: the four
# fields every model reads, then each covariate the chosen drug reads, read
# from "tdmCov_<field>".  A blank numeric field is NULL (the model's
# assumed-normal value); "pulmonaryHypertension" and "heartFailure" are read
# as logicals.  Only
# the keys recalculatePK() accepts are returned.
tdmEnginePatient <- function(input, drug, international = FALSE) {
  # `international`: TRUE for the units used outside the United States, or a
  # function of the input ID giving the unit of the number that field holds
  # (internationalFieldTracker(), which lags the box by the browser's round
  # trip after a conversion)
  unitOf <- function(id) if (is.function(international)) isTRUE(international(id)) else isTRUE(international)
  num <- function(x) { v <- suppressWarnings(as.numeric(x)); if (length(v) == 1 && is.finite(v)) v else NULL }
  orElse <- function(x, default) if (is.null(x)) default else x
  patient <- list(
    weight = orElse(num(input$tdmWeight), 70),
    height = orElse(num(input$tdmHeight), 170),
    age    = orElse(num(input$tdmAge), 40),
    sex    = if (identical(input$tdmSex, "female")) "female" else "male",
    adjustToFFM = !isFALSE(input$tdmAdjustToFFM))
  for (field in tdmEngineCovariates(drug)) {
    v <- input[[paste0("tdmCov_", field)]]
    patient[[field]] <- switch(field,
      # typed in the units the field asked for (R/internationalUnits.R)
      creatinine = labEntered(num(v), "creatinine", unitOf(paste0("tdmCov_", field))),
      albumin = labEntered(num(v), "albumin", unitOf(paste0("tdmCov_", field))),
      ast = , gestationalAge = num(v),
      pulmonaryHypertension = , heartFailure = identical(v, "yes"),
      pregnant = isTRUE(v),
      if (is.character(v) && length(v) == 1 && nzchar(v)) v else NULL)
  }
  patient[!vapply(patient, is.null, logical(1))]
}

# ---- The fit (Shiny-free; the alignment surface the tests pin) -----------

#' TDMEngineR's Bayesian update for one case
#'
#' Builds the drug's prior pharmacokinetics from the patient's covariates
#' (recalculatePK()), then, if there are measured levels, the maximum a
#' posteriori clearance and volume (bayesianUpdateDrugs()).  It is exactly
#' what stanpumpR's \code{bayesUpdate()} does for a one-drug case at normal
#' physiology -- TDMEngineR has no physiology sliders (decision 7) -- so the
#' two give the same numbers (test-tdm-engine-app.R).
#'
#' @param drug the drug name (one of \code{tdmEngineDrugChoices()}).
#' @param patient a named list of covariates for \code{recalculatePK()}:
#'   weight, height, age, sex and any the drug's model reads.
#' @param DT the dose table (Drug, Time in minutes, Dose, Units).
#' @param ET the event table, or NULL.
#' @param observations the measured levels (Drug, Time in minutes,
#'   Concentration), or NULL.
#' @param pkVariability,volumeVariability,residualVariability the CVs (per
#'   cent) of the clearance factor, the volume factor and the within-patient
#'   residual.
#' @param maximum the plot length in minutes: a level after it is set aside.
#' @param drugDefaults the drug library.
#' @param longest the latest time a level may have, minutes: a year
#'   (\code{BAYES_MAX_TIME}) unless an edition of the page names its own, as
#'   AmiodaroneR does (\code{bayesianUpdateDrugs(longest =)}).
#' @returns the list \code{bayesianUpdateDrugs()} returns (drugs, fits,
#'   problems, failed, cache), with \code{priors} added: the drugs before the
#'   update.  Without levels, \code{drugs} is \code{priors}.
#' @keywords internal
tdmEngineFit <- function(drug, patient, DT, ET = NULL, observations = NULL,
                         pkVariability = BAYES_PK_VARIABILITY_DEFAULT,
                         volumeVariability = BAYES_VOLUME_VARIABILITY_DEFAULT,
                         residualVariability = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
                         maximum = NULL, drugDefaults = getDrugDefaultsGlobal(),
                         longest = BAYES_MAX_TIME) {
  buildPK <- function(doseTable, individual = NULL)
    do.call(recalculatePK, c(list(NULL, drugDefaults, doseTable), patient,
                             list(individual = individual)))
  priors <- buildPK(DT)
  obs <- bayesianObservations(observations)
  if (nrow(obs) == 0 || is.null(DT) || nrow(DT) == 0)
    return(list(priors = priors, drugs = priors, fits = list(),
                problems = character(0), failed = list(), cache = list()))
  result <- bayesianUpdateDrugs(
    priors, DT, ET, obs,
    pkVariability = pkVariability,
    volumeVariability = volumeVariability,
    residualVariability = residualVariability,
    # The rebuild is the single drug at the patient's covariates, as
    # stanpumpR's rebuild is but without the physiology step it has no sliders
    # for.  One drug per case (decision 1) means there is never an interacting
    # PAIR, but the antiseizure interactions are left ON to match stanpumpR
    # (whose Graph Option is on by default for carbamazepine): a non-antiseizure
    # drug has no interacting partner so the setting is a no-op, while
    # carbamazepine's own autoinduction is applied in the fit as the app applies
    # it (Shafer, 2026-12-16, on Devin/CodeRabbit's PR #1350 finding; the
    # earlier "no antiseizure interactions" overlooked carbamazepine's
    # self-induction).  Its schedule is then refused as nonlinear (below).
    rebuild = function(d, individual)
      buildPK(DT[DT$Drug == d, , drop = FALSE], individual)[[d]],
    antiseizureInteractions = TRUE,
    maximum = maximum,
    longest = longest)
  result$priors <- priors
  result
}

# The estimate in words for the drug, from a fit: "Clearance x 0.81, volume
# x 0.78 (from 3 levels)", or NULL where the drug was not updated.  Read from
# the updated entry's $bayesian (clearance, volume, n), which
# bayesianUpdateDrugs() writes.
tdmEngineEstimateText <- function(fit, drug) {
  b <- fit$drugs[[drug]]$bayesian
  if (is.null(b) || is.null(b$clearance) || is.null(b$volume)) return(NULL)
  sprintf("Clearance x %.2f, volume x %.2f (from %d %s).",
          b$clearance, b$volume, b$n, ngettext(b$n, "level", "levels"))
}

# ---- The grids' canonical rows -------------------------------------------

# The rows to seed a grid with, re-expressing the kept times (which are held in
# MINUTES, the display-unit-independent source of truth) in the current display
# unit and padding with blank rows for editing room.  `kept` is the stored
# data.frame (its Time column in minutes, the others as strings) or NULL;
# `blank` is one blank row with the grid's columns.  This is what lets a change
# of display unit re-express the entered doses and levels instead of rebuilding
# the grids from blank and losing them (Devin, PR #1350).
#
# The time is written by minutesToDisplayTime() and read back by
# minutesInUnit() (tdmEngineGridMinutes()), stanpumpR's own pair, of which a
# kept time is a fixed point.  A grid drawn again sends its rows back, so with
# format()'s seven digits a time that is no whole number in the new unit came
# back changed: day 100 shown in weeks returned as day 99.99997, and a level
# at the last day a case may hold, day 1,825 of AmiodaroneR, as day 1,825.0001,
# past the end, where it was set aside (Devin's review of PR 1483).
tdmEngineGridData <- function(kept, unit, blank, minRows = 4L) {
  if (is.null(kept) || nrow(kept) == 0)
    return(blank[rep(1L, minRows), , drop = FALSE])
  kept <- kept[, names(blank), drop = FALSE]
  kept$Time <- minutesToDisplayTime(suppressWarnings(as.numeric(kept$Time)), unit)
  pad <- max(minRows - nrow(kept), 1L)
  rbind(kept, blank[rep(1L, pad), , drop = FALSE], make.row.names = FALSE)
}

# A grid's Time column, as typed in `unit`, in minutes: minutesInUnit(), so
# that a time tdmEngineGridData() wrote is read back as it was kept
tdmEngineGridMinutes <- function(time, unit)
  minutesInUnit(suppressWarnings(as.numeric(time)), unit)

# Like tdmEngineGridData() but for the levels grid, whose kept Concentration is
# in the drug's OWN units: `concFactor` (concentrationFactor()) re-expresses it
# in the display unit (drug-own * factor, the inverse of concentrationEntered()),
# as the kept Time (minutes) is re-expressed in the display time unit.  So the
# SI box and the time unit both re-draw the levels without changing them.
tdmEngineLevelsGridData <- function(kept, unit, concFactor, minRows = 4L) {
  blank <- data.frame(Time = "", Concentration = "", stringsAsFactors = FALSE)
  if (is.null(kept) || nrow(kept) == 0)
    return(blank[rep(1L, minRows), , drop = FALSE])
  shownIn <- function(x, div) vapply(x, function(v) {
    if (!is.finite(v)) return("")
    format(signif(v / div, 6), scientific = FALSE, trim = TRUE)
  }, character(1))
  out <- data.frame(
    Time = minutesToDisplayTime(suppressWarnings(as.numeric(kept$Time)), unit),
    Concentration = shownIn(suppressWarnings(as.numeric(kept$Concentration)), 1 / concFactor),
    stringsAsFactors = FALSE)
  pad <- max(minRows - nrow(out), 1L)
  rbind(out, blank[rep(1L, pad), , drop = FALSE], make.row.names = FALSE)
}

# ---- The plot length and the time axis -----------------------------------

# The plot length in minutes: the smallest of the unit's lengths
# (tdmEngineOwnLengths()) that holds the last dose or level with a tenth
# over, or the longest.  DT and observations carry their times in minutes
# already.
tdmEngineMaximum <- function(DT, observations, unit, lengths = NULL, ahead = 0) {
  unit <- validTimeUnit(unit)
  times <- suppressWarnings(as.numeric(c(DT$Time, observations$Time)))
  times <- times[is.finite(times)]
  last <- if (length(times)) max(times, 0) else 0
  # An edition whose drug is taken for years names longer lengths of its own
  # (tdmEngineLengths()), and how far ahead of the last entry its plot runs
  if (is.null(lengths)) lengths <- tdmEngineOwnLengths(unit)
  fit <- lengths[lengths >= max(last * 1.1, last + ahead)]
  if (length(fit)) fit[1] else max(lengths)
}

# The step between the time axis's ticks, minutes.  Up to stanpumpR's longest
# plot it is stanpumpR's own (axisTimeStep()), so a case drawn here and there
# is ticked alike; past it, where only an edition with longer lengths goes,
# the first of TDM_LONG_AXIS_STEPS that keeps the ticks few.  Between the two
# is the year in weeks, a day longer than stanpumpR's 52 weeks: a plot less
# than one tick longer than stanpumpR's longest keeps that plot's ticks, so
# the year is ticked every four weeks to week 52 as the 52 weeks are, where
# the long steps would tick it every eight.
tdmEngineAxisStep <- function(maximum, unit) {
  unit <- validTimeUnit(unit)
  standard <- MAX_TIMES[[unit]]
  top <- which.max(standard$times)
  if (maximum <= standard$times[top] + 1e-6) return(axisTimeStep(0, maximum, unit))
  if (maximum < standard$times[top] + standard$steps[top] - 1e-6) return(standard$steps[top])
  steps <- TDM_LONG_AXIS_STEPS[[unit]]
  if (is.null(steps)) return(axisTimeStep(0, maximum, unit))
  fits <- steps[maximum / steps <= TDM_LONG_AXIS_MAX_TICKS]
  if (length(fits)) fits[1] else max(steps)
}

# ---- The schedule (phase 2) ----------------------------------------------

# Why a schedule cannot be suggested for the drug, or NULL.  It is
# stanpumpR's own rule (tdmScheduleDrugProblem(): a drug with a rate or
# repeated-dose unit, linear in its dose), read from the fit's own entry so
# the two apps agree.  For warfarin and phenytoin the reason carries the
# pointer to step 2 of the Bayesian review (decision 4): their update works
# today, but the clearance/volume fit forecasts the wrong response to a dose
# change, so the schedule waits for the mechanism-specific parameterization.
tdmEngineScheduleStep2 <- paste(
  "It will be schedulable once the Bayesian update fits its mechanism",
  "directly (warfarin: clearance and EC50; phenytoin: Vmax and Km).")

tdmEngineScheduleEligibility <- function(fit, drug) {
  if (is.null(fit) || inherits(fit, "tdmError")) return("Enter a drug and at least one dose first.")
  entry <- fit$drugs[[drug]]
  why <- tdmScheduleDrugProblem(drug, entry)
  if (is.null(why)) return(NULL)
  if (drug %in% c("warfarin", "phenytoin")) why <- paste(why, tdmEngineScheduleStep2)
  why
}

# The schedule form's default entries, seeded from the fit's drug, the doses
# and the levels (tdmScheduleDefaults(), the same the stanpumpR dialog uses).
tdmEngineScheduleDefaults <- function(fit, drug, DT, observations, maximum,
                                      drugDefaults = getDrugDefaultsGlobal(), given = list(),
                                      levelsAsUsed = FALSE, longest = BAYES_MAX_TIME) {
  entry <- fit$drugs[[drug]]
  levels <- if (is.null(observations)) numeric(0)
            else suppressWarnings(as.numeric(observations$Time[as.character(observations$Drug) == drug]))
  levels <- levels[is.finite(levels)]
  tdmScheduleDefaults(drug, entry, DT, levels, drugDefaults, maximum, given = given,
                      levelsAsUsed = levelsAsUsed, longest = longest)
}

# The schedule form's entries as an edition's page opens with them: the
# defaults, counted from the edition's own time between levels where it has
# one (the reach-by and hold-to times and the maintenance then follow from
# it), within the edition's longest time, and with its own dose step (the
# half of a tablet, where the default follows the size of the dose running).
# TDMEngineR's edition has neither, so its entries are the defaults.
tdmEngineScheduleSeed <- function(edition, fit, drug, DT, observations, maximum,
                                  drugDefaults = getDrugDefaultsGlobal()) {
  seed <- tdmEngineScheduleDefaults(
    fit, drug, DT, observations, maximum, drugDefaults, longest = edition$longest,
    given = if (is.null(edition$scheduleLevels)) list() else list(levels = edition$scheduleLevels))
  if (!is.null(edition$scheduleStep)) seed$step <- edition$scheduleStep
  seed
}

# The schedule form, a tagList for the modal, mirroring the stanpumpR dialog's
# (tdmScheduleServer()'s renderUI) but for one fixed drug, with the time
# between levels and the fewer-changes-or-closer control as plain selects
# (TDMEngineR does not load stanpumpR's app.js, which labels those sliders).
tdmEngineScheduleForm <- function(seed, entry, levels, format, reference, concUnits,
                                  longest = timeSliderRange(format[["unit"]])$max) {
  time <- function(m) minutesToEntryTime(m, format, reference)
  label <- function(what) paste0(what, " (", timeEntryUnitText(format), ")")
  pair <- function(a, b) shiny::fluidRow(shiny::column(6, a), shiny::column(6, b))
  offered <- tdmScheduleEntryUnits(entry)
  levelChoices <- stats::setNames(as.character(TDM_SCHEDULE_LEVEL_TIMES),
                                  tdmScheduleLevelLabel(TDM_SCHEDULE_LEVEL_TIMES))
  changeChoices <- stats::setNames(as.character(TDM_SCHEDULE_CHANGE_MISSES^2),
                                   tdmScheduleMissLabel(TDM_SCHEDULE_CHANGE_MISSES))
  # The fit status is read from the Bayesian update, not from the levels
  # entered: bayesianUpdateDrugs() sets aside a level at or before the drug's
  # first positive dose (and skips the drug if none remain), so the schedule
  # then runs on the population model.  entry$bayesian$n is the number of
  # levels the fit actually used; it is NULL when the drug was not updated, so
  # the form must not call a population schedule "individualized".  (Excluded
  # levels are at or before the first dose, i.e. the earliest, so when any
  # level was fitted the LAST entered level is one of them.)
  fitted <- entry$bayesian$n
  fitNote <- if (!is.null(fitted) && fitted >= 1)
      sprintf("Individualized to %d measured level%s; the last at %s.",
              fitted, if (fitted == 1) "" else "s", time(max(levels)))
    else if (length(levels))
      sprintf(paste("%d measured level%s entered, but none could individualize the fit",
                    "(a level at or before the first dose is set aside): the schedule is",
                    "for the model's typical patient."),
              length(levels), if (length(levels) == 1) "" else "s")
    else "No measured level: the schedule is for the model's typical patient."
  shiny::tagList(
    if (longest < MINS_PER_WEEK)
      shiny::tags$p(class = "small text-warning mb-2",
        paste0("In ", format[["unit"]], " the plot ends at ", tdmSchedulePlotEnd(longest),
               ": for a schedule over days, set Times are in to days.")),
    shiny::tags$p(class = "small mb-2", fitNote),
    pair(shiny::textInput("tdmSchStart", label("Start"), time(seed$start)),
         shiny::selectInput("tdmSchUnits", "Dose unit", offered, seed$units)),
    pair(shiny::selectInput("tdmSchLevels", "Time between levels", levelChoices,
                            selected = as.character(seed$levels)),
         shiny::textInput("tdmSchMaintenance", label("Maintenance from"), time(seed$maintenance))),
    shiny::tags$p(class = "small text-muted mt-n2", "The dose changes only where a level is drawn."),
    pair(shiny::selectInput("tdmSchMetric", "Target read as", TDM_SCHEDULE_METRICS, seed$target$metric),
         shiny::tagList(
           shiny::conditionalPanel("input.tdmSchMetric == 'after'",
             shiny::textInput("tdmSchAfter", "Hours after each dose",
                              tdmScheduleShown(seed$target$after / MINS_PER_HOUR))),
           shiny::conditionalPanel("input.tdmSchMetric == 'auc'",
             shiny::textInput("tdmSchAucFrom", label("Area from"), time(seed$aucFrom))))),
    shiny::conditionalPanel("input.tdmSchMetric == 'auc'",
      shiny::tags$p(class = "small text-muted",
        paste0("The area under the curve of the course, from its start to long after its end, in ",
               concUnits, " x hours: type the target and band in those units. Tick A course."))),
    shiny::fluidRow(
      shiny::column(4, shiny::textInput("tdmSchTarget", paste0("Target (", concUnits, ")"),
                                        tdmScheduleShown(seed$target$value))),
      shiny::column(4, shiny::textInput("tdmSchLower", "Band bottom", tdmScheduleShown(seed$target$lower))),
      shiny::column(4, shiny::textInput("tdmSchUpper", "Band top", tdmScheduleShown(seed$target$upper)))),
    # said only while the reading is of the kind the numbers are for
    if (!is.null(tdmScheduleTargetNote(seed$target)))
      shiny::conditionalPanel(tdmScheduleKindCondition("tdmSchMetric", seed$target$metric),
        shiny::tags$p(class = "small text-muted", tdmScheduleTargetNote(seed$target))),
    pair(shiny::textInput("tdmSchReachBy", label("Reach the target by"), time(seed$reachBy)),
         shiny::textInput("tdmSchHoldTo", label("Hold it to"), time(seed$holdTo))),
    shiny::checkboxInput("tdmSchCourse",
      "A course: stop the drug at the hold-to time (the last change is the last dose)",
      isTRUE(seed$course)),
    pair(shiny::textInput("tdmSchStep", "Round doses to (blank: no rounding)",
                          tdmScheduleShown(seed$step)),
         shiny::textInput("tdmSchMax", "Largest dose (blank: none)", "")),
    shiny::selectInput("tdmSchChange", "Fewer changes or closer to the target",
                       changeChoices, selected = as.character(TDM_SCHEDULE_CHANGE_COST)),
    shiny::tags$p(class = "small text-muted",
      "A rounded dose changes only where that brings the schedule closer to the target ",
      "than a steady miss of the size shown would cost."))
}

# ---- A drug's own page: its starting priors and its edition ---------------

# The three variability sliders' starting values for a drug, CV per cent: the
# drug's own where the variability registry has rows for it
# (pkVariabilityPrior(), R/pkVariability.R: inst/extdata/pkVariability.csv),
# and the general defaults, the medians of the library's models, where it has
# not.  So a drug whose variability is read into the registry opens with it at
# the next publish, with nothing here changed (Steven L. Shafer, 2026-12-31,
# asked whether a drug's page would expand by itself as variability is read:
# "Build it that way").
#
# A registry value is rounded to a whole per cent and held to what a slider
# can show, 1 to TDM_VARIABILITY_SLIDER_MAX; `capped` says where the top held
# it (amiodarone's volume, recorded as 105%).  A slider that starts at a
# registry value steps by 1, since such a value is seldom a multiple of the
# general step.
#
# Returns `variability` and `step` as tdmEngineEdition() takes them, and
# `own`, by slider, what the registry gave: its row (cv, parameter, printed,
# source, verification), the value `shown` and `capped`.  A registry that
# cannot be read gives the general defaults, a page being better opened at
# those than not at all; test-pk-variability.R holds the registry itself.
tdmEnginePriors <- function(drug) {
  shown <- list(clearance = BAYES_PK_VARIABILITY_DEFAULT,
                volume = BAYES_VOLUME_VARIABILITY_DEFAULT,
                residual = BAYES_RESIDUAL_VARIABILITY_DEFAULT)
  recorded <- tryCatch(pkVariabilityPrior(drug), error = function(e) NULL)
  own <- list()
  for (what in names(shown)) {
    row <- recorded[[what]]
    if (is.null(row) || !is.finite(row$cv)) next
    value <- min(max(round(row$cv), 1), TDM_VARIABILITY_SLIDER_MAX)
    shown[[what]] <- value
    own[[what]] <- c(row, list(shown = value, capped = round(row$cv) > TDM_VARIABILITY_SLIDER_MAX))
  }
  list(variability = shown, own = own,
       step = list(between = if (any(c("clearance", "volume") %in% names(own))) 1
                             else BAYES_PK_VARIABILITY_STEP,
                   residual = if ("residual" %in% names(own)) 1 else BAYES_RESIDUAL_VARIABILITY_STEP))
}

# The sentence under a drug's sliders: which values are the drug's own, where
# they were read, and which are the general ones
tdmEnginePriorNote <- function(drug, priors = tdmEnginePriors(drug)) {
  own <- priors$own
  words <- c(clearance = "between patients on clearance", volume = "between patients on volume",
             residual = "within a patient")
  if (length(own) == 0)
    return(paste0("These are TDMEngineR's general starting values, the medians of the models in ",
                  "stanpumpR's library: no variability of ", drug, "'s own model is recorded yet."))
  listed <- function(x) if (length(x) < 2) x
                        else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
  theirs <- vapply(names(own), function(what) sprintf("%d%% %s", own[[what]]$shown, words[[what]]),
                   character(1))
  general <- setdiff(names(words), names(own))
  capped <- names(own)[vapply(own, function(x) isTRUE(x$capped), logical(1))]
  sources <- unique(vapply(own, function(x) as.character(x$source), character(1)))
  paste0(
    "These start at ", drug, "'s own values: ", listed(unname(theirs)), ".",
    if (length(capped))
      paste0(" Recorded as ",
             listed(vapply(capped, function(what) sprintf("%d%% %s", round(own[[what]]$cv), words[[what]]),
                           character(1), USE.NAMES = FALSE)),
             "; a slider stops at ", TDM_VARIABILITY_SLIDER_MAX, "."),
    if (length(general))
      paste0(" No value of its own is recorded for the variability ", listed(unname(words[general])),
             ", which ", if (length(general) > 1) "start at the general values."
                         else "starts at the general value."),
    " Source: ", paste(sources, collapse = "; "), ".")
}

# What a drug's page says of its model, above the intended-use statement: the
# model is the library's, so its source, its parameters and its range are on
# its stanpumpR help page; and the way back to the page that offers every drug
tdmEngineDrugAbout <- function(drug, stanpumpRUrl = "https://stanpumpr.io/") {
  page <- paste0(sub("[?#].*$", "", stanpumpRUrl), "?help=drugs/",
                 utils::URLencode(drug, reserved = TRUE))
  shiny::tagList(
    shiny::h4("The model"),
    shiny::p(class = "small",
      if (tdmEngineTargetOnly(drug)) "The model and its source are stanpumpR's: "
      else "The model, its source and its therapeutic range are stanpumpR's: ",
      shiny::tags$a(href = page, target = "_blank", rel = "noopener noreferrer",
                    paste0(drug, " in stanpumpR's help"), .noWS = "after"), "."),
    shiny::p(class = "small",
      shiny::tags$a(href = "./", "TDMEngineR for another drug", .noWS = "after"), "."))
}

# The edition of the page for one of the drugs it offers, made from data: the
# drug fixed, its sliders at its own values where the registry has them
# (tdmEnginePriors()), its teaching cases as examples
# (tdmEngineDrugExamples()), and a link to its help page.  Everything else is
# TDMEngineR's own, so its fit and its schedule are TDMEngineR's at the same
# sliders.
tdmEngineDrugEdition <- function(drug, stanpumpRUrl = "https://stanpumpr.io/",
                                 drugDefaults = getDrugDefaultsGlobal()) {
  stopifnot(is.character(drug), length(drug) == 1, drug %in% tdmEngineDrugChoices(drugDefaults))
  priors <- tdmEnginePriors(drug)
  examples <- tdmEngineDrugExamples(drug)
  # The page opens in the unit its first teaching case needs, so that a drug
  # whose case runs a week opens in days; with no case, in TDMEngineR's own.
  # Claude's choice, a [decision] for Shafer.
  own <- tdmEngineEdition()
  unit <- if (length(examples)) tdmEngineExampleUnit(examples[[1]], own, own$unit) else own$unit
  tdmEngineEdition(
    name = paste0("TDMEngineR: ", drug),
    drug = drug,
    unit = unit,
    # a drug offered through a recorded target has no range to shade
    # (tdmEngineBand()); what it is dosed to is said under the estimate
    intro = c(paste0("Therapeutic drug monitoring for ", drug, ". "),
              "Enter the patient, the doses given and the levels measured. ",
              if (tdmEngineTargetOnly(drug))
                "The plot shows the model's prediction, this patient's and the levels."
              else c("The plot shows the model's prediction, this patient's, the levels and the ",
                     "therapeutic range.")),
    variability = priors$variability,
    variabilityStep = priors$step,
    variabilityNote = tdmEnginePriorNote(drug, priors),
    examples = if (length(examples)) examples else NULL,
    about = tdmEngineDrugAbout(drug, stanpumpRUrl))
}

# The editions written by hand, by drug, each a function of stanpumpR's
# address.  A drug link opens one of these where the drug has one, so
# "?drug=amiodarone" is AmiodaroneR's own page (R/amiodaroneApp.R), and
# tdmEngineDrugEdition()'s for every other drug.  A drug that deserves more
# than the data give it (its own time units, a longer case, a dose step, a
# summary) gets its edition here.
tdmEngineDrugEditions <- function() list(amiodarone = amiodaroneEdition)

# The edition a drug link opens for one of the drugs the page offers
tdmEngineLinkEdition <- function(drug, stanpumpRUrl = "https://stanpumpr.io/",
                                 drugDefaults = getDrugDefaultsGlobal()) {
  made <- tdmEngineDrugEditions()
  if (drug %in% names(made)) return(made[[drug]](stanpumpRUrl))
  tdmEngineDrugEdition(drug, stanpumpRUrl, drugDefaults)
}

# ---- The drug link ---------------------------------------------------------

# The drug an address names: NULL where it names none, the name as written
# where it names one, and NA where it names one in a way that cannot be read.
# `search` is the browser's own account of the page's address
# (session$clientData$url_search), so everything here is untrusted.
#
# The address is read pair by pair, each pair cut at its FIRST "=" into a
# name and a value, and each piece decoded on its own as Shiny decodes a
# query string (tdmEngineLinkDecode()).  The drug's pair is the one whose
# DECODED name is the parameter's, so "%64rug" is the parameter as "drug" is.
# Then:
#   - no such pair, or an empty value ("?drug="): no drug is named;
#   - the name given twice: unreadable;
#   - a value that cannot be decoded (an encoded NUL), or that is not valid
#     UTF-8: unreadable;
#   - a value with an "=" of its own: unreadable.
#
# Until the reviews of PR 1502 the whole address was handed to
# shiny::parseQueryString(), which went wrong three ways.  It cuts a pair at
# EVERY "=" and keeps the piece after the first, so
# "?drug=warfarin=tacrolimus" came back as warfarin and opened warfarin's
# page, for a value that is no drug's name (Devin, and CodeRabbit).  It fails
# as a whole when any piece cannot be decoded, so whether the address named a
# drug was then guessed from the letters "drug" in it, which "?%64rug=a%00b"
# does not have: that address opened the page with nothing said, where
# "?drug=a%00b" was called unreadable (CodeRabbit).  And for the same reason
# an unreadable value of ANOTHER parameter made a readable drug unreadable.
#
# An address longer than TDM_LINK_SEARCH_MAX is not cut into pairs at all, so
# that the work is bounded: it is unreadable where the letters of the
# parameter's name are in it, and otherwise no link.
tdmEngineLinkAsked <- function(search) {
  if (!is.character(search) || length(search) != 1 || is.na(search) || !nzchar(search))
    return(NULL)
  if (nchar(search, type = "bytes") > TDM_LINK_SEARCH_MAX)
    return(if (grepl(TDM_LINK_PARAMETER, search, fixed = TRUE, useBytes = TRUE)) NA_character_
           else NULL)
  pairs <- strsplit(sub("^[?]", "", search), "&", fixed = TRUE)[[1]]
  pairs <- pairs[nzchar(pairs)]
  if (length(pairs) == 0) return(NULL)
  cut <- regexpr("=", pairs, fixed = TRUE)
  keys <- ifelse(cut < 0, pairs, substr(pairs, 1, cut - 1))
  values <- ifelse(cut < 0, "", substring(pairs, cut + 1))
  names <- vapply(keys, tdmEngineLinkDecode, character(1), USE.NAMES = FALSE)
  mine <- which(!is.na(names) & names == TDM_LINK_PARAMETER)
  if (length(mine) == 0) return(NULL)
  if (length(mine) > 1) return(NA_character_)
  value <- values[mine]
  if (grepl("=", value, fixed = TRUE)) return(NA_character_)
  value <- tdmEngineLinkDecode(value)
  if (is.na(value)) return(NA_character_)
  value <- trimws(value)
  if (!nzchar(value)) return(NULL)
  value
}

# One piece of a query string, a name or a value with no "=" or "&" in it,
# decoded as shiny::parseQueryString() decodes it ("+" is a blank, "%64" a
# "d"), which is how every other reader of an address in the package reads
# one.  NA where it cannot be decoded (an encoded NUL stops the decoder) or
# is not valid UTF-8 once it is.  A piece with nothing to decode is itself.
tdmEngineLinkDecode <- function(piece) {
  if (!grepl("[%+]", piece, useBytes = TRUE))
    return(if (validUTF8(piece)) piece else NA_character_)
  decoded <- tryCatch(shiny::parseQueryString(paste0("k=", piece))[["k"]],
                      error = function(e) NA_character_)
  if (!is.character(decoded) || length(decoded) != 1 || is.na(decoded) || !validUTF8(decoded))
    return(NA_character_)
  decoded
}

# Whether a name asked for has the shape of a library name, which is the only
# kind the page shows back: letters and digits, at most TDM_LINK_NAME_MAX
tdmEngineLinkNameShaped <- function(asked)
  is.character(asked) && length(asked) == 1 && !is.na(asked) &&
    grepl(sprintf("^[A-Za-z][A-Za-z0-9]{0,%d}$", TDM_LINK_NAME_MAX - 1), asked)

# The one of `names` a name asked for is: itself, or the one that differs
# only in capitals.  NULL for none, and for a name that is not name-shaped.
# Nothing nearer than that is taken for the drug: a page for another drug
# than the one asked for is the failure a link must not have.
tdmEngineLinkMatch <- function(asked, names) {
  if (!tdmEngineLinkNameShaped(asked)) return(NULL)
  if (asked %in% names) return(asked)
  hit <- names[tolower(names) == tolower(asked)]
  if (length(hit) == 1) hit else NULL
}

# The drugs of `names` nearest a name asked for, nearest first, at most
# `most`: those the name is part of ("lithium" for lithiumCarbonate), then
# those a letter or two away ("tacrolimis"): one for a name of up to five
# letters, two up to eleven, three beyond.  `closer` asks for one letter
# fewer and no part-names, for a name the page can only mention, not open.
# Offered as links, never opened.
tdmEngineLinkSuggestions <- function(asked, names, most = TDM_LINK_SUGGESTIONS, closer = FALSE) {
  if (!tdmEngineLinkNameShaped(asked) || length(names) == 0) return(character(0))
  a <- tolower(asked)
  n <- tolower(names)
  apart <- as.numeric(utils::adist(a, n)[1, ])
  within <- if (nchar(a) <= 5) 1 else if (nchar(a) <= 11) 2 else 3
  if (closer) within <- max(within - 1, 1)
  part <- !closer & nchar(a) >= 3 &
    vapply(n, function(x) grepl(a, x, fixed = TRUE), logical(1), USE.NAMES = FALSE)
  starts <- part & startsWith(n, a)
  keep <- part | apart <= within
  rank <- ifelse(starts, 0, ifelse(part, 1, 2))
  found <- names[keep][order(rank[keep], apart[keep], names[keep])]
  utils::head(found, most)
}

# What the page says of a drug link it cannot open, as tags: the name was
# unreadable; or it is a drug of stanpumpR's library that this page does not
# offer; or it is no drug, with the nearest the page has as links and, where
# the nearest of all is one it does not offer, that said too ("cefazolim":
# cefazolin, which has no range drawn).  The name asked for is shown only
# where it is name-shaped, and as text.
tdmEngineLinkNotice <- function(asked, offered, drugDefaults = getDrugDefaultsGlobal(),
                                stanpumpRUrl = "https://stanpumpr.io/") {
  # (.noWS: a tag's children are written a line each, which a browser shows as
  # a blank, and a link here is followed by a comma, a full stop or a question
  # mark)
  linkTo <- function(name)
    shiny::tags$a(href = paste0("?", TDM_LINK_PARAMETER, "=", name), name, .noWS = "after")
  listed <- function(names) {
    parts <- list()
    for (i in seq_along(names))
      parts <- c(parts, list(linkTo(names[i])),
                 if (i < length(names) - 1) list(", ") else if (i == length(names) - 1) list(" or "))
    parts
  }
  notOffered <- paste(
    "TDMEngineR offers the drugs that have a therapeutic range to read a level against,",
    "and those with a dosing target recorded in its place.")
  inStanpumpR <- shiny::tagList(
    "stanpumpR's Therapeutic Drug Monitoring panel fits measured levels of any drug in its library: ",
    shiny::tags$a(href = sub("[?#].*$", "", stanpumpRUrl), target = "_blank",
                  rel = "noopener noreferrer", "stanpumpR", .noWS = "after"), ".")
  choose <- shiny::p("Choose a drug below.")
  box <- function(...) shiny::div(class = "tdm-notice", role = "alert", ...)
  if (!tdmEngineLinkNameShaped(asked))
    return(box(shiny::p(shiny::tags$strong("This link names a drug in a way TDMEngineR cannot read.")),
               choose))
  known <- setdiff(visibleDrugNames(FALSE, drugDefaults), offered)
  inLibrary <- tdmEngineLinkMatch(asked, known)
  near <- tdmEngineLinkSuggestions(asked, offered)
  if (!is.null(inLibrary))
    return(box(
      shiny::p(shiny::tags$strong(paste0("TDMEngineR does not offer ", inLibrary, "."))),
      shiny::p(paste0(inLibrary, " is in stanpumpR's library, but no therapeutic range is drawn ",
                      "and no dosing target is recorded for it. ", notOffered)),
      # "heparin" is not offered, and heparinCPB is
      if (length(near)) do.call(shiny::p, c(list("It does offer "), listed(near), list("."))),
      shiny::p(inStanpumpR),
      choose))
  elsewhere <- tdmEngineLinkSuggestions(asked, known, 1, closer = TRUE)
  # the nearest name of all, where it is one this page does not offer and no
  # offered name is as near
  beyond <- NULL
  if (length(elsewhere)) {
    apart <- function(name) as.numeric(utils::adist(tolower(asked), tolower(name)))
    if (length(near) == 0 || apart(elsewhere) < min(vapply(near, apart, numeric(1))))
      beyond <- elsewhere
  }
  box(
    shiny::p(shiny::tags$strong(paste0("TDMEngineR has no drug named \"", asked, "\"."))),
    if (length(near)) do.call(shiny::p, c(list("Did you mean "), listed(near), list("?"))),
    if (!is.null(beyond))
      shiny::p(paste0("The nearest name in stanpumpR's library is ", beyond,
                      ", which TDMEngineR does not offer: no therapeutic range is drawn and no ",
                      "dosing target is recorded for it. "),
               inStanpumpR),
    choose)
}

# What a page's address asks of it (tdmEngineAppServer()): `asked`, the name
# as tdmEngineLinkAsked() read it; `drug` and `edition`, the drug it is and
# the edition to show, or NULL; and `notice`, what to say where the name is
# no drug the page offers, or NULL.
tdmEngineLink <- function(search, stanpumpRUrl = "https://stanpumpr.io/",
                          drugDefaults = getDrugDefaultsGlobal()) {
  asked <- tdmEngineLinkAsked(search)
  if (is.null(asked)) return(list(asked = NULL, drug = NULL, edition = NULL, notice = NULL))
  offered <- tdmEngineDrugChoices(drugDefaults)
  drug <- tdmEngineLinkMatch(asked, offered)
  if (is.null(drug))
    return(list(asked = asked, drug = NULL, edition = NULL,
                notice = tdmEngineLinkNotice(asked, offered, drugDefaults, stanpumpRUrl)))
  edition <- tryCatch(tdmEngineLinkEdition(drug, stanpumpRUrl, drugDefaults), error = function(e) NULL)
  if (is.null(edition))
    return(list(asked = asked, drug = NULL, edition = NULL,
                notice = shiny::div(class = "tdm-notice", role = "alert",
                  shiny::p(shiny::tags$strong(paste0("The page for ", drug, " could not be made."))),
                  shiny::p("Choose ", drug, " below."))))
  list(asked = asked, drug = drug, edition = edition, notice = NULL)
}

# ---- The app -------------------------------------------------------------

#' Run TDMEngineR, the therapeutic-drug-monitoring workflow
#'
#' One patient, one drug, the doses given and the levels measured, with the
#' patient's own pharmacokinetics fitted by stanpumpR's Bayesian update and
#' drawn against the model's and the therapeutic range, and a schedule that
#' holds the target (\emph{Suggest a schedule}).  A second app of the package,
#' aligned with stanpumpR: it shares the engine (see the file header).  Phases
#' 1 and 2 (docs/tdm-engine-r.md): the links, the reload store and the chart
#' record follow.
#'
#' With \code{?drug=<name>} in its address the page opens for that one drug,
#' as AmiodaroneR is for amiodarone: the drug fixed, its variability sliders
#' at the drug's own values where the registry has them, and its teaching
#' cases as examples (\code{tdmEngineAppServer()}).  A name the page does not
#' offer is said on the page, which then opens as usual.
#'
#' @param stanpumpRUrl stanpumpR's address, for a drug page's link to the
#'   drug's help page (and for phase 3's \emph{Open in stanpumpR}).
#' @param ... passed to \code{shiny::shinyApp()}'s options.
#' @returns a Shiny app object.
#' @export
run_tdm_app <- function(stanpumpRUrl = "https://stanpumpr.io/", ...) {
  server <- function(input, output, session) tdmEngineAppServer(input, output, session, stanpumpRUrl)
  shiny::shinyApp(tdmEngineUI(), server, options = list(...))
}

#' TDMEngineR's server, for the edition its address asks for
#'
#' The page is built before anything knows its address: Posit Connect Cloud,
#' where TDMEngineR is published, does not give the page build its query
#' string at all (measured on the soak, 2026-12-11).  So the page served is
#' always TDMEngineR's own, and the server, which the browser tells its
#' address as it connects, puts the drug's edition in its place where the
#' address names a drug the page offers: the page's shell is taken out and the
#' edition's put in (\code{tdmEngineShell()}), and the rest of the session
#' runs as that edition.  The page hides its shell until the server has
#' answered, where its address names a drug, so that TDMEngineR's own page is
#' not seen first (\code{tdmEngineLinkHead()}).
#'
#' @param input,output,session the Shiny session's.
#' @param stanpumpRUrl stanpumpR's address.
#' @param search the query string of the page's address, as the browser
#'   reports it; untrusted (\code{tdmEngineLinkAsked()}).
#' @param show what puts an edition on the page, \code{function(session,
#'   edition, linked)}: \code{tdmEngineShowEdition()}, or a test's own.
#' @keywords internal
tdmEngineAppServer <- function(input, output, session, stanpumpRUrl = "https://stanpumpr.io/",
                               search = shiny::isolate(session$clientData$url_search),
                               show = tdmEngineShowEdition) {
  # An address is whatever somebody wrote, and an error here would end the
  # session: anything that goes wrong reading it leaves TDMEngineR's own page
  link <- tryCatch(tdmEngineLink(search, stanpumpRUrl),
                   error = function(e) list(edition = NULL, notice = NULL))
  linked <- !is.null(link$edition)
  edition <- if (linked) link$edition else tdmEngineEdition()
  show(session, edition, linked)
  output$tdmLinkNotice <- shiny::renderUI(link$notice)
  tdmEngineServer(input, output, session, stanpumpRUrl, edition = edition)
}

# Puts an edition on the page a browser was served (tdmEngineAppServer()).
# For a drug link the page's shell is taken out and the edition's put in its
# place, in that order and at once, so that no control is on the page twice.
# Then, a drug named or not, the page is told which edition it is
# ("tdm-link"): that is what shows a page that hid its shell while it waited,
# and what names a drug's edition in the browser's tab.
tdmEngineShowEdition <- function(session, edition, linked) {
  if (linked) {
    shiny::removeUI(selector = ".tdm-shell", immediate = TRUE, session = session)
    shiny::insertUI(selector = "#tdm-busy", where = "afterEnd", ui = tdmEngineShell(edition),
                    immediate = TRUE, session = session)
  }
  session$sendCustomMessage("tdm-link", list(title = if (linked) edition$name else ""))
}

# The drug link's half of TDMEngineR's page, for its <head>: the notice's
# style, and a script.  Where the address names a drug the script hides the
# page's shell at once, before anything is drawn, and shows it when the
# server says which edition the page is ("tdm-link"), which is also when the
# browser's tab takes the edition's name; it shows it after ten seconds
# whatever happens, and when the connection closes.  Only the page that reads
# a link has it: an edition served as an app of its own (AmiodaroneR) has no
# server that answers, and its page is as it was.
tdmEngineLinkHead <- function() {
  shiny::tagList(
    shiny::tags$style(shiny::HTML(paste(
      paste0(".tdm-notice { border: 1px solid #c9a227; background: #fff8e1; border-radius: 6px; ",
             "padding: 8px 10px 2px; margin: 8px 0; font-size: 13px; }"),
      ".tdm-notice p { margin: 0 0 6px; }",
      "html.tdm-link-pending .tdm-shell { visibility: hidden; }",
      sep = "\n"))),
    shiny::tags$script(shiny::HTML(paste(
      "(function(){",
      "  var root = document.documentElement;",
      # the parameter's name is read decoded, as the server reads it ("%64rug"
      # is "drug"), so that an address the server opens a drug for is one this
      # hides the shell for (CodeRabbit's review of PR 1502)
      "  var named = false;",
      "  try {",
      sprintf("    named = new URLSearchParams(window.location.search).getAll('%s')", TDM_LINK_PARAMETER),
      "      .some(function(value){ return value.trim() !== ''; });",
      "  } catch (e) {",
      sprintf("    named = /[?&]%s=[^&#]/.test(window.location.search);", TDM_LINK_PARAMETER),
      "  }",
      "  var settle = function(){ root.classList.remove('tdm-link-pending'); };",
      "  if (named) { root.classList.add('tdm-link-pending'); setTimeout(settle, 10000); }",
      "  var register = function(){",
      "    if (!window.Shiny || !window.Shiny.addCustomMessageHandler) return false;",
      "    window.Shiny.addCustomMessageHandler('tdm-link', function(message){",
      "      if (message && typeof message.title === 'string' && message.title)",
      "        document.title = message.title;",
      "      settle();",
      "    });",
      "    return true;",
      "  };",
      "  if (!register())",
      "    document.addEventListener('DOMContentLoaded', function(){ if (!register()) settle(); });",
      "  window.addEventListener('load', function(){",
      "    if (window.jQuery) window.jQuery(document).on('shiny:disconnected', settle);",
      "  });",
      "})();",
      sep = "\n"))))
}

#' TDMEngineR's page
#'
#' @param edition the edition of the page (\code{tdmEngineEdition()}):
#'   TDMEngineR's own by default, or one drug's, as AmiodaroneR's is.
#' @keywords internal
tdmEngineUI <- function(edition = tdmEngineEdition()) {
  shiny::fluidPage(
    title = edition$name,
    shiny::tags$head(shiny::tags$style(shiny::HTML(paste(
      ".tdm-shell { display: flex; gap: 16px; align-items: flex-start; padding: 8px; }",
      ".tdm-side { width: 360px; flex: none; }",
      ".tdm-main { flex: 1; min-width: 0; }",
      ".tdm-side h4 { margin: 14px 0 6px; font-size: 15px; }",
      ".tdm-side .small { color: #555; }",
      ".tdm-estimate { margin: 8px 0; font-size: 14px; }",
      ".tdm-estimate .estimate { font-weight: bold; }",
      ".tdm-problem { color: #a05a00; }",
      ".tdm-target { color: #444; margin-top: 4px; }",
      "@media (max-width: 900px) { .tdm-shell { flex-direction: column; } .tdm-side { width: 100%; } }",
      paste0("#tdm-busy { position: fixed; inset: 0; z-index: 10000; display: none; ",
             "background: rgba(255,255,255,0.55); cursor: progress; }"),
      "#tdm-busy.show { display: flex; align-items: center; justify-content: center; }",
      paste0("#tdm-busy .box { background: #fff; border: 1px solid #bbb; border-radius: 6px; ",
             "padding: 14px 20px; font-size: 15px; box-shadow: 0 2px 12px rgba(0,0,0,0.18); }"),
      sep = "\n"))),
      # The working cover: TDMEngineR does not load stanpumpR's app.js, so this
      # is its own feedback for a slow synchronous turn (the schedule search,
      # the Bayesian fit).  It covers the page and blocks clicks while the server
      # is busy, so a slow Suggest cannot be clicked again (CodeRabbit, PR #1350);
      # shown only after a short delay, so a fast turn does not flash it.
      shiny::tags$script(shiny::HTML(paste(
        "window.addEventListener('load', function(){",
        "  if (!window.jQuery) return;",
        "  var $ = window.jQuery, timer = null;",
        "  var cover = function(){ return document.getElementById('tdm-busy'); };",
        "  $(document).on('shiny:busy', function(){",
        "    if (timer) return;",
        "    timer = setTimeout(function(){ var c = cover(); if (c) c.classList.add('show'); }, 400);",
        "  });",
        "  $(document).on('shiny:idle', function(){",
        "    if (timer) { clearTimeout(timer); timer = null; }",
        "    var c = cover(); if (c) c.classList.remove('show');",
        "  });",
        "});",
        sep = "\n"))),
      # The page that offers every drug is the one that reads a drug link
      if (is.null(edition$drug)) tdmEngineLinkHead()),
    shiny::div(id = "tdm-busy", shiny::div(class = "box", "Working. This may take a moment...")),
    tdmEngineShell(edition))
}

#' The page's shell: everything an edition shows, under the page's head
#'
#' Apart from the page so that the server can put one edition's in another's
#' place (\code{tdmEngineAppServer()}, for a drug link).
#'
#' @param edition the edition of the page (\code{tdmEngineEdition()}).
#' @keywords internal
tdmEngineShell <- function(edition = tdmEngineEdition()) {
  choices <- tryCatch(tdmEngineDrugChoices(), error = function(e) character(0))
  default <- if ("warfarin" %in% choices) "warfarin" else if (length(choices)) choices[1] else ""
  # A sentence under a control, where the edition has one
  note <- function(text) if (is.null(text)) NULL else shiny::p(class = "small", text)
  shiny::div(class = "tdm-shell",
    shiny::div(class = "tdm-side",
      shiny::h3(edition$name),
      # What the page says of a drug link it could not open
      if (is.null(edition$drug)) shiny::uiOutput("tdmLinkNotice"),
      do.call(shiny::p, c(list(class = "small"), as.list(edition$intro))),

      # The drug: a choice, or, in an edition for one drug, no control at
      # all (the server reads the edition, never an input)
      if (is.null(edition$drug)) shiny::tagList(
        shiny::h4("Drug"),
        shiny::selectizeInput("tdmDrug", NULL, choices = choices, selected = default, width = "100%"),
        # the link that opens the page for the drug chosen, alone
        shiny::uiOutput("tdmDrugLink")),

      # Cases the page can load, where the edition has any
      if (length(edition$examples)) shiny::tagList(
        shiny::h4("Examples"),
        shiny::selectInput("tdmExample", NULL, width = "100%",
          choices = stats::setNames(vapply(edition$examples, function(e) e$id, character(1)),
                                    vapply(edition$examples, function(e) e$label, character(1)))),
        shiny::actionButton("tdmExampleLoad", "Load this example"),
        shiny::uiOutput("tdmExampleNote")),

      shiny::h4("Patient"),
      shiny::numericInput("tdmWeight", "Weight (kg)", edition$patient$weight, min = 1, max = 250),
      shiny::numericInput("tdmHeight", "Height (cm)", edition$patient$height, min = 40, max = 230),
      shiny::numericInput("tdmAge", "Age (years)", edition$patient$age, min = 0, max = 100),
      shiny::selectInput("tdmSex", "Sex", c(Male = "male", Female = "female")),
      shiny::checkboxInput("tdmAdjustToFFM", "Adjust weight to fat-free mass", TRUE),
      shiny::uiOutput("tdmCovariates"),

      shiny::h4("Time"),
      shiny::selectInput("tdmUnit", "Times are in",
                         stats::setNames(edition$units, tools::toTitleCase(edition$units)),
                         selected = edition$unit),

      shiny::h4("Doses given"),
      shiny::uiOutput("tdmDosesGrid"),
      note(edition$doseNote),

      shiny::h4("Levels measured"),
      shiny::uiOutput("tdmLevelsGrid"),
      note(edition$levelNote),

      shiny::h4("Units"),
      shiny::checkboxInput(INTERNATIONAL_UNITS_INPUT, INTERNATIONAL_UNITS_LABEL, FALSE),
      shiny::p(class = "small",
               "Levels and the plot in mg/L and \u00b5g/L, which are the same numbers as ",
               "mcg/mL and ng/mL, or in \u00b5mol/L for a drug whose concentration is ",
               "reported in molar units; the laboratory fields in \u00b5mol/L and g/L. ",
               "It changes only what is shown and what a field asks you to type."),

      shiny::h4("Variability"),
      shiny::sliderInput("tdmPkCV", "Between-patient, clearance (CV %)",
                         0, TDM_VARIABILITY_SLIDER_MAX, edition$variability$clearance,
                         step = edition$variabilityStep$between),
      shiny::sliderInput("tdmVolCV", "Between-patient, volume (CV %)",
                         0, TDM_VARIABILITY_SLIDER_MAX, edition$variability$volume,
                         step = edition$variabilityStep$between),
      shiny::sliderInput("tdmResCV", "Within-patient (CV %)",
                         0, TDM_VARIABILITY_SLIDER_MAX, edition$variability$residual,
                         step = edition$variabilityStep$residual),
      note(edition$variabilityNote),

      shiny::h4("Schedule"),
      shiny::uiOutput("tdmScheduleArea"),

      edition$about,

      shiny::p(class = "small", style = "margin-top: 16px;",
               "An advisory simulator intended to facilitate perioperative patient care, teaching ",
               "and research. It does not control drug delivery, has not been reviewed or cleared by ",
               "any regulatory agency, and how its predictions apply to a patient is a matter of ",
               "clinical judgment.")
    ),
    shiny::div(class = "tdm-main",
      shiny::uiOutput("tdmEstimate"),
      if (is.function(edition$summary)) shiny::uiOutput("tdmSummary"),
      shiny::plotOutput("tdmPlot", height = "520px")
    )
  )
}

#' TDMEngineR's server
#'
#' @param input,output,session the Shiny session's.
#' @param stanpumpRUrl stanpumpR's address.
#' @param edition the edition of the page (\code{tdmEngineEdition()}), the
#'   one its page was drawn with.
#' @keywords internal
tdmEngineServer <- function(input, output, session, stanpumpRUrl = "https://stanpumpr.io/",
                            edition = tdmEngineEdition()) {
  defaults <- getDrugDefaultsGlobal()
  # The drug: the page's choice, or the edition's one drug.  An edition for
  # one drug reads no input for it, so nothing a browser sends can change it.
  drug <- shiny::reactive({
    d <- if (is.null(edition$drug)) input$tdmDrug else edition$drug
    if (is.character(d) && length(d) == 1 && d %in% tdmEngineDrugChoices(defaults)) d else NULL
  })
  # On the page that offers every drug, the link that opens it for the drug
  # chosen alone (the drug link, tdmEngineAppServer()): the same page with
  # that drug fixed, for a bookmark or a link from elsewhere
  if (is.null(edition$drug))
    output$tdmDrugLink <- shiny::renderUI({
      d <- drug()
      if (is.null(d)) return(NULL)
      shiny::p(class = "small",
        shiny::tags$a(href = paste0("?", TDM_LINK_PARAMETER, "=", d),
                      paste0("A page for ", d, " alone"), .noWS = "after"),
        ": this page with the drug fixed, for a bookmark or a link.")
    })
  # The unit the times are in: one the edition offers, else the one it opens in
  unit <- shiny::reactive({
    u <- validTimeUnit(input$tdmUnit)
    if (u %in% edition$units) u else edition$unit
  })
  # Counts the cases loaded into the grids (an edition's examples, below):
  # each grid is drawn again when it moves
  gridSeed <- shiny::reactiveVal(0L)
  # The units used outside the United States (R/internationalUnits.R).  A
  # display-only toggle: the plot and every reading follow the box, and no
  # stored number changes.  The laboratory fields are converted in place (each
  # says which unit it is in through the tracker); the levels grid is kept in
  # the drug's OWN concentration units (keptLevels, below) and re-drawn from
  # that store in whichever unit the box is on, so ticking it re-expresses the
  # levels without changing them.
  units <- shiny::reactive(internationalUnits(input[[INTERNATIONAL_UNITS_INPUT]]))
  shown <- shiny::reactiveVal(FALSE)
  TDM_UNIT_FIELDS <- c(tdmCov_creatinine = "creatinine", tdmCov_albumin = "albumin")
  tracker <- internationalFieldTracker(input, names(TDM_UNIT_FIELDS), FALSE)

  # The committed grids are kept in MINUTES, the single source of truth that
  # does not depend on the display unit: doseTable()/observations() read them,
  # and the grids are re-seeded from them (tdmEngineGridData()).  So a change of
  # display unit only re-expresses the numbers instead of rebuilding the grids
  # from blank and losing the entered doses and levels (Devin, PR #1350).  Each
  # commit observer reads the unit in force at the commit, isolated, so a unit
  # change does not re-run it (and so never re-scales the stored minutes); the
  # grids' renderUI isolates the kept rows, so a commit does not re-render the
  # grid mid-edit.  The kept value is stamped with the drug it belongs to, so a
  # new drug (a new case) shows blank rows: the readers compare the stamp with
  # the current drug rather than a separate clear observer, which could race the
  # commit when the drug and the grid change in one reactive flush.
  keptDoses <- shiny::reactiveVal(NULL)   # list(drug, rows) with rows$Time in minutes, or NULL
  keptLevels <- shiny::reactiveVal(NULL)

  keptFor <- function(kept, d)
    if (!is.null(kept) && identical(kept$drug, d)) kept$rows else NULL

  shiny::observeEvent(input$tdmDoses, {
    rows <- tableGridRead(input$tdmDoses,
      list(tableColumn("Time", type = "number"), tableColumn("Dose", type = "dose"),
           tableColumn("Units", type = "select")))
    if (!is.null(rows) && nrow(rows) > 0) {
      has <- nzchar(trimws(as.character(rows$Time))) | nzchar(trimws(as.character(rows$Dose)))
      rows <- rows[has, , drop = FALSE]
    }
    if (is.null(rows) || nrow(rows) == 0) rows <- NULL
    else rows$Time <- tdmEngineGridMinutes(rows$Time, shiny::isolate(unit()))
    keptDoses(list(drug = shiny::isolate(drug()), rows = rows))
  }, ignoreNULL = FALSE)

  shiny::observeEvent(input$tdmLevels, {
    rows <- tableGridRead(input$tdmLevels,
      list(tableColumn("Time", type = "number"), tableColumn("Concentration", type = "number")))
    if (!is.null(rows) && nrow(rows) > 0) {
      has <- nzchar(trimws(as.character(rows$Time))) | nzchar(trimws(as.character(rows$Concentration)))
      rows <- rows[has, , drop = FALSE]
    }
    if (is.null(rows) || nrow(rows) == 0) rows <- NULL
    else {
      # Time in minutes; Concentration in the drug's OWN units, so a later SI
      # toggle only re-expresses the display (concentrationEntered: display /
      # factor).  The grid's tag says which unit the number was typed in.
      si <- identical(tableGridTag(input$tdmLevels), "si")
      rows$Time <- tdmEngineGridMinutes(rows$Time, shiny::isolate(unit()))
      rows$Concentration <- concentrationEntered(suppressWarnings(as.numeric(rows$Concentration)),
                                                 shiny::isolate(drug()), defaults, si)
    }
    keptLevels(list(drug = shiny::isolate(drug()), rows = rows))
  }, ignoreNULL = FALSE)

  # The covariate inputs the chosen drug reads
  output$tdmCovariates <- shiny::renderUI({
    d <- drug(); if (is.null(d)) return(NULL)
    si <- shiny::isolate(shown())
    # a field drawn afresh is blank, in the unit the page is in
    for (id in names(TDM_UNIT_FIELDS)) tracker$settle(id, si)
    inputs <- lapply(tdmEngineCovariates(d), tdmEngineCovariateInput, international = si)
    inputs <- Filter(Negate(is.null), inputs)
    if (length(inputs) == 0) return(NULL)
    shiny::tagList(inputs)
  })

  # The doses grid, its unit choices the chosen drug's.  Re-rendered when the
  # drug changes (a new drug is a new case: its stamp no longer matches, so the
  # grid is blank) or the display unit changes (the kept rows are re-expressed
  # in it); it isolates the kept rows, so an edit does not re-render it mid-type.
  output$tdmDosesGrid <- shiny::renderUI({
    d <- drug(); if (is.null(d)) return(shiny::p(class = "small", "Choose a drug."))
    gridSeed()
    du <- tdmEngineDoseUnits(d, defaults)
    data <- tdmEngineGridData(keptFor(shiny::isolate(keptDoses()), d), unit(),
      data.frame(Time = "", Dose = "", Units = du$default, stringsAsFactors = FALSE))
    tableGridInput("tdmDoses",
      columns = list(
        tableColumn("Time", sprintf("Time (%s)", unit()), type = "number"),
        tableColumn("Dose", "Dose", type = "dose"),
        tableColumn("Units", "Units", type = "select", options = du$units, wrapUnits = TRUE)),
      data = data, rowMenu = TRUE, label = "Doses given")
  })

  # The levels grid: time and concentration in the drug's plotted unit
  output$tdmLevelsGrid <- shiny::renderUI({
    d <- drug(); if (is.null(d)) return(NULL)
    gridSeed()
    si <- shown()
    conc <- if (!si && !is.null(edition$levelUnit)) edition$levelUnit
            else tdmEngineConcentrationUnit(d, defaults, si)
    data <- tdmEngineLevelsGridData(keptFor(shiny::isolate(keptLevels()), d), unit(),
                                    concentrationFactor(d, defaults, si))
    # Re-rendered on the drug (a new case is blank: its stamp no longer matches),
    # the display unit, and the SI box (shown()); the kept rows are isolated so a
    # commit does not re-render it mid-edit.  The tag says which unit the grid's
    # numbers are in, so a level committed just before the grid is re-drawn in
    # the other unit is still read in its own.
    tableGridInput("tdmLevels", tag = if (si) "si" else "us",
      columns = list(
        tableColumn("Time", sprintf("Time (%s)", unit()), type = "number"),
        tableColumn("Concentration", sprintf("Level (%s)", conc), type = "number")),
      data = data, rowMenu = TRUE, label = "Levels measured")
  })

  # The dose table, in minutes, from the kept rows (already minutes): complete
  # rows only.  Unit-independent, so a display-unit change does not re-fit.
  doseTable <- shiny::reactive({
    d <- drug(); rows <- keptFor(keptDoses(), d)
    if (is.null(d) || is.null(rows) || nrow(rows) == 0) return(NULL)
    t <- suppressWarnings(as.numeric(rows$Time))
    dose <- suppressWarnings(as.numeric(rows$Dose))
    keep <- is.finite(t) & t >= 0 & is.finite(dose) & nzchar(as.character(rows$Units))
    if (!any(keep)) return(NULL)
    out <- data.frame(Drug = d, Time = t[keep], Dose = dose[keep],
                      Units = as.character(rows$Units)[keep], stringsAsFactors = FALSE)
    out[order(out$Time), , drop = FALSE]
  })

  # The measured levels, in minutes, for the chosen drug (from the kept rows).
  # Concentration is already in the drug's own units (the commit observer
  # converted it), which the pharmacokinetics read, so the SI box does not
  # re-fit (R/internationalUnits.R).
  observations <- shiny::reactive({
    d <- drug(); rows <- keptFor(keptLevels(), d)
    if (is.null(d) || is.null(rows) || nrow(rows) == 0) return(NULL)
    t <- suppressWarnings(as.numeric(rows$Time))
    conc <- suppressWarnings(as.numeric(rows$Concentration))
    keep <- is.finite(t) & t >= 0 & is.finite(conc) & conc > 0
    if (!any(keep)) return(NULL)
    data.frame(Drug = d, Time = t[keep], Concentration = conc[keep], stringsAsFactors = FALSE)
  })

  # The box: each laboratory field's number converted where it is, so ticking
  # it changes neither the patient nor the levels.  The levels grid re-renders
  # from its kept rows (in the drug's own units) when shown() changes, so there
  # is nothing to seed here.
  shiny::observeEvent(units(), ignoreInit = TRUE, {
    si <- units()
    if (identical(si, shiny::isolate(shown()))) return()
    for (id in names(TDM_UNIT_FIELDS)) {
      if (is.null(input[[id]])) { tracker$settle(id, si); next }
      f <- INTERNATIONAL_PATIENT_FIELDS[[TDM_UNIT_FIELDS[[id]]]]
      internationalConvertField(session, tracker, id, f$quantity, si, f$label,
                                range = c(f$min, f$max, f$step), siStep = f$siStep)
    }
    shown(si)
  })

  maximum <- shiny::reactive(tdmEngineMaximum(doseTable(), observations(), unit(),
                                              tdmEngineLengths(edition, unit()), edition$ahead))

  # The fit: the drug's prior, updated by the levels (tdmEngineFit()).  A
  # long search is covered by the browser's wait; errors are caught so the
  # session is not ended.
  fit <- shiny::reactive({
    d <- drug(); DT <- doseTable()
    if (is.null(d) || is.null(DT)) return(NULL)
    patient <- tdmEnginePatient(input, d, tracker$units)
    tryCatch(
      tdmEngineFit(d, patient, DT, ET = NULL, observations = observations(),
                   pkVariability = input$tdmPkCV, volumeVariability = input$tdmVolCV,
                   residualVariability = input$tdmResCV, maximum = maximum(),
                   drugDefaults = defaults, longest = edition$longest),
      error = function(e) structure(list(error = conditionMessage(e)), class = "tdmError"))
  })

  # The drugs drawn: the chosen drug (and any metabolite it forms), simulated
  # on its doses (processdoseTable(), which folds metabolites itself).
  drawn <- shiny::reactive({
    f <- fit(); DT <- doseTable()
    if (is.null(f) || inherits(f, "tdmError") || is.null(DT)) return(NULL)
    entries <- drawnDrugEntries(f$drugs, unique(DT$Drug))
    if (length(entries) == 0) return(NULL)
    processdoseTable(DT, data.frame(Time = numeric(0), Event = character(0)),
                     entries, maximum(), FALSE)
  })

  output$tdmEstimate <- shiny::renderUI({
    f <- fit(); d <- drug()
    if (is.null(f) || is.null(d)) return(NULL)
    if (inherits(f, "tdmError"))
      return(shiny::div(class = "tdm-estimate tdm-problem", f$error))
    est <- tdmEngineEstimateText(f, d)
    parts <- list()
    if (!is.null(est))
      parts <- c(parts, list(shiny::div(class = "estimate", est)))
    else if (nrow(bayesianObservations(observations())) == 0)
      parts <- c(parts, list(shiny::div(class = "small",
        "Enter one or more measured levels to fit this patient's clearance and volume.")))
    for (p in f$problems) parts <- c(parts, list(shiny::div(class = "small tdm-problem", p)))
    # a drug dosed to a recorded target, not to a range: what that target is
    target <- tdmEngineTargetNote(d, defaults, tdmEngineConcentrationUnit(d, defaults, units()))
    if (!is.null(target)) parts <- c(parts, list(shiny::div(class = "small tdm-target", target)))
    shiny::div(class = "tdm-estimate", parts)
  })

  output$tdmPlot <- shiny::renderPlot({
    entries <- drawn()
    if (is.null(entries)) {
      shiny::validate(shiny::need(FALSE, "Enter a drug and at least one dose."))
    }
    m <- maximum(); u <- unit()
    step <- tdmEngineAxisStep(m, u)
    breaks <- axisTimeBreaks(0, m, step)
    labels <- breaks / TIME_UNITS[[u]]
    result <- simulationPlot(
      drugs = entries,
      events = data.frame(Time = numeric(0), Event = character(0)),
      drugDefaults = defaults,
      eventDefaults = getEventDefaults(),
      xBreaks = breaks,
      xLabels = labels,
      xAxisLabel = sprintf("Time (%s)", tools::toTitleCase(u)),
      xMaximum = m,
      observations = observations(),
      typical = tdmEngineBand(edition, drug()),
      international = units())
    result$plotObject
  })

  # What an edition says under the estimate (AmiodaroneR: the patient's
  # clearance and what a daily dose settles at), from the same fit
  if (is.function(edition$summary))
    output$tdmSummary <- shiny::renderUI({
      f <- fit(); d <- drug()
      if (is.null(f) || is.null(d) || inherits(f, "tdmError")) return(NULL)
      tryCatch(edition$summary(f, d, doseTable()), error = function(e) NULL)
    })

  # ---- An edition's examples ---------------------------------------------

  # A case loaded into the page: the patient into its fields, the doses and
  # the levels into the kept rows (in minutes and the drug's own units, as a
  # commit would have left them), and the grids drawn again from those, in
  # whichever unit the page is in.  The id comes from the browser, so it is
  # held to the edition's own list.
  #
  # The rows are placed once the patient's fields hold the example's patient,
  # its covariates included, and the page is in the unit the case needs
  # (tdmEngineExampleUnit()), and never before.  Those fields are the browser's: the server asks it to
  # change them and reads them back a moment later, and rows placed at once
  # were fitted to the PREVIOUS patient first, a wrong estimate on the screen
  # for the three seconds the fit of a long history takes, and then fitted
  # again (seen in a browser, 2026-12-30).  Where the fields have not shown
  # the patient within TDM_EXAMPLE_WAIT_MS the example is given up: nothing
  # is placed, the case on the page stays as it is, and the page says that the
  # example was not loaded.  Until CodeRabbit's review of PR 1483 it was
  # placed all the same after that wait, which fitted it to the patient
  # before, the very thing the wait is for; and an example left waiting for
  # good could have replaced a case typed since, had the fields come to hold
  # its patient later.
  if (length(edition$examples)) {
    pendingExample <- shiny::reactiveVal(NULL)
    loadedExample <- shiny::reactiveVal(NULL)
    # TRUE once an example was given up, until another is asked for
    failedExample <- shiny::reactiveVal(FALSE)
    exampleStamp <- 0L
    exampleById <- function(id) {
      id <- asScalarString(id)
      for (e in edition$examples) if (identical(e$id, id)) return(e)
      NULL
    }
    placeExample <- function(example) {
      d <- shiny::isolate(drug())
      rows <- tdmEngineExampleRows(example)
      keptDoses(list(drug = d, rows = rows$doses))
      keptLevels(list(drug = d, rows = rows$levels))
      gridSeed(shiny::isolate(gridSeed()) + 1L)
      loadedExample(example)
    }
    sexOf <- function(x) if (identical(x, "female")) "female" else "male"
    # An example's covariates (tdmEngineExampleCovariates()), each in the
    # page's own field: a choice is a string, Pregnant a logical, and NA
    # empties a laboratory field
    covariateId <- function(field) paste0("tdmCov_", field)
    covariateShown <- function(field, want) {
      v <- input[[covariateId(field)]]
      if (is.character(want)) return(identical(asScalarString(v), want))
      if (is.logical(want)) return(identical(isTRUE(v), want))
      # an emptied number reads as NULL or NA
      n <- suppressWarnings(as.numeric(v))
      length(n) == 0 || (length(n) == 1 && is.na(n))
    }
    patientShown <- function(p, covariates = list()) {
      same <- function(x, y) {
        x <- suppressWarnings(as.numeric(x))
        length(x) == 1 && is.finite(x) && isTRUE(all.equal(x, as.numeric(y)))
      }
      same(input$tdmWeight, p$weight) && same(input$tdmHeight, p$height) &&
        same(input$tdmAge, p$age) && identical(sexOf(input$tdmSex), sexOf(p$sex)) &&
        identical(!isFALSE(input$tdmAdjustToFFM), !isFALSE(p$adjustToFFM)) &&
        all(vapply(names(covariates), function(field) covariateShown(field, covariates[[field]]),
                   logical(1)))
    }
    shiny::observeEvent(input$tdmExampleLoad, {
      example <- exampleById(input$tdmExample)
      if (is.null(example) || is.null(drug())) return()
      p <- example$patient
      shiny::updateNumericInput(session, "tdmWeight", value = p$weight)
      shiny::updateNumericInput(session, "tdmHeight", value = p$height)
      shiny::updateNumericInput(session, "tdmAge", value = p$age)
      shiny::updateSelectInput(session, "tdmSex", selected = sexOf(p$sex))
      shiny::updateCheckboxInput(session, "tdmAdjustToFFM", value = !isFALSE(p$adjustToFFM))
      for (field in names(example$covariates)) {
        want <- example$covariates[[field]]
        if (is.character(want)) shiny::updateSelectInput(session, covariateId(field), selected = want)
        else if (is.logical(want)) shiny::updateCheckboxInput(session, covariateId(field), value = want)
        else shiny::updateNumericInput(session, covariateId(field), value = NA)
      }
      # the unit the case needs, where the page's own plot would end before it
      needed <- tdmEngineExampleUnit(example, edition, unit())
      if (!identical(needed, unit())) shiny::updateSelectInput(session, "tdmUnit", selected = needed)
      exampleStamp <<- exampleStamp + 1L
      failedExample(FALSE)
      pendingExample(list(example = example, stamp = exampleStamp, unit = needed))
    })
    # The stamp of an example that has waited TDM_EXAMPLE_WAIT_MS, COPIED by
    # an observer at the moment its wait runs out.  The debounced reactive
    # itself must not be what is asked: it is recomputed when it is next READ,
    # not when its time runs out, so read during a later load it gave that
    # load's own stamp, and every example loaded more than the wait after
    # another was taken at once to have waited too long (seen in a browser,
    # 2026-12-30: the second example was placed, and then, once that was
    # changed, given up, before the browser had answered, every time; no
    # server test caught it until one let time pass between two loads)
    waitedExample <- shiny::debounce(shiny::reactive(pendingExample()$stamp), TDM_EXAMPLE_WAIT_MS)
    overdueExample <- shiny::reactiveVal(NULL)
    shiny::observe(overdueExample(waitedExample()))
    shiny::observe({
      pending <- pendingExample()
      if (is.null(pending)) return()
      if (patientShown(pending$example$patient, pending$example$covariates) &&
          identical(unit(), pending$unit)) {
        pendingExample(NULL)
        placeExample(pending$example)
      } else if (identical(overdueExample(), pending$stamp)) {
        pendingExample(NULL)
        failedExample(TRUE)
      }
    })
    output$tdmExampleNote <- shiny::renderUI({
      if (isTRUE(failedExample()))
        return(shiny::p(class = "small tdm-problem", TDM_EXAMPLE_NOT_LOADED))
      example <- loadedExample()
      if (is.null(example) || is.null(example$summary)) return(NULL)
      shiny::p(class = "small", example$summary)
    })
  }

  # ---- Suggest a schedule (phase 2) --------------------------------------

  # TDMEngineR's times are relative (elapsed from 0), in the chosen unit; the
  # schedule helpers read a format of c(unit, mode), as stanpumpR's do.
  scheduleFormat <- shiny::reactive(stats::setNames(c(unit(), TIME_MODE_DEFAULT),
                                                    c("unit", "mode")))
  scheduleReference <- NULL
  scheduleSuggestion <- shiny::reactiveVal(NULL)

  # The plotted-concentration unit's text for the drug
  concUnitsOf <- function(d)
    plottedUnitText(defaults$Concentration.Units[match(d, defaults$Drug)], d)

  # The left panel's Schedule control: the button, a reason it is not offered
  # (greyed, with step 2's pointer for warfarin and phenytoin), or a hint
  output$tdmScheduleArea <- shiny::renderUI({
    d <- drug(); if (is.null(d)) return(NULL)
    f <- fit(); DT <- doseTable()
    if (is.null(f) || inherits(f, "tdmError") || is.null(DT))
      return(shiny::p(class = "small", "Enter at least one dose to suggest a schedule."))
    why <- tdmEngineScheduleEligibility(f, d)
    if (!is.null(why)) return(shiny::p(class = "small tdm-problem", why))
    shiny::actionButton("tdmSchOpen", "Suggest a schedule...", class = "btn-primary")
  })

  # The schedule form's entries, read: a list, or a sentence saying what is
  # wrong (mirrors tdmScheduleServer()'s readEntries(), one drug, relative
  # times, the two selects in place of sliders)
  readScheduleEntries <- function() {
    format <- scheduleFormat(); reference <- scheduleReference
    toMinutes <- function(x) {
      x <- trimws(asScalarString(x))
      if (!nzchar(x)) return(NA_real_)
      displayTimeToMinutes(validateTime(x), referenceForFormat(format, reference), format[["unit"]])
    }
    metric <- asScalarString(input$tdmSchMetric)
    times <- list(start = toMinutes(input$tdmSchStart),
                  maintenance = toMinutes(input$tdmSchMaintenance),
                  reachBy = toMinutes(input$tdmSchReachBy),
                  holdTo = toMinutes(input$tdmSchHoldTo))
    if (identical(metric, "auc")) times$aucFrom <- toMinutes(input$tdmSchAucFrom)
    unit <- timeEntryUnitText(format)
    if (any(!vapply(times, is.finite, logical(1))))
      return(paste0("A time could not be read: enter times as ", unit, "."))
    # Each time as the table would hold it (a whole minute for a clock time)
    times <- lapply(times, function(t) toMinutes(minutesToEntryTime(t, format, reference)))
    if (any(!vapply(times, is.finite, logical(1))))
      return(paste0("A time could not be read: enter times as ", unit, "."))
    longest <- max(tdmEngineLengths(edition, format[["unit"]]))
    if (times$holdTo > longest + 1e-6)
      return(paste0("In ", format[["unit"]], " the plot ends at ", tdmSchedulePlotEnd(longest),
                    ", before the target is held to: ",
                    if (longest < MINS_PER_WEEK) "set Times are in to days, or " else "",
                    "hold it for a shorter time."))
    change <- suppressWarnings(as.numeric(asScalarString(input$tdmSchLevels)))
    if (length(change) != 1 || !is.finite(change) || change <= 0)
      return("Choose the time between levels.")
    changeCost <- suppressWarnings(as.numeric(asScalarString(input$tdmSchChange)))
    if (length(changeCost) != 1 || !is.finite(changeCost) || changeCost < 0)
      return("Choose between fewer changes and closer to the target.")
    unreadable <- tdmScheduleUnreadable(c(
      list(Target = input$tdmSchTarget, `Band bottom` = input$tdmSchLower,
           `Band top` = input$tdmSchUpper),
      if (identical(metric, "after")) list(`Hours after each dose` = input$tdmSchAfter),
      list(`Round doses to` = input$tdmSchStep, `Largest dose` = input$tdmSchMax)))
    if (!is.null(unreadable))
      return(paste0(unreadable, " could not be read: enter a number, such as 1600, ",
                    "with no commas or units."))
    # A default's number under a reading of another kind is refused, whatever
    # the page did with the fields
    carried <- tdmScheduleCarriedTarget(
      metric, list(input$tdmSchTarget, input$tdmSchLower, input$tdmSchUpper),
      defaultTarget(drug()))
    if (!is.null(carried)) return(carried)
    c(times, list(
      drug = drug(),
      units = asScalarString(input$tdmSchUnits),
      change = change,
      target = list(metric = metric, value = tdmScheduleNumber(input$tdmSchTarget),
                    lower = tdmScheduleNumber(input$tdmSchLower),
                    upper = tdmScheduleNumber(input$tdmSchUpper),
                    after = tdmScheduleNumber(input$tdmSchAfter) * MINS_PER_HOUR,
                    from = if (is.null(times$aucFrom)) NA_real_ else times$aucFrom),
      step = tdmScheduleNumber(input$tdmSchStep),
      maxDose = tdmScheduleNumber(input$tdmSchMax),
      course = isTRUE(input$tdmSchCourse),
      changeCost = changeCost,
      format = format, reference = reference))
  }

  shiny::observeEvent(input$tdmSchOpen, {
    scheduleSuggestion(NULL)
    d <- drug(); f <- fit(); DT <- doseTable()
    if (is.null(d) || is.null(f) || inherits(f, "tdmError") || is.null(DT)) {
      shiny::showNotification("Enter a drug and at least one dose first.", type = "warning")
      return()
    }
    why <- tdmEngineScheduleEligibility(f, d)
    if (!is.null(why)) { shiny::showNotification(why, type = "warning", duration = 10); return() }
    entry <- f$drugs[[d]]
    format <- scheduleFormat()
    obs <- observations()
    levels <- if (is.null(obs)) numeric(0)
              else suppressWarnings(as.numeric(obs$Time[as.character(obs$Drug) == d]))
    levels <- levels[is.finite(levels)]
    seed <- tdmEngineScheduleSeed(edition, f, d, DT, obs, maximum(), defaults)
    shiny::showModal(shiny::modalDialog(
      title = paste0("Suggest a dose schedule for ", d),
      shiny::tags$p(class = "small text-muted",
        "A schedule from a start time on, for this patient: the measured levels fit it, and with ",
        "none the model's typical patient. The doses before the start are kept. The schedule is ",
        "for the most likely patient; the next level is what corrects it."),
      tdmEngineScheduleForm(seed, entry, levels, format, scheduleReference, concUnitsOf(d),
                            longest = max(tdmEngineLengths(edition, format[["unit"]]))),
      shiny::uiOutput("tdmSchResult"),
      footer = shiny::tagList(
        shiny::actionButton("tdmSchSuggest", "Suggest", class = "btn-primary"),
        shiny::modalButton("Close")),
      size = "l", easyClose = TRUE))
  })

  # An area metric (a course's AUC, or a maintenance AUC24) targets an area, so
  # the Target input's label gains " x h", as in stanpumpR's dialog; it is
  # built with the drug's units at open, so this follows the read-as.
  shiny::observeEvent(input$tdmSchMetric, {
    d <- drug()
    if (is.null(d)) return()
    area <- isTRUE(asScalarString(input$tdmSchMetric) %in% c("auc", "auc24"))
    shiny::updateTextInput(session, "tdmSchTarget",
                           label = paste0("Target (", concUnitsOf(d),
                                          if (area) " \u00D7 h" else "", ")"))
    # The default's numbers belong to the default's reading: under a reading
    # of another kind they are emptied, and put back with it (R/tdm-schedule.R,
    # "A target is a number and what it is read as, together")
    fields <- tdmScheduleTargetOnMetric(
      asScalarString(input$tdmSchMetric),
      list(input$tdmSchTarget, input$tdmSchLower, input$tdmSchUpper), defaultTarget(d))
    if (!is.null(fields)) {
      shiny::updateTextInput(session, "tdmSchTarget", value = fields[["value"]])
      shiny::updateTextInput(session, "tdmSchLower", value = fields[["lower"]])
      shiny::updateTextInput(session, "tdmSchUpper", value = fields[["upper"]])
    }
  })

  # The drug's default target as the form shows it
  defaultTarget <- function(d)
    tdmScheduleShownTarget(tdmScheduleTargetDefault(d, defaults))

  shiny::observeEvent(input$tdmSchSuggest, {
    scheduleSuggestion(NULL)
    entries <- readScheduleEntries()
    if (is.character(entries)) { shiny::showNotification(entries, type = "error"); return() }
    d <- drug(); f <- fit(); DT <- doseTable()
    if (is.null(d) || is.null(f) || inherits(f, "tdmError") || is.null(DT)) return()
    obs <- observations()
    result <- tryCatch(
      tdmSchedule(d, f$drugs, DT, data.frame(Time = numeric(0), Event = character(0)),
                  start = entries$start, units = entries$units, change = entries$change,
                  maintenance = entries$maintenance, target = entries$target,
                  reachBy = entries$reachBy, holdTo = entries$holdTo,
                  step = entries$step, maxDose = entries$maxDose,
                  notBefore = { lv <- obs$Time[as.character(obs$Drug) == d]
                                if (length(lv)) max(lv) else NA_real_ },
                  # Interactions on, to match stanpumpR (see tdmEngineFit): a
                  # no-op for a drug with no interacting partner, and for
                  # carbamazepine the autoinduction makes the schedule nonlinear,
                  # so tdmSchedule() refuses it (tdmScheduleRefused) rather than
                  # giving an uninduced schedule that drifts from the app.
                  antiseizureInteractions = TRUE, course = entries$course,
                  changeCost = entries$changeCost, longest = edition$longest),
      tdmScheduleRefused = function(e) structure(conditionMessage(e), class = "tdmRefused"),
      error = function(e) structure(paste("Suggest a schedule failed:", conditionMessage(e)),
                                    class = "tdmRefused"))
    if (inherits(result, "tdmRefused")) {
      shiny::showNotification(unclass(result), type = "error", duration = 12)
      return()
    }
    scheduleSuggestion(list(result = result, drug = d, start = entries$start, entries = entries,
                            format = entries$format, reference = entries$reference,
                            levels = if (is.null(obs)) NULL else obs[as.character(obs$Drug) == d, ]))
  })

  output$tdmSchResult <- shiny::renderUI({
    s <- scheduleSuggestion()
    if (is.null(s)) return(NULL)
    r <- s$result; format <- s$format; target <- s$entries$target
    units <- concUnitsOf(s$drug)
    shown <- function(x) trimws(formatC(x, digits = 3, format = "fg"))
    metricName <- tolower(names(TDM_SCHEDULE_METRICS)[TDM_SCHEDULE_METRICS == target$metric])
    # AUC24 values are an area, the concentration units times hours
    metricUnits <- if (identical(target$metric, "auc24")) paste0(units, " \u00D7 h") else units
    shiny::tagList(
      shiny::tags$hr(),
      shiny::tags$h6("The schedule"),
      shiny::tags$ul(class = "small",
        lapply(tdmScheduleRowText(r$rows, format, s$reference, s$start, r$course), shiny::tags$li)),
      if (identical(target$metric, "auc"))
        shiny::tags$p(class = "small", tdmScheduleAucText(r$highest, target, units))
      else
        shiny::tags$p(class = "small", paste0(
          sprintf("From the reach-by time to the hold-to time the %s is in the band %s%% of the time",
                  metricName, round(100 * r$inBand)),
          sprintf("; its highest is %s %s", shown(r$highest), metricUnits),
          if (is.finite(r$steady))
            sprintf("; on the maintenance it reaches %s %s at %s.", shown(r$steady), metricUnits,
                    bayesTimeLabel(r$steadyTime, format, s$reference))
          else ".")),
      if (length(r$notes)) shiny::tags$p(class = "small text-muted", paste(r$notes, collapse = " ")),
      shiny::checkboxInput("tdmSchNextLevel", "Suggest when to take the next level", FALSE),
      shiny::uiOutput("tdmSchNextLevelText"),
      shiny::plotOutput("tdmSchPlot", height = "260px"))
  })

  nextLevel <- shiny::reactive({
    s <- scheduleSuggestion()
    if (is.null(s) || !isTRUE(input$tdmSchNextLevel)) return(NULL)
    tdmScheduleNextLevel(s$result, s$entries$units, s$start, s$entries$target$metric,
                         TIME_UNITS[[s$format[["unit"]]]])
  })

  output$tdmSchNextLevelText <- shiny::renderUI({
    s <- scheduleSuggestion(); n <- nextLevel()
    if (is.null(s) || !isTRUE(input$tdmSchNextLevel)) return(NULL)
    if (is.null(n))
      return(shiny::tags$p(class = "small",
        if (identical(s$entries$target$metric, "auc"))
          "An area under the curve is not one level a draw would read: the rule has nothing to suggest."
        else "The schedule has no reading after its start to suggest."))
    shiny::tags$p(class = "small",
      tdmScheduleNextLevelText(n, s$entries$target, s$format, s$reference,
                               concUnitsOf(s$drug), s$entries$units))
  })

  output$tdmSchPlot <- shiny::renderPlot({
    s <- scheduleSuggestion(); shiny::req(s)
    tdmSchedulePlot(s$result, s$entries, s$levels, s$format, s$drug, concUnitsOf(s$drug), nextLevel())
  })

  invisible()
}
