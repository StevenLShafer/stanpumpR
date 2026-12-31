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
                                       "The plot shows the model's prediction, this patient's, the levels and the ",
                                       "therapeutic range."),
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
# drug's case into its page.
tdmEngineScenarioExample <- function(id, drug, label = NULL) {
  s <- tryCatch(helpScenarioById(id), error = function(e) NULL)
  if (is.null(s) || nrow(s$doses) == 0 || any(as.character(s$doses$Drug) != drug)) return(NULL)
  levels <- s$measurements[as.character(s$measurements$Drug) == drug, c("Time", "Concentration"),
                           drop = FALSE]
  list(id = id, label = if (is.null(label)) s$title else label, summary = s$summary,
       patient = s$patient[c("weight", "height", "age", "sex", "adjustToFFM")],
       doses = s$doses[, c("Time", "Dose", "Units"), drop = FALSE],
       levels = levels)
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
# "drawn_on_metabolite"), that a user can dose and that are offered on their
# own (visibleDrugNames(): a Category, not a model candidate, not illicit).
# A drawn range is the schedule's default target (decision 2); a drug reached
# only by an explicit target (methotrexate's AUC course) comes later, so it
# is not in this set.  Warfarin and phenytoin are in it: their Bayesian
# update works today, and their schedule is greyed until step 2 of the review
# (decision 4), which phase 2 handles.
tdmEngineDrugChoices <- function(drugDefaults = getDrugDefaultsGlobal()) {
  tr <- therapeuticRanges()
  drawn <- unique(as.character(tr$drug[tr$band_status %in% c("drawn", "drawn_on_metabolite")]))
  sort(intersect(drawn, visibleDrugNames(FALSE, drugDefaults)))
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
    if (!is.null(seed$target$source))
      shiny::tags$p(class = "small text-muted",
                    paste0("From the therapeutic range: ", seed$target$source, ".")),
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
#' @param stanpumpRUrl stanpumpR's address (for phase 3's \emph{Open in
#'   stanpumpR}; unused so far).
#' @param ... passed to \code{shiny::shinyApp()}'s options.
#' @returns a Shiny app object.
#' @export
run_tdm_app <- function(stanpumpRUrl = "https://stanpumpr.io/", ...) {
  server <- function(input, output, session) tdmEngineServer(input, output, session, stanpumpRUrl)
  shiny::shinyApp(tdmEngineUI(), server, options = list(...))
}

#' TDMEngineR's page
#'
#' @param edition the edition of the page (\code{tdmEngineEdition()}):
#'   TDMEngineR's own by default, or one drug's, as AmiodaroneR's is.
#' @keywords internal
tdmEngineUI <- function(edition = tdmEngineEdition()) {
  choices <- tryCatch(tdmEngineDrugChoices(), error = function(e) character(0))
  default <- if ("warfarin" %in% choices) "warfarin" else if (length(choices)) choices[1] else ""
  # A sentence under a control, where the edition has one
  note <- function(text) if (is.null(text)) NULL else shiny::p(class = "small", text)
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
        sep = "\n")))),
    shiny::div(id = "tdm-busy", shiny::div(class = "box", "Working. This may take a moment...")),
    shiny::div(class = "tdm-shell",
      shiny::div(class = "tdm-side",
        shiny::h3(edition$name),
        do.call(shiny::p, c(list(class = "small"), as.list(edition$intro))),

        # The drug: a choice, or, in an edition for one drug, no control at
        # all (the server reads the edition, never an input)
        if (is.null(edition$drug)) shiny::tagList(
          shiny::h4("Drug"),
          shiny::selectizeInput("tdmDrug", NULL, choices = choices, selected = default, width = "100%")),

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
                           0, 100, edition$variability$clearance, step = edition$variabilityStep$between),
        shiny::sliderInput("tdmVolCV", "Between-patient, volume (CV %)",
                           0, 100, edition$variability$volume, step = edition$variabilityStep$between),
        shiny::sliderInput("tdmResCV", "Within-patient (CV %)",
                           0, 100, edition$variability$residual, step = edition$variabilityStep$residual),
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
      typical = edition$band,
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
  # and never before.  Those fields are the browser's: the server asks it to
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
    patientShown <- function(p) {
      same <- function(x, y) {
        x <- suppressWarnings(as.numeric(x))
        length(x) == 1 && is.finite(x) && isTRUE(all.equal(x, as.numeric(y)))
      }
      same(input$tdmWeight, p$weight) && same(input$tdmHeight, p$height) &&
        same(input$tdmAge, p$age) && identical(sexOf(input$tdmSex), sexOf(p$sex)) &&
        identical(!isFALSE(input$tdmAdjustToFFM), !isFALSE(p$adjustToFFM))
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
      exampleStamp <<- exampleStamp + 1L
      failedExample(FALSE)
      pendingExample(list(example = example, stamp = exampleStamp))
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
      if (patientShown(pending$example$patient)) {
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
  })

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
