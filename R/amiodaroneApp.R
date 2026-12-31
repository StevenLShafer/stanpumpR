# AmiodaroneR: therapeutic drug monitoring of long-term oral amiodarone, on a
# page of its own
#
# Steven L. Shafer, 2026-12-30: "I want to create a new routine called
# 'AmiodaroneR'. It will be TDM, but just for amiodarone. I'll create a link
# to 'AmiodaroneR.io' once the routine is written and merged. The point is to
# help clinicians adjust amiodarone doses during chronic therapy to balance
# cardiac rhythm stability against amiodarone toxicity. This has been a
# lifetime goal of my friend, Tim Pollak."  Design, decisions and how it is
# deployed: docs/amiodarone-r.md.
#
# WHAT IT IS
# ==========
# A fourth app of the package (run_amiodarone_app(); R/standalone-apps.R
# selects it with STANPUMPR_APP=amiodarone), and an EDITION of the TDMEngineR
# page (tdmEngineEdition(), R/tdmEngineApp.R): the same page and the same
# server with the drug fixed to "amiodarone" and amiodarone's own defaults.
# So it has no pharmacokinetics of its own, and no page of its own either.
# The model is the library's amiodarone (R/drugs_amiodarone.R: Pollak,
# Bouillon and Shafer 2000), the update is bayesianUpdateDrugs(), the
# schedule is tdmSchedule() and the plot is simulationPlot(), exactly as
# TDMEngineR and stanpumpR call them: a case entered here, in TDMEngineR and
# in stanpumpR's Therapeutic Drug Monitoring panel gives the same numbers at
# the same settings (test-amiodarone-app.R).
#
# WHAT DIFFERS FROM TDMEngineR, AND WHY
# =====================================
# 1. One drug, and no control that chooses it.  The server reads the edition,
#    never an input, so nothing a browser sends can make this page run
#    another drug.
#
# 2. FIVE YEARS, not one.  Amiodarone's terminal half-life is 55 days and its
#    patients take it for years (Pollak's cohort: a mean of 24 months, up to
#    92).  stanpumpR's longest plot is a year, which is the limit of its
#    update and its schedule too (BAYES_MAX_TIME).  A year cannot hold both
#    the doses a level depends on and the months after it: a model started
#    with an empty body nine months before a level is 2.5% short of steady
#    state then, and six months before, 7.6% (0.8% at a year, 0.01% at two;
#    test-amiodarone-app.R has the independent solution these come from).
#    So this
#    edition names its own longest time (AMIODARONE_APP_YEARS), which
#    bayesianUpdateDrugs(longest =) and tdmSchedule(longest =) take; every
#    other caller keeps the year.  The engines need nothing: the model is
#    two compartments with a constant daily rate, in closed form, and five
#    years cost what one does, a fraction of a second.
#
# 3. The variability sliders start at amiodarone's own values, where
#    TDMEngineR's start at the library's medians.  They are read from the
#    variability registry (inst/extdata/pkVariability.csv, through
#    tdmEnginePriors(), R/tdmEngineApp.R), as every drug's page reads its
#    own; docs/bayesian-tdm-review/amiodarone.md has the re-estimate they
#    come from.
#
# 4. Suggest a schedule rounds to 100 mg/day, the half of a scored 200 mg
#    tablet, and draws a level every four weeks, where its own defaults are a
#    step taken from the dose running and a level a week.  The plot shades
#    the whole range, 1.0 to 2.5 mg/L, and runs at least half a year past the
#    last dose or level entered.
#
# 5. Examples the page can load, and under the estimate the three numbers a
#    clinician adjusting a long-term dose asks for: this patient's clearance,
#    what the dose now running settles at, and the dose that settles at the
#    target.  At steady state the level is the daily dose over the
#    clearance, which is not new arithmetic: it is the model's own steady
#    state, and the test holds it to a five-year simulation.
#
# WHAT IT DOES NOT DO
# ===================
# It fits amiodarone's level only.  Desethylamiodarone is drawn, as the
# library draws it, and is not fitted, having no therapeutic range.  It
# models no effect and no toxicity: the range is the label's, and the
# target, 1.5 mg/L, is Pollak's.  Intravenous amiodarone is another model
# (R/drugs_amiodaroneIV.R) and is not on this page.
#
# This file is read before R/constants.R and R/tdmEngineApp.R, so nothing at
# its top level may use a constant or a function of theirs: the numbers
# below are plain, and everything else is inside a function.

# The drug, as the library names it
AMIODARONE_APP_DRUG <- "amiodarone"

# How long a case may run, years.  Claude's figure, a [decision] for Shafer:
# past two years nothing of an earlier dose is left (0.01% at the model's
# half-life), so five holds any history a level can depend on and three
# years after it.
AMIODARONE_APP_YEARS <- 5

# THE SLIDERS' STARTING VALUES are not in this file.  Until 2026-12-31 they
# were a constant here, 33%, 100% and 29%; they are now amiodarone's rows of
# the variability registry (inst/extdata/pkVariability.csv), which
# tdmEnginePriors() reads for every drug's page, so that a drug's priors are
# data in one place (Steven L. Shafer, 2026-12-31, of drug pages that take up
# variability as it is read: "Build it that way").  The values are the same,
# and test-amiodarone-app.R pins them.
#
# They are the fit of the paper's own 76 patients with every typical value
# held at Table II and a log-transformed residual, which is the form the
# update uses (docs/bayesian-tdm-review/amiodarone.md, "The variability,
# re-estimated with NONMEM"): log-domain SDs of 0.32 on CL1/F, 0.86 on V2/F
# and 0.82 on CL2/F, and 0.28 on the residual.  The one volume slider starts
# from V2/F's, 105%, shown as 100, where the slider stops; the data support
# no variability on V1.  The paper prints no residual at all, and its own
# between-patient figures are 31% on clearance and 58% and 56% on the two
# volume terms.  The registry marks the rows as a re-estimate, which no
# source prints.
#
# A [decision] for Shafer.  He chose, on 2026-12-11, the fit with the
# paper's own error model as the one that matches the paper; its residual is
# proportional plus additive (19.4% and 0.173 mg/L), which the update cannot
# carry, and how it should is still open in that document.  These are the
# values he gave Pollak on 2026-12-09 for use with the sliders, 33% and 29%.

# Suggest a schedule's dose step, mg/day: half of the scored 200 mg tablet
AMIODARONE_APP_DOSE_STEP <- 100

# Suggest a schedule's default time between levels, days: four weeks, half a
# half-life.  Claude's figure, a [decision] for Shafer.
AMIODARONE_APP_LEVEL_DAYS <- 28

# How far past the last dose or level the plot runs at least, days: half a
# year, a little over three half-lives, so that the plot shows where the
# level is going on the dose now running.  Claude's figure.
AMIODARONE_APP_AHEAD_DAYS <- 182

# The plot lengths the page offers beyond the app's own year, years
AMIODARONE_APP_PLOT_YEARS <- c(1.5, 2, 3, 4, 5)

# The lengths a case's plot may have, minutes, by unit: stanpumpR's own up to
# a year, then to AMIODARONE_APP_YEARS.
#
# Both units end at the same time, the longest a case runs
# (amiodaroneAppLongest()).  In whole weeks alone the weekly lengths ended at
# 260 weeks, five days short of the 1,825 days the daily ones reach, so a
# level entered in those five days was fitted while the page was in days and
# set aside once it was in weeks, and Suggest a schedule's own default hold-to
# time, which is counted to the longest time, was refused there (Devin's
# review of PR 1483).  tdmEngineEdition() now refuses lengths that end
# anywhere else.
amiodaroneAppLengths <- function() {
  years <- AMIODARONE_APP_PLOT_YEARS[AMIODARONE_APP_PLOT_YEARS <= AMIODARONE_APP_YEARS]
  longest <- amiodaroneAppLongest()
  ends <- function(lengths) sort(unique(c(lengths[lengths < longest], longest)))
  list(days = ends(c(MAX_TIMES[["days"]]$times, floor(365 * years) * MINS_PER_DAY)),
       weeks = ends(c(MAX_TIMES[["weeks"]]$times, 52 * years * MINS_PER_WEEK)))
}

# The longest a case runs, minutes
amiodaroneAppLongest <- function() AMIODARONE_APP_YEARS * 365 * MINS_PER_DAY

# A case of long-term therapy for the page to load, which no stanpumpR
# teaching scenario can be: stanpumpR's plot ends at a year.  A 72-year-old
# woman of 65 kg and 160 cm is loaded within the label's ranges and kept on
# 400 mg/day, the label's usual maintenance.  Her levels are those of a
# patient like her who clears amiodarone at 0.70 of the model's rate, read
# off the model at days 90, 365 and 730 and rounded to one decimal (2.41,
# 3.02 and 3.06 mg/L); test-amiodarone-app.R recomputes them.  The model's
# typical patient of her size settles at 2.14 mg/L on that dose, inside the
# range; she settles at 3.1, above it.
amiodaroneAppChronicExample <- function() {
  list(
    id = "long-term-high-level",
    label = "Two years on 400 mg/day, and levels above the range",
    summary = paste(
      "A 72-year-old woman of 65 kg was loaded with 800 mg/day for two weeks and 600 mg/day",
      "for four, and has taken 400 mg/day since. Her levels were 2.4 mg/L at three months,",
      "3.0 at one year and 3.1 at two: above the range, and settled. The update reads them",
      "as a clearance about three quarters of the model's. Open Suggest a schedule to see",
      "the dose that brings her back to 1.5 mg/L."),
    patient = list(weight = 65, height = 160, age = 72, sex = "female", adjustToFFM = TRUE),
    doses = data.frame(Time = c(0, 14, 42) * MINS_PER_DAY, Dose = c(800, 600, 400),
                       Units = "mg/day PO", stringsAsFactors = FALSE),
    levels = data.frame(Time = c(90, 365, 730) * MINS_PER_DAY,
                        Concentration = c(2.4, 3.0, 3.1), stringsAsFactors = FALSE))
}

# The cases the page offers: long-term therapy first, which is what the page
# is for, then two of stanpumpR's own teaching scenarios
amiodaroneAppExamples <- function() {
  Filter(Negate(is.null), list(
    amiodaroneAppChronicExample(),
    tdmEngineScenarioExample("amiodarone-level-taper", AMIODARONE_APP_DRUG,
                             "Loading: a high level at four weeks"),
    tdmEngineScenarioExample("amiodarone-pollak-regimen", AMIODARONE_APP_DRUG,
                             "Starting: Pollak's stepped loading, no level yet")))
}

# The three numbers under the estimate, from a fit (tdmEngineFit()): the
# patient's clearance and the model's for a patient of this size (L/day),
# the dose running at the end of the doses entered (mg/day; NA for none),
# what that dose settles at (mg/L), the target and the range (mg/L) with the
# daily doses that settle at each, and the terminal half-life (days).  NULL
# where the fit has no amiodarone.
#
# At steady state the level is the daily dose over the clearance.  That is
# the model's own steady state (a constant rate into a linear model), read
# from the clearance the fit already holds, and the test holds it to the
# simulated level after five years.
amiodaroneAppSteadyState <- function(fit, drug = AMIODARONE_APP_DRUG, DT = NULL) {
  entry <- fit$drugs[[drug]]
  prior <- fit$priors[[drug]]
  clearance <- function(e) {
    cl <- e$PK[[1]]$cl1
    if (is.null(cl) || length(cl) != 1 || !is.finite(cl) || cl <= 0) NA_real_ else cl * MINS_PER_DAY
  }
  own <- if (is.null(entry)) NA_real_ else clearance(entry)
  if (!is.finite(own)) return(NULL)
  # The dose running at the end of what was entered, as the simulation takes
  # it: the rate set at the last time a row is entered for, and rows entered
  # for ONE time add (doseLines(): "several rows at one time are summed").
  # The last ROW alone was read here until Devin's review of PR 1483: with 400
  # and 300 mg/day both entered for the last day the curve settled at 700
  # mg/day's level, 3.06 mg/L, above the range, while this said 300 mg/day
  # and 1.31 mg/L, "inside the range".  `rows` is how many were added, which
  # the summary says, a second row for one day being more often a slip than
  # two tablets.
  dose <- NA_real_
  tied <- 0L
  if (!is.null(DT) && nrow(DT) > 0) {
    rows <- DT[as.character(DT$Drug) == drug & as.character(DT$Units) %in% poRateUnits, , drop = FALSE]
    time <- suppressWarnings(as.numeric(rows$Time))
    value <- suppressWarnings(as.numeric(rows$Dose))
    keep <- is.finite(time) & is.finite(value)
    if (any(keep)) {
      last <- keep & time == max(time[keep])
      dose <- sum(value[last])
      tied <- sum(last)
    }
  }
  number <- function(x) { x <- suppressWarnings(as.numeric(x)); if (length(x) == 1 && is.finite(x) && x > 0) x else NA_real_ }
  target <- number(entry$typical); lower <- number(entry$lowerTypical); upper <- number(entry$upperTypical)
  halfLife <- tdmScheduleHalfLife(entry)
  list(clearance = own,
       population = if (is.null(prior)) NA_real_ else clearance(prior),
       individualized = !is.null(entry$bayesian) && !is.null(entry$bayesian$clearance),
       dose = dose, rows = tied,
       steady = if (is.finite(dose)) dose / own else NA_real_,
       target = target, lower = lower, upper = upper,
       targetDose = target * own, lowerDose = lower * own, upperDose = upper * own,
       halfLife = if (is.finite(halfLife)) halfLife / MINS_PER_DAY else NA_real_)
}

# Those numbers in sentences, for the page (the edition's `summary`)
amiodaroneAppSummary <- function(fit, drug = AMIODARONE_APP_DRUG, DT = NULL) {
  s <- amiodaroneAppSteadyState(fit, drug, DT)
  if (is.null(s)) return(NULL)
  shown <- function(x, digits = 3) trimws(formatC(signif(x, digits), digits = digits, format = "fg"))
  mg <- function(x) format(round(x / 5) * 5, scientific = FALSE, trim = TRUE)
  lines <- list()
  lines <- c(lines, list(
    if (s$individualized && is.finite(s$population))
      sprintf("This patient's clearance is estimated at %s L/day. The model's, for a patient of this size, is %s L/day.",
              shown(s$clearance), shown(s$population))
    else
      sprintf("With no level to fit, the clearance is the model's for a patient of this size: %s L/day.",
              shown(s$clearance))))
  if (is.finite(s$dose) && s$dose > 0 && is.finite(s$steady)) {
    where <- if (is.finite(s$upper) && s$steady > s$upper) ", above the range"
             else if (is.finite(s$lower) && s$steady < s$lower) ", below the range"
             else if (is.finite(s$lower) && is.finite(s$upper)) ", inside the range"
             else ""
    what <- if (s$rows > 1)
        sprintf("the sum of the %d doses entered for the last time (doses entered for one time add)", s$rows)
      else "the last dose entered"
    lines <- c(lines, list(sprintf(
      "On %s mg/day, %s, the level settles at %s mg/L%s.",
      shown(s$dose, 4), what, shown(s$steady), where)))
  }
  if (is.finite(s$targetDose)) {
    range <- if (is.finite(s$lowerDose) && is.finite(s$upperDose))
        sprintf(" The range of %s to %s mg/L takes %s to %s mg/day.",
                shown(s$lower), shown(s$upper), mg(s$lowerDose), mg(s$upperDose))
      else ""
    lines <- c(lines, list(sprintf(
      "A settled level of %s mg/L takes about %s mg/day.%s", shown(s$target), mg(s$targetDose), range)))
  }
  if (is.finite(s$halfLife))
    lines <- c(lines, list(sprintf(paste(
      "The terminal half-life is %s days, so a change of dose takes most of a year to show in full:",
      "the plot shows where the level is on the way."), shown(s$halfLife, 2))))
  shiny::div(class = "tdm-estimate", lapply(lines, function(x) shiny::div(class = "small", x)))
}

# What the page says of the model and its limits, above the intended-use
# statement
amiodaroneAppAbout <- function(stanpumpRUrl = "https://stanpumpr.io/") {
  page <- paste0(sub("[?#].*$", "", stanpumpRUrl), "?help=drugs/amiodarone")
  shiny::tagList(
    shiny::h4("The model, and what it leaves out"),
    shiny::p(class = "small",
      "The model is Pollak, Bouillon and Shafer, ",
      shiny::tags$em("Clin Pharmacol Ther"), " 2000;67:642-652: 77 patients on long-term oral ",
      "amiodarone, 605 trough levels, followed for a mean of two years. ",
      shiny::tags$a(href = page, target = "_blank", rel = "noopener noreferrer",
                    "The model and its limits"), "."),
    shiny::p(class = "small",
      "The range of 1.0 to 2.5 mg/L is the product label's: concentrations much below 1 mg/L are ",
      "often ineffective, and levels above 2.5 mg/L are generally not needed. The target, ",
      "1.5 mg/L, is Pollak's. Neither is a measure of effect in one patient."),
    shiny::p(class = "small",
      "It models no rhythm, no QT interval and no toxicity. Use the lowest effective dose, and ",
      "watch for pulmonary, hepatic, thyroid and visual toxicity whatever the level."),
    shiny::p(class = "small",
      "A low level in a patient treated at home is often missed tablets, not a fast clearance. ",
      "The update cannot tell the two apart."))
}

# The edition of the TDM page that is AmiodaroneR (tdmEngineEdition(),
# R/tdmEngineApp.R)
amiodaroneEdition <- function(stanpumpRUrl = "https://stanpumpr.io/") {
  tdmEngineEdition(
    name = "AmiodaroneR",
    drug = AMIODARONE_APP_DRUG,
    intro = c("Therapeutic drug monitoring for long-term oral amiodarone. ",
              "Enter the patient, the daily doses taken and the serum levels measured. ",
              "The plot shows the model's prediction, this patient's own, the levels and the ",
              "range of 1.0 to 2.5 mg/L."),
    units = c("days", "weeks"), unit = "days",
    lengths = amiodaroneAppLengths(), longest = amiodaroneAppLongest(),
    ahead = AMIODARONE_APP_AHEAD_DAYS * MINS_PER_DAY,
    patient = list(weight = 70, height = 170, age = 65),
    # amiodarone's own, from the variability registry
    variability = tdmEnginePriors(AMIODARONE_APP_DRUG)$variability,
    variabilityStep = list(between = 1, residual = 1),
    variabilityNote = paste(
      "These start at amiodarone's own values, from the 76 patients of the 2000 paper: 33% between",
      "patients on clearance, about 100% on the volumes, and 29% within a patient."),
    doseNote = paste(
      "Times count from the first dose entered, day 0. Each row is the average daily dose from",
      "its day until the next row, and 0 stops the drug. Enter one row for a day: two rows",
      "for the same time are added together. A dose not taken every day is its",
      "average: 200 mg on five days a week is 143 mg/day. The page holds",
      AMIODARONE_APP_YEARS, "years. For a patient treated longer, enter the last years, starting",
      "at least a year before the first level."),
    levelNote = paste(
      "Serum amiodarone, a trough drawn before the morning dose, as the model was fitted;",
      "mcg/mL is the same number as mg/L. Desethylamiodarone is drawn and not fitted: enter",
      "amiodarone's level only."),
    levelUnit = "mcg/mL",
    # the whole range, 1.0 to 2.5 mg/L, which is what a level is read against
    # (TDMEngineR's own since 2026-12-30; said here because this page's words
    # about the range depend on it)
    band = "Range",
    scheduleStep = AMIODARONE_APP_DOSE_STEP,
    scheduleLevels = AMIODARONE_APP_LEVEL_DAYS * MINS_PER_DAY,
    examples = amiodaroneAppExamples(),
    about = amiodaroneAppAbout(stanpumpRUrl),
    summary = amiodaroneAppSummary)
}

#' Run AmiodaroneR, therapeutic drug monitoring of long-term oral amiodarone
#'
#' One patient, the daily doses taken and the serum amiodarone levels
#' measured, with the patient's own pharmacokinetics fitted by stanpumpR's
#' Bayesian update and drawn against the model's and the therapeutic range,
#' and a dose schedule that holds the target (\emph{Suggest a schedule}).  A
#' fourth app of the package and an edition of the TDMEngineR page with the
#' drug fixed (\code{run_tdm_app()}): it shares the page, the server and the
#' engine, and has no pharmacokinetics of its own.  The model is Pollak,
#' Bouillon and Shafer 2000.  A case may run for five years, where
#' TDMEngineR's and stanpumpR's run for one.
#'
#' @param stanpumpRUrl stanpumpR's address, for the page's link to the
#'   model's help page.
#' @param ... passed to \code{shiny::shinyApp()}'s options.
#' @returns a Shiny app object.
#' @export
run_amiodarone_app <- function(stanpumpRUrl = "https://stanpumpr.io/", ...) {
  edition <- amiodaroneEdition(stanpumpRUrl)
  server <- function(input, output, session)
    tdmEngineServer(input, output, session, stanpumpRUrl, edition = edition)
  shiny::shinyApp(tdmEngineUI(edition), server, options = list(...))
}
