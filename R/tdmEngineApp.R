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
# This file is phase 1 of five (docs/tdm-engine-r.md): the page, one drug,
# the patient, the doses, the levels, the Bayesian update and its plot.  The
# schedule (phase 2), the links/reload/record (phase 3), the deployment
# (phase 4) and the Laplace band (phase 5) follow in their own pull requests.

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

# The drug's plotted concentration unit, for the levels grid's column label
# and the plot (drugDefaults$Concentration.Units: "mcg/mL", "ng/mL", and for
# warfarin "INR", for heparinCPB "ACT", which is what a level of those drugs
# is entered and plotted in).
tdmEngineConcentrationUnit <- function(drug, drugDefaults = getDrugDefaultsGlobal(),
                                       international = FALSE) {
  u <- as.character(drugDefaults$Concentration.Units[drugDefaults$Drug == drug])
  if (length(u) == 0 || is.na(u[1]) || !nzchar(u[1])) return("concentration")
  # The units used outside the United States (R/internationalUnits.R): what
  # the levels grid asks for and the plot draws, which for a drug reported in
  # molar units is micromol/L or nmol/L
  if (isTRUE(international)) internationalConcentration(u[1], drug, TRUE)$label else u[1]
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
                          "pulmonaryHypertension", "infection", "race", "ethnicity",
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
    infection = shiny::selectInput(id, label, INFECTION_LABELS, selected = INFECTION_DEFAULT),
    race      = shiny::selectInput(id, label, RACE_LABELS, selected = RACE_DEFAULT),
    ethnicity = shiny::selectInput(id, label, ETHNICITY_LABELS, selected = ETHNICITY_DEFAULT),
    pregnant  = shiny::checkboxInput(id, label, FALSE),
    NULL)
}

# The patient list recalculatePK() wants, from the page's inputs: the four
# fields every model reads, then each covariate the chosen drug reads, read
# from "tdmCov_<field>".  A blank numeric field is NULL (the model's
# assumed-normal value); "pulmonaryHypertension" is read as a logical.  Only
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
      pulmonaryHypertension = identical(v, "yes"),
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
#' @returns the list \code{bayesianUpdateDrugs()} returns (drugs, fits,
#'   problems, failed, cache), with \code{priors} added: the drugs before the
#'   update.  Without levels, \code{drugs} is \code{priors}.
#' @keywords internal
tdmEngineFit <- function(drug, patient, DT, ET = NULL, observations = NULL,
                         pkVariability = BAYES_PK_VARIABILITY_DEFAULT,
                         volumeVariability = BAYES_VOLUME_VARIABILITY_DEFAULT,
                         residualVariability = BAYES_RESIDUAL_VARIABILITY_DEFAULT,
                         maximum = NULL, drugDefaults = getDrugDefaultsGlobal()) {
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
    # One drug per case (decision 1): no antiseizure interactions, and the
    # rebuild is the single drug at the patient's covariates, as stanpumpR's
    # rebuild is but without the physiology step it has no sliders for.
    rebuild = function(d, individual)
      buildPK(DT[DT$Drug == d, , drop = FALSE], individual)[[d]],
    antiseizureInteractions = FALSE,
    maximum = maximum)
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

# ---- The plot length and the time axis -----------------------------------

# The plot length in minutes: the smallest of the unit's standard lengths
# (MAX_TIMES) that holds the last dose or level with a tenth over, or the
# longest.  DT and observations carry their times in minutes already.
tdmEngineMaximum <- function(DT, observations, unit) {
  unit <- validTimeUnit(unit)
  times <- suppressWarnings(as.numeric(c(DT$Time, observations$Time)))
  times <- times[is.finite(times)]
  last <- if (length(times)) max(times, 0) else 0
  lengths <- MAX_TIMES[[unit]]$times
  fit <- lengths[lengths >= last * 1.1]
  if (length(fit)) fit[1] else max(lengths)
}

# ---- The app -------------------------------------------------------------

#' Run TDMEngineR, the therapeutic-drug-monitoring workflow
#'
#' One patient, one drug, the doses given and the levels measured, with the
#' patient's own pharmacokinetics fitted by stanpumpR's Bayesian update and
#' drawn against the model's and the therapeutic range.  A second app of the
#' package, aligned with stanpumpR: it shares the engine (see the file
#' header).  Phase 1 (docs/tdm-engine-r.md): the schedule, the links and the
#' chart record follow.
#'
#' @param stanpumpRUrl stanpumpR's address (for phase 3's \emph{Open in
#'   stanpumpR}; unused in phase 1).
#' @param ... passed to \code{shiny::shinyApp()}'s options.
#' @returns a Shiny app object.
#' @export
run_tdm_app <- function(stanpumpRUrl = "https://stanpumpr.io/", ...) {
  server <- function(input, output, session) tdmEngineServer(input, output, session, stanpumpRUrl)
  shiny::shinyApp(tdmEngineUI(), server, options = list(...))
}

#' TDMEngineR's page
#' @keywords internal
tdmEngineUI <- function() {
  choices <- tryCatch(tdmEngineDrugChoices(), error = function(e) character(0))
  default <- if ("warfarin" %in% choices) "warfarin" else if (length(choices)) choices[1] else ""
  shiny::fluidPage(
    title = "TDMEngineR",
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
      sep = "\n")))),
    shiny::div(class = "tdm-shell",
      shiny::div(class = "tdm-side",
        shiny::h3("TDMEngineR"),
        shiny::p(class = "small",
                 "Enter the drug, the patient, the doses given and the levels measured. ",
                 "The plot shows the model's prediction, this patient's, the levels and the ",
                 "therapeutic range."),

        shiny::h4("Drug"),
        shiny::selectizeInput("tdmDrug", NULL, choices = choices, selected = default, width = "100%"),

        shiny::h4("Patient"),
        shiny::numericInput("tdmWeight", "Weight (kg)", 70, min = 1, max = 250),
        shiny::numericInput("tdmHeight", "Height (cm)", 170, min = 40, max = 230),
        shiny::numericInput("tdmAge", "Age (years)", 40, min = 0, max = 100),
        shiny::selectInput("tdmSex", "Sex", c(Male = "male", Female = "female")),
        shiny::checkboxInput("tdmAdjustToFFM", "Adjust weight to fat-free mass", TRUE),
        shiny::uiOutput("tdmCovariates"),

        shiny::h4("Time"),
        shiny::selectInput("tdmUnit", "Times are in",
                           stats::setNames(names(TIME_UNITS), tools::toTitleCase(names(TIME_UNITS))),
                           selected = "hours"),

        shiny::h4("Doses given"),
        shiny::uiOutput("tdmDosesGrid"),

        shiny::h4("Levels measured"),
        shiny::uiOutput("tdmLevelsGrid"),

        shiny::h4("Units"),
        shiny::checkboxInput(INTERNATIONAL_UNITS_INPUT, INTERNATIONAL_UNITS_LABEL, FALSE),
        shiny::p(class = "small",
                 "Levels and the plot in mg/L and \u00b5g/L, which are the same numbers as ",
                 "mcg/mL and ng/mL, or in \u00b5mol/L for a drug whose concentration is ",
                 "reported in molar units; the laboratory fields in \u00b5mol/L and g/L. ",
                 "It changes only what is shown and what a field asks you to type."),

        shiny::h4("Variability"),
        shiny::sliderInput("tdmPkCV", "Between-patient, clearance (CV %)",
                           0, 100, BAYES_PK_VARIABILITY_DEFAULT, step = BAYES_PK_VARIABILITY_STEP),
        shiny::sliderInput("tdmVolCV", "Between-patient, volume (CV %)",
                           0, 100, BAYES_VOLUME_VARIABILITY_DEFAULT, step = BAYES_PK_VARIABILITY_STEP),
        shiny::sliderInput("tdmResCV", "Within-patient (CV %)",
                           0, 100, BAYES_RESIDUAL_VARIABILITY_DEFAULT, step = BAYES_RESIDUAL_VARIABILITY_STEP),

        shiny::p(class = "small", style = "margin-top: 16px;",
                 "An advisory simulator intended to facilitate perioperative patient care, teaching ",
                 "and research. It does not control drug delivery, has not been reviewed or cleared by ",
                 "any regulatory agency, and how its predictions apply to a patient is a matter of ",
                 "clinical judgment.")
      ),
      shiny::div(class = "tdm-main",
        shiny::uiOutput("tdmEstimate"),
        shiny::plotOutput("tdmPlot", height = "520px")
      )
    )
  )
}

#' TDMEngineR's server
#' @keywords internal
tdmEngineServer <- function(input, output, session, stanpumpRUrl = "https://stanpumpr.io/") {
  defaults <- getDrugDefaultsGlobal()
  drug <- shiny::reactive({
    d <- input$tdmDrug
    if (is.character(d) && length(d) == 1 && d %in% tdmEngineDrugChoices(defaults)) d else NULL
  })
  unit <- shiny::reactive(validTimeUnit(input$tdmUnit))
  # The units used outside the United States (R/internationalUnits.R).  The
  # plot follows the box; the fields and the levels grid are NOT drawn again
  # when it changes, which emptied them: their numbers are converted where
  # they are (below), and each says which unit it is in -- a field through
  # the tracker, the levels grid through its tag.
  units <- shiny::reactive(internationalUnits(input[[INTERNATIONAL_UNITS_INPUT]]))
  shown <- shiny::reactiveVal(FALSE)
  TDM_UNIT_FIELDS <- c(tdmCov_creatinine = "creatinine", tdmCov_albumin = "albumin")
  tracker <- internationalFieldTracker(input, names(TDM_UNIT_FIELDS), FALSE)
  # the levels typed so far, converted, for the grid drawn again in the new
  # unit; NULL for a fresh grid
  levelsSeed <- shiny::reactiveVal(NULL)
  # a change of the time unit draws the grid afresh, as it did before the box
  shiny::observeEvent(unit(), levelsSeed(NULL), ignoreInit = TRUE)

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

  # The doses grid, its unit choices the chosen drug's.  Rebuilt when the
  # drug changes (a new drug is a new case), so it opens with blank rows.
  output$tdmDosesGrid <- shiny::renderUI({
    d <- drug(); if (is.null(d)) return(shiny::p(class = "small", "Choose a drug."))
    du <- tdmEngineDoseUnits(d, defaults)
    data <- data.frame(Time = rep("", 4), Dose = rep("", 4),
                       Units = rep(du$default, 4), stringsAsFactors = FALSE)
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
    seed <- levelsSeed()
    if (!is.null(seed) && identical(seed$drug, d)) {
      si <- seed$si
      data <- seed$rows
    } else {
      si <- shiny::isolate(shown())
      data <- data.frame(Time = rep("", 4), Concentration = rep("", 4), stringsAsFactors = FALSE)
    }
    conc <- tdmEngineConcentrationUnit(d, defaults, si)
    # the tag says which unit the grid's numbers are in, so a level is read in
    # it until the grid drawn in the other unit has reached the browser
    tableGridInput("tdmLevels", tag = if (si) "si" else "us",
      columns = list(
        tableColumn("Time", sprintf("Time (%s)", unit()), type = "number"),
        tableColumn("Concentration", sprintf("Level (%s)", conc), type = "number")),
      data = data, rowMenu = TRUE, label = "Levels measured")
  })

  # The dose table, in minutes, from the grid: complete rows only
  doseTable <- shiny::reactive({
    d <- drug(); if (is.null(d)) return(NULL)
    rows <- tableGridRead(input$tdmDoses,
      list(tableColumn("Time", type = "number"), tableColumn("Dose", type = "dose"),
           tableColumn("Units", type = "select")))
    if (is.null(rows) || nrow(rows) == 0) return(NULL)
    t <- suppressWarnings(as.numeric(rows$Time)) * TIME_UNITS[[unit()]]
    dose <- suppressWarnings(as.numeric(rows$Dose))
    keep <- is.finite(t) & t >= 0 & is.finite(dose) & nzchar(as.character(rows$Units))
    if (!any(keep)) return(NULL)
    out <- data.frame(Drug = d, Time = t[keep], Dose = dose[keep],
                      Units = as.character(rows$Units)[keep], stringsAsFactors = FALSE)
    out[order(out$Time), , drop = FALSE]
  })

  # The measured levels, in minutes, for the chosen drug
  observations <- shiny::reactive({
    d <- drug(); if (is.null(d)) return(NULL)
    rows <- tableGridRead(input$tdmLevels,
      list(tableColumn("Time", type = "number"), tableColumn("Concentration", type = "number")))
    if (is.null(rows) || nrow(rows) == 0) return(NULL)
    t <- suppressWarnings(as.numeric(rows$Time)) * TIME_UNITS[[unit()]]
    conc <- suppressWarnings(as.numeric(rows$Concentration))
    keep <- is.finite(t) & t >= 0 & is.finite(conc) & conc > 0
    if (!any(keep)) return(NULL)
    # Typed in the units the grid asked for; the pharmacokinetics read the
    # drug's own (R/internationalUnits.R)
    data.frame(Drug = d, Time = t[keep],
               Concentration = concentrationEntered(conc[keep], d, defaults,
                                                    identical(tableGridTag(input$tdmLevels), "si")),
               stringsAsFactors = FALSE)
  })

  # The box: each laboratory field's number converted where it is, and the
  # levels typed so far drawn again in the new unit, so that ticking it
  # changes neither the patient nor the levels
  shiny::observeEvent(units(), ignoreInit = TRUE, {
    si <- units()
    if (identical(si, shiny::isolate(shown()))) return()
    for (id in names(TDM_UNIT_FIELDS)) {
      if (is.null(input[[id]])) { tracker$settle(id, si); next }
      f <- INTERNATIONAL_PATIENT_FIELDS[[TDM_UNIT_FIELDS[[id]]]]
      internationalConvertField(session, tracker, id, f$quantity, si, f$label,
                                range = c(f$min, f$max, f$step), siStep = f$siStep)
    }
    # The levels grid is drawn again in the new unit whatever it holds, so
    # its heading says the unit its numbers are read in
    d <- drug()
    if (!is.null(d)) {
      rows <- tableGridRead(input$tdmLevels,
        list(tableColumn("Time", type = "number"), tableColumn("Concentration", type = "number")))
      if (is.null(rows) || nrow(rows) == 0)
        rows <- data.frame(Time = rep("", 4), Concentration = rep("", 4), stringsAsFactors = FALSE)
      from <- identical(tableGridTag(input$tdmLevels), "si")
      factor <- concentrationFactor(d, defaults, si) / concentrationFactor(d, defaults, from)
      conc <- suppressWarnings(as.numeric(rows$Concentration))
      moved <- vapply(seq_along(conc), function(i)
        if (is.finite(conc[i])) format(signif(conc[i] * factor, 6), trim = TRUE, digits = 6)
        else as.character(rows$Concentration[i]), "")
      levelsSeed(list(drug = d, si = si,
                      rows = data.frame(Time = as.character(rows$Time), Concentration = moved,
                                        stringsAsFactors = FALSE)))
    }
    shown(si)
  })

  maximum <- shiny::reactive(tdmEngineMaximum(doseTable(), observations(), unit()))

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
                   drugDefaults = defaults),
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
    step <- axisTimeStep(0, m, u)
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
      typical = "Mid",
      international = units())
    result$plotObject
  })

  invisible()
}
