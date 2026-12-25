# -----------------------------------------------------------------------------
# Help pages generated from the drug library
# -----------------------------------------------------------------------------
# Provenance
# ----------
# Drafted by Claude Code (Claude Fable 5.1), 2026-10-06, at the request of
# Steven L. Shafer.  Verified by tests/testthat/test-help-drugs.R.
#
# Every drug in inst/extdata/drugDefaults_global.csv gets a help page that is
# computed, not written: the model function in R/drugs_<drug>.R is run at a
# handful of reference patients and its volumes, clearances, rate constants,
# half-lives and effect-site equilibration are tabulated, together with the
# units, typical range and thresholds from the defaults table and the citation
# the model function returns.  The user's guide noted that a hand-maintained
# model table "drifted once already"; this one cannot.
#
# The narrative about each model -- the population it was fitted to, where it
# is extrapolated, who did the work -- is Markdown in inst/app-help/drugs/<drug>.md
# and is appended to the generated page.
# -----------------------------------------------------------------------------

#' The patients at which the drug models are tabulated
#'
#' Chosen to show which covariates a model responds to: the reference adult
#' most models are centred on; a woman, for the models with a sex term; an
#' older adult; an obese adult (BMI 41, which switches remifentanil to the Kim
#' model); a child; and an infant (dexmedetomidine switches to its infant model
#' at age <= 1).
#' @noRd
helpReferencePatients <- function() {
  data.frame(
    label  = c("Reference adult", "Adult woman", "Older adult", "Obese adult", "Child", "Infant"),
    age    = c(40, 40, 80, 40, 5, 0.5),
    weight = c(70, 60, 70, 120, 20, 7),
    height = c(170, 165, 170, 170, 110, 65),
    sex    = c(SEX_MALE, SEX_FEMALE, SEX_MALE, SEX_MALE, SEX_MALE, SEX_MALE),
    stringsAsFactors = FALSE
  )
}

#' getDrugPK() for one reference patient, or NULL if the model errors
#' @noRd
helpDrugPK <- function(drug, patient, drugDefaults = getDrugDefaultsGlobal(), ...) {
  row <- drugDefaults[drugDefaults$Drug == drug, ]
  if (nrow(row) == 0) return(NULL)
  tryCatch(
    suppressWarnings(getDrugPK(
      drug = drug,
      weight = patient$weight,
      height = patient$height,
      age = patient$age,
      sex = patient$sex,
      drugDefaults = row,
      ...
    )),
    error = function(e) NULL
  )
}

#' The drug's model function, or NULL for a drug without one (the gases)
#' @noRd
helpDrugFunction <- function(drug) {
  if (!exists(drug, mode = "function")) return(NULL)
  get(drug, mode = "function")
}

#' The raw list a drug's model function returns at one patient, or NULL
#'
#' This is the function's own output, before getDrugPK() turns it into rate
#' constants: it is where the metabolite link and its formation parameters
#' live.  `...` is for `cyp2d6` and `adjustToFFM`, passed only when the
#' function declares them.
#' @noRd
helpDrugModelOutput <- function(drug, patient, ...) {
  fn <- helpDrugFunction(drug)
  if (is.null(fn)) return(NULL)
  args <- list(weight = patient$weight, height = patient$height, age = patient$age, sex = patient$sex)
  extra <- list(...)
  extra <- extra[names(extra) %in% names(formals(fn))]
  tryCatch(suppressWarnings(do.call(fn, c(args, extra))), error = function(e) NULL)
}

#' Does the drug's model declare this argument (cyp2d6, adjustToFFM)?
#' @noRd
helpDrugDeclares <- function(drug, arg) {
  fn <- helpDrugFunction(drug)
  !is.null(fn) && arg %in% names(formals(fn))
}

#' The drugs whose model names `drug` as its active metabolite
#' @noRd
helpParentDrugs <- function(drug, drugDefaults = getDrugDefaultsGlobal()) {
  iv <- drugDefaults$Drug[!isGasDrug(drugDefaults$Drug)]
  adult <- helpReferencePatients()[1, ]
  Filter(function(d) {
    X <- helpDrugModelOutput(d, adult)
    # The closed-form metabolite route, or a transit chain's (enalaprilat,
    # dihydroartemisinin)
    identical(X$metabolite$name, drug) ||
      identical(X$transitChain$metabolite$name, drug) ||
      # the factor VIII a VWF concentrate protects (R/vwfFactorVIII.R)
      identical(X$factorVIIIResponse$name, drug)
  }, iv)
}

#' Whether the fat-free-mass switch changes this model's parameters
#'
#' Evaluated at the obese reference patient, where the fat-free-mass and
#' total-weight factors differ most.  NA when the model takes no such switch.
#' @noRd
helpDrugRespondsToFFM <- function(drug, drugDefaults = getDrugDefaultsGlobal()) {
  if (!helpDrugDeclares(drug, "adjustToFFM")) return(NA)
  obese <- helpReferencePatients()[4, ]
  on <- helpDrugPK(drug, obese, drugDefaults, adjustToFFM = TRUE)
  off <- helpDrugPK(drug, obese, drugDefaults, adjustToFFM = FALSE)
  if (is.null(on) || is.null(off)) return(NA)
  a <- on$PK[[PK_EVENT_DEFAULT]]
  b <- off$PK[[PK_EVENT_DEFAULT]]
  !isTRUE(all.equal(c(a$v1, a$v2, a$v3, a$cl1, a$cl2, a$cl3),
                    c(b$v1, b$v2, b$v3, b$cl1, b$cl2, b$cl3)))
}

helpHalfLife <- function(lambda) {
  if (is.null(lambda) || length(lambda) == 0 || is.na(lambda) || lambda <= 0) return(NA_real_)
  log(2) / lambda
}

#' A half-life for a table whose column is in minutes
#'
#' Minutes, as every other time on the page, but a half-life of a day or
#' more also gives its length in days, so that amiodarone's 55-day terminal
#' half-life does not read only as "79,700".  (Claude Code, 2026-10-07, at
#' the request of Steven L. Shafer.)
#' @noRd
helpFormatHalfLife <- function(minutes) {
  shown <- helpFormatNumber(minutes)
  long <- !is.na(minutes) & is.finite(minutes) & minutes >= MINS_PER_DAY
  shown[long] <- sprintf("%s (%s d)", shown[long], helpFormatNumber(minutes[long] / MINS_PER_DAY))
  shown
}

#' Does the drug's defaults row carry no typical-range band?
#'
#' A drug with no established range (desethylamiodarone), or none that
#' applies to its model (amiodaroneIV, whose chronic trough window does not
#' describe loading), carries zeros in the band columns, which the plot draws
#' as no band at all; the help says so rather than printing "0 to 0", and the
#' drug's narrative says why.  (Claude Code, 2026-10-07; worded for both
#' cases 2026-10-08.)
#' @noRd
helpNoBand <- function(row) {
  isTRUE(row$Lower == 0) && isTRUE(row$Upper == 0) && isTRUE(row$Typical == 0)
}

#' Volumes, clearances and derived constants of a drug at the reference patients
#'
#' @returns a data frame with one row per patient for which the model ran:
#'   covariates, V1-V3 (L), CL1-CL3 (L/min), k10-k31 (1/min), the three
#'   disposition half-lives (min), ke0 (1/min), its half-time, tPeak (min) and
#'   the citation in force for that patient
#' @noRd
helpDrugParameterTable <- function(drug, drugDefaults = getDrugDefaultsGlobal(),
                                   patients = helpReferencePatients(), ...) {
  rows <- lapply(seq_len(nrow(patients)), function(i) {
    p <- patients[i, ]
    pk <- helpDrugPK(drug, p, drugDefaults, ...)
    if (is.null(pk)) return(NULL)
    d <- pk$PK[[PK_EVENT_DEFAULT]]
    if (is.null(d)) d <- pk$PK[[1]]
    lambdas <- sort(c(d$lambda_1, d$lambda_2, d$lambda_3), decreasing = TRUE)
    # A one- or two-compartment model carries placeholder volumes of 1 L for
    # the compartments it lacks, with zero clearance into them.  Report those
    # as absent rather than as a litre.
    v2 <- if (isTRUE(d$cl2 > 0)) d$v2 else NA_real_
    v3 <- if (isTRUE(d$cl3 > 0)) d$v3 else NA_real_
    data.frame(
      Patient = p$label, Age = p$age, Weight = p$weight, Height = p$height, Sex = p$sex,
      V1 = d$v1, V2 = v2, V3 = v3,
      CL1 = d$cl1, CL2 = d$cl2, CL3 = d$cl3,
      k10 = d$k10, k12 = d$k12, k13 = d$k13, k21 = d$k21, k31 = d$k31,
      halfLife1 = helpHalfLife(lambdas[1]),
      halfLife2 = helpHalfLife(lambdas[2]),
      halfLife3 = helpHalfLife(lambdas[3]),
      ke0 = d$ke0,
      ke0HalfTime = helpHalfLife(d$ke0),
      tPeak = pk$tPeak,
      # Which curve tPeak was observed against ("IV" or "PO"), and whether the
      # model supplied ke0 directly instead of a tPeak (desmetramadol)
      tPeakRoute = if (is.null(pk$tPeakRoute)) ROUTE_IV else pk$tPeakRoute,
      ke0Supplied = isTRUE(pk$tPeak == 0) && isTRUE(d$ke0 > 0),
      metabolite = if (is.null(pk$metaboliteName)) "" else pk$metaboliteName,
      events = paste(pk$pkEvents, collapse = ", "),
      reference = pk$reference,
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(NULL)
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}

helpConcentrationUnits <- function(units) {
  switch(as.character(units),
         "mcg" = "mcg/mL", "ng" = "ng/mL", "mg" = "mg/mL", "pg" = "pg/mL",
         "%" = "% of one atmosphere",
         # An osmotic agent is plotted as the serum osmolality it produces.
         "mOsm" = "mOsm/kg (serum osmolality)",
         # Intravenous calcium is plotted as the change in ionized calcium.
         "mmol" = "mmol/L (change in ionized calcium)",
         # The insulins are dosed in units and plotted in microunits per mL.
         "mcU" = "mcU/mL (microunits per mL, = mU/L)",
         # Heparin is measured by its activity, warfarin by the INR.
         "IU" = "IU/mL (activity)",
         # A factor concentrate: the patient's own activity plus the infused
         # (R/factorBaselines.R), in IU/dL, which is % of normal.
         "IUdL" = "IU/dL (activity, % of normal, baseline included)",
         # Fibrinogen concentrate: the patient's own level plus the infused
         "mgdL" = "mg/dL (baseline included)",
         # Intravenous immunoglobulin: serum IgG, the patient's own included
         "gL" = "g/L (serum IgG, baseline included)",
         "INR" = "INR (international normalized ratio)",
         # Heparin on bypass is plotted as the activated clotting time (R/act.R).
         "ACT" = "ACT (s, activated clotting time)",
         as.character(units))
}

# The citation as plain text, for the drug index: a URL that ends it is
# dropped, one inside it is replaced by its site's name, as citationHTML()
# shows it (R/utils-shiny-ui.R); an unrecognised URL stays as written.
helpReferenceShort <- function(reference) {
  if (is.null(reference) || is.na(reference) || !nzchar(reference)) return("Not available")
  links <- citationLinks(reference)
  if (!is.null(links)) {
    for (i in rev(seq_len(nrow(links)))) {
      after <- substr(reference, links$end[i] + 1L, nchar(reference))
      trailing <- !nzchar(trimws(after))
      reference <- paste0(substr(reference, 1L, links$start[i] - 1L),
                          if (trailing) "" else links$label[i], after)
    }
  }
  trimws(sub("\\s+https?://\\S+$", "", reference))
}

helpDrugUnits <- function(row) {
  u <- row$Units
  if (is.list(u)) u <- u[[1]]
  # getDrugDefaultsGlobal() gives Units as a list column, already split; with
  # splitUnits = FALSE it is the raw comma-joined string.  Splitting here makes
  # the helper give the same answer either way: without it doseRoute() reads
  # "mg IM,mcg IM,mg IN,mcg IN" as one unit and finds only the last route, so a
  # drug offering two routes silently loses one.
  u <- unlist(strsplit(as.character(u), ",", fixed = TRUE))
  u <- trimws(u)
  u <- u[!is.na(u) & nzchar(u)]
  u
}

#' The terminal half-life a saturable model approaches at low concentration
#'
#' Below Km the Michaelis-Menten term Vmax C / (Km + C) becomes (Vmax/Km) C,
#' an ordinary first-order clearance, so the model is linear in that limit and
#' has a terminal half-life.  It is NOT the half-life in the parameter table
#' above: that one is computed from the linear compartments alone, and a drug
#' whose peripheral compartment is declared inside the saturable block (GHB's
#' k23/k32) has v2 = 1 there, so the table reports its one-compartment value.
#' GHB's is 17.9 minutes against a true low-concentration terminal half-life of
#' 82 minutes, which is why this is computed rather than borrowed.
#'
#' @param X a drug model's output, carrying a `michaelisMenten` block
#' @returns the terminal half-life in minutes, or NA when the block is absent
#' @noRd
helpSaturableTerminalHalfLife <- function(X) {
  mm <- X$michaelisMenten
  if (is.null(mm)) return(NA_real_)
  # Saturable binding (linagliptin, vildagliptin) makes even the
  # low-concentration limit depend on the target's capacity: not computed.
  if (!is.null(mm$rapidBinding) || !is.null(mm$targetBinding)) return(NA_real_)
  set <- X$PK[[PK_EVENT_DEFAULT]]
  v1 <- set$v1
  if (!isTRUE(v1 > 0) || !isTRUE(mm$km > 0)) return(NA_real_)
  # CL/V1 in the low-C limit, with any parallel linear clearance (exenatide)
  clLinear <- if (is.null(mm$clLinear)) 0 else mm$clLinear
  k10 <- (mm$vmax / mm$km + clLinear) / v1
  if (!isTRUE(k10 > 0)) return(NA_real_)
  # The peripheral compartment, declared as k23/k32 (GHB) or as the PK set's
  # cl2 and v2 (exenatide)
  if (!is.null(mm$k23)) {
    k12 <- mm$k23
    k21 <- mm$k32
  } else if (isTRUE(set$cl2 > 0) && isTRUE(set$v2 > 0)) {
    k12 <- set$cl2 / v1
    k21 <- set$cl2 / set$v2
  } else {
    k12 <- k21 <- 0
  }
  sd <- mm$saturableDistribution
  if (!is.null(sd)) {
    # A saturable distribution compartment (paclitaxel) is, below its Km, a
    # third compartment entered at Vmax/(Km V1) and left at k21: the slowest
    # eigenvalue of the three-compartment rate matrix
    k13 <- sd$vmax / sd$km / v1
    # its return: first order (k21), or saturable from the store's volume v,
    # which below Km is the clearance vmax / km over v
    k31 <- if (is.null(sd[["volume"]])) sd$k21 else sd$vmax / sd$km / sd[["volume"]]
    A <- matrix(c(-(k10 + k12 + k13), k12, k13,
                  k21, -k21, 0,
                  k31, 0, -k31), 3, 3)
    # (an absent linear compartment, k12 = k21 = 0, adds a spurious zero)
    rates <- -Re(eigen(A, only.values = TRUE)$values)
    return(log(2) / min(rates[rates > 1e-12]))
  }
  if (k12 <= 0 || k21 <= 0) return(log(2) / k10)
  # The slower root of the two-compartment characteristic equation
  s <- k10 + k12 + k21
  beta <- (s - sqrt(s^2 - 4 * k10 * k21)) / 2
  log(2) / beta
}

#' Section heading as an HTML string
#' @noRd
helpH2 <- function(text) sprintf("<h2>%s</h2>", htmltools::htmlEscape(text))

#' The teaching scenarios that give a drug, as a Markdown-free HTML list
#' @noRd
helpScenariosUsingDrugHTML <- function(drug, scenarios = helpScenarios()) {
  scen <- Filter(function(s) drug %in% s$doses$Drug, scenarios)
  if (length(scen) == 0) return("")
  items <- vapply(scen, function(s) {
    sprintf('<li><a href="#" data-help-page="scenarios/%s">%s</a> \u2014 %s</li>',
            s$id, htmltools::htmlEscape(s$title), htmltools::htmlEscape(s$summary))
  }, character(1))
  paste0(helpH2("Teaching scenarios that use this drug"),
         "<ul>", paste(items, collapse = ""), "</ul>")
}

#' A short label for a pregnancy source: the first author's surname and year
#'
#' From the registry's `source` field, a semicolon-separated list of
#' citations; the first is the one the table links.
#' @noRd
helpPregnancySourceShort <- function(source) {
  first <- trimws(strsplit(source, ";", fixed = TRUE)[[1]][1])
  if (is.na(first) || !nzchar(first)) return("")
  author <- regmatches(first, regexpr("^[[:alpha:]'-]+", first))
  year <- regmatches(first, regexpr("(19|20)[0-9]{2}", first))
  label <- paste(c(author, year), collapse = " ")
  if (nzchar(label)) label else substr(first, 1, 40)
}

#' Registry text made safe for Markdown: a literal asterisk (CYP2C9*1/*1)
#' must not open an emphasis
#' @noRd
helpPregnancyEscape <- function(x) gsub("*", "\\*", x, fixed = TRUE)

#' What each pregnancy group means, as the drug pages and the pregnancy page say it
#' @noRd
PREGNANCY_GROUP_LABELS <- c(
  applied = "Adjusted when Pregnant is ticked.",
  unquantified = "Changed in pregnancy, but not by an amount the library can apply: not adjusted.",
  unchanged = "Studied in pregnancy, with no meaningful change: not adjusted.",
  unknown = "No human pharmacokinetic data in pregnancy were found: not adjusted.",
  source_pregnant = "The model was fitted in pregnant women, so it already describes them: Pregnant changes nothing.",
  not_applicable = "Pregnant changes nothing for this drug."
)

#' The Pregnancy section of a drug's page
#'
#' The drug's row of the pregnancy registry (pregnancyFindings(),
#' R/pregnancy.R): what is known, what the model applies, and the sources,
#' so every drug's page says what the literature review found for it.
#'
#' @param drug the drug's name
#' @returns HTML, or "" for a drug with no row
#' @noRd
helpDrugPregnancyHTML <- function(drug) {
  f <- pregnancyFindings()
  r <- f[f$drug == drug, ]
  if (nrow(r) == 0) return("")
  r <- r[1, ]
  evidence <- paste(c(
    if (nzchar(r$design)) r$design,
    if (!is.na(r$n)) sprintf("n = %s", r$n),
    if (nzchar(r$trimester)) sprintf("trimester: %s", r$trimester),
    if (nzchar(r$comparator)) sprintf("compared with %s", r$comparator),
    if (nzchar(r$confidence)) sprintf("confidence %s", r$confidence)
  ), collapse = "; ")
  md <- c(
    sprintf("**%s** %s", PREGNANCY_GROUP_LABELS[[r$group]], helpPregnancyEscape(r$finding)),
    if (nzchar(r$applied)) c("", sprintf("**What the model applies:** %s", helpPregnancyEscape(r$applied))),
    if (nzchar(evidence)) c("", sprintf("*Evidence:* %s.", helpPregnancyEscape(evidence))),
    if (nzchar(r$source)) c("", sprintf("*Sources:* %s%s", helpPregnancyEscape(r$source),
                                        if (nzchar(r$source_url)) sprintf(" (<%s>)", r$source_url) else "")),
    "", "See [Pregnancy](help:models/pregnancy)."
  )
  paste0(helpH2("Pregnancy"), helpMarkdownToHTML(paste(md, collapse = "\n")))
}

#' The generated page for one drug or gas, as an HTML string
#' @noRd
helpDrugPageHTML <- function(drug, drugDefaults = getDrugDefaultsGlobal()) {
  row <- drugDefaults[drugDefaults$Drug == drug, ]
  if (nrow(row) == 0) {
    return(sprintf("<p>There is no drug called <code>%s</code> in the library.</p>",
                   htmltools::htmlEscape(drug)))
  }
  row <- row[1, ]
  if (isGasDrug(drug)) return(helpGasPageHTML(drug, row))
  if (isCombinationProduct(drug)) return(helpProductPageHTML(drug, row, drugDefaults))
  helpIvDrugPageHTML(drug, row, drugDefaults)
}

#' The help page of a combination product drawn as its components
#'
#' A product has no model of its own (R/combination-products.R), so its page
#' lists its components, each linked to its own page, which carries the
#' model, the parameters and the pregnancy and therapeutic-range rows.
#' @noRd
helpProductPageHTML <- function(drug, row, drugDefaults) {
  esc <- htmltools::htmlEscape
  spec <- COMBINATION_PRODUCTS[[drug]]
  units <- helpDrugUnits(row)
  byMass <- combinationByMass(drug)
  amounts <- combinationAmounts(drug)
  componentItems <- vapply(names(amounts), function(d) {
    conc <- drugDefaults$Concentration.Units[drugDefaults$Drug == d]
    carried <- if (byMass && !is.null(spec$shareUnit))
      paste0(esc(helpFormatNumber(signif(amounts[[d]], 3))), " ", esc(spec$shareUnit))
    else if (byMass)
      paste0(esc(helpFormatNumber(signif(100 * amounts[[d]], 3))), "% of each dose by weight")
    else
      paste0(esc(helpFormatNumber(amounts[[d]])), " mg a ", esc(spec$unit))
    paste0("<li>", helpPageLink(paste0("drugs/", d)), ": ", carried,
           ", drawn in ", esc(helpConcentrationUnits(conc)), "</li>")
  }, character(1))
  drawnAs <- if (length(componentItems) == 1)
    "A combination product, drawn as its one active component" else
    sprintf("A combination product, drawn as its %d components", length(componentItems))
  enteredIn <- if (!is.null(spec$dosedIn)) paste0(spec$dosedIn, ", as its label doses it,") else
    if (byMass) "the combined weight of its ingredients, as its label doses it," else
    paste0(spec$unit, "s")
  glance <- data.frame(
    Property = c("Given as", "Units offered in the dose table", "Default unit", "Category"),
    Value = c(
      drawnAs,
      paste(units, collapse = ", "),
      as.character(row$Default.Units),
      as.character(row$Category)
    ),
    stringsAsFactors = FALSE
  )
  narrative <- helpMarkdownToHTML(helpReadMarkdown(paste0("drugs/", drug)))
  paste0(
    helpH2("At a glance"), helpTableHTML(glance),
    helpH2("Components"),
    "<p>A dose of ", esc(drug), " is entered in ", esc(enteredIn), " and simulated as its ",
    "drawn components, each from its own model and drawn in its own panel. A component that ",
    "is there only to change the other's efficacy or exposure, such as a beta-lactamase ",
    "inhibitor, is not drawn. The models, their ",
    "parameters, their pregnancy findings and their therapeutic ranges are on the ",
    "components' pages.</p>",
    "<ul>", paste(componentItems, collapse = ""), "</ul>",
    if (nzchar(narrative)) paste0(helpH2("About this product"), narrative) else "",
    helpDrugFdaLabelHTML(drug),
    helpDrugDigestsHTML(drug),
    helpScenariosUsingDrugHTML(drug),
    helpH2("See also"),
    "<ul>",
    "<li>", helpPageLink("drugs/index", "All drugs"), "</li>",
    "<li>", helpPageLink("models/covariates"), "</li>",
    "</ul>"
  )
}

#' The searchable text of a drug's page, without running the model
#'
#' The title, the drug's name, its category and units, the citation its model
#' function returns, its narrative and the scenarios that use it.  What is
#' left out is numbers: the parameter tables and half-lives.
#' @noRd
helpDrugSearchText <- function(drug, drugDefaults = getDrugDefaultsGlobal(),
                               scenarios = helpScenarios()) {
  row <- drugDefaults[drugDefaults$Drug == drug, ]
  if (nrow(row) == 0) return("")
  row <- row[1, ]
  modelOut <- helpDrugModelOutput(drug, helpReferencePatients()[1, ])
  reference <- if (is.character(modelOut$reference)) modelOut$reference else ""
  narrative <- helpMarkdownToHTML(helpReadMarkdown(paste0("drugs/", drug)))
  helpPlainText(paste(
    helpDrugTitle(drug), drug, as.character(row$Category),
    paste(helpDrugUnits(row), collapse = ", "),
    reference, narrative, helpScenariosUsingDrugHTML(drug, scenarios)
  ))
}

helpIvDrugPageHTML <- function(drug, row, drugDefaults) {
  params <- helpDrugParameterTable(drug, drugDefaults)
  units <- helpDrugUnits(row)
  concUnits <- helpConcentrationUnits(row$Concentration.Units)
  adult <- helpReferencePatients()[1, ]
  pkRef <- helpDrugPK(drug, adult, drugDefaults)
  modelOut <- helpDrugModelOutput(drug, adult)
  metabolite <- if (is.null(pkRef$metaboliteName)) NULL else pkRef$metaboliteName
  parents <- helpParentDrugs(drug, drugDefaults)
  # A drug with no effect site in the model (tPeak and ke0 both zero).  When it
  # also names a metabolite it is a prodrug, such as codeine, whose effect
  # appears on the metabolite's row; without one (an antibiotic, say) it is
  # simply plotted as plasma only.  A model can say it is NOT a prodrug
  # (prodrug = FALSE): amiodarone is active itself, and merely has no
  # effect-site model, so its effect is not "the metabolite's".
  noEffectSite <- !is.null(pkRef) && isTRUE(pkRef$tPeak == 0) &&
    isTRUE(pkRef$PK[[PK_EVENT_DEFAULT]]$ke0 == 0)
  prodrug <- noEffectSite && !is.null(metabolite) && !isFALSE(modelOut$prodrug)
  # An antibiotic's threshold is free drug at the MIC; see R/antibioticThresholds.R
  mic <- antibioticMic(drug)

  # --- At a glance -----------------------------------------------------------
  esc <- htmltools::htmlEscape
  route <- doseRoute(units)
  routes <- c(if (ROUTE_PO %in% route) "oral", if (ROUTE_SL %in% route) "sublingual",
              if (ROUTE_IM %in% route) "intramuscular", if (ROUTE_IN %in% route) "intranasal",
              if (ROUTE_SC %in% route) "subcutaneous",
              if (ROUTE_TD %in% route) "transdermal (a patch)",
              if (ROUTE_RA %in% route) "by tissue injection (regional anesthesia)")
  intravenous <- any(units %in% c(bolusUnits, infusionUnits, calciumUnits, iuUnits, ivPotencyUnits, milliunitRateUnits,
                      aminophyllineUnits, caffeineCitrateUnits, caffeineSodiumBenzoateUnits))
  tci <- any(units %in% tciUnits)
  product <- combinationProductFor(drug)
  given <- if (length(units) == 0 && !is.na(product)) {
    paste0("Not dosed directly: a component of ", product,
           ", given in the dose table as ", product)
  } else if (length(units) == 0) {
    paste0("Not dosed directly: appears only as the active metabolite of ",
           paste(helpDrugTitle(parents), collapse = " and "))
  } else if (intravenous && length(routes)) {
    paste0("Intravenous, also ", paste(routes, collapse = " and "))
  } else if (intravenous) {
    "Intravenous"
  } else {
    paste0(tools::toTitleCase(paste(routes, collapse = " and ")), " only")
  }
  unitsShown <- if (length(units)) paste(units, collapse = ", ") else
    "None: this drug cannot be entered in the dose table"
  # A drug with no dosing unit reads the blank CSV cell as NA, which
  # nzchar() alone would print as "NA"
  defaultShown <- if (!is.na(row$Default.Units) && nzchar(as.character(row$Default.Units)))
    as.character(row$Default.Units) else "\u2014"
  meacShown <- if (!is.na(row$MEAC) && row$MEAC > 0) {
    sprintf("%s %s", helpFormatNumber(row$MEAC), concUnits)
  } else if (prodrug) {
    "None: the effect is the metabolite's, which carries its own MEAC"
  } else if (identical(as.character(row$Category), "Opioids")) {
    # An opioid with no established MEAC (buprenorphine, a partial agonist)
    "None established: not on the MEAC panel (see the model notes)"
  } else {
    "Not an opioid: not on the MEAC panel"
  }
  glance <- data.frame(
    Property = esc(c("Given as", "Concentration units", "Units offered in the dose table",
                     "Default unit", "Target-controlled infusion", "Active metabolite", "Formed from",
                     "Typical concentration (shaded band)",
                     "Typical value", "MEAC", "Recovery threshold (endCe)", "Plot colour")),
    Value = c(
      esc(given),
      esc(concUnits),
      esc(unitsShown),
      esc(defaultShown),
      esc(if (tci) "Yes: Plasma target and Effect site target units" else "No"),
      if (!is.null(metabolite)) helpPageLink(paste0("drugs/", metabolite)) else esc("None modelled"),
      if (length(parents)) paste(vapply(parents, function(p) helpPageLink(paste0("drugs/", p)), character(1)),
                                 collapse = ", ") else esc("Not a modelled metabolite of any drug in the library"),
      esc(if (helpNoBand(row)) "None: no range applies to this model, so no band is drawn"
          else if (!is.null(mic) && antibioticBandIsTrough(drug))
            sprintf("%s to %s %s, total drug: a trough range for monitoring, not an MBC band (the recommended range and its source are below)",
                    helpFormatNumber(row$Lower), helpFormatNumber(row$Upper), concUnits)
          else if (!is.null(mic)) sprintf("%s to %s %s, free drug at the expected MBC of the common pathogens (see below)",
                                          helpFormatNumber(row$Lower), helpFormatNumber(row$Upper), concUnits)
          else sprintf("%s to %s %s", helpFormatNumber(row$Lower), helpFormatNumber(row$Upper), concUnits)),
      esc(if (helpNoBand(row)) "None" else sprintf("%s %s", helpFormatNumber(row$Typical), concUnits)),
      esc(meacShown),
      esc(if (!is.null(mic)) {
            sprintf("%s %s %s, the level at which free drug equals the MIC (%s mg/L); timed on the plasma",
                    helpFormatNumber(row$endCe), concUnits, mic$Plotted, helpFormatNumber(mic$MIC))
          } else if (noEffectSite && !is.na(row$endCe) && row$endCe > 0) {
            sprintf("%s %s, timed on the plasma (no effect site in the model)",
                    helpFormatNumber(row$endCe), concUnits)
          } else if (isTRUE(modelOut$pkPlaceholder)) {
            "None: no time until threshold for a curve computed from its parent's model"
          } else if (noEffectSite) {
            "None by default; a threshold set under Drug Thresholds is timed on the plasma"
          } else if (is.na(row$endCe) || row$endCe <= 0) {
            "None by default; a threshold set under Drug Thresholds is timed on the effect site"
          } else
            sprintf("%s %s", helpFormatNumber(row$endCe), concUnits)),
      paste0(as.character(helpColorSwatch(row$Color)), " ", esc(as.character(row$Color)))
    ),
    stringsAsFactors = FALSE
  )
  # The therapeutic reference range and its source (R/therapeuticRanges.R),
  # for the drugs the registry covers
  range <- therapeuticRange(drug)
  if (!is.null(range))
    glance <- rbind(glance, data.frame(Property = esc("Therapeutic reference range"),
                                       Value = esc(therapeuticRangeSummary(range)),
                                       stringsAsFactors = FALSE))
  glanceHTML <- helpRawTableHTML(glance)

  # --- Model source ----------------------------------------------------------
  sourceHTML <- "<p>The model function returned no citation.</p>"
  if (!is.null(params)) {
    refs <- unique(params$reference)
    items <- vapply(refs, function(r) {
      who <- params$Patient[params$reference == r]
      note <- if (length(refs) > 1) sprintf(" <span class='text-muted small'>(applies to: %s)</span>",
                                             paste(who, collapse = ", ")) else ""
      paste0("<li>", as.character(citationItemHTML(drug, r, row$Color)), note, "</li>")
    }, character(1))
    sourceHTML <- paste0(
      "<p>The pharmacokinetic parameters are those of:</p><ul class='help-citations'>",
      paste(items, collapse = ""), "</ul>",
      "<p class='small text-muted'>This is the citation the model function returns, and what the ",
      "References panel under the plot shows when the drug is simulated. ",
      "The notes further down this page say more about where the parameters come from.</p>"
    )
  }

  # --- Parameters at the reference patients ----------------------------------
  paramsHTML <- "<p>The model could not be evaluated at any reference patient.</p>"
  if (!is.null(params)) {
    shown <- data.frame(
      Patient = sprintf("%s (%s y, %s kg, %s cm, %s)", params$Patient,
                        helpFormatNumber(params$Age), params$Weight, params$Height, params$Sex),
      `V1 (L)` = helpFormatNumber(params$V1),
      `V2 (L)` = helpFormatNumber(params$V2),
      `V3 (L)` = helpFormatNumber(params$V3),
      `CL1 (L/min)` = helpFormatNumber(params$CL1),
      `CL2 (L/min)` = helpFormatNumber(params$CL2),
      `CL3 (L/min)` = helpFormatNumber(params$CL3),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    tPeakShown <- vapply(seq_len(nrow(params)), function(i) {
      if (isTRUE(params$ke0Supplied[i])) return("ke0 supplied by the model")
      if (isTRUE(params$tPeak[i] == 0)) return("none: no effect site")
      paste0(helpFormatNumber(params$tPeak[i]),
             if (identical(params$tPeakRoute[i], ROUTE_PO)) " after an oral dose" else "")
    }, character(1))
    derived <- data.frame(
      params$Patient,
      helpFormatHalfLife(params$halfLife1),
      helpFormatHalfLife(params$halfLife2),
      helpFormatHalfLife(params$halfLife3),
      ifelse(params$ke0 > 0, helpFormatNumber(params$ke0), "none"),
      helpFormatHalfLife(params$ke0HalfTime),
      tPeakShown,
      stringsAsFactors = FALSE
    )
    names(derived) <- c("Patient", "t\u00bd \u03b1 (min)", "t\u00bd \u03b2 (min)",
                        "t\u00bd \u03b3 (min)", "ke0 (1/min)", "t\u00bd ke0 (min)", "tPeak (min)")
    varies <- function(x) length(unique(round(x, 6))) > 1
    # The fat-free-mass switch (docs/weight-adjustment.md): most models are
    # scaled to it by default, a few carry their own size covariate, and one
    # (hydrocodone) is deliberately unscaled.
    ffm <- helpDrugRespondsToFFM(drug, drugDefaults)
    # Whether the model has covariates of its OWN is judged with the switch
    # off, so that a drug that varies between patients only because of the
    # default fat-free-mass scaling is not described as having covariates.
    paramsOff <- if (isTRUE(ffm)) helpDrugParameterTable(drug, drugDefaults, adjustToFFM = FALSE) else params
    ownCovariates <- varies(paramsOff$V1) || varies(paramsOff$CL1)
    covariateNote <- if (ownCovariates) {
      "The parameters change between these patients, so this model has covariates: see the notes below for which ones and how."
    } else if (isTRUE(ffm)) {
      "The published model has no covariates of its own. The values here differ between patients only because of the fat-free-mass scaling, on by default; untick <em>Adjust weight to fat-free mass</em> and they are identical at every size. Dose in per-kilogram units if you want the dose scaled too."
    } else {
      "The parameters are the same for every patient: this model has no covariates, and a dose is the same whether the patient weighs 20 kg or 120 kg. Dose in per-kilogram units if you want size taken into account."
    }
    # Whether the switch moves the reference adult (the table's first row): it
    # does for a model anchored at its source's cohort, whose published values
    # belong to that cohort's typical patient rather than to a 70 kg man.
    referenceMoves <- isTRUE(ffm) && isTRUE(
      (abs(params$V1[1] / paramsOff$V1[1] - 1) > 0.005 ||
         abs(params$CL1[1] / paramsOff$CL1[1] - 1) > 0.005))
    referenceNote <- if (referenceMoves) {
      paste0("This model's published values belong to the typical patient of its source's cohort, so it is ",
             "scaled about that patient, and the reference adult's values differ from the published ones; ",
             "a patient like the cohort's receives the published values. ")
    } else "The 70 kg reference man is unchanged. "
    ffmNote <- if (isTRUE(ffm)) {
      paste0("These values are with <em>Adjust weight to fat-free mass</em> ticked, as it is by default: ",
             "the model is scaled to the patient's fat-free mass rather than total weight. For most models ",
             "that means volumes by the ratio of the patient's fat-free mass to a 70 kg, 170 cm man's, and ",
             "clearances by that ratio to the 0.75 power; a model with its own size term applies it to the ",
             "fat-free-mass weight instead, as its notes describe. ", referenceNote,
             "Unticking the box restores the scaling the published model used. See ",
             helpPageLink("models/fat-free-mass"), ".")
    } else if (isFALSE(ffm)) {
      paste0("The <em>Adjust weight to fat-free mass</em> switch does not change this model: it either carries ",
             "its own body-size covariate or, as its notes explain, is deliberately not scaled. See ",
             helpPageLink("models/fat-free-mass"), ".")
    } else ""
    effectNote <- if (prodrug) {
      paste0("This drug has <strong>no effect site of its own</strong>: ke0 is zero, only the plasma ",
             "concentration is plotted, and the effect appears on the ",
             helpPageLink(paste0("drugs/", metabolite)), " row, which receives the metabolite formed from it. See ",
             helpPageLink("models/metabolites"), ".")
    } else if (noEffectSite) {
      "This model has <strong>no effect site</strong>: ke0 is zero and only the plasma concentration is plotted."
    } else if (any(params$ke0Supplied) && length(units) == 0) {
      paste0("ke0 is supplied by the model rather than solved from a tPeak, because this drug is never dosed ",
             "directly and its time to peak effect is observed after a dose of its parent; see ",
             helpPageLink("models/effect-site", "The effect site and ke0"), ".")
    } else if (any(params$ke0Supplied)) {
      # Dosed directly, with a published equilibration rate (acetaminophen,
      # ibuprofen, alprazolam): the reason is the source, not a parent
      paste0("ke0 is supplied by the model rather than solved from a tPeak, because its source reports the ",
             "equilibration rate itself rather than a time to peak effect; the notes below say where it ",
             "comes from. See ", helpPageLink("models/effect-site", "The effect site and ke0"), ".")
    } else if (any(params$tPeakRoute == ROUTE_PO)) {
      paste0("ke0 is solved so that the effect-site concentration after an <strong>oral</strong> dose peaks at tPeak, ",
             "because that is how this drug's time to peak effect was observed; see ",
             helpPageLink("models/effect-site", "The effect site and ke0"), ".")
    } else {
      paste0("ke0 is solved so that the effect-site concentration after a bolus peaks at tPeak; see ",
             helpPageLink("models/effect-site", "The effect site and ke0"), ".")
    }
    paramsHTML <- paste0(
      "<p>", covariateNote, "</p>",
      if (nzchar(ffmNote)) paste0("<p>", ffmNote, "</p>") else "",
      helpTableHTML(shown, "Volumes and clearances"),
      helpTableHTML(derived, "Half-lives, effect-site equilibration and time to peak effect"),
      "<p class='small text-muted'>The disposition half-lives are ln(2) divided by the ",
      "eigenvalues of the compartment model (\u03b1 fastest, \u03b3 slowest); a dash means the ",
      "compartment is absent, and a half-life of a day or more also gives its length in days (d). ",
      # A saturable model has no fixed clearance and no fixed half-life, so
      # the two tables above would be read as saying something they do not.
      # Say so here rather than leaving it to the section further down.
      if (!is.null(modelOut$michaelisMenten) &&
          (!is.null(modelOut$michaelisMenten$rapidBinding) ||
           !is.null(modelOut$michaelisMenten$targetBinding)))
        paste0("<strong>This drug's binding to its target saturates</strong>, so the clearance and ",
               "half-lives above are those of the unbound drug, not of the total concentration ",
               "plotted; see <em>Saturable binding</em> below. ")
      else if (!is.null(modelOut$michaelisMenten) &&
               isTRUE(modelOut$michaelisMenten$vmax == 0) &&
               !is.null(modelOut$michaelisMenten$autoinduction))
        paste0("<strong>This drug induces its own clearance</strong>, so CL1 and the half-lives ",
               "above are the <strong>uninduced</strong> values, before the first dose; over a ",
               "course of doses the clearance rises and the half-lives shorten. See ",
               "<em>Autoinduction</em> below. ")
      else if (!is.null(modelOut$michaelisMenten))
        paste0("<strong>This drug's elimination saturates</strong>, so neither CL1 nor the half-lives ",
               "above are fixed properties of it. CL1 is the central clearance approached at ",
               "concentrations far BELOW Km, and falls from there as the dose rises. The half-lives ",
               "are computed from the linear compartments alone, so for a drug whose peripheral ",
               "compartment is declared inside the saturable block they are <strong>not</strong> ",
               "that drug's terminal half-life even at vanishing concentration: the ",
               "<em>Saturable elimination</em> section below gives the right one, and the peripheral ",
               "volume that explains the difference. ") else "",
      effectNote, "</p>"
    )
  }

  # --- Active metabolite ---------------------------------------------------
  metaboliteHTML <- ""
  if (!is.null(metabolite) && !is.null(modelOut$metabolite)) {
    m <- modelOut$metabolite
    firstPass <- if (is.null(m$firstPassFraction)) 0 else m$firstPassFraction
    mwRatio <- if (is.null(m$mwRatio)) 1 else m$mwRatio
    formation <- data.frame(
      Parameter = c("Metabolite", "Formation rate constant, kFormation (1/min)",
                    "Formation half-time (min)",
                    "Fraction of an oral dose converted during first pass",
                    "Molecular weight ratio (metabolite / parent)"),
      Value = c(helpPageLink(paste0("drugs/", metabolite)),
                helpFormatNumber(m$kFormation),
                helpFormatHalfLife(log(2) / m$kFormation),
                helpFormatNumber(firstPass),
                helpFormatNumber(mwRatio)),
      stringsAsFactors = FALSE
    )
    phenotypeHTML <- ""
    if (helpDrugDeclares(drug, "cyp2d6")) {
      byPhenotype <- lapply(CYP2D6_VALUES, function(ph) {
        X <- helpDrugModelOutput(drug, adult, cyp2d6 = ph)
        if (is.null(X)) return(NULL)
        fp <- if (is.null(X$metabolite$firstPassFraction)) 0 else X$metabolite$firstPassFraction
        data.frame(phenotype = ph, kFormation = X$metabolite$kFormation, firstPass = fp,
                   cl1 = X$PK[[PK_EVENT_DEFAULT]]$cl1, stringsAsFactors = FALSE)
      })
      byPhenotype <- do.call(rbind, byPhenotype[!vapply(byPhenotype, is.null, logical(1))])
      normal <- byPhenotype[byPhenotype$phenotype == CYP2D6_NORMAL, ]
      if (nrow(byPhenotype) > 0 && nrow(normal) == 1) {
        tab <- data.frame(
          `CYP2D6 phenotype` = tools::toTitleCase(byPhenotype$phenotype),
          `Formation rate, relative to normal` = helpFormatNumber(byPhenotype$kFormation / normal$kFormation),
          `First-pass fraction` = helpFormatNumber(byPhenotype$firstPass),
          `Parent clearance CL1 (L/min)` = helpFormatNumber(byPhenotype$cl1),
          check.names = FALSE, stringsAsFactors = FALSE
        )
        phenotypeHTML <- paste0(
          "<p>Formation is by CYP2D6, so the <strong>CYP 2D6</strong> field in the Patient Profile changes it. ",
          "At the reference adult:</p>",
          helpTableHTML(tab, "Effect of CYP2D6 phenotype"),
          "<p class='small text-muted'>Where formation is a branch of the parent's clearance, the parent's ",
          "own clearance moves with phenotype too, as the last column shows.</p>"
        )
      }
    }
    metaboliteHTML <- paste0(
      helpH2("Active metabolite"),
      "<p>A dose of this drug also produces a curve for <strong>", esc(helpDrugTitle(metabolite)),
      "</strong>, formed from it and added to that drug's own row (a row is created if ",
      esc(helpDrugTitle(metabolite)), " was not given). Formation is a first-order transfer out of ",
      "this drug's central compartment at the rate below; it does not change this drug's own curve, ",
      "whose fitted clearance already includes it. See ", helpPageLink("models/metabolites"), ".</p>",
      helpRawTableHTML(formation, "Formation at the reference adult"),
      phenotypeHTML
    )
  }

  # --- Formed from ------------------------------------------------------------
  formedHTML <- ""
  if (length(parents) && isTRUE(modelOut$pkPlaceholder)) {
    items <- vapply(parents, function(p) {
      paste0("<li>", helpPageLink(paste0("drugs/", p)), "</li>")
    }, character(1))
    formedHTML <- paste0(
      helpH2("Formed from"),
      "<p>This curve is computed from the model of ", if (length(parents) > 1) "these drugs" else "this drug",
      ", and drawn whenever ", if (length(parents) > 1) "one of them is" else "it is",
      " given. It has no time until threshold. The equations are on the parent's page.</p>",
      "<ul>", paste(items, collapse = ""), "</ul>"
    )
  } else if (length(parents)) {
    items <- vapply(parents, function(p) {
      paste0("<li>", helpPageLink(paste0("drugs/", p)), "</li>")
    }, character(1))
    formedHTML <- paste0(
      helpH2("Formed as a metabolite"),
      "<p>This drug is the modelled active metabolite of ", if (length(parents) > 1) "these drugs" else "this drug",
      ". Giving ", if (length(parents) > 1) "any of them" else "it",
      " adds the metabolite formed to this drug's row, whether or not this drug was given itself, and the ",
      "time until threshold is solved from the combined curve. The formation parameters are on the parent's page.</p>",
      "<ul>", paste(items, collapse = ""), "</ul>"
    )
  }

  # --- CYP2C19 phenotype -----------------------------------------------------
  # A model that declares cyp2c19 (escitalopram, citalopram) has its clearance
  # move with the Patient Profile's CYP 2C19 field: tabulate it at the
  # reference adult.
  cyp2c19HTML <- ""
  if (helpDrugDeclares(drug, "cyp2c19")) {
    byPhenotype <- lapply(CYP2C19_VALUES, function(ph) {
      X <- helpDrugModelOutput(drug, adult, cyp2c19 = ph)
      if (is.null(X)) return(NULL)
      data.frame(phenotype = ph, cl1 = X$PK[[PK_EVENT_DEFAULT]]$cl1, stringsAsFactors = FALSE)
    })
    byPhenotype <- do.call(rbind, byPhenotype[!vapply(byPhenotype, is.null, logical(1))])
    normal <- byPhenotype[byPhenotype$phenotype == CYP2C19_NORMAL, ]
    if (!is.null(byPhenotype) && nrow(normal) == 1) {
      tab <- data.frame(
        `CYP2C19 phenotype` = tools::toTitleCase(rev(byPhenotype$phenotype)),
        `Clearance CL1 (L/min)` = helpFormatNumber(rev(byPhenotype$cl1)),
        `Relative to normal` = helpFormatNumber(rev(byPhenotype$cl1) / normal$cl1),
        check.names = FALSE, stringsAsFactors = FALSE
      )
      cyp2c19HTML <- paste0(
        helpH2("CYP2C19 phenotype"),
        "<p>This model's clearance depends on CYP2C19, so the <strong>CYP 2C19</strong> field in the ",
        "Patient Profile changes it. At the reference adult:</p>",
        helpTableHTML(tab, "Effect of CYP2C19 phenotype"),
        "<p class='small text-muted'>Where the source did not estimate a phenotype separately, the ",
        "drug's own description below says which group it is given.</p>"
      )
    }
  }

  # --- CYP2D6 (without a metabolite) and CYP2C9 ------------------------------
  # A model may read a genotype field for its own clearance rather than for a
  # metabolite's formation (haloperidol and aripiprazole: CYP2D6; meloxicam
  # and phenytoin: CYP2C9).  Tabulate what moves at the reference adult: the
  # clearance, or for a Michaelis-Menten model its Vmax.
  cypSection <- function(arg, values, normal, gene, field) {
    if (!helpDrugDeclares(drug, arg)) return("")
    rowsCyp <- lapply(values, function(v) {
      X <- do.call(helpDrugModelOutput, c(list(drug, adult), stats::setNames(list(v), arg)))
      if (is.null(X)) return(NULL)
      data.frame(value = v, cl1 = X$PK[[PK_EVENT_DEFAULT]]$cl1,
                 vmax = if (is.null(X$michaelisMenten$vmax)) NA_real_ else X$michaelisMenten$vmax,
                 stringsAsFactors = FALSE)
    })
    byValue <- do.call(rbind, rowsCyp[!vapply(rowsCyp, is.null, logical(1))])
    if (is.null(byValue) || sum(byValue$value == normal) != 1) return("")
    ref <- byValue[byValue$value == normal, ]
    varies <- function(x) length(unique(round(x, 9))) > 1
    useVmax <- !is.na(ref$vmax) && varies(byValue$vmax)
    moving <- if (useVmax) byValue$vmax else byValue$cl1
    if (!varies(moving)) return("")
    tab <- data.frame(
      byValue$value,
      helpFormatNumber(moving),
      helpFormatNumber(moving / (if (useVmax) ref$vmax else ref$cl1)),
      stringsAsFactors = FALSE
    )
    names(tab) <- c(if (arg == "cyp2c9") "CYP2C9 genotype" else paste(gene, "phenotype"),
                    if (useVmax) "Vmax (mg/min)" else "Clearance CL1 (L/min)",
                    paste("Relative to", normal))
    if (arg != "cyp2c9") tab[[1]] <- tools::toTitleCase(tab[[1]])
    paste0(
      helpH2(paste(gene, if (arg == "cyp2c9") "genotype" else "phenotype")),
      "<p>This model's ", if (useVmax) "maximal elimination rate" else "clearance",
      " depends on ", gene, ", so the <strong>", field, "</strong> field in the Patient Profile changes it. ",
      "At the reference adult:</p>",
      helpTableHTML(tab, paste("Effect of", gene, if (arg == "cyp2c9") "genotype" else "phenotype"))
    )
  }
  cypOtherHTML <- paste0(
    if (is.null(metabolite)) cypSection("cyp2d6", CYP2D6_VALUES, CYP2D6_NORMAL, "CYP2D6", "CYP 2D6") else "",
    cypSection("cyp2c9", CYP2C9_VALUES, CYP2C9_DEFAULT, "CYP2C9", "CYP 2C9"),
    cypSection("cyp2b6", CYP2B6_VALUES, CYP2B6_DEFAULT, "CYP2B6", "CYP 2B6")
  )

  # --- Renal function --------------------------------------------------------
  # A model that reads the Patient Profile's serum creatinine is tabulated
  # above with the field blank: at an assumed normal creatinine for the
  # reference patient's age and sex (R/renalFunction.R).
  renalHTML <- if (helpDrugDeclares(drug, "creatinine")) paste0(
    "<p>This model reads the <strong>Serum creatinine</strong> field in the Patient Profile to estimate ",
    "renal function. The tables on this page leave the field blank, so they are at the normal creatinine ",
    "assumed for each reference patient's age and sex; a higher creatinine lowers the renal part of the ",
    "clearance. See ", helpPageLink("patient-profile"), ".</p>") else ""
  # Likewise the serum albumin, tabulated blank: each model's reference.
  renalHTML <- paste0(renalHTML, if (helpDrugDeclares(drug, "albumin")) paste0(
    "<p>This model reads the <strong>Serum albumin</strong> field in the Patient Profile. The tables on ",
    "this page leave the field blank, so they are at the model's reference albumin. See ",
    helpPageLink("patient-profile"), ".</p>") else "")
  # And the AST, tabulated blank: the model's reference, a normal AST.
  renalHTML <- paste0(renalHTML, if (helpDrugDeclares(drug, "ast")) paste0(
    "<p>This model reads the <strong>Serum AST</strong> field in the Patient Profile. The tables on ",
    "this page leave the field blank, so they are at the model's reference, a normal AST. See ",
    helpPageLink("patient-profile"), ".</p>") else "")

  # --- Absorption routes -----------------------------------------------------
  absorptionHTML <- ""
  if (!is.null(pkRef)) {
    d <- pkRef$PK[[PK_EVENT_DEFAULT]]
    slowRA <- isTRUE(d$ka_RAslow > 0)
    secondPO <- isTRUE(d$ka_PO2 > 0)
    # A subcutaneous drug's absorption rides on the tissue-depot (RA) fields
    # (R/subcutaneous.R), so its rows are named for the route it really has.
    tissue <- if (identical(pkRef$tissueRoute, ROUTE_SC)) "Subcutaneous (SC)" else
      if (identical(pkRef$tissueRoute, ROUTE_TD)) "Transdermal (TD), release from the skin" else
      "Regional anesthesia (RA)"
    routes <- list(PO = if (secondPO) "Oral (PO), first depot" else "Oral (PO)",
                   PO2 = "Oral (PO), second depot", SL = "Sublingual (SL)",
                   IM = "Intramuscular (IM)", IN = "Intranasal (IN)",
                   RA = if (slowRA) paste0(tissue, ", fast depot") else tissue,
                   RAslow = paste0(tissue, ", slow depot"))
    # An oral release into the gut rides on the tissue depot (R/subcutaneous.R):
    # its depot is the oral one, shown once, as oral.
    if (isTRUE(pkRef$zeroOrderPO)) routes$RA <- routes$RAslow <- NULL
    # So does an enteral infusion's without a transit chain (R/enteral.R): its
    # tissue depot is the gut absorption of the oral route, not a regional
    # route of its own.
    if (isTRUE(pkRef$enteralInfusion)) routes$RA <- routes$RAslow <- NULL
    # One transit compartment before the depot, both emptied at ka_PO (a
    # transit chain of two, R/advanceTransitChain.R: levodopa, its gel,
    # opicapone): one oral row, named for the structure.
    tc <- pkRef$transitChain
    # Longer chains of equal steps too (artemether, two transit compartments;
    # lumefantrine, five: Ding 2026).
    transit <- !is.null(tc) && isTRUE(tc$n >= 2) && isTRUE(d$ka_PO > 0) &&
      isTRUE(abs(tc$ktr / d$ka_PO - 1) < 1e-6)
    nTransit <- if (transit) as.integer(tc$n) - 1L else 0L
    transitWords <- if (nTransit == 1L) "one transit compartment" else
      paste(nTransit, "transit compartments")
    if (transit) routes$PO <- paste("Oral (PO), through", transitWords)
    rows <- lapply(names(routes), function(r) {
      ka <- d[[paste0("ka_", r)]]
      if (is.null(ka) || is.na(ka) || ka <= 0) return(NULL)
      data.frame(
        Route = routes[[r]],
        `ka (1/min)` = helpFormatNumber(ka),
        `Absorption half-time (min)` = helpFormatNumber(log(2) / ka),
        `Bioavailability` = helpFormatNumber(d[[paste0("bioavailability_", r)]]),
        `Lag time (min)` = helpFormatNumber(d[[paste0("tlag_", r)]]),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    })
    # Oral forms with absorption of their own (getDrugPK()'s oralFormulations):
    # a unit naming one ("mg PO liquid") uses its row; plain "mg PO", and a
    # form the drug offers without listing it, use the default oral row.
    forms <- names(pkRef$oralFormulations)
    formRows <- lapply(forms, function(f) {
      fd <- pkRef$oralFormulations[[f]][[PK_EVENT_DEFAULT]]
      if (is.null(fd) || !isTRUE(fd$ka_PO > 0)) return(NULL)
      data.frame(
        Route = sprintf("Oral, %s (mg PO %s)", f, f),
        `ka (1/min)` = helpFormatNumber(fd$ka_PO),
        `Absorption half-time (min)` = helpFormatNumber(log(2) / fd$ka_PO),
        `Bioavailability` = helpFormatNumber(fd$bioavailability_PO),
        `Lag time (min)` = helpFormatNumber(fd$tlag_PO),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    })
    formRows <- formRows[!vapply(formRows, is.null, logical(1))]
    if (length(formRows) && length(rows) && identical(rows[[1]]$Route, routes$PO))
      rows[[1]]$Route <- "Oral (PO), default form"
    rows <- c(rows[1], formRows, rows[-1])
    rows <- rows[!vapply(rows, is.null, logical(1))]
    pulses <- pkRef$oralPulses
    pulseNote <- if (length(pulses)) paste(vapply(names(pulses), function(f) {
      p <- pulses[[f]]
      # The reserved default form is every plain oral dose and names no
      # formulation, so it is described as the dose rather than as a product.
      sprintf("%s is released in %d parts (%s of the dose at %s minutes after it is given), each absorbed as the default form. ",
              if (identical(f, ORAL_PULSE_DEFAULT_FORM))
                "Each <strong>mg PO</strong> dose"
              else
                sprintf("An <strong>mg PO %s</strong> dose", f),
              length(p$fraction),
              paste(sprintf("%s%%", helpFormatNumber(100 * p$fraction)), collapse = ", "),
              paste(helpFormatNumber(p$delay), collapse = ", "))
    }, character(1)), collapse = "") else ""
    # Zero-order subcutaneous input (R/subcutaneous.R)
    zero <- pkRef$zeroOrderSC
    zeroOrderNote <- if (is.null(zero)) "" else if (isTRUE(pkRef$zeroOrderPO) && zero$into == "central") sprintf(paste0(
      "Besides the depot, %s%% of each oral dose enters the circulation directly at a constant ",
      "rate over %s minutes %s, and the depot absorbs the rest ",
      "(parallel zero- and first-order absorption). "),
      helpFormatNumber(100 * zero$fraction), helpFormatNumber(zero$duration),
      if (isTRUE(zero$lag > 0)) sprintf("starting %s minutes after it is taken", helpFormatNumber(zero$lag)) else
        "from the moment it is taken") else if (isTRUE(pkRef$zeroOrderPO)) sprintf(paste0(
      "Each oral dose is released into the gut at a constant rate over %s minutes, starting at ",
      "the lag, and absorbed from it first order (sequential zero- and first-order absorption). "),
      helpFormatNumber(zero$duration)) else if (zero$into == "central") sprintf(paste0(
      "Besides the depot%s, %s%% of each SC dose enters the circulation directly at a constant ",
      "rate over %s minutes from the moment of injection (zero-order absorption); the depot ",
      "bioavailability shown is the share it absorbs. "),
      if (slowRA) "s" else "", helpFormatNumber(100 * zero$fraction), helpFormatNumber(zero$duration)) else
      sprintf(paste0("Each SC dose is released into the depot at a constant rate over %s minutes ",
                     "(sequential zero- and first-order absorption). "), helpFormatNumber(zero$duration))
    if (length(rows) > 0) {
      absorptionHTML <- paste0(
        helpH2("Extravascular routes"),
        "<p>Doses with PO, SL, IM, IN, SC or RA units are absorbed by first-order kinetics into the central ",
        "compartment after a lag, with the fraction shown reaching the circulation. ",
        if (identical(pkRef$tissueRoute, ROUTE_SC)) paste0(
          "SC is a subcutaneous injection",
          if (any(units %in% insulinRateUnits)) ", or a continuous subcutaneous infusion from an insulin pump (U/hr SC), which feeds the same depot" else "",
          ". ") else if (identical(pkRef$tissueRoute, ROUTE_TD)) paste0(
          "TD is a transdermal patch, which delivers drug into the skin at a constant rate (mg/day TD) ",
          "while it is worn; the skin releases it first-order, after the patch is removed as well. ",
          "Removing the patch is a rate of 0. ") else if (any(doseRoute(units) == ROUTE_RA)) paste0(
          "RA is a local anesthetic injected into tissue (a nerve block or an infiltration)",
          if (any(units %in% raRateUnits)) ", or infused into it through a perineural catheter (mg/hr RA), which feeds the same depot" else "",
          ". ") else "",
        zeroOrderNote,
        if (length(formRows)) paste0("A unit naming an oral form listed in the table uses that form's ",
                                     "absorption; plain mg PO, and any other form offered, use the default. ") else "",
        pulseNote,
        if (transit) paste0(
          "Each dose passes from its depot through ", transitWords, " into the central compartment, ",
          if (nTransit == 1L) "both" else "all", " emptied at the rate constant shown (",
          if (nTransit == 1L) "two" else nTransit + 1L, " equal first-order steps), so the absorption ",
          "half-time shown is that of each step. ") else "",
        if (isTRUE(pkRef$enteralInfusion)) paste0(
          "The doses (mg PO) and the continuous rate (mg/hr PO) are pumped into the jejunum through ",
          "a tube and absorbed from it this way. ") else "",
        if (secondPO) paste0("Each oral dose is absorbed through two depots in parallel, each with ",
                             "its own lag; the bioavailability of each is its share of the dose. ") else "",
        if (slowRA) paste0("Each ", if (identical(pkRef$tissueRoute, ROUTE_SC)) "SC" else "RA",
                           " dose is absorbed through a fast and a slow depot in parallel; ",
                           "the bioavailability of each is its share of the dose. ") else "",
        "See ",
        helpPageLink("models/absorption"), ".</p>",
        helpTableHTML(do.call(rbind, rows))
      )
      # Dose-dependent absorption: each oral or sublingual dose is scaled by
      # its own fraction (oralSaturationFraction()), in one of five forms.
      saturable <- list(
        list(sat = pkRef$oralSaturation, F = d$bioavailability_PO, route = "Oral",
             doses = c(300, 600, 900, 1200)),
        list(sat = pkRef$sublingualSaturation, F = d$bioavailability_SL, route = "Sublingual",
             doses = c(0.4, 2, 8, 16, 24, 32))
      )
      for (s in saturable) {
        if (is.null(s$sat)) next
        sat <- s$sat
        doses <- if (is.null(sat$exampleDoses)) s$doses else sat$exampleDoses
        f <- s$F * oralSaturationFraction(doses, sat)
        absorbed <- data.frame(helpFormatNumber(doses), helpFormatNumber(f),
                               helpFormatNumber(doses * f), stringsAsFactors = FALSE)
        names(absorbed) <- c(sprintf("%s dose (mg)", s$route), "Fraction absorbed",
                             "Amount absorbed (mg)")
        # a relative bioavailability can exceed 1: its product with the dose is
        # the dose that the reference band would give the same exposure, not a mass
        if (oralSaturationForm(sat) == ORAL_SATURATION_STEP)
          names(absorbed)[2:3] <- c("Relative bioavailability", "Equivalent dose (mg)")
        explanation <- switch(oralSaturationForm(sat),
          saturable = paste0(
            "<p>", s$route, " absorption <strong>saturates</strong>: the fraction absorbed falls as the dose ",
            "rises, as 1 &minus; ", helpFormatNumber(sat$Imax), " &times; D / (",
            helpFormatNumber(sat$ID50), " + D) with D the dose in mg, so the bioavailability above is ",
            "the limit for a very small dose. "),
          rising = paste0(
            "<p>", s$route, " bioavailability <strong>rises with the dose</strong>, as D / (",
            helpFormatNumber(sat$D50), " + D) with D the dose in mg, times the bioavailability above, ",
            "which is its maximum. "),
          # The power acts on apparent clearance (paroxetine, the default) or,
          # with on = "bioavailability", on F itself (opicapone, mirabegron);
          # its sign says whether exposure rises faster or slower than the dose.
          power = paste0(
            "<p>Exposure is <strong>", if (sat$exponent > 0) "more" else "less",
            " than proportional to the dose</strong>: each ", tolower(s$route),
            " dose is scaled by (D / ", helpFormatNumber(sat$Dref), ")<sup>", helpFormatNumber(sat$exponent),
            "</sup> with D the dose in mg. ",
            if (identical(sat$on, "bioavailability"))
              paste0("This is the source's empirical power of the dose on the bioavailability itself, ",
                     "relative to the bioavailability above, which is its value at a dose of ",
                     helpFormatNumber(sat$Dref), " mg; the \"fraction\" is that ratio, and can exceed 1 ",
                     if (sat$exponent > 0) "above" else "below", " the reference dose. ")
            else
              paste0("This carries the source's empirical power of the daily dose ",
                     "on apparent clearance, and reproduces its steady-state exposure for once-daily dosing; the ",
                     "\"fraction\" can exceed 1 ", if (sat$exponent > 0) "above" else "below",
                     " the reference dose, because it is an exposure scale on ",
                     "apparent parameters, not a physical bioavailability. ")),
          reduction = paste0(
            "<p>", s$route, " bioavailability <strong>falls with the dose</strong> above ",
            helpFormatNumber(sat$D0), " mg, as 1 &minus; ", helpFormatNumber(sat$I50),
            " &times; ((D &minus; ", helpFormatNumber(sat$D0), ") / ",
            helpFormatNumber(sat$D50 - sat$D0), ")<sup>", helpFormatNumber(sat$exponent),
            "</sup> with D the dose in mg, relative to a dose of ", helpFormatNumber(sat$D0),
            " mg or less. "),
          exponential = paste0(
            "<p>", s$route, " bioavailability <strong>falls with the dose</strong>, as ",
            helpFormatNumber(sat$Fmin), " + ", helpFormatNumber(sat$Fmax - sat$Fmin),
            " &times; exp(&minus;ln 2 &times; D / ", helpFormatNumber(sat$D50),
            ") with D the dose in mg. It is relative bioavailability on the apparent scale, ",
            "and can exceed 1 for a small dose. "),
          # Written per mg for the patient the page shows (lumefantrine's dose
          # per kilogram, Ding 2026), held within the studied doses.
          linear = paste0(
            "<p>", s$route, " bioavailability <strong>falls with the dose</strong>, as 1 ",
            if (sat$slope < 0) "&minus; " else "+ ", helpFormatNumber(abs(sat$slope)),
            " &times; (D &minus; ", helpFormatNumber(sat$Dref), ") with D the dose in mg, ",
            "held at its value for ", helpFormatNumber(sat$Dmin), " and ",
            helpFormatNumber(sat$Dmax), " mg outside that range, which is the range the source ",
            "studied. It is relative to the source's reference dose and can exceed 1 below it. "),
          step = {
            b <- helpFormatNumber(sat$breaks); fr <- helpFormatNumber(sat$fractions)
            n <- length(b)
            bands <- c(paste0(fr[1], " below ", b[1], " mg"),
                       if (n > 1) paste0(fr[2:n], " from ", b[1:(n - 1)], " to ", b[2:n], " mg"),
                       paste0(fr[n + 1], " above ", b[n], " mg"))
            paste0(
              "<p>", s$route, " bioavailability <strong>steps with the size of the dose</strong>, ",
              "relative to the bioavailability above: ", paste(bands, collapse = "; "), ". ",
              "It is relative bioavailability on the apparent scale, and can exceed 1. ")
          }
        )
        absorptionHTML <- paste0(
          absorptionHTML,
          explanation,
          "Each ", tolower(s$route), " dose is scaled by its own fraction. Doses entered as separate ",
          "rows at the same time are scaled separately, not by their sum.</p>",
          helpTableHTML(absorbed)
        )
      }
    }
  }

  # --- Time until threshold: free drug at the MIC -----------------------------
  micHTML <- ""
  if (!is.null(mic)) {
    unbound <- mic$Plotted == "unbound"
    tab <- data.frame(
      Quantity = c("Target organism", "MIC (free drug)", "What the curve shows",
                   "Unbound (free) fraction at that level", "Threshold on the curve"),
      Value = c(mic$Organism,
                sprintf("%s mg/L", helpFormatNumber(mic$MIC)),
                if (unbound) "Unbound (free) drug" else "Total (bound plus free) drug",
                if (unbound) "Not needed: the curve is already free drug"
                else helpFormatNumber(mic$FreeFraction),
                sprintf("%s %s %s", helpFormatNumber(row$endCe), concUnits, mic$Plotted)),
      stringsAsFactors = FALSE
    )
    micHTML <- paste0(
      helpH2("Time until threshold: free drug at the MIC"),
      "<p>The antibiotics have no effect site, so <em>Time until threshold</em> times the ",
      "<strong>plasma</strong> curve. It shows how long, if no more is given, until <strong>free</strong> ",
      esc(tolower(helpDrugTitle(drug))), " falls below the MIC: the time left above the MIC, which ",
      "is when to redose. It is free drug that acts on the organism, and susceptibility ",
      "breakpoints are set against it.</p>",
      if (unbound) {
        "<p>This model plots <strong>unbound</strong> drug, so the threshold is the MIC itself.</p>"
      } else {
        paste0("<p>This model plots <strong>total</strong> drug, bound plus free, which is what a ",
               "laboratory reports. Binding is not simulated. Instead the threshold is set to the total ",
               "concentration at which the free concentration equals the MIC, using the unbound fraction ",
               "measured at that low level", if (isTRUE(mic$Saturable)) {
                 " (binding is saturable, so the free fraction rises as the concentration rises; the value at the threshold is the one that matters)"
               } else "", ".</p>")
      },
      helpTableHTML(tab),
      "<p class='small text-muted'>Sources: ", esc(mic$MicSource), " ", esc(mic$BindingSource),
      " The threshold can be changed under Settings \u2192 Drug Thresholds; see ",
      helpPageLink("models/recovery"), ".</p>"
    )
  }

  # --- Shaded band: free drug at the MBC -------------------------------------
  mbcHTML <- helpAntibioticMbcHTML(drug, concUnits)

  # --- Parallel systems ------------------------------------------------------
  # A drug plotted as the sum of independent systems (ketorolac: S and R
  # enantiomers; meloxicam: the oral and intravenous fits, each limited to
  # its routes).  The parameter tables above are the drug's own system; the
  # others are listed here at the adult reference patient.
  parallelHTML <- ""
  if (!is.null(pkRef$parallelSystems)) {
    share <- function(x) if (is.null(x)) 1 else x
    systemRow <- function(name, fraction, routes, d) {
      three <- isTRUE(d$k31 > 0)
      data.frame(
        System = name,
        Routes = if (is.null(routes)) "All" else paste(routes, collapse = ", "),
        `Share of each dose` = helpFormatNumber(share(fraction)),
        `V1 (L)` = helpFormatNumber(d$v1), `V2 (L)` = helpFormatNumber(d$v2),
        `V3 (L)` = if (three) helpFormatNumber(d$v3) else "",
        `CL1 (L/min)` = helpFormatNumber(d$cl1), `CL2 (L/min)` = helpFormatNumber(d$cl2),
        `CL3 (L/min)` = if (three) helpFormatNumber(d$cl3) else "",
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }
    rows <- c(
      list(systemRow("This drug's own (tables above)", pkRef$doseFraction, pkRef$routes, pkRef$PK[[1]])),
      lapply(pkRef$parallelSystems, function(sys) systemRow(sys$name, sys$doseFraction, sys$routes, sys$PK[[1]]))
    )
    parallelHTML <- paste0(
      helpH2("Parallel systems"),
      "<p>The plotted concentration is the sum of independent linear systems. Each is given ",
      "its share of every dose by the routes it takes, simulated on its own, and added. The parameter tables above ",
      "are this drug's own system. At the adult reference patient:</p>",
      helpTableHTML(do.call(rbind, rows))
    )
  }

  # --- Events ----------------------------------------------------------------
  eventsHTML <- ""
  if (!is.null(params) && any(nzchar(params$events) & params$events != PK_EVENT_DEFAULT)) {
    withEvents <- params[params$events != PK_EVENT_DEFAULT, ]
    ev <- unique(unlist(strsplit(withEvents$events, ", ")))
    ev <- setdiff(ev, PK_EVENT_DEFAULT)
    eventsHTML <- paste0(
      helpH2("Events that change the kinetics"),
      sprintf("<p>For %s, the parameters change when these clinical events are entered (Graph Options \u2192 Additional plots \u2192 Events): <strong>%s</strong>. See %s.</p>",
              paste(unique(withEvents$Patient), collapse = " and "),
              htmltools::htmlEscape(paste(ev, collapse = ", ")),
              helpPageLink("models/pk-events"))
    )
  }

  # --- Saturable (Michaelis-Menten) elimination ------------------------------
  # Without this the two tables above describe a saturable drug as a linear
  # one: its Vmax and Km appear nowhere, and a peripheral compartment declared
  # through k23/k32 reads as absent.  Phenytoin, GHB and exenatide; the DPP-4
  # inhibitors' saturation is in their binding, described separately below.
  michaelisHTML <- ""
  mmBinding <- !is.null(modelOut$michaelisMenten$rapidBinding) ||
    !is.null(modelOut$michaelisMenten$targetBinding)
  if (!is.null(modelOut$michaelisMenten) &&
      identical(modelOut$michaelisMenten$rapidBinding$plotted, "unbound")) {
    # Vincristine in children: a tissue pool (beta-tubulin) fed from the
    # central amount, the unbound plasma concentration plotted
    michaelisHTML <- paste0(
      helpH2("Saturable binding"),
      "<p>This drug binds a tissue target, filled from the central compartment, whose capacity ",
      "is small: a large dose saturates it, so the unbound concentration plotted is far higher ",
      "early on than the dose alone would predict, and as the bound drug is released the terminal ",
      "phase is longer than the linear compartments give. Elimination and distribution act on ",
      "the unbound drug, so doses do not add independently, and the drug is simulated by ",
      "numerical integration of the whole dose table at once. The binding is fast and is held at ",
      "its equilibrium with the unbound drug. The clearance in the table above is that of the ",
      "unbound drug. See the model description below.</p>")
  } else if (!is.null(modelOut$michaelisMenten) && mmBinding) {
    michaelisHTML <- paste0(
      helpH2("Saturable binding"),
      "<p>This drug binds its target, dipeptidyl peptidase-4, in the plasma and the tissues, and ",
      "the target's capacity is small: at low concentrations most of the drug is bound, and as ",
      "the concentration rises the unbound fraction rises with it. Elimination and distribution ",
      "act on the unbound drug, so the clearance of the total concentration falls as doses fall ",
      "and the terminal phase is long. Doses therefore do not add independently, and the drug is ",
      "simulated by numerical integration of the whole dose table at once. The clearance in the ",
      "table above is that of the unbound drug, not of the total concentration plotted. See the ",
      "model description below.</p>")
  } else if (!is.null(modelOut$michaelisMenten) &&
             isTRUE(modelOut$michaelisMenten$vmax == 0) &&
             !is.null(modelOut$michaelisMenten$autoinduction)) {
    # Autoinduction without saturable elimination (ifosfamide,
    # cyclophosphamide in children, nevirapine): the clearance RISES with
    # exposure, the reverse of what the saturable section says
    michaelisHTML <- paste0(
      helpH2("Autoinduction"),
      "<p>This drug induces the enzyme that clears it. ",
      if (isTRUE(modelOut$michaelisMenten$clLinear > 0))
        "Part of its clearance (the induced route) is multiplied by the amount of that enzyme; the rest is a parallel clearance the enzyme does not change. "
      else "Its clearance is multiplied by the amount of that enzyme. ",
      "The amount is relative to its amount before the first dose, rises while the drug is present ",
      "and returns toward that baseline as the concentration falls, at the enzyme's own turnover ",
      "rate. Clearance therefore <strong>rises</strong> over a course of doses, and later doses are ",
      "cleared faster than the first. Because the clearance depends on the dose history, the drug ",
      "is simulated by numerical integration of the whole dose table at once rather than by ",
      "adding exponentials. The clearance in the table above is the <strong>uninduced</strong> ",
      "one, before the first dose. See the model description below.</p>")
  } else if (!is.null(modelOut$michaelisMenten)) {
    mm <- modelOut$michaelisMenten
    # Vmax is an amount per minute, in the mass that the concentration unit
    # holds per litre (mcg/mL is mg/L; exenatide's pg/mL is ng/L)
    amountUnit <- switch(as.character(row$Concentration.Units),
                         mcg = "mg", ng = "mcg", pg = "ng", mg = "g", "mg")
    rowsMM <- lapply(seq_len(nrow(helpReferencePatients())), function(i) {
      p <- helpReferencePatients()[i, ]
      X <- helpDrugModelOutput(drug, p)
      if (is.null(X) || is.null(X$michaelisMenten)) return(NULL)
      v1 <- X$PK[[PK_EVENT_DEFAULT]]$v1
      k23 <- X$michaelisMenten$k23; k32 <- X$michaelisMenten$k32
      set <- X$PK[[PK_EVENT_DEFAULT]]
      vmaxCol <- sprintf("Vmax (%s/min)", amountUnit)
      out <- data.frame(
        Patient = p$label,
        Vmax = helpFormatNumber(X$michaelisMenten$vmax),
        Km = helpFormatNumber(X$michaelisMenten$km),
        `Peripheral volume (L)` =
          if (!is.null(k23) && !is.null(k32)) helpFormatNumber(k23 / k32 * v1)
          else if (isTRUE(set$cl2 > 0)) helpFormatNumber(set$v2)
          else "\u2014",
        TerminalHalfLife =
          helpFormatHalfLife(helpSaturableTerminalHalfLife(X)),
        check.names = FALSE, stringsAsFactors = FALSE)
      names(out)[names(out) == "Vmax"] <- vmaxCol
      # named here: R takes no \u escape inside backticks, and the R code
      # must be ASCII (R CMD check)
      names(out)[names(out) == "TerminalHalfLife"] <- "Terminal t\u00BD below Km (min)"
      out
    })
    mmTab <- do.call(rbind, rowsMM[!vapply(rowsMM, is.null, logical(1))])
    distributionNote <- if (!is.null(mm$saturableDistribution)) paste0(
      "<p>Distribution saturates too: the drug passes from the central compartment into a further ",
      "compartment at a rate that approaches a ceiling as the concentration rises, and returns ",
      if (is.null(mm$saturableDistribution[["volume"]])) "at first order. That compartment has no volume of its own (it is an amount), so it is not in " else
        "at a rate that saturates in the same way. That compartment is not in ",
      "the tables above; the peripheral volume given is the linear compartment's. The terminal ",
      "half-life below Km includes it.</p>") else ""
    linearNote <- if (isTRUE(mm$clLinear > 0)) paste0(
      "<p>A linear clearance runs in parallel with the saturable one, so the clearance never falls ",
      "below it; the CL1 above is the sum of the two at low concentrations.</p>") else ""
    if (!is.null(mmTab)) {
      mmTab[["Concentration at half maximal rate"]] <- NULL
      salts <- mm$saltFactor
      # The block keys a factor by route or oral form; "default" is the form
      # dosed as plain "mg PO", which means nothing to a reader as it stands.
      saltLabel <- function(key) switch(key,
        default = "the default oral form",
        IV = "intravenous",
        PE = "doses in drug equivalents (PE)",
        key)
      saltNote <- if (length(salts)) paste0(
        "<p>A dose is multiplied by a <strong>salt factor</strong> before it enters: the mass of the ",
        "modelled substance in a unit of what was given, so that a dose of a salt or a prodrug is ",
        "counted as the substance this page plots. Here ",
        paste(sprintf("<strong>%s</strong>, %s",
                      vapply(names(salts), saltLabel, character(1)),
                      vapply(salts, helpFormatNumber, character(1))), collapse = "; "),
        ".</p>") else ""
      michaelisHTML <- paste0(
        helpH2("Saturable elimination"),
        "<p>This drug is <strong>not</strong> eliminated by a fixed clearance. It is removed at a rate ",
        "that approaches a ceiling, Vmax, as the concentration rises, and reaches half that ceiling ",
        "at a concentration Km:</p>",
        "<p class='text-center'><em>rate = Vmax &times; C / (Km + C)</em></p>",
        "<p>Two consequences, and they are the reason the drug is modelled this way. Exposure rises ",
        "<strong>faster than the dose</strong>: doubling a dose more than doubles the area under the ",
        "curve once concentrations approach Km. And doses do not add independently \u2014 a second dose ",
        "is cleared more slowly because the first is still present \u2014 so this drug is simulated by ",
        "numerical integration of the whole dose table at once rather than by adding exponentials.</p>",
        "<p>Below Km the rate becomes Vmax &times; C / Km, an ordinary first-order clearance of ",
        "Vmax/Km, which is the CL1 given in the table above. That is the fastest this drug is ever ",
        "cleared; at the doses it is given, it is slower.</p>",
        helpTableHTML(mmTab, "Saturable elimination parameters"),
        "<p class='small text-muted'>Km is in ", concUnits, ", this drug's own concentration ",
        "units. A peripheral compartment, where one is declared, is the ratio of the two ",
        "distribution rate constants times the central volume; elimination saturates on the ",
        "<strong>central</strong> concentration only, and a dash means the drug has none. The ",
        "terminal half-life is the one the model approaches at concentrations far below Km, where ",
        "the saturable term becomes an ordinary clearance of Vmax/Km: it is computed from the ",
        "central volume AND that peripheral compartment, so it is the half-life the table of ",
        "half-lives above cannot give. At the doses the drug is given it is longer still.</p>",
        linearNote,
        distributionNote,
        saltNote
      )
    }
  }

  # A drug whose curve is computed from its parent's model (the factor VIII
  # a VWF concentrate protects) carries a PK set only because every drug
  # does; its volumes and half-lives describe nothing that is drawn.
  if (isTRUE(modelOut$pkPlaceholder))
    paramsHTML <- paste0(
      "<p>None: this curve is not a compartmental model. It is computed from the ",
      "model of the drug that forms it, described in the notes below, and the ",
      "compartmental parameters the library holds for it are a placeholder that ",
      "nothing simulates.</p>")

  narrative <- helpMarkdownToHTML(helpReadMarkdown(paste0("drugs/", drug)))

  paste0(
    helpH2("At a glance"), glanceHTML,
    helpH2("Model source"), sourceHTML,
    helpH2("Parameters at reference patients"), paramsHTML, renalHTML,
    michaelisHTML,
    cyp2c19HTML,
    cypOtherHTML,
    absorptionHTML,
    if (any(units %in% poRateUnits)) paste0(
      if (!nzchar(absorptionHTML)) helpH2("Oral dosing") else "",
      "<p>An <strong>mg/day PO</strong> dose is a constant oral input from its time until the next ",
      "mg/day PO row for the drug: it is applied to the model's apparent oral parameters as a steady ",
      "rate, with no absorption step and no separate bioavailability, which those parameters already ",
      "contain. See ", helpPageLink("models/absorption"), ".</p>") else "",
    parallelHTML,
    metaboliteHTML,
    formedHTML,
    micHTML,
    mbcHTML,
    eventsHTML,
    if (nzchar(narrative)) paste0(helpH2("About this model"), narrative) else "",
    helpDrugPregnancyHTML(drug),
    helpDrugFdaLabelHTML(drug),
    helpDrugDigestsHTML(drug),
    helpScenariosUsingDrugHTML(drug),
    helpH2("See also"),
    "<ul>",
    "<li>", helpPageLink("drugs/index", "All drugs"), "</li>",
    "<li>", helpPageLink("models/three-compartment"), "</li>",
    "<li>", helpPageLink("models/covariates"), "</li>",
    "<li>", helpPageLink("drug-library"), "</li>",
    "</ul>"
  )
}

#' Role of a gas entry in the dose table
#' @noRd
helpGasRole <- function(gas) {
  if (gas %in% potentAgents()) return("Anesthetic agent")
  switch(gas,
         air = "Carrier gas (fresh gas flow)",
         oxygen = "Carrier gas (fresh gas flow)",
         ventilation = "Ventilator setting (minute ventilation)",
         "Inhaled-gas entry")
}

helpGasPageHTML <- function(gas, row) {
  props <- getGasProperties()
  p <- props[props$gas == gas, ]
  units <- helpDrugUnits(row)

  esc <- htmltools::htmlEscape
  glance <- data.frame(
    Property = esc(c("Role", "Units in the dose table", "What the number means", "Plotted as",
                     "Recovery threshold (endCe)", "Plot colour")),
    Value = c(
      esc(helpGasRole(gas)),
      esc(paste(units, collapse = ", ")),
      esc(if (identical(units, "%")) "Vaporizer setting, % of one atmosphere in the fresh gas"
          else if (gas == "ventilation") "Minute ventilation, L/min (30% is dead space)"
          else "Flowmeter setting, L/min of fresh gas"),
      esc(if (gas == "air") "The flowmeter's setting, a panel of its own in L/min under the ventilation"
          else if (gas == "ventilation") "A ventilation panel, the first of the gas panels: the ventilation set (dashed), the ventilation delivered (solid) and the part rebreathed (dotted), L/min"
          else if (gas == "oxygen") "The flowmeter's setting, a panel in L/min under the ventilation; the inspired oxygen, FiO2, a panel in per cent under MAC, followed by the arterial oxygen tension, PaO2, in mmHg and the arterial saturation, SpO2, in per cent"
          else if (gas == "nitrousOxide") "The flowmeter's setting, a panel in L/min under air and oxygen; then the alveolar (end-tidal) tension as the \u201cplasma\u201d line and the vessel-rich group (brain) tension as the \u201ceffect site\u201d line"
          else "Alveolar (end-tidal) tension as the \u201cplasma\u201d line; vessel-rich group (brain) tension as the \u201ceffect site\u201d line"),
      esc(if (!is.na(row$endCe) && row$endCe > 0) {
        if (gas %in% ageAdjustedThresholdGases())
          sprintf("%s%% at age 40 and 37 \u00b0C (0.1 MAC); follows MAC with age and body temperature",
                  helpFormatNumber(row$endCe))
        else if (gas %in% potentAgents())
          sprintf("%s%% at 37 \u00b0C; follows MAC with body temperature", helpFormatNumber(row$endCe))
        else sprintf("%s%%", helpFormatNumber(row$endCe))
      } else "Not timed"),
      paste0(as.character(helpColorSwatch(row$Color)), " ", esc(as.character(row$Color)))
    ),
    stringsAsFactors = FALSE
  )
  glanceHTML <- helpRawTableHTML(glance)

  propsHTML <- ""
  if (nrow(p) == 1) {
    tab <- data.frame(
      Property = c("Blood:gas partition coefficient", "Brain (vessel-rich group):gas",
                   "Muscle:gas", "Fat:gas", "MAC at age 40 (% of 1 atm)",
                   "Contributes to MAC equivalents"),
      Value = c(helpFormatNumber(p$lambda_blood), helpFormatNumber(p$tg_brain),
                helpFormatNumber(p$tg_muscle), helpFormatNumber(p$tg_fat),
                helpFormatNumber(p$MAC40), if (isTRUE(p$potent)) "Yes" else "No"),
      stringsAsFactors = FALSE
    )
    # MAC at 40 is Mapleson's since 2026-11-23 (R/gasProperties.R); GasMan's
    # own is said beside it
    gasmanMAC <- unname(GASMAN_MAC40[gas])
    macNote <- if (isTRUE(p$potent) && length(gasmanMAC) == 1 && !is.na(gasmanMAC))
      paste0(" MAC at 40 is the exception: it is Mapleson's (1996), the meta-analysis whose age relation is used below, ",
             "adopted on 23 November 2026 as the program moved from GasMan to more recent research; GasMan's was ",
             helpFormatNumber(gasmanMAC), "%. MAC enters no uptake, so the comparison with GasMan is unchanged.") else ""
    propsHTML <- paste0(
      helpH2("Physical properties"),
      "<p>",
      # The volatile agents' blood:gas coefficients are Esper 2015's since
      # 2026-11-28 (GAS_BLOOD_GAS); everything else in the table is GasMan's
      if (gas %in% names(GAS_BLOOD_GAS))
        paste0("The tissue:gas coefficients are GasMan\u00ae's, carried unchanged. The blood:gas coefficient is ",
               "Esper's (2015), measured in 120 adult patients and adopted on 28 November 2026; GasMan's was ",
               helpFormatNumber(GASMAN_BLOOD_GAS[[gas]]),
               ", which the engine still takes when it is run as GasMan is, for the comparison with GasMan; see ")
      else
        "These are GasMan\u00ae's values, carried unchanged so that the engine can be checked against GasMan; see ",
      helpPageLink("models/gas-engine"), ".", htmltools::htmlEscape(macNote), "</p>",
      helpTableHTML(tab)
    )
    if (isTRUE(p$flagged)) {
      propsHTML <- paste0(propsHTML,
        "<div class='help-callout help-callout-warn'><strong>Flagged value.</strong> ",
        htmltools::htmlEscape(p$flagNote), "</div>")
    }
    if (isTRUE(p$potent)) {
      ages <- c(1, 10, 20, 40, 60, 80)
      mac <- data.frame(
        `Age (years)` = ages,
        `MAC (%)` = helpFormatNumber(macForAge(p$MAC40, ages)),
        check.names = FALSE, stringsAsFactors = FALSE
      )
      propsHTML <- paste0(propsHTML,
        helpH2("MAC and age"),
        "<p>MAC falls about 6% per decade (Mapleson): MAC(age) = MAC\u2084\u2080 \u00d7 10<sup>\u22120.00269 (age \u2212 40)</sup>, at 37 \u00b0C (",
        helpPageLink("models/physiology"), " gives its fall with body temperature). ",
        "The MAC-equivalents panel divides the alveolar concentration by the MAC at the patient's age.</p>",
        helpTableHTML(mac))
    }
  }

  narrative <- helpMarkdownToHTML(helpReadMarkdown(paste0("drugs/", gas)))

  paste0(
    helpH2("At a glance"), glanceHTML,
    propsHTML,
    if (nzchar(narrative)) paste0(helpH2("Notes"), narrative) else "",
    helpDrugPregnancyHTML(gas),
    helpDrugFdaLabelHTML(gas),
    helpDrugDigestsHTML(gas),
    helpScenariosUsingDrugHTML(gas),
    helpH2("See also"),
    "<ul>",
    "<li>", helpPageLink("inhaled-agents"), "</li>",
    "<li>", helpPageLink("models/gas-engine"), "</li>",
    "<li>", helpPageLink("models/gas-differences"), "</li>",
    "<li>", helpPageLink("models/recovery"), "</li>",
    "</ul>"
  )
}

#' The drug index page: every drug, its model source and its units
#' @noRd
helpDrugIndexHTML <- function(drugDefaults = getDrugDefaultsGlobal()) {
  adult <- helpReferencePatients()[1, ]
  drugDefaults <- drugDefaults[helpTitleOrder(helpDrugTitle(drugDefaults$Drug)), ]
  iv <- drugDefaults[!isGasDrug(drugDefaults$Drug), ]
  gas <- drugDefaults[isGasDrug(drugDefaults$Drug), ]

  ivRows <- lapply(seq_len(nrow(iv)), function(i) {
    row <- iv[i, ]
    pk <- helpDrugPK(row$Drug, adult, drugDefaults)
    conc <- helpConcentrationUnits(row$Concentration.Units)
    units <- helpDrugUnits(row)
    product <- combinationProductFor(row$Drug)
    given <- if (length(units) == 0 && !is.na(product)) paste("given as", product)
      else if (length(units) == 0) "metabolite only"
      else if (any(units %in% c(bolusUnits, infusionUnits, calciumUnits, iuUnits, ivPotencyUnits, milliunitRateUnits,
                      aminophyllineUnits, caffeineCitrateUnits, caffeineSodiumBenzoateUnits))) {
        route <- doseRoute(units)
        paste(c("IV", if (ROUTE_PO %in% route) "oral", if (ROUTE_SL %in% route) "SL",
                if (ROUTE_IM %in% route) "IM",
                if (ROUTE_IN %in% route) "IN", if (ROUTE_RA %in% route) "RA",
                if (ROUTE_SC %in% route) "SC", if (ROUTE_TD %in% route) "TD",
                if (any(units %in% tciUnits)) "TCI"), collapse = ", ")
      } else {
        # No intravenous unit: name the routes it does have
        route <- unique(doseRoute(units))
        paste(c(if (ROUTE_PO %in% route) "oral", if (ROUTE_SL %in% route) "SL",
                if (ROUTE_IM %in% route) "IM", if (ROUTE_IN %in% route) "IN",
                if (ROUTE_RA %in% route) "RA", if (ROUTE_SC %in% route) "SC",
                if (ROUTE_TD %in% route) "TD"),
              collapse = ", ")
      }
    metabolite <- if (is.null(pk$metaboliteName)) "" else
      sprintf('<a href="#" data-help-page="drugs/%s">%s</a>', pk$metaboliteName, helpDrugTitle(pk$metaboliteName))
    data.frame(
      Drug = sprintf('<a href="#" data-help-page="drugs/%s">%s%s</a>', row$Drug,
                     as.character(helpColorSwatch(row$Color)), helpDrugTitle(row$Drug)),
      `Model source` = helpLinkInvestigators(
        htmltools::htmlEscape(if (is.null(pk)) "Not available" else helpReferenceShort(pk$reference)),
        "citation"),
      `Given as` = given,
      `Active metabolite` = metabolite,
      `Default unit` = htmltools::htmlEscape(if (!is.na(row$Default.Units) && nzchar(as.character(row$Default.Units)))
                                               as.character(row$Default.Units) else "\u2014"),
      `Typical range` = if (helpNoBand(row)) "none" else
        sprintf("%s\u2013%s %s", helpFormatNumber(row$Lower), helpFormatNumber(row$Upper), conc),
      MEAC = if (!is.na(row$MEAC) && row$MEAC > 0) sprintf("%s %s", helpFormatNumber(row$MEAC), conc) else "",
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  ivTable <- helpRawTableHTML(do.call(rbind, ivRows), "Drugs, by any route")

  gasRows <- lapply(seq_len(nrow(gas)), function(i) {
    row <- gas[i, ]
    data.frame(
      Entry = sprintf('<a href="#" data-help-page="drugs/%s">%s%s</a>', row$Drug,
                      as.character(helpColorSwatch(row$Color)), helpDrugTitle(row$Drug)),
      Units = htmltools::htmlEscape(paste(helpDrugUnits(row), collapse = ", ")),
      Role = htmltools::htmlEscape(helpGasRole(row$Drug)),
      check.names = FALSE, stringsAsFactors = FALSE
    )
  })
  gasTable <- if (length(gasRows)) helpRawTableHTML(do.call(rbind, gasRows), "Inhaled agents and gas settings") else ""

  paste0(
    "<p>Every drug in stanpumpR is a published pharmacokinetic model. Which model was chosen ",
    "matters as much as the dose you type, so each drug has a page recording what the code ",
    "actually computes: its parameters at a set of reference patients, the citation, the units ",
    "it accepts and the typical concentrations that draw the shaded band. The model source shown ",
    "here is the one in force for a 40-year-old, 70 kg, 170 cm man; a few drugs switch models ",
    "with age or body size, and their pages say where. A drug with an active metabolite adds a ",
    "curve for it when given (", helpPageLink("models/metabolites"), "); TCI marks the drugs that ",
    "accept target-controlled infusion units (", helpPageLink("tci"), ").</p>",
    "<p>The library can be edited for the current session under ",
    helpPageLink("drug-library", "Settings \u2192 Drug Library"), ".</p>",
    helpH2("Drugs"), ivTable,
    helpH2("Inhaled anesthetics"), gasTable,
    "<p>How to add a drug is described under ", helpPageLink("contributing"), ".</p>"
  )
}

#' A table whose cells are already HTML (links, swatches)
#' @noRd
helpRawTableHTML <- function(df, caption = NULL) {
  if (is.null(df) || nrow(df) == 0) return("")
  header <- paste0("<tr>", paste0("<th>", htmltools::htmlEscape(names(df)), "</th>", collapse = ""), "</tr>")
  body <- vapply(seq_len(nrow(df)), function(i) {
    paste0("<tr>", paste0("<td>", unlist(df[i, ]), "</td>", collapse = ""), "</tr>")
  }, character(1))
  paste0(
    "<table class='table table-sm table-striped help-table'>",
    if (!is.null(caption)) paste0("<caption>", htmltools::htmlEscape(caption), "</caption>"),
    "<thead>", header, "</thead><tbody>", paste(body, collapse = ""), "</tbody></table>"
  )
}

#' The bibliography page: every citation the drug models return, then the
#' hand-written list of methods references in inst/app-help/references.md
#' @noRd
helpReferencesHTML <- function(drugDefaults = getDrugDefaultsGlobal()) {
  patients <- helpReferencePatients()
  iv <- drugDefaults$Drug[!isGasDrug(drugDefaults$Drug)]
  # A drug whose model the program chooses (R/modelSelection.R) returns its
  # chosen candidate's citation; each candidate is listed under its own name.
  iv <- setdiff(iv, names(MODEL_GROUPS))
  cites <- list()
  for (drug in iv) {
    for (i in seq_len(nrow(patients))) {
      # The citation is the model function's own; getDrugPK() passes it
      # through unchanged, so the model is not fitted just to read it.
      out <- helpDrugModelOutput(drug, patients[i, ])
      ref <- out$reference
      if (!is.character(ref) || length(ref) != 1 || !nzchar(ref)) next
      cites[[ref]] <- unique(c(cites[[ref]], drug))
    }
  }
  refs <- names(cites)
  refs <- refs[order(tolower(refs))]
  items <- vapply(refs, function(r) {
    drugs <- vapply(cites[[r]], function(d) {
      sprintf('<a href="#" data-help-page="drugs/%s">%s</a>', d, helpDrugTitle(d))
    }, character(1))
    paste0("<li>", as.character(citationItemHTML(paste(helpDrugTitle(cites[[r]]), collapse = ", "), r, NULL)),
           " <span class='small'>[", paste(drugs, collapse = ", "), "]</span></li>")
  }, character(1))

  paste0(
    helpH2("Pharmacokinetic models in the drug library"),
    "<p>These are the citations the drug model functions return, collected across the reference ",
    "patients, so a drug that switches models with age or size appears under each.</p>",
    "<ul class='help-citations'>", paste(items, collapse = ""), "</ul>",
    helpLinkInvestigators(helpMarkdownToHTML(helpReadMarkdown("references")), "citation")
  )
}


#' The antibiotics' help section on the shaded band: free drug at the MBC
#'
#' Generated from \code{antibioticMbcTable()} and \code{antibioticMbcBand()}
#' (R/antibioticMbc.R), so the page and the band cannot drift apart.
#'
#' @param drug a drug name
#' @param concUnits the plotted concentration unit, for display
#' @returns HTML, or "" for a drug with no MBC rows
#' @noRd
helpAntibioticMbcHTML <- function(drug, concUnits) {
  esc <- htmltools::htmlEscape
  if (antibioticBandIsTrough(drug)) {
    tb <- antibioticTroughBands()
    tb <- tb[tb$Drug == drug, ]
    return(paste0(
      helpH2("Shaded band: a trough range, not an MBC"),
      "<p>Most antibiotics' band marks the expected MBC, the concentration of free drug that kills. ",
      esc(helpDrugTitle(drug)), " is the exception. ", esc(tb$Reason), "</p>",
      "<p>Its default band is instead the trough range recommended for monitoring (an edit in the ",
      "Drug Library changes the band drawn, not this recommendation), ",
      sprintf("%s to %s %s total drug (typical %s): ", helpFormatNumber(tb$Lower),
              helpFormatNumber(tb$Upper), esc(concUnits), helpFormatNumber(tb$Typical)),
      esc(tb$Source), " It is a trough range, drawn against the whole curve.</p>"))
  }
  if (drug %in% antibioticNoBands()$Drug) {
    nb <- antibioticNoBands()
    return(paste0(
      helpH2("No shaded band"),
      "<p>Most antibiotics' band marks the expected MBC, the concentration of free drug that kills. ",
      esc(helpDrugTitle(drug)), " has none. ", esc(nb$Reason[nb$Drug == drug]), "</p>"))
  }
  band <- antibioticMbcBand(drug)
  if (is.null(band)) return("")
  mic <- antibioticMic(drug)
  x <- antibioticMbcTable()
  x <- x[x$Drug == drug, ]
  killed <- x[x$Role != "excluded", ]
  excluded <- x[x$Role == "excluded", ]
  unbound <- mic$Plotted == "unbound"
  role <- c(principal = "Principal", core = "Common")

  pathogens <- data.frame(
    Pathogen = killed$Pathogen,
    Role = unname(role[killed$Role]),
    `MIC50 / MIC90` = paste(helpFormatNumber(killed$MIC50), "/", helpFormatNumber(killed$MIC90)),
    `MBC50 / MBC90 (free)` = paste(helpFormatNumber(killed$MBC50), "/", helpFormatNumber(killed$MBC90)),
    `How the MBC was obtained` = killed$Basis,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  edges <- data.frame(
    Edge = c("Lower edge", "Typical", "Upper edge"),
    Meaning = c(
      paste0("MBC50 of the principal pathogen (", band$principal, ")"),
      "MBC90 of the principal pathogen",
      "Highest MBC90 among the pathogens in the table above"),
    `Free drug` = sprintf("%s mg/L", helpFormatNumber(band$free)),
    `On the plotted curve` = sprintf("%s %s %s", helpFormatNumber(band$plotted), concUnits, mic$Plotted),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  excludedHTML <- if (nrow(excluded)) {
    paste0("<p>Not in the band, because the drug does not kill them at concentrations the curve reaches, ",
           "or because plasma is not the concentration that matters:</p><ul>",
           paste0("<li><strong>", esc(excluded$Pathogen), "</strong>: ", esc(excluded$Note), "</li>",
                  collapse = ""), "</ul>")
  } else ""
  notes <- killed$Note[nzchar(killed$Note)]
  notesHTML <- if (length(notes)) {
    paste0("<ul>", paste0("<li><strong>", esc(killed$Pathogen[nzchar(killed$Note)]), "</strong>: ",
                          esc(notes), "</li>", collapse = ""), "</ul>")
  } else ""

  paste0(
    helpH2("Shaded band: free drug at the MBC"),
    "<p>The MIC is the concentration at which an organism stops growing; the <strong>MBC</strong>, the ",
    "minimum bactericidal concentration, is the concentration that kills 99.9 per cent of it in 24 hours. ",
    "The shaded band marks the expected MBCs, as <strong>free</strong> drug, of the common pathogens ",
    esc(tolower(helpDrugTitle(drug))), " is given against. Its lower edge is the MBC50 of the principal ",
    "pathogen, below which the drug no longer kills a typical isolate of it; the typical value is that ",
    "pathogen's MBC90; the upper edge is the highest MBC90 among the common pathogens, above which free drug ",
    "kills 90 per cent of the isolates of each of them. MBCs are measured in protein-free broth, so they are ",
    "free-drug values. ",
    if (unbound) "This curve is unbound drug, so the band is drawn at the MBCs themselves."
    else if (isTRUE(mic$Saturable))
      "This curve is total drug and the binding saturates, so each free MBC is placed on the curve through the binding fit given under <em>Time until threshold</em> above."
    else sprintf("This curve is total drug, so each free MBC is divided by the free fraction, %s.",
                 helpFormatNumber(mic$FreeFraction)),
    "</p>",
    helpTableHTML(edges),
    helpTableHTML(pathogens),
    notesHTML,
    excludedHTML,
    "<p>Most of these MBCs are not modern measurements. Where none was found the MBC is the MIC times the ",
    "MBC/MIC ratio reported for the drug or its class against that organism, as the table says. The MBC is ",
    "poorly reproducible from laboratory to laboratory, rises with the inoculum, and is far higher in ",
    "biofilm; an isolate's own MIC, where known, is the better guide. The band is orientation for a ",
    "susceptible isolate, not a dosing target.</p>",
    "<p class='small text-muted'>Sources: ",
    esc(paste(unique(x$Source), collapse = " ")),
    " The rule, and the literature that would firm these values up: ",
    helpPageLink("models/antibiotics"), ".</p>"
  )
}
