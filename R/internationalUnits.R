# Units used outside the United States
#
# Steven L. Shafer, 2026-12-16: "Some countries express concentration as moles
# (or a fraction of moles) / unit volume, while others use grams (or fractions
# of grams) per unit of volume. Similarly, some countries use mmHg as measures
# of partial pressure, while other use pascals, or fractions of pascals ...  We
# need to add a checkbox to the graph options for units that are used outside
# of the United States. Those units need to propagate to the Gas Engine and to
# the TDM engine."
#
# The review of every unit stanpumpR shows, what is used where, and the
# decisions still open, is docs/international-units.md.
#
# WHAT THIS IS: a DISPLAY conversion and nothing else, like the pH-stat display
# (R/gasDrugEntries.R).  No engine, no model, no parameter and no stored value
# changes: the gas engine keeps its tensions in per cent of an atmosphere, the
# drug engines keep their amounts in the drug's own mass units, a bookmark
# carries what it always carried, and a saved Visualizer run file keeps mmHg.
# Everything here acts at the moment a number is drawn, or at the moment one is
# typed in (where a typed number is converted back into the library's units).
# NEVER let a factor from this file reach a simulation.
#
# THREE KINDS OF CHANGE, in rising order of how much they can mislead:
#
#   1. A relabelling, with the number unchanged.  1 mcg/mL IS 1 mg/L and
#      1 ng/mL IS 1 mcg/L, so a plot relabelled from mcg/ml to mg/L shows the
#      same curve against the same axis.  Outside the United States mg/L and
#      microgram/L are the usual spellings, and "mc" for micro is a US
#      convention that laboratories elsewhere do not use.  Nothing typed
#      anywhere needs converting for these, which is why they are safe.
#
#   2. An arithmetic conversion of a quantity whose SI unit is settled: a
#      partial pressure in kPa rather than mmHg, serum creatinine in micromol/L
#      rather than mg/dL, albumin and hemoglobin in g/L rather than g/dL,
#      fibrinogen in g/L rather than mg/dL.
#
#   3. A molar drug concentration (micromol/L, nmol/L).  This needs the
#      drug's molecular weight AND the moiety that weight belongs to: the
#      label's stated weight is very often the SALT's (the phenytoin labels
#      state fosphenytoin's 406.24; quetiapine's states the fumarate's
#      883.11; eslicarbazepine's states the acetate's 296.32), while the
#      plotted analyte is the base.  So a molecular weight is applied only
#      where it was read in a source that names the moiety, and the drug's
#      row in inst/extdata/internationalUnits.csv records which source and
#      which moiety.  A drug with no verified weight keeps its mass unit,
#      relabelled as in (1); that is a correct answer, not a gap.
#
# WHAT THE BOX DOES NOT TOUCH, and why (docs/international-units.md lists these
# as decisions for Shafer): the dose table (a dose is prescribed in mass
# everywhere, so only its TCI target rows are concentrations), the Drug Library
# dialog, the Drug Thresholds dialog, the workbook and the Simulation API.  For
# every drug in kind (1) those surfaces agree with the plot anyway, the number
# being the same; for a molar drug they do not, and the help page says so.

# ---- The option ---------------------------------------------------------

#' The Graph Options checkbox's input ID and label
#' @keywords internal
INTERNATIONAL_UNITS_INPUT <- "internationalUnits"

#' @rdname INTERNATIONAL_UNITS_INPUT
#' @keywords internal
INTERNATIONAL_UNITS_LABEL <- "Units used outside the United States"

#' Whether the units used outside the United States are asked for
#'
#' Reads an untrusted value (a checkbox, a link's input, a scenario's option)
#' as one logical.
#'
#' @param x the input's value
#' @returns TRUE or FALSE
#' @keywords internal
internationalUnits <- function(x)
{
  if (length(x) != 1) return(FALSE)
  v <- suppressWarnings(as.logical(x))
  isTRUE(v)
}

#' Whether a session's units box is ticked
#'
#' For a function that is handed the session rather than the input (the
#' Physiology panel's controls, a teaching scenario's load).  Isolated: it is
#' read to label a control, never to make one depend on it.
#' @param session the Shiny session
#' @keywords internal
internationalFromSession <- function(session)
{
  internationalUnits(tryCatch(shiny::isolate(session$input[[INTERNATIONAL_UNITS_INPUT]]),
                              error = function(e) NULL))
}

#' Whether a list of inputs has the units box ticked
#'
#' For a function that is handed the inputs (a link's restored ones, the
#' Physiology panel's reader).  A link from before the box has none, which
#' reads as FALSE, the units the app has always shown.
#' @param input the inputs, as a list or the session's
#' @keywords internal
internationalFromInput <- function(input)
{
  internationalUnits(tryCatch(input[[INTERNATIONAL_UNITS_INPUT]], error = function(e) NULL))
}

# ---- Partial pressure ----------------------------------------------------

#' Kilopascals in one millimetre of mercury
#'
#' Exact by definition: 1 mmHg = 133.322387415 Pa (the conventional
#' millimetre of mercury, 13595.1 kg/m^3 under a standard gravity of
#' 9.80665 m/s^2; BIPM, *The International System of Units*, 9th edition,
#' 2019, Table 8).  The gas engine works in per cent of an atmosphere and
#' reads a tension in mmHg at \code{GAS_ALVEOLAR_TORR} per 100%; this factor
#' turns that reading into kPa and nothing else.
#' @keywords internal
KPA_PER_MMHG <- 0.133322387415

#' A partial pressure for display
#'
#' @param mmHg the pressure the engine reports, in mmHg (or Torr, which the
#'   engine treats as the same unit)
#' @param international TRUE for kPa
#' @returns the number to show
#' @keywords internal
pressureShown <- function(mmHg, international = FALSE)
{
  if (!isTRUE(international)) return(mmHg)
  mmHg * KPA_PER_MMHG
}

#' The unit a partial pressure is shown in
#' @param international TRUE for kPa
#' @keywords internal
pressureUnitLabel <- function(international = FALSE)
{
  if (isTRUE(international)) "kPa" else "mmHg"
}

#' How many decimals a partial pressure is shown to
#'
#' A carbon dioxide of 40 mmHg is 5.3 kPa, so a whole number of mmHg needs one
#' decimal in kPa to say as much; an arterial oxygen of 500 mmHg is 67 kPa,
#' where the decimal says nothing, so a pressure above
#' \code{PRESSURE_KPA_WHOLE} is shown whole.
#' @param mmHg the pressure, in mmHg
#' @param international TRUE for kPa
#' @keywords internal
pressureDigits <- function(mmHg = 0, international = FALSE)
{
  if (!isTRUE(international)) return(0)
  if (any(is.finite(mmHg)) && max(abs(mmHg[is.finite(mmHg)])) >= PRESSURE_KPA_WHOLE) 0 else 1
}

#' Above this many mmHg a pressure in kPa is shown as a whole number
#' @keywords internal
PRESSURE_KPA_WHOLE <- 150

#' A partial pressure written out, with no unit
#'
#' @param mmHg the pressure in mmHg
#' @param international TRUE for kPa
#' @returns a character vector
#' @keywords internal
pressureText <- function(mmHg, international = FALSE)
{
  value <- pressureShown(mmHg, international)
  digits <- pressureDigits(mmHg, international)
  formatC(round(value, digits), format = "f", digits = digits)
}

# ---- The laboratory values the Patient Profile and Physiology ask for -----

#' The laboratory quantities whose unit changes outside the United States
#'
#' One row per field the app asks for or shows: the unit the United States
#' uses, the unit used in most of the rest of the world, the factor from the
#' first to the second, and how many decimals to show.  A factor of 1 is a
#' relabelling (bicarbonate's mEq/L is mmol/L for a monovalent ion, and an
#' osmolality in mOsm/kg is mmol/kg), which is why those rows carry one.
#'
#' Hemoglobin is the one quantity here with TWO conventions outside the United
#' States: g/L in most of the world, mmol/L (of the monomer, 1 g/dL = 0.6206
#' mmol/L) in the Netherlands, Denmark and Sweden.  g/L is used, and
#' docs/international-units.md records the choice for Shafer.
#'
#' @returns a data frame: field, us, si, factor, digits
#' @keywords internal
internationalLabUnits <- function()
{
  data.frame(
    field  = c("creatinine", "albumin", "haemoglobin", "fibrinogen",
               "bicarbonate", "osmolality"),
    us     = c("mg/dL", "g/dL", "g/dL", "mg/dL", "mEq/L", "mOsm/kg"),
    si     = c("\u00b5mol/L", "g/L", "g/L", "g/L", "mmol/L", "mmol/kg"),
    # creatinine: SCR_UMOL_PER_MG_DL (88.4), the factor R/renalFunction.R
    # already uses for the models whose terms are in micromol/L
    # fibrinogen: mg/dL to g/L is divide by 100
    factor = c(SCR_UMOL_PER_MG_DL, 10, 10, 0.01, 1, 1),
    digits = c(0, 0, 0, 2, 0, 0),
    stringsAsFactors = FALSE
  )
}

#' One laboratory quantity's display unit and factor
#'
#' @param field one of \code{internationalLabUnits()}'s fields
#' @param international TRUE for the unit used outside the United States
#' @returns a list: `unit`, `factor` (multiply the US value by it), `digits`
#' @keywords internal
labUnit <- function(field, international = FALSE)
{
  table <- internationalLabUnits()
  i <- match(field, table$field)
  if (is.na(i)) return(list(unit = "", factor = 1, digits = 2))
  if (!isTRUE(international))
    return(list(unit = table$us[i], factor = 1, digits = 2))
  list(unit = table$si[i], factor = table$factor[i], digits = table$digits[i])
}

#' A laboratory value for display, in the unit asked for
#' @param value the value in the app's own unit (mg/dL, g/dL, mEq/L, mOsm/kg)
#' @param field one of \code{internationalLabUnits()}'s fields
#' @param international TRUE for the unit used outside the United States
#' @keywords internal
labShown <- function(value, field, international = FALSE)
{
  u <- labUnit(field, international)
  round(value * u$factor, u$digits)
}

#' A laboratory value a user typed, back in the app's own unit
#'
#' The inverse of \code{labShown()}, for a field whose label the box changed:
#' a creatinine typed as 80 while the label says micromol/L is 0.905 mg/dL,
#' which is what every model reads.  NULL and NA pass through, which is how a
#' blank field says "the assumed normal value for this patient".
#' @param value the value as typed
#' @param field one of \code{internationalLabUnits()}'s fields
#' @param international TRUE when the field was labelled in the other unit
#' @keywords internal
labEntered <- function(value, field, international = FALSE)
{
  if (is.null(value)) return(NULL)
  u <- labUnit(field, international)
  value / u$factor
}

#' The Patient Profile fields whose unit the box changes
#'
#' One entry per input, keyed by its input ID: the label without its unit, the
#' quantity in \code{internationalLabUnits()}, and the limits and step of the
#' box in each system.  A field whose factor is 1 (the osmolality) is only
#' relabelled, so its limits do not move.
#' @keywords internal
INTERNATIONAL_PATIENT_FIELDS <- list(
  creatinine = list(label = "Serum creatinine", quantity = "creatinine",
                    min = MIN_CREATININE, max = MAX_CREATININE,
                    step = 0.1, siStep = 1),
  albumin = list(label = "Serum albumin", quantity = "albumin",
                 min = MIN_ALBUMIN, max = MAX_ALBUMIN,
                 step = 0.1, siStep = 1),
  fibrinogenBaseline = list(label = "Fibrinogen baseline", quantity = "fibrinogen",
                            min = 0, max = 1500, step = 10, siStep = 0.1),
  osmolality = list(label = "Baseline serum osmolality", quantity = "osmolality",
                    min = MIN_OSMOLALITY, max = MAX_OSMOLALITY,
                    step = 1, siStep = 1)
)

#' What one Patient Profile field looks like in the units asked for
#'
#' @param id the input ID, one of \code{INTERNATIONAL_PATIENT_FIELDS}
#' @param international TRUE for the units used outside the United States
#' @returns a list: `label` (with the unit), `min`, `max`, `step`, `factor`
#'   (the app's own unit times this is what the box shows) and `digits`
#' @keywords internal
internationalPatientField <- function(id, international = FALSE)
{
  f <- INTERNATIONAL_PATIENT_FIELDS[[id]]
  if (is.null(f)) return(NULL)
  u <- labUnit(f$quantity, international)
  # The limits in the unit shown, to the decimals the unit is shown to: a
  # creatinine of 0.2 to 15 mg/dL is 18 to 1326 micromol/L, not 17.68
  list(label = sprintf("%s (%s)", f$label, u$unit),
       min = round(f$min * u$factor, u$digits), max = round(f$max * u$factor, u$digits),
       step = if (isTRUE(international)) f$siStep else f$step,
       factor = u$factor, digits = u$digits)
}

#' A field's label with its unit, in the unit asked for
#' @param label the label without the unit, e.g. "Serum creatinine"
#' @param field one of \code{internationalLabUnits()}'s fields
#' @param international TRUE for the unit used outside the United States
#' @keywords internal
labLabel <- function(label, field, international = FALSE)
{
  sprintf("%s (%s)", label, labUnit(field, international)$unit)
}

# ---- Drug concentrations -------------------------------------------------

#' The molecular weights a molar concentration is computed from
#'
#' \code{inst/extdata/internationalUnits.csv}, written by
#' \code{data-raw/internationalUnits.R}: one row per drug whose plotted
#' concentration can be shown in molar units, with the analyte the weight
#' belongs to, the weight in g/mol, the source it was read in and how far it
#' was read.  Only a row whose \code{status} is \code{"applied"} is used; a
#' \code{pending_verification} row records a candidate weight whose moiety has
#' not been confirmed against the plotted analyte, and is NOT applied.
#'
#' @returns a data frame, cached for the session
#' @keywords internal
molarWeights <- function()
{
  if (is.null(.internationalUnitsCache$molar)) {
    path <- system.file("extdata", "internationalUnits.csv", package = "stanpumpR")
    table <- if (nzchar(path) && file.exists(path)) {
      utils::read.csv(path, stringsAsFactors = FALSE)
    } else {
      data.frame(drug = character(0), analyte = character(0),
                 molecular_weight = numeric(0), status = character(0),
                 stringsAsFactors = FALSE)
    }
    .internationalUnitsCache$molar <- table
  }
  .internationalUnitsCache$molar
}

.internationalUnitsCache <- new.env(parent = emptyenv())

#' One drug's molar display, or NULL
#'
#' @param drug the drug name
#' @returns a list of the molecular weight (g/mol) and the registry's
#'   \code{molar_unit}, for a row whose status is \code{"applied"}; NULL
#'   otherwise
#' @keywords internal
molarWeightOf <- function(drug)
{
  table <- molarWeights()
  i <- match(drug, table$drug)
  if (is.na(i) || !identical(as.character(table$status[i]), "applied")) return(NULL)
  w <- suppressWarnings(as.numeric(table$molecular_weight[i]))
  if (!is.finite(w) || w <= 0) return(NULL)
  unit <- as.character(table$molar_unit[i])
  if (is.na(unit) || !unit %in% names(MOLAR_SCALES)) return(NULL)
  list(weight = w, unit = unit)
}

#' The mole scale of each molar unit the registry may name
#'
#' Moles per litre times this is the number shown.
#' @keywords internal
MOLAR_SCALES <- c("mmol/L" = 1e3, "umol/L" = 1e6, "nmol/L" = 1e9, "pmol/L" = 1e12)

#' Grams per litre of one unit of a plotted concentration
#'
#' 1 mcg/mL is 1 mg/L, 1e-3 g/L; 1 ng/mL is 1 microgram/L, 1e-6 g/L; 1 pg/mL
#' is 1 ng/L, 1e-9 g/L.  Keyed by the library's \code{Concentration.Units}.
#' @keywords internal
GRAMS_PER_LITRE <- c(mcg = 1e-3, ng = 1e-6, pg = 1e-9)

#' A molar unit as it is written, with the micro sign
#' @param unit the registry's \code{molar_unit}
#' @keywords internal
molarUnitLabel <- function(unit)
{
  sub("^umol", "\u00b5mol", unit)
}

#' How a drug's plotted concentration is shown outside the United States
#'
#' @param units the drug's \code{Concentration.Units}
#' @param drug the drug's name (for a molar weight)
#' @param international TRUE for the units used outside the United States
#' @returns a list: `label` (what the panel's title and the hover say),
#'   `factor` (multiply the plotted value by it) and `molar` (TRUE when the
#'   number changed)
#' @keywords internal
internationalConcentration <- function(units, drug = NA_character_,
                                       international = FALSE)
{
  units <- as.character(units)[1]
  plain <- list(label = plottedUnitText(units, drug), factor = 1, molar = FALSE)
  if (!isTRUE(international) || is.na(units)) return(plain)
  grams <- GRAMS_PER_LITRE[units]
  if (!is.na(grams)) {
    molar <- molarWeightOf(drug)
    # moles per litre is the mass per litre over the molecular weight, and the
    # registry's unit says which multiple of a mole to show
    if (!is.null(molar))
      return(list(label = molarUnitLabel(molar$unit),
                  factor = unname(MOLAR_SCALES[[molar$unit]] * grams / molar$weight),
                  molar = TRUE))
  }
  label <- switch(
    units,
    # 1 mcg/mL is 1 mg/L and 1 ng/mL is 1 microgram/L: the number does not move
    mcg  = "mg/L",
    ng   = "\u00b5g/L",
    pg   = "ng/L",
    # milli-units per litre: 1 mcU/mL is 1 mU/L
    mcU  = "mU/L",
    IU   = "IU/mL",
    # an osmolality: mOsm/kg is mmol/kg
    mOsm = "mmol/kg",
    # fibrinogen, the one plotted concentration in mg/dL
    mgdL = "g/L",
    NULL
  )
  if (is.null(label)) return(plain)
  factor <- if (identical(units, "mgdL")) 0.01 else 1
  list(label = label, factor = factor, molar = FALSE)
}

# ---- Converting the panels of a plot -------------------------------------

#' Every panel of a plot, converted for display
#'
#' Called by \code{simulationPlot()} once, after every panel has been added
#' and before the factors are built, so that one conversion serves the plot,
#' the hover (which reads the returned \code{plotResults}, values and panel
#' titles alike) and the bands.  A panel whose unit is not one of the units
#' this file converts is left exactly as it was, which is every panel in per
#' cent, in MAC equivalents, in L/min, an INR, an ACT, a pump's rate, a depot's
#' amount, a tolerance and a % effect.
#'
#' @param plotResults the series, with \code{Drug}, \code{Y} and \code{Wrap}
#' @param plotTable one row per panel, with \code{Concentration.Units},
#'   \code{Wrap} and the band columns
#' @param observations the measured concentrations drawn as points, or NULL
#' @param drugDefaults the drug library
#' @param nominal the physiology ribbon's nominal entries, or NULL: its
#'   \code{results} are the same concentrations in the same units, and are
#'   scaled with them so that the ribbon spans the right part of the panel
#' @returns a list of the four, converted
#' @keywords internal
internationalizePanels <- function(plotResults, plotTable, observations = NULL,
                                   drugDefaults = NULL, nominal = NULL)
{
  panels <- as.character(plotTable$Drug)
  units <- as.character(plotTable$Concentration.Units)
  # The drug a panel's concentration belongs to: the panel itself, or for a
  # compartment panel ("propofol V2") the drug its name starts with.  A panel
  # whose unit is not a concentration never reaches molarWeightOf(), so a
  # name that matches nothing is harmless.
  sourceDrug <- internationalPanelDrug(panels, if (is.null(drugDefaults)) character(0)
                                               else as.character(drugDefaults$Drug))
  factor <- rep(1, length(panels))
  label <- rep(NA_character_, length(panels))
  for (i in seq_along(panels)) {
    conv <- internationalConcentration(units[i], sourceDrug[i], TRUE)
    # A pressure panel (the arterial oxygen and the carbon dioxide) is
    # converted by gasDrugEntries() itself, which also needs the unit for its
    # band and its hover, so it arrives here already in kPa.
    if (identical(conv$factor, 1) && identical(conv$label, plottedUnitText(units[i], panels[i])))
      next
    factor[i] <- conv$factor
    label[i] <- conv$label
  }
  changed <- which(!is.na(label))
  if (length(changed) == 0)
    return(list(plotResults = plotResults, plotTable = plotTable,
                observations = observations, nominal = nominal))
  oldWrap <- as.character(plotTable$Wrap)
  newWrap <- oldWrap
  for (i in changed)
    newWrap[i] <- internationalRelabelWrap(oldWrap[i], label[i])
  # The series: scaled, then moved to the new panel title
  at <- match(as.character(plotResults$Wrap), oldWrap)
  scale <- factor[at]
  scale[is.na(scale)] <- 1
  plotResults$Y <- plotResults$Y * scale
  moved <- !is.na(at)
  plotResults$Wrap[moved] <- newWrap[at[moved]]
  # The panel: its band, its MEAC, its threshold and its title
  for (col in c("typical", "lowerTypical", "upperTypical", "MEAC", "endCe",
                "MaxCp", "MaxCe", "y", "ymin", "ymax")) {
    if (!col %in% names(plotTable)) next
    value <- suppressWarnings(as.numeric(plotTable[[col]]))
    plotTable[[col]][changed] <- value[changed] * factor[changed]
  }
  # A potent agent's stepped threshold (thresholdSteps(), a list column)
  if ("endCeSteps" %in% names(plotTable)) {
    for (i in changed) {
      steps <- plotTable$endCeSteps[[i]]
      if (is.data.frame(steps) && "endCe" %in% names(steps)) {
        steps$endCe <- steps$endCe * factor[i]
        plotTable$endCeSteps[[i]] <- steps
      }
    }
  }
  plotTable$Concentration.Units[changed] <- label[changed]
  plotTable$Wrap <- newWrap
  # The measured concentrations are in the drug's own units, so they take the
  # drug's own factor
  if (!is.null(observations) && nrow(observations) > 0) {
    obsAt <- match(as.character(observations$Drug), panels)
    obsScale <- factor[obsAt]
    obsScale[is.na(obsScale)] <- 1
    observations$Concentration <- observations$Concentration * obsScale
  }
  # The physiology ribbon's nominal curves, in the same units as the drawn
  # ones: scaled with them, or the ribbon would span a thousandfold
  if (!is.null(nominal) && length(nominal) > 0) {
    for (drug in intersect(names(nominal), panels[changed])) {
      f <- factor[match(drug, panels)]
      if (!is.finite(f) || f == 1) next
      if (!is.null(nominal[[drug]]$results$Y))
        nominal[[drug]]$results$Y <- nominal[[drug]]$results$Y * f
    }
  }
  list(plotResults = plotResults, plotTable = plotTable, observations = observations,
       nominal = nominal)
}

#' The drug a panel's concentration belongs to
#'
#' A drug's own panel is the drug; a compartment panel is "<drug> V2", "<drug>
#' V3" or "<drug> Depot" (R/compartments.R).  The longest library name the
#' panel starts with, so that "propofol V2" is propofol and a drug whose name
#' is the start of another's is not mistaken for it.
#' @param panels the panel names
#' @param drugs the library's drug names
#' @keywords internal
internationalPanelDrug <- function(panels, drugs)
{
  vapply(as.character(panels), function(panel) {
    if (panel %in% drugs) return(panel)
    starts <- drugs[startsWith(panel, paste0(drugs, " "))]
    if (length(starts) == 0) return(panel)
    starts[which.max(nchar(starts))]
  }, character(1), USE.NAMES = FALSE)
}

#' A panel's title with its unit replaced
#'
#' A title is "<name>\n(<unit>)" (\code{simulationPlot()}); only the bracket at
#' the end is replaced, so a name holding brackets of its own survives.
#' @param wrap the title
#' @param unit the new unit
#' @keywords internal
internationalRelabelWrap <- function(wrap, unit)
{
  if (!grepl("\\([^()]*\\)\\s*$", wrap)) return(wrap)
  sub("\\([^()]*\\)(\\s*)$", paste0("(", unit, ")\\1"), wrap)
}

#' A measured concentration typed in the units shown, back in the drug's own
#'
#' The Bayesian update, the schedule and TDMEngineR all read a level that was
#' typed under a label this file wrote, so each converts it back before the
#' pharmacokinetics see it.  A drug whose unit was only relabelled has a factor
#' of 1, so nothing moves for it.
#' @param value the number as typed
#' @param drug the drug's name
#' @param drugDefaults the drug library
#' @param international TRUE when the label was the one used outside the US
#' @keywords internal
concentrationEntered <- function(value, drug, drugDefaults, international = FALSE)
{
  if (!isTRUE(international)) return(value)
  units <- as.character(drugDefaults$Concentration.Units[match(drug, drugDefaults$Drug)])
  factor <- vapply(seq_along(units), function(i)
    internationalConcentration(units[i], drug[i], TRUE)$factor, numeric(1))
  factor[!is.finite(factor) | factor <= 0] <- 1
  value / factor
}

#' The factor between a drug's own concentration unit and the one shown
#'
#' One number: the plotted value times this is what is shown, and what is
#' typed divided by it is what the pharmacokinetics read.  1 where the unit
#' was only relabelled or the box is off.
#' @param drug the drug's name
#' @param drugDefaults the drug library
#' @param international TRUE for the units used outside the United States
#' @keywords internal
concentrationFactor <- function(drug, drugDefaults, international = FALSE)
{
  if (!isTRUE(international) || length(drug) != 1) return(1)
  units <- as.character(drugDefaults$Concentration.Units[match(drug, drugDefaults$Drug)])[1]
  f <- internationalConcentration(units, drug, TRUE)$factor
  if (!is.finite(f) || f <= 0) 1 else f
}

#' The unit a drug's measured concentration is entered in
#' @param drugs the drug names
#' @param drugDefaults the drug library
#' @param international TRUE for the units used outside the United States
#' @keywords internal
concentrationUnitText <- function(drugs, drugDefaults, international = FALSE)
{
  units <- as.character(drugDefaults$Concentration.Units[match(drugs, drugDefaults$Drug)])
  vapply(seq_along(drugs), function(i)
    internationalConcentration(units[i], drugs[i], international)$label,
    character(1))
}
