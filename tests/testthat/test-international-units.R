# Units used outside the United States (R/internationalUnits.R)
#
# Steven L. Shafer, 2026-12-16, asked for a Graph Options checkbox for the
# units used outside the United States, propagating to the Gas Engine and the
# TDM engine.  The review is docs/international-units.md.
#
# The rule these tests exist to hold: the box is a DISPLAY conversion.  Nothing
# here may change an engine, a parameter or a stored value, and every applied
# molar weight is pinned against the figures its own source prints.

test_that("the option reads an untrusted value as one logical", {
  expect_false(internationalUnits(NULL))
  expect_false(internationalUnits(character(0)))
  expect_false(internationalUnits(c(TRUE, TRUE)))
  expect_false(internationalUnits("not a logical"))
  expect_false(internationalUnits(FALSE))
  expect_false(internationalUnits(0))
  expect_true(internationalUnits(TRUE))
  expect_true(internationalUnits("TRUE"))
  expect_true(internationalUnits(1))
  # a one-element list holding a logical reads as that logical, which is what
  # a checkbox sent through a list is; anything longer, or unreadable, is the
  # units the app has always shown
  expect_true(internationalUnits(list(TRUE)))
  expect_false(internationalUnits(list(TRUE, TRUE)))
  expect_false(internationalUnits(list("not a logical")))
  # a link from before the box has no value at all
  expect_false(internationalFromInput(list()))
})

# ---- Partial pressure ---------------------------------------------------

test_that("mmHg to kPa is the SI definition", {
  # 1 mmHg = 133.322387415 Pa exactly (BIPM, SI brochure 9th ed., Table 8)
  expect_equal(KPA_PER_MMHG, 0.133322387415)
  expect_equal(pressureShown(760, TRUE), 101.325, tolerance = 1e-6)
  expect_equal(pressureShown(40, TRUE), 5.3328955, tolerance = 1e-6)
  # off, the engine's own number, untouched
  expect_identical(pressureShown(40, FALSE), 40)
  expect_identical(pressureShown(c(40, 500)), c(40, 500))
})

test_that("a pressure is written to the decimals that say something", {
  expect_identical(pressureUnitLabel(), "mmHg")
  expect_identical(pressureUnitLabel(TRUE), "kPa")
  # a carbon dioxide needs its decimal; an arterial oxygen on oxygen does not
  expect_identical(pressureText(40, TRUE), "5.3")
  expect_identical(pressureText(35, TRUE), "4.7")
  expect_identical(pressureText(50, TRUE), "6.7")
  expect_identical(pressureText(500, TRUE), "67")
  expect_identical(pressureText(760, TRUE), "101")
  expect_identical(pressureDigits(40, TRUE), 1)
  expect_identical(pressureDigits(500, TRUE), 0)
  expect_identical(pressureDigits(40, FALSE), 0)
  # a vector takes one choice, the largest value's, so a panel's axis is
  # labelled consistently
  expect_identical(pressureDigits(c(40, 500), TRUE), 0)
  expect_identical(pressureText(40, FALSE), "40")
  # non-finite values do not choose the digits
  expect_identical(pressureDigits(c(NA, 40), TRUE), 1)
})

# ---- The laboratory values ----------------------------------------------

test_that("each laboratory conversion is the one clinicians use", {
  expect_identical(labUnit("creatinine")$unit, "mg/dL")
  expect_identical(labUnit("creatinine", TRUE)$unit, "\u00b5mol/L")
  # 88.4 is SCR_UMOL_PER_MG_DL, which R/renalFunction.R already holds for the
  # models whose own creatinine terms are printed in micromol/L
  expect_equal(labUnit("creatinine", TRUE)$factor, SCR_UMOL_PER_MG_DL)
  expect_equal(labShown(1, "creatinine", TRUE), 88)
  expect_equal(labShown(0.9, "creatinine", TRUE), 80)
  expect_identical(labUnit("albumin", TRUE)$unit, "g/L")
  expect_equal(labShown(4, "albumin", TRUE), 40)
  expect_identical(labUnit("haemoglobin", TRUE)$unit, "g/L")
  expect_equal(labShown(15, "haemoglobin", TRUE), 150)
  expect_identical(labUnit("fibrinogen", TRUE)$unit, "g/L")
  expect_equal(labShown(300, "fibrinogen", TRUE), 3)
  # mEq/L is mmol/L for a monovalent ion, and mOsm/kg is mmol/kg: the number
  # does not move
  expect_identical(labUnit("bicarbonate", TRUE)$unit, "mmol/L")
  expect_equal(labUnit("bicarbonate", TRUE)$factor, 1)
  expect_equal(labShown(24, "bicarbonate", TRUE), 24)
  expect_identical(labUnit("osmolality", TRUE)$unit, "mmol/kg")
  expect_equal(labShown(290, "osmolality", TRUE), 290)
  # a quantity this file does not know changes nothing
  expect_identical(labUnit("ast", TRUE)$factor, 1)
})

test_that("a value typed under the other label comes back in the app's unit", {
  # the round trip is what keeps a model reading what it has always read
  for (field in c("creatinine", "albumin", "haemoglobin", "fibrinogen")) {
    f <- labUnit(field, TRUE)$factor
    expect_equal(labEntered(2.5 * f, field, TRUE), 2.5, tolerance = 1e-9,
                 label = field)
  }
  expect_equal(labEntered(88.4, "creatinine", TRUE), 1)
  expect_equal(labEntered(80, "creatinine", TRUE), 0.904977, tolerance = 1e-5)
  expect_equal(labEntered(40, "albumin", TRUE), 4)
  expect_equal(labEntered(3, "fibrinogen", TRUE), 300)
  # off, a typed number is the number
  expect_equal(labEntered(1, "creatinine", FALSE), 1)
  # a blank field is still "the assumed normal value for this patient"
  expect_null(labEntered(NULL, "creatinine", TRUE))
  expect_true(is.na(labEntered(NA, "creatinine", TRUE)))
})

test_that("a patient field's limits are whole numbers of its own unit", {
  f <- internationalPatientField("creatinine", TRUE)
  expect_identical(f$label, "Serum creatinine (\u00b5mol/L)")
  # 0.2 to 15 mg/dL is 18 to 1326 micromol/L, not 17.68
  expect_equal(f$min, 18)
  expect_equal(f$max, 1326)
  expect_equal(f$step, 1)
  expect_equal(f$factor, SCR_UMOL_PER_MG_DL)
  us <- internationalPatientField("creatinine", FALSE)
  expect_identical(us$label, "Serum creatinine (mg/dL)")
  expect_equal(us$min, MIN_CREATININE)
  expect_equal(us$max, MAX_CREATININE)
  expect_equal(us$factor, 1)
  a <- internationalPatientField("albumin", TRUE)
  expect_equal(c(a$min, a$max), c(MIN_ALBUMIN * 10, MAX_ALBUMIN * 10))
  # the osmolality is a relabelling, so its limits do not move
  o <- internationalPatientField("osmolality", TRUE)
  expect_equal(c(o$min, o$max), c(MIN_OSMOLALITY, MAX_OSMOLALITY))
  expect_identical(o$label, "Baseline serum osmolality (mmol/kg)")
  expect_null(internationalPatientField("not a field", TRUE))
})

test_that("the creatinine placeholder follows the unit", {
  expect_match(creatininePlaceholder(35, "Male", FALSE), "0\\.9 assumed")
  expect_match(creatininePlaceholder(35, "Male", TRUE), "80 assumed")
})

test_that("labLabel writes a control's unit", {
  expect_identical(labLabel("Hemoglobin", "haemoglobin"), "Hemoglobin (g/dL)")
  expect_identical(labLabel("Hemoglobin", "haemoglobin", TRUE), "Hemoglobin (g/L)")
  expect_identical(labLabel("Bicarbonate", "bicarbonate", TRUE), "Bicarbonate (mmol/L)")
})

# ---- Drug concentrations: the relabelled units --------------------------

test_that("a mass concentration is relabelled and the number does not move", {
  # 1 mcg/mL IS 1 mg/L; 1 ng/mL IS 1 microgram/L; 1 pg/mL IS 1 ng/L
  for (pair in list(c("mcg", "mg/L"), c("ng", "\u00b5g/L"), c("pg", "ng/L"),
                    c("mcU", "mU/L"), c("mOsm", "mmol/kg"))) {
    conv <- internationalConcentration(pair[1], "a drug with no row", TRUE)
    expect_identical(conv$label, pair[2])
    expect_equal(conv$factor, 1)
    expect_false(conv$molar)
  }
  # fibrinogen, the one plotted concentration in mg/dL
  conv <- internationalConcentration("mgdL", "fibrinogen", TRUE)
  expect_identical(conv$label, "g/L")
  expect_equal(conv$factor, 0.01)
  # an activity, an INR, an ACT and a per cent are universal
  expect_identical(internationalConcentration("IU", "heparin", TRUE)$label, "IU/mL")
  expect_equal(internationalConcentration("INR", "warfarin", TRUE)$factor, 1)
  expect_identical(internationalConcentration("INR", "warfarin", TRUE)$label,
                   plottedUnitText("INR", "warfarin"))
  expect_identical(internationalConcentration("ACT", "heparinCPB", TRUE)$label,
                   plottedUnitText("ACT", "heparinCPB"))
})

test_that("with the box off nothing at all changes", {
  defaults <- getDrugDefaultsGlobal()
  for (drug in c("propofol", "carbamazepine", "fentanyl", "warfarin", "heparin")) {
    units <- defaults$Concentration.Units[match(drug, defaults$Drug)]
    conv <- internationalConcentration(units, drug, FALSE)
    expect_equal(conv$factor, 1)
    expect_identical(conv$label, plottedUnitText(units, drug))
    expect_false(conv$molar)
  }
})

# ---- Drug concentrations: the molar tier --------------------------------

test_that("the registry is evidence-gated", {
  table <- molarWeights()
  expect_true(all(table$status %in% c("applied", "pending_verification")))
  applied <- table[table$status == "applied", ]
  # every applied row names its analyte, its weight, its molar unit, the
  # source the weight was read in and the source of the molar convention
  expect_true(all(nzchar(applied$analyte)))
  expect_true(all(is.finite(applied$molecular_weight) & applied$molecular_weight > 0))
  expect_true(all(applied$molar_unit %in% names(MOLAR_SCALES)))
  expect_true(all(nzchar(applied$weight_source)))
  expect_true(all(nzchar(applied$molar_source)))
  # a pending row records what is still missing, and is never applied
  pending <- table[table$status == "pending_verification", ]
  expect_true(all(nzchar(pending$missing)))
  for (drug in pending$drug) expect_null(molarWeightOf(drug))
  # every drug named is a drug of the library (a metabolite entry included)
  expect_true(all(table$drug %in% getDrugDefaultsGlobal()$Drug))
})

test_that("each applied weight gives the figures its own source prints", {
  defaults <- getDrugDefaultsGlobal()
  shown <- function(drug, value) {
    units <- defaults$Concentration.Units[match(drug, defaults$Drug)]
    conv <- internationalConcentration(units, drug, TRUE)
    expect_true(conv$molar)
    list(label = conv$label, value = value * conv$factor)
  }

  # carbamazepine: the non-US Tegretol product information prints
  # "4 to 12 mcg/mL (17 to 50 micromol/L)"
  cbz <- shown("carbamazepine", c(4, 12))
  expect_identical(cbz$label, "\u00b5mol/L")
  expect_equal(cbz$value, c(16.93, 50.79), tolerance = 1e-3)

  # quinidine: its own US label prints "2 to 6 mg/L (6.2 to 18.5 micromol/L)"
  qui <- shown("quinidine", c(2, 6))
  expect_equal(qui$value, c(6.16, 18.49), tolerance = 1e-2)

  # gabapentin: Johannessen Landmark 2015, the Oslo range, 70 to 120 micromol/L
  # (12 to 20.5 mg/L)
  gbp <- shown("gabapentin", c(12, 20.5))
  expect_equal(gbp$value, c(70.08, 119.7), tolerance = 1e-1)

  # pregabalin: the same paper, 10 to 30 micromol/L (1.6 to 4.8 mg/L)
  pgb <- shown("pregabalin", c(1.6, 4.8))
  expect_equal(pgb$value, c(10.05, 30.15), tolerance = 1e-2)

  # methotrexate: the glucarpidase criterion, more than 1 micromole per litre,
  # which the US label itself states; and the 0.1 micromol/L rescue threshold
  mtx <- shown("methotrexate", 0.045444)
  expect_equal(mtx$value, 0.1, tolerance = 1e-4)

  # paclitaxel: the time above 0.05 or 0.1 micromol/L
  ptx <- shown("paclitaxel", 0.08539)
  expect_equal(ptx$value, 0.1, tolerance = 1e-4)

  # chloroquine: Abd-Rahman 2020's whole-blood EC50, 0.28 micromol/L (about
  # 90 ng/mL).  Plotted in ng/mL and shown in micromol/L, because that is the
  # unit its own source states: the prefix is the registry's, not the plot's.
  cq <- shown("chloroquine", 90)
  expect_identical(cq$label, "\u00b5mol/L")
  expect_equal(cq$value, 0.2814, tolerance = 1e-3)
})

test_that("a drug with no applied row keeps its mass unit", {
  defaults <- getDrugDefaultsGlobal()
  # propofol in mg/L is what a laboratory outside the United States reports
  conv <- internationalConcentration(
    defaults$Concentration.Units[match("propofol", defaults$Drug)], "propofol", TRUE)
  expect_identical(conv$label, "mg/L")
  expect_equal(conv$factor, 1)
  expect_false(conv$molar)
  # digoxin's weight is in the registry but pending, so it is not applied
  expect_null(molarWeightOf("digoxin"))
  dig <- internationalConcentration(
    defaults$Concentration.Units[match("digoxin", defaults$Drug)], "digoxin", TRUE)
  expect_identical(dig$label, "\u00b5g/L")
  expect_equal(dig$factor, 1)
})

test_that("a typed concentration comes back in the drug's own unit", {
  defaults <- getDrugDefaultsGlobal()
  # a molar drug: 50 micromol/L of carbamazepine is 11.81 mg/L, which is what
  # the pharmacokinetics read
  back <- concentrationEntered(50, "carbamazepine", defaults, TRUE)
  expect_equal(back, 50 * 236.27 / 1e3, tolerance = 1e-6)
  expect_equal(concentrationEntered(back * 1e3 / 236.27, "carbamazepine", defaults, FALSE),
               back * 1e3 / 236.27)
  # a relabelled drug: the number is the number
  expect_equal(concentrationEntered(3, "propofol", defaults, TRUE), 3)
  # the round trip, for every applied drug
  for (drug in molarWeights()$drug[molarWeights()$status == "applied"]) {
    f <- concentrationFactor(drug, defaults, TRUE)
    expect_gt(f, 0)
    expect_equal(concentrationEntered(7 * f, drug, defaults, TRUE), 7, tolerance = 1e-9)
  }
  # off, the factor is 1 for every drug
  expect_equal(concentrationFactor("carbamazepine", defaults, FALSE), 1)
  # an unknown drug is harmless
  expect_equal(concentrationFactor("not a drug", defaults, TRUE), 1)
  expect_equal(concentrationEntered(5, "not a drug", defaults, TRUE), 5)
})

test_that("concentrationUnitText labels a level grid", {
  defaults <- getDrugDefaultsGlobal()
  expect_identical(concentrationUnitText("carbamazepine", defaults, TRUE), "\u00b5mol/L")
  expect_identical(concentrationUnitText("propofol", defaults, TRUE), "mg/L")
  expect_identical(concentrationUnitText("propofol", defaults, FALSE),
                   plottedUnitText(defaults$Concentration.Units[
                     match("propofol", defaults$Drug)], "propofol"))
  expect_identical(concentrationUnitText(c("propofol", "carbamazepine"), defaults, TRUE),
                   c("mg/L", "\u00b5mol/L"))
})

# ---- Converting a plot's panels -----------------------------------------

test_that("a panel's title keeps its name and changes its unit", {
  expect_identical(internationalRelabelWrap("propofol\n(mcg/ml)", "mg/L"),
                   "propofol\n(mg/L)")
  expect_identical(internationalRelabelWrap("carbamazepine\n(mcg/ml)", "\u00b5mol/L"),
                   "carbamazepine\n(\u00b5mol/L)")
  # a compartment panel, and a name holding brackets of its own
  expect_identical(internationalRelabelWrap("propofol V2\n(mcg/ml)", "mg/L"),
                   "propofol V2\n(mg/L)")
  expect_identical(internationalRelabelWrap("propofol (Schnider)\n(mcg/ml)", "mg/L"),
                   "propofol (Schnider)\n(mg/L)")
  # a title with no unit is left as it is
  expect_identical(internationalRelabelWrap("Events", "mg/L"), "Events")
})

test_that("a compartment panel takes its own drug's conversion", {
  drugs <- c("propofol", "carbamazepine", "oxycodone", "oxycodoneER")
  expect_identical(internationalPanelDrug("propofol", drugs), "propofol")
  expect_identical(internationalPanelDrug("propofol V2", drugs), "propofol")
  expect_identical(internationalPanelDrug("carbamazepine Depot", drugs), "carbamazepine")
  # the longest name the panel starts with, so a drug whose name is the start
  # of another's is not mistaken for it
  expect_identical(internationalPanelDrug("oxycodoneER V3", drugs), "oxycodoneER")
  expect_identical(internationalPanelDrug("MAC", drugs), "MAC")
})

test_that("internationalizePanels converts the curve, the band and the levels", {
  defaults <- getDrugDefaultsGlobal()
  plotTable <- data.frame(
    Drug = c("carbamazepine", "propofol", "MAC"),
    Concentration.Units = c("mcg", "mcg", "MAC"),
    Wrap = c("carbamazepine\n(mcg/ml)", "propofol\n(mcg/ml)", "MAC\n(MAC)"),
    typical = c(8, 3, 1), lowerTypical = c(4, 2, 0.8), upperTypical = c(12, 4, 1.2),
    MEAC = c(0, 0, 0), endCe = c(0, 1.2, 0.33),
    stringsAsFactors = FALSE
  )
  plotResults <- data.frame(
    Drug = rep(c("carbamazepine", "propofol", "MAC"), each = 2),
    Wrap = rep(plotTable$Wrap, each = 2),
    Y = c(8, 12, 3, 4, 1, 1.2),
    stringsAsFactors = FALSE
  )
  observations <- data.frame(Drug = c("carbamazepine", "propofol"),
                             Concentration = c(8, 3), stringsAsFactors = FALSE)
  out <- internationalizePanels(plotResults, plotTable, observations, defaults)

  # carbamazepine is molar: the curve, the band and the measured levels all move
  f <- 1e3 / 236.27
  expect_identical(out$plotTable$Concentration.Units[1], "\u00b5mol/L")
  expect_identical(out$plotTable$Wrap[1], "carbamazepine\n(\u00b5mol/L)")
  expect_equal(out$plotTable$typical[1], 8 * f, tolerance = 1e-6)
  expect_equal(out$plotTable$lowerTypical[1], 4 * f, tolerance = 1e-6)
  expect_equal(out$plotTable$upperTypical[1], 12 * f, tolerance = 1e-6)
  expect_equal(out$plotResults$Y[1:2], c(8, 12) * f, tolerance = 1e-6)
  expect_identical(out$plotResults$Wrap[1], "carbamazepine\n(\u00b5mol/L)")
  expect_equal(out$observations$Concentration[1], 8 * f, tolerance = 1e-6)

  # propofol is relabelled: the title changes and nothing else does
  expect_identical(out$plotTable$Wrap[2], "propofol\n(mg/L)")
  expect_equal(out$plotTable$typical[2], 3)
  expect_equal(out$plotResults$Y[3:4], c(3, 4))
  expect_equal(out$plotTable$endCe[2], 1.2)
  expect_equal(out$observations$Concentration[2], 3)

  # MAC is dimensionless: untouched, title and all
  expect_identical(out$plotTable$Wrap[3], "MAC\n(MAC)")
  expect_identical(out$plotTable$Concentration.Units[3], "MAC")
  expect_equal(out$plotResults$Y[5:6], c(1, 1.2))
  expect_equal(out$plotTable$endCe[3], 0.33)
})

test_that("a plot of nothing convertible is returned unchanged", {
  plotTable <- data.frame(Drug = c("MAC", "Events"),
                          Concentration.Units = c("MAC", "Events"),
                          Wrap = c("MAC\n(MAC)", "Events"),
                          typical = c(1, 0), stringsAsFactors = FALSE)
  plotResults <- data.frame(Drug = c("MAC", "Events"), Wrap = plotTable$Wrap,
                            Y = c(1, 0), stringsAsFactors = FALSE)
  out <- internationalizePanels(plotResults, plotTable, NULL, getDrugDefaultsGlobal())
  expect_identical(out$plotResults, plotResults)
  expect_identical(out$plotTable, plotTable)
  expect_null(out$observations)
})

test_that("a potent agent's stepped threshold and the ribbon move with the panel", {
  defaults <- getDrugDefaultsGlobal()
  plotTable <- data.frame(
    Drug = "carbamazepine", Concentration.Units = "mcg",
    Wrap = "carbamazepine\n(mcg/ml)", typical = 8, stringsAsFactors = FALSE)
  plotTable$endCeSteps <- list(data.frame(Time = c(0, 60), endCe = c(4, 6)))
  plotResults <- data.frame(Drug = "carbamazepine", Wrap = plotTable$Wrap, Y = 8,
                            stringsAsFactors = FALSE)
  nominal <- list(carbamazepine = list(results = data.frame(Y = c(8, 12))))
  out <- internationalizePanels(plotResults, plotTable, NULL, defaults, nominal)
  f <- 1e3 / 236.27
  expect_equal(out$plotTable$endCeSteps[[1]]$endCe, c(4, 6) * f, tolerance = 1e-6)
  expect_equal(out$nominal$carbamazepine$results$Y, c(8, 12) * f, tolerance = 1e-6)
})

# ---- The gas panels ------------------------------------------------------

iuGasRows <- function()
  data.frame(Drug = c("sevoflurane", "oxygen", "ventilation"), Time = 0,
             Dose = c(2, 2, 6.2), stringsAsFactors = FALSE)

test_that("the blood gas panels are in kPa and their bands with them", {
  rows <- iuGasRows()
  sim <- simulateGases(rows, weight = 70, age = 40, maximum = 60,
                       height = 170, sex = "male")
  entries <- function(international)
    gasDrugEntries(sim, rows, maximum = 60, age = 40, bloodGases = TRUE,
                   international = international)
  us <- entries(FALSE)
  si <- entries(TRUE)

  pao2 <- GAS_BLOOD_GAS_SERIES[["arterialOxygen"]]
  co2  <- GAS_BLOOD_GAS_SERIES[["carbonDioxide"]]
  expect_identical(us[[pao2]]$Concentration.Units, "mmHg")
  expect_identical(si[[pao2]]$Concentration.Units, "kPa")
  expect_identical(us[[co2]]$Concentration.Units, "mmHg")
  expect_identical(si[[co2]]$Concentration.Units, "kPa")

  # The band is GAS_PAO2_BAND (75 to 100 mmHg), which is 10.0 to 13.3 kPa
  expect_equal(c(si[[pao2]]$lowerTypical, si[[pao2]]$upperTypical),
               c(us[[pao2]]$lowerTypical, us[[pao2]]$upperTypical) * KPA_PER_MMHG,
               tolerance = 1e-9)
  # and the carbon dioxide band, 35 to 50 mmHg, is 4.7 to 6.7 kPa
  expect_equal(si[[co2]]$lowerTypical, us[[co2]]$lowerTypical * KPA_PER_MMHG,
               tolerance = 1e-9)
  expect_equal(si[[co2]]$upperTypical, us[[co2]]$upperTypical * KPA_PER_MMHG,
               tolerance = 1e-9)
  # and so is every drawn point.  Only the drawn sites: the normalization
  # series (CpNormCp and its kin) are per cent of a peak and so are the same
  # number in either unit, which is exactly right.
  drawn <- function(e) e$results$Y[e$results$Site %in% c("Plasma", "Effect Site")]
  normalized <- function(e) e$results$Y[!e$results$Site %in% c("Plasma", "Effect Site")]
  expect_equal(drawn(si[[pao2]]), drawn(us[[pao2]]) * KPA_PER_MMHG, tolerance = 1e-9)
  expect_equal(drawn(si[[co2]]), drawn(us[[co2]]) * KPA_PER_MMHG, tolerance = 1e-9)
  expect_equal(normalized(si[[pao2]]), normalized(us[[pao2]]), tolerance = 1e-9)
  expect_equal(normalized(si[[co2]]), normalized(us[[co2]]), tolerance = 1e-9)

  # The agent, MAC, the inspired oxygen and the saturation are per cent, which
  # is what every machine shows: untouched
  for (name in c("sevoflurane", "MAC", "oxygen",
                 GAS_BLOOD_GAS_SERIES[["saturation"]])) {
    if (is.null(us[[name]])) next
    expect_identical(si[[name]]$Concentration.Units, us[[name]]$Concentration.Units,
                     label = name)
    expect_equal(si[[name]]$results$Y, us[[name]]$results$Y, label = name)
  }
  # The pH is a pH
  ph <- GAS_BLOOD_GAS_SERIES[["pH"]]
  expect_equal(si[[ph]]$results$Y, us[[ph]]$results$Y)

  # The stored frames keep mmHg whatever is shown, so the Visualizer and the
  # machine screen read one unit and convert for themselves
  expect_equal(si[[pao2]]$arterialOxygen$shown, us[[pao2]]$arterialOxygen$shown)
})

test_that("the blood gas hover says the unit it shows", {
  rows <- iuGasRows()
  sim <- simulateGases(rows, weight = 70, age = 40, maximum = 60,
                       height = 170, sex = "male")
  si <- gasDrugEntries(sim, rows, maximum = 60, age = 40, bloodGases = TRUE,
                       international = TRUE)
  us <- gasDrugEntries(sim, rows, maximum = 60, age = 40, bloodGases = TRUE)
  defaults <- getDrugDefaultsGlobal()
  pao2 <- GAS_BLOOD_GAS_SERIES[["arterialOxygen"]]
  co2  <- GAS_BLOOD_GAS_SERIES[["carbonDioxide"]]
  for (name in c(pao2, co2)) {
    usText <- bloodGasHover(name, us, 30, FALSE, FALSE)
    siText <- bloodGasHover(name, si, 30, FALSE, TRUE)
    expect_true(grepl("mmHg", paste(usText, collapse = " "), fixed = TRUE), label = name)
    expect_true(grepl("kPa", paste(siText, collapse = " "), fixed = TRUE), label = name)
    expect_false(grepl("mmHg", paste(siText, collapse = " "), fixed = TRUE), label = name)
  }
})

test_that("the gas run carries the display units to the Visualizer", {
  expect_identical(viewerDisplayUnits(FALSE)$pressure, "mmHg")
  expect_identical(viewerDisplayUnits(TRUE)$pressure, "kPa")
  expect_equal(viewerDisplayUnits(TRUE)$pressureFactor, KPA_PER_MMHG)
  expect_identical(viewerDisplayUnits(TRUE)$haemoglobin, "g/L")
  expect_identical(viewerDisplayUnits(FALSE)$haemoglobin, "g/dL")
})

# ---- The two standalone apps --------------------------------------------

test_that("TDMEngineR shows a drug's concentration in the units asked for", {
  defaults <- getDrugDefaultsGlobal()
  expect_identical(tdmEngineConcentrationUnit("carbamazepine", defaults, TRUE), "\u00b5mol/L")
  expect_identical(tdmEngineConcentrationUnit("amiodarone", defaults, TRUE), "mg/L")
  # an INR is an INR
  expect_identical(tdmEngineConcentrationUnit("warfarin", defaults, TRUE),
                   plottedUnitText(defaults$Concentration.Units[
                     match("warfarin", defaults$Drug)], "warfarin"))
})

iuText <- function(tag) paste(as.character(tag), collapse = " ")

test_that("TDMEngineR's covariate fields take the unit", {
  us <- iuText(tdmEngineCovariateInput("creatinine", FALSE))
  si <- iuText(tdmEngineCovariateInput("creatinine", TRUE))
  expect_true(grepl("mg/dL", us, fixed = TRUE))
  expect_true(grepl("\u00b5mol/L", si, fixed = TRUE))
  expect_false(grepl("mg/dL", si, fixed = TRUE))
  # and the limits are in that unit
  expect_true(grepl("1326", si, fixed = TRUE))
  a <- iuText(tdmEngineCovariateInput("albumin", TRUE))
  expect_true(grepl("g/L", a, fixed = TRUE))
})

test_that("GasEngineR's panel labels hemoglobin in the units asked for", {
  us <- iuText(gasLiveControls(international = FALSE))
  si <- iuText(gasLiveControls(international = TRUE))
  expect_true(grepl("g/dL", us, fixed = TRUE))
  expect_false(grepl("g/dL", si, fixed = TRUE))
  expect_true(grepl("g/L", si, fixed = TRUE))
  expect_true(grepl("mEq/L", us, fixed = TRUE))
  expect_true(grepl("mmol/L", si, fixed = TRUE))
})

test_that("both standalone apps offer the box, since neither has Graph Options", {
  for (ui in list(gasEngineUI(), tdmEngineUI())) {
    page <- iuText(ui)
    expect_true(grepl(INTERNATIONAL_UNITS_INPUT, page, fixed = TRUE))
    expect_true(grepl(INTERNATIONAL_UNITS_LABEL, page, fixed = TRUE))
  }
})

# ---- Nothing reaches a simulation ---------------------------------------

test_that("the box cannot reach a simulation", {
  # Not one of these takes the flag, which is the point of the design: there
  # is no path from the checkbox into an engine, a model or a search.  If one
  # of these ever gains an `international` argument, the display-only rule has
  # been broken and this test is how you find out.
  for (f in list(simulateDrugsWithCovariates, getDrugPK, simCpCe,
                 advanceClosedFormGas, simulateGases, bayesianUpdateDrugs,
                 tdmSchedule, recalculatePK, processdoseTable))
    expect_false("international" %in% names(formals(f)))
  # The pressure and laboratory factors are display constants, not model ones
  expect_false(any(grepl("KPA_PER_MMHG|pressureShown|labShown|labEntered|internationalizePanels",
                         deparse(body(simulateGases)))))
})

test_that("a run file written before the box reads as the units it was written in", {
  # viewerDisplayUnits() is what a run carries; a run with no `display` block
  # at all is read by tools/viewer/src/units.js as mmHg and g/dL, so an older
  # saved run opens correctly
  expect_identical(viewerDisplayUnits(FALSE),
                   viewerDisplayUnits())
  js <- file.path(testthat::test_path(), "..", "..", "tools", "viewer", "src", "units.js")
  skip_if_not(file.exists(js), "not a source checkout")
  src <- paste(readLines(js, warn = FALSE), collapse = "\n")
  expect_true(grepl("UNITS_DEFAULT", src, fixed = TRUE))
  expect_true(grepl("mmHg", src, fixed = TRUE))
  expect_true(grepl("g/dL", src, fixed = TRUE))
})

# ---- The fields through the browser's round trip, and through a link -------
#
# Found 2026-12-16, before the box shipped: a field's number reached the
# models in the wrong unit for the round trip after a tick, and a link made
# with the box ticked had its numbers converted a second time on a host that
# pushes the link's inputs after building the page (Posit Connect Cloud).

iuRecord <- function(session) {
  sent <- new.env()
  sent$inputs <- list()
  session$sendInputMessage <- function(inputId, message)
    sent$inputs[[length(sent$inputs) + 1]] <- list(id = inputId, message = message)
  sent
}
iuLast <- function(sent, id) {
  hits <- Filter(function(m) identical(m$id, id) && !is.null(m$message$value), sent$inputs)
  if (length(hits) == 0) NULL else hits[[length(hits)]]$message
}
iuLabel <- function(sent, id) {
  hits <- Filter(function(m) identical(m$id, id) && !is.null(m$message$label), sent$inputs)
  if (length(hits) == 0) "" else paste(unlist(hits[[length(hits)]]$message$label), collapse = " ")
}
iuAppInputs <- function(...) utils::modifyList(list(
  timeUnits = "minutes", timeMode = "relative", referenceTime = "08:00", maximum = "60",
  plotWidth = 800, yaxisHeight = 200, plasmaLinetype = "blank", effectsiteLinetype = "solid",
  weight = 70, weightUnit = "1", height = 170, heightUnit = "1", age = 40, ageUnit = "1",
  sex = "male", showThreshold = FALSE, normalization = "none", typical = "Range", logY = FALSE,
  physiology_haemoglobin = 15), list(...))

test_that("a field's number is read in its unit through the browser's round trip", {
  shiny::testServer(function(input, output, session) {
    tracker <- internationalFieldTracker(input, "creatinine", FALSE)
  }, {
    session$setInputs(creatinine = 1)
    expect_false(shiny::isolate(tracker$units("creatinine")))
    tracker$sent("creatinine", 88, TRUE)
    # sent, and not yet back: the field still holds 1 mg/dL
    expect_false(shiny::isolate(tracker$units("creatinine")))
    expect_equal(tracker$eventual("creatinine"), list(value = 88, si = TRUE))
    session$setInputs(creatinine = 88)
    expect_true(shiny::isolate(tracker$units("creatinine")))
    # a number typed afterwards is in the unit the field now shows
    session$setInputs(creatinine = 90)
    expect_true(shiny::isolate(tracker$units("creatinine")))
    # two conversions on their way at once: each is recognised as it lands
    tracker$sent("creatinine", 1.02, FALSE)
    tracker$sent("creatinine", 90, TRUE)
    expect_true(shiny::isolate(tracker$units("creatinine")))
    session$setInputs(creatinine = 1.02)
    expect_false(shiny::isolate(tracker$units("creatinine")))
    session$setInputs(creatinine = 90)
    expect_true(shiny::isolate(tracker$units("creatinine")))
    # a blank is in every unit, and settles the field
    tracker$sent("creatinine", NA, FALSE)
    expect_false(shiny::isolate(tracker$units("creatinine")))
    # a number the field already holds is not sent back: it is settled
    session$setInputs(creatinine = 2)
    tracker$sent("creatinine", 2, TRUE)
    expect_true(shiny::isolate(tracker$units("creatinine")))
  })
})

test_that("ticking the box does not change the patient, before or after the echo", {
  shiny::testServer(app_server, {
    sent <- iuRecord(session)
    do.call(session$setInputs, iuAppInputs())
    startFormatFromInputs(session)
    session$setInputs(creatinine = 1.5, albumin = 3.2)
    expect_equal(creatinine(), 1.5)
    expect_equal(albumin(), 3.2)
    session$setInputs(internationalUnits = TRUE)
    # the converted numbers are on their way; the server still holds the old
    # ones, and reads them in the unit they are in
    expect_equal(as.numeric(iuLast(sent, "creatinine")$value), 133)
    expect_equal(as.numeric(iuLast(sent, "albumin")$value), 32)
    expect_match(iuLabel(sent, "creatinine"), "\u00b5mol/L", fixed = TRUE)
    expect_equal(creatinine(), 1.5)
    expect_equal(albumin(), 3.2)
    # the browser's echo: the same patient, in the other unit
    session$setInputs(creatinine = 133, albumin = 32)
    expect_equal(creatinine(), 133 / SCR_UMOL_PER_MG_DL)
    expect_equal(albumin(), 3.2)
    # the hemoglobin slider moved with its range, onto its g/L step
    hb <- iuLast(sent, "physiology_haemoglobin")
    expect_equal(as.numeric(hb$value), 150)
    expect_equal(c(as.numeric(hb$min), as.numeric(hb$max)), c(40, 200))
    # and back
    session$setInputs(internationalUnits = FALSE)
    expect_equal(as.numeric(iuLast(sent, "creatinine")$value), 1.5)
    session$setInputs(creatinine = 1.5)
    expect_equal(creatinine(), 1.5)
  })
})

test_that("a link made with the box ticked restores its numbers once (Connect Cloud)", {
  # The page is built in the US units and the link's inputs arrive after it:
  # the box and the creatinine together, the creatinine already micromol/L
  shiny::testServer(app_server, {
    sent <- iuRecord(session)
    do.call(session$setInputs, iuAppInputs())
    startFormatFromInputs(session)
    # what onRestored() does before it pushes the inputs
    unitsRestore(TRUE)
    session$setInputs(internationalUnits = TRUE, creatinine = 88)
    expect_equal(creatinine(), 88 / SCR_UMOL_PER_MG_DL)
    # no second conversion was sent
    creat <- Filter(function(m) identical(m$id, "creatinine") && !is.null(m$message$value),
                    sent$inputs)
    expect_length(creat, 0)
    # the hemoglobin, which no link carries, was converted from the page's 15 g/dL
    expect_equal(as.numeric(iuLast(sent, "physiology_haemoglobin")$value), 150)
  })
})

test_that("a link made with the box ticked restores its numbers once (shinyapps.io)", {
  # The page is built from the link: the box is ticked, and the creatinine
  # already micromol/L, when the session starts
  shiny::testServer(app_server, {
    sent <- iuRecord(session)
    do.call(session$setInputs, iuAppInputs(internationalUnits = TRUE, creatinine = 88))
    startFormatFromInputs(session)
    # onRestored(): a no-op where the session started with the box ticked,
    # and here, where testServer starts the server before any input, the
    # same record a real restore makes
    unitsRestore(TRUE)
    expect_equal(creatinine(), 88 / SCR_UMOL_PER_MG_DL)
    # nothing converted, and the label says the unit
    expect_null(iuLast(sent, "creatinine"))
    expect_match(iuLabel(sent, "creatinine"), "\u00b5mol/L", fixed = TRUE)
    # the box then reaching the observer changes nothing
    session$setInputs(internationalUnits = TRUE)
    expect_equal(creatinine(), 88 / SCR_UMOL_PER_MG_DL)
  })
})

test_that("a link carries the measured concentrations in each drug's own unit", {
  defaults <- getDrugDefaultsGlobal()
  # what onBookmark() saves for 50 micromol/L of carbamazepine typed with the
  # box ticked: 11.81 mcg/mL, which a link opened either way reads correctly
  expect_equal(concentrationEntered(50, "carbamazepine", defaults, TRUE),
               50 * 236.27 / 1e3, tolerance = 1e-9)
})

test_that("a scenario writes its laboratory values in the unit the field is in", {
  session <- shiny::MockShinySession$new()
  sent <- list()
  unlockBinding("sendInputMessage", session)
  session$sendInputMessage <- function(inputId, message) sent[[inputId]] <<- message
  lockBinding("sendInputMessage", session)
  session$userData$unitsShown <- function() TRUE
  doseTable <- shiny::reactiveVal(doseTableInit)
  eventTable <- shiny::reactiveVal(eventTableInit)
  # no shipped scenario names a creatinine or an albumin today, so one is
  # given them: a test that skipped for want of one would test nothing
  s <- helpScenarios()[[1]]
  s$patient$creatinine <- 1.5
  s$patient$albumin <- 3.2
  shiny::isolate(applyHelpScenario(session, s, doseTable, eventTable))
  expect_equal(as.numeric(sent$creatinine$value),
               round(1.5 * SCR_UMOL_PER_MG_DL))
  expect_equal(as.numeric(sent$albumin$value), 32)
  # the osmolality has the same number in either unit
  expect_equal(as.numeric(sent$osmolality$value), s$patient$osmolality)
  # and the hemoglobin in g/L with its range
  expect_equal(as.numeric(sent$physiology_haemoglobin$max), 200)
})

# ---- The molar list, drug by drug ----------------------------------------
#
# Steven L. Shafer, 2026-12-16: "only if molar units are used somewhere", and
# "Why ask about any drug category? The math is the same".  The rule is per
# drug; the two guidelines that establish molar reporting for a table of
# drugs at once are ILAE 2008 (Patsalos, Table 1) and AGNP 2026 (Hart,
# Table 5).

iuFormulaWeight <- function(formula) {
  # IUPAC's conventional atomic weights
  atomic <- c(C = 12.011, H = 1.008, N = 14.007, O = 15.999, S = 32.06,
              Cl = 35.45, F = 18.998)
  parts <- regmatches(formula, gregexpr("[A-Z][a-z]?[0-9]*", formula))[[1]]
  expect_identical(paste(parts, collapse = ""), formula)
  sum(vapply(parts, function(p) {
    element <- sub("[0-9]+$", "", p)
    n <- suppressWarnings(as.integer(sub("^[A-Z][a-z]?", "", p)))
    expect_true(element %in% names(atomic), info = formula)
    atomic[[element]] * (if (is.na(n)) 1 else n)
  }, numeric(1)))
}

test_that("every applied weight is its own molecular formula's", {
  table <- molarWeights()
  applied <- table[table$status == "applied", ]
  expect_true(all(nzchar(applied$formula)))
  for (i in seq_len(nrow(applied))) {
    calc <- iuFormulaWeight(applied$formula[i])
    # a salt's weight, the trap the registry guards against, is 5% or more
    # away; the weights are printed to two decimals, and chloroquine's 319.8
    # is its model's rounding of 319.88
    expect_lt(abs(calc / applied$molecular_weight[i] - 1), 1e-3,
              label = applied$drug[i])
  }
})

# Table 5's conversion factors as printed where they do not match the weight
# of what the panel plots, each read on the page image on 2026-12-16
IU_AGNP_MISPRINTS <- c(lacosamide = 2.66, buprenorphine = 2.38, fluoxetine = 3.32,
                       temazepam = 3.19, trazodone = 3.39, noresketamine = 3.84,
                       amantadineER = 5.98, amitriptyline = 3.80, lorazepam = 3.2,
                       morphine = 1.50, eslicarbazepine = 3.37)

test_that("each guideline's printed factor agrees with the weight, or is a recorded misprint", {
  table <- molarWeights()
  applied <- table[table$status == "applied", ]
  given <- 1000 / applied$molecular_weight
  for (i in which(is.finite(applied$ilae_factor)))
    expect_lte(abs(applied$ilae_factor[i] / given[i] - 1), 0.01, label = applied$drug[i])
  for (i in which(is.finite(applied$agnp_factor))) {
    drug <- applied$drug[i]
    off <- abs(applied$agnp_factor[i] / given[i] - 1)
    if (drug %in% names(IU_AGNP_MISPRINTS)) {
      # the weight was not bent to the misprint, and the row says why
      expect_equal(applied$agnp_factor[i], IU_AGNP_MISPRINTS[[drug]], label = drug)
      expect_gt(off, 0.01, label = drug)
      expect_true(nzchar(applied$note[i]), label = drug)
    } else {
      expect_lte(off, 0.01, label = drug)
    }
  }
  expect_true(all(names(IU_AGNP_MISPRINTS) %in% applied$drug))
})

test_that("every library drug the two guidelines name is on the list", {
  table <- molarWeights()
  applied <- table$drug[table$status == "applied"]
  guideline <- c(
    # ILAE Table 1 and AGNP Table 5's antiseizure drugs
    "carbamazepine", "clonazepam", "ethosuximide", "gabapentin", "lamotrigine",
    "levetiracetam", "phenobarbital", "phenytoin", "pregabalin", "tiagabine",
    "topiramate", "valproate", "zonisamide", "eslicarbazepine", "cenobamate",
    "lacosamide",
    # AGNP Table 5's other drugs, and their active metabolites
    "levodopa", "levodopaIntestinalGel", "levodopaSimon",
    "levodopaEntacaponeIntestinalGel", "amantadineER", "pimavanserin",
    "aripiprazole", "dehydroaripiprazole", "clozapine", "norclozapine",
    "haloperidol", "haloperidolIV", "olanzapine", "quetiapine", "risperidone",
    "hydroxyrisperidone", "amitriptyline", "nortriptyline", "bupropion",
    "hydroxybupropion", "citalopram", "escitalopram", "desvenlafaxine",
    "desvenlafaxineER", "venlafaxine", "duloxetine", "fluoxetine", "norfluoxetine",
    "mirtazapine", "paroxetine", "sertraline", "trazodone", "alprazolam",
    "diazepam", "lorazepam", "temazepam", "midazolam", "zolpidem",
    "diphenhydramine", "esketamine", "noresketamine", "methylphenidate",
    "methylphenidatePediatric", "modafinil", "mixedAmphetamineSalts",
    "lisdexamfetamine", "buprenorphine", "methadone", "morphine", "diamorphine")
  expect_true(all(guideline %in% applied),
              info = paste(setdiff(guideline, applied), collapse = ", "))
  # held, and only for the reason a test below gives
  held <- table[table$drug %in% c("ketamine", "oxycodone"), ]
  expect_true(all(held$status == "pending_verification"))
  expect_true(all(grepl("TCI target", held$missing)))
})

test_that("the antiseizure drugs are in micromol/L, ILAE's unit", {
  table <- molarWeights()
  defaults <- getDrugDefaultsGlobal()
  applied <- table[table$status == "applied", ]
  ilae <- applied[is.finite(applied$ilae_factor), ]
  expect_true(all(ilae$molar_unit == "umol/L"))
  seizure <- applied[applied$drug %in% defaults$Drug[defaults$Category == "Antiseizure"], ]
  expect_true(all(seizure$molar_unit == "umol/L"))
  # phenytoin: ILAE's "10-20 mg/L (40-79 micromol/L)"
  pht <- internationalConcentration("mcg", "phenytoin", TRUE)
  expect_identical(pht$label, "\u00b5mol/L")
  expect_equal(c(10, 20) * pht$factor, c(39.64, 79.28), tolerance = 1e-3)
  # valproate: ILAE's 50-100 mg/L at 6.93
  vpa <- internationalConcentration("mcg", "valproate", TRUE)
  expect_equal(c(50, 100) * vpa$factor, c(346.7, 693.4), tolerance = 1e-3)
})

test_that("a drug whose AGNP range is in ng/mL is shown in nmol/L", {
  # olanzapine, plotted in ng/mL: 20-40 ng/mL at Table 5's 3.2
  ola <- internationalConcentration("ng", "olanzapine", TRUE)
  expect_identical(ola$label, "nmol/L")
  expect_equal(c(20, 40) * ola$factor, c(64.01, 128.0), tolerance = 1e-3)
  # midazolam is plotted in mcg/mL, and 0.1 mcg/mL is 307 nmol/L
  mdz <- internationalConcentration("mcg", "midazolam", TRUE)
  expect_identical(mdz$label, "nmol/L")
  expect_equal(0.1 * mdz$factor, 306.97, tolerance = 1e-4)
  # morphine: by its own weight, not Table 5's morphine sulfate
  mor <- internationalConcentration("mcg", "morphine", TRUE)
  expect_equal(mor$factor, 1e6 / 285.34, tolerance = 1e-9)
})

test_that("no molar drug takes a target in the dose table, which is not converted", {
  # A TCI target row is typed in the drug's own unit and the dose table is not
  # converted (docs/international-units.md, section 3.7), so a drug shown in
  # moles cannot take one: the curve would sit at 4,206 nmol/L where the row
  # says 1 mcg/mL of ketamine
  defaults <- getDrugDefaultsGlobal()
  table <- molarWeights()
  applied <- table$drug[table$status == "applied"]
  units <- defaults$Units[match(applied, defaults$Drug)]
  takesTarget <- applied[grepl("target", units, ignore.case = TRUE)]
  expect_identical(takesTarget, character(0))
})

test_that("Suggest Dosing's targets are typed in the units shown", {
  defaults <- getDrugDefaultsGlobal()
  # 40 micromol/L of phenytoin is 10.09 mg/L; a blank stays blank, and a
  # thousands separator is read as the grid reads it
  out <- suggestTargetsEntered(c("40", "", "1,000", NA), "phenytoin", defaults, TRUE)
  expect_equal(as.numeric(out[1]), 40 * 252.27 / 1000, tolerance = 1e-9)
  expect_identical(out[2], "")
  expect_equal(as.numeric(out[3]), 1000 * 252.27 / 1000, tolerance = 1e-9)
  expect_true(is.na(out[4]))
  # what suggestTargets() then reads is the drug's own unit
  table <- data.frame(Time = c("0", "30"), Target = out[c(1, 3)])
  read <- suggestTargets(table, 60, REFERENCE_TIME_NONE)
  expect_equal(read$targets$Target, c(40, 1000) * 252.27 / 1000, tolerance = 1e-9)
  # off, a relabelled drug, and an unreadable cell: untouched
  expect_identical(suggestTargetsEntered("40", "phenytoin", defaults, FALSE), "40")
  expect_identical(suggestTargetsEntered("3", "propofol", defaults, TRUE), "3")
  expect_identical(suggestTargetsEntered("abc", "phenytoin", defaults, TRUE), "abc")
})

test_that("Suggest Dosing says the unit its targets are typed in", {
  shiny::testServer(app_server, {
    do.call(session$setInputs, iuAppInputs())
    session$setInputs(targetDrug = "midazolam")
    expect_match(paste(as.character(output$targetUnitNote$html), collapse = ""),
                 "Targets in mcg/ml", fixed = TRUE)
    session$setInputs(internationalUnits = TRUE)
    expect_match(paste(as.character(output$targetUnitNote$html), collapse = ""),
                 "Targets in nmol/L", fixed = TRUE)
    session$setInputs(targetDrug = "propofol")
    expect_match(paste(as.character(output$targetUnitNote$html), collapse = ""),
                 "Targets in mg/L", fixed = TRUE)
  })
})

test_that("the Drug Thresholds dialog says its thresholds stay in each drug's unit", {
  ticked <- as.character(drugThresholdsModal(TRUE, FALSE, international = TRUE))
  expect_true(grepl("each drug's own unit", ticked, fixed = TRUE))
  expect_false(grepl("each drug's own unit",
                     as.character(drugThresholdsModal(TRUE, FALSE)), fixed = TRUE))
})

test_that("the % MEAC overlay sits on a morphine panel drawn in nmol/L", {
  local_mocked_bindings(outputComments = function(...) {})
  defaults <- getDrugDefaultsGlobal(FALSE)
  dt <- data.frame(Drug = "morphine", Time = 0, Dose = 10, Units = "mg")
  events <- data.frame(Time = numeric(0), Event = character(0))
  drugs <- suppressMessages(processdoseTable(
    dt, events, recalculatePK(NULL, defaults, dt, 40, 70, 170, "male"), 240, FALSE))
  p <- simulationPlot(drugs = drugs, events = events, drugDefaults = defaults,
                      eventDefaults = getEventDefaults(), xBreaks = seq(0, 240, 40),
                      plasmaLinetype = "blank", plotMEACOverlay = TRUE,
                      international = TRUE)
  built <- ggplot2::ggplot_build(p$plotObject)
  layout <- built$layout$layout
  k <- grep("^morphine\n", as.character(layout$Wrap))
  expect_length(k, 1)
  expect_match(as.character(layout$Wrap[k]), "nmol/L", fixed = TRUE)
  limits <- built$layout$panel_scales_y[[layout$SCALE_Y[k]]]$get_limits()
  # the overlay's line, mapped onto the converted panel: within its height
  overlay <- NULL
  for (layer in rev(p$plotObject$layers)) {
    d <- layer$data
    if (is.data.frame(d) && all(c("Drug", "Time", "Y", "Wrap") %in% names(d)) &&
        is.null(layer$mapping$colour)) { overlay <- d; break }
  }
  expect_false(is.null(overlay))
  y <- overlay$Y[overlay$Drug == "morphine"]
  expect_true(length(y) > 0)
  expect_true(all(y >= limits[1] - 1e-9 & y <= limits[2] + 1e-9))
  # and the curve itself is in nmol/L: 3,505 per mcg/mL
  curve <- p$plotResults[p$plotResults$Drug == "morphine" &
                           p$plotResults$Site == "Effect Site", ]
  raw <- drugs$morphine$results
  raw <- raw[raw$Site == "Effect Site", ]
  expect_gt(nrow(curve), 0)
  expect_equal(max(curve$Y), max(raw$Y) * 1e6 / 285.34, tolerance = 1e-2)
})

# --- Devin's review of PR 1354 ---------------------------------------------------

test_that("the hover factor is the panel's, and only where the title shows the converted unit", {
  expect_equal(internationalHoverFactor("mcg", "morphine", "nmol/L", TRUE), 1e6 / 285.34,
               tolerance = 1e-6)
  # the box off, a relabelled drug, a normalized or depot panel: nothing moves
  expect_identical(internationalHoverFactor("mcg", "morphine", "nmol/L", FALSE), 1)
  expect_identical(internationalHoverFactor("mcg", "propofol", "mg/L", TRUE), 1)
  expect_identical(internationalHoverFactor("mcg", "morphine", "% Peak Cp", TRUE), 1)
  expect_identical(internationalHoverFactor("mcg", "morphine", "mg", TRUE), 1)
  # fibrinogen's mg/dL is shown in g/L, a hundredth
  expect_identical(internationalHoverFactor("mgdL", "fibrinogen", "g/L", TRUE), 0.01)
})

test_that("a molar drug's hover reads what its panel draws", {
  shiny::testServer(app_server, {
    do.call(session$setInputs, iuAppInputs(maximum = "240", internationalUnits = TRUE))
    session$env$setDoseTable(
      data.frame(Drug = c("morphine", "propofol"), Time = "0", Dose = c("10", "100"),
                 Units = "mg", stringsAsFactors = FALSE),
      timeFormat("minutes", "relative"))
    session$flushReact()
    shown <- plotResultsReactive()
    hoverAt <- function(drug, x) {
      wrap <- as.character(shown$Wrap[shown$Drug == drug])[1]
      text <- xy_str(list(x = x, y = 1, panelvar1 = wrap))
      list(wrap = wrap, text = text,
           value = as.numeric(sub("^.*C[ep]: ([^ ]+) .*$", "\\1", text)))
    }
    raw <- function(drug, x) hoverConcentration(drugs()[[drug]]$results, x)$value
    m <- hoverAt("morphine", 60)
    expect_match(m$wrap, "nmol/L", fixed = TRUE)
    expect_match(m$text, "nmol/L", fixed = TRUE)
    # the number is the molar one, as the curve under the pointer
    expect_equal(m$value, signif(raw("morphine", 60) * 1e6 / 285.34, 2))
    curve <- shown[shown$Drug == "morphine" & shown$Site == "Effect Site", ]
    expect_equal(m$value, signif(stats::approx(curve$Time, curve$Y, 60)$y, 2),
                 tolerance = 0.05)
    # a relabelled drug's number does not move
    p <- hoverAt("propofol", 60)
    expect_match(p$text, "mg/L", fixed = TRUE)
    expect_equal(p$value, signif(raw("propofol", 60), 2))
    # under normalization the per cent is read as it is
    session$setInputs(normalization = "Peak plasma")
    session$flushReact()
    shown <- plotResultsReactive()
    n <- hoverAt("morphine", 60)
    expect_equal(n$value, signif(hoverConcentration(drugs()$morphine$results, 60,
                                                    "Peak plasma")$value, 2))
  })
})

test_that("a Drug Library unit switch leaves a molar drug's measured levels where they are", {
  # the factors alone: a molar drug's shown unit is nmol/L either way
  current <- getDrugDefaultsGlobal(FALSE)
  new <- current
  new$Concentration.Units[new$Drug %in% c("midazolam", "propofol")] <- "ng"
  factors <- c(midazolam = 1000, propofol = 1000)
  expect_identical(internationalLevelFactors(factors, current, new, FALSE), factors)
  expect_equal(internationalLevelFactors(factors, current, new, TRUE), c(propofol = 1000))
  cells <- function(x) lapply(seq_len(nrow(x)), function(i)
    lapply(x[i, ], function(v) if (is.na(v)) "" else as.character(v)))
  for (international in c(TRUE, FALSE)) {
    shiny::testServer(app_server, {
      do.call(session$setInputs, iuAppInputs(maximum = "240"))
      # ticked as the user ticks it, so that unitsShown() follows the box
      # (an observer with ignoreInit = TRUE, which a value set with the
      # first inputs would not reach)
      session$setInputs(internationalUnits = international)
      session$env$setDoseTable(
        data.frame(Drug = c("midazolam", "propofol"), Time = "0", Dose = c("5", "100"),
                   Units = "mg", stringsAsFactors = FALSE),
        timeFormat("minutes", "relative"))
      session$flushReact()
      expect_identical(shiny::isolate(unitsShown()), international)
      bayes$rows(list(rows = data.frame(Drug = c("midazolam", "propofol"), Time = "30",
                                        Concentration = c("300", "2"), stringsAsFactors = FALSE),
                      format = timeFormat("minutes", "relative")))
      # the concentration a level stands for, in the drug's own unit
      physical <- function(value, drug, defaults)
        concentrationEntered(as.numeric(value), drug, defaults, international)
      beforeMidazolam <- physical(300, "midazolam", drugDefaults())
      beforePropofol <- physical(2, "propofol", drugDefaults())
      grid <- drugLibraryGridData(drugDefaults())
      grid$Concentration.Units[grid$Drug %in% c("midazolam", "propofol")] <- "ng"
      session$setInputs(editDrugsHTML = tableGridInputValue(cells(grid)), drugEditsOK = 1)
      session$flushReact()
      expect_identical(drugDefaults()$Concentration.Units[drugDefaults()$Drug == "midazolam"], "ng")
      levels <- shiny::isolate(bayes$rows())$rows
      shownMidazolam <- if (international) "300" else "300000"
      expect_identical(levels$Concentration[levels$Drug == "midazolam"], shownMidazolam,
                       info = international)
      # a relabelled drug moves with the library either way (mg/L to ug/L)
      expect_identical(levels$Concentration[levels$Drug == "propofol"], "2000",
                       info = international)
      # and what the fit reads is the same physical concentration, in the
      # drug's new unit (a thousandfold number for a thousandfold unit)
      expect_equal(physical(levels$Concentration[levels$Drug == "midazolam"], "midazolam",
                            drugDefaults()),
                   1000 * beforeMidazolam, tolerance = 1e-9, info = international)
      expect_equal(physical(levels$Concentration[levels$Drug == "propofol"], "propofol",
                            drugDefaults()),
                   1000 * beforePropofol, tolerance = 1e-9, info = international)
    })
  }
})
