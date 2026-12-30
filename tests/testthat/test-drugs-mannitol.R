test_that("returns the published parameters with the switch off", {
  # Kaneda 2010 population means, high-dose clearance.  With the switch off
  # the volumes and distribution clearances are unscaled whatever the
  # patient's size; CL1 still carries renal function, Cockcroft-Gault on total
  # weight at the assumed creatinine (0.8 for a woman):
  #   (140 - 50) x 95 / (72 x 0.8) x 0.85 = 126.17 mL/min, against the
  #   reference man's (140 - 35) x 70 / (72 x 0.9) = 113.43, so
  #   CL1 = 0.07 x 1.112372.
  actual <- mannitol(95, 160, 50, "female", adjustToFFM = FALSE)

  expected <- list(
    PK = list(
      default = list(
        v1 = 2.80,
        v2 = 8.86,
        v3 = 12.0,
        cl1 = 0.077866071,
        cl2 = 2.07,
        cl3 = 0.16
      )
    ),
    tPeak = 0,
    MEAC = 0,
    typical = 310,
    upperTypical = 320,
    lowerTypical = 300,
    reference = paste(
      "Kaneda K et al., J Clin Pharmacol 2010;50(5):536-543. https://pubmed.ncbi.nlm.nih.gov/20051588/",
      "Osmolality: Rudehill A et al., J Neurosurg Anesthesiol 1993;5(1):4-12. https://pubmed.ncbi.nlm.nih.gov/8431668/",
      "Renal function: stanpumpR assumption, CL1 scaled by Cockcroft-Gault creatinine clearance",
      "over that of Kaneda's own 1 g/kg patients (with fat-free-mass scaling off, over the",
      "reference patient's), from the entered creatinine or an assumed normal one."
    ),
    osmotic = list(
      baseline = 280,
      # (310 - 292) / (5.91 mg/mL * 1000 / 182.17), worked out by hand
      fraction = 0.55483249,
      molecularWeight = 182.17
    )
  )

  expect_equal_rounded(actual, expected)
})

kanedaCohort <- function() cohortFactorsIndependent(list(groups = list(
  list(weight = 79, height = 167, age = 56, men = 3, women = 7),
  list(weight = 93, height = 168, age = 56, men = 3, women = 9))))
# The Cockcroft-Gault creatinine clearance of Kaneda's 1.0 g/kg patients (Table
# I: 93 kg, 168 cm, 56 y, creatinine 0.8 mg/dL, 3 men and 9 women), written out
# here and not taken from the package: Al-Sallami's fat-free mass, the weight a
# model scaled on it sees (70 kg x FFM / the reference man's FFM), Cockcroft and
# Gault, and the geometric mean of the man and the woman weighted 3 to 9.  On
# total weight when fatFree is FALSE.
kanedaCrcl <- function(fatFree = TRUE) {
  ffm <- function(w, h, a, male) {
    bmi <- w / (h / 100)^2
    if (male) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
    else (1.11 - 0.11 / (1 + (a / 7.1)^(-1.1))) * 9270 * w / (8780 + 244 * bmi)
  }
  one <- function(male) {
    w <- if (fatFree) 70 * ffm(93, 168, 56, male) / ffm(70, 170, 35, TRUE) else 93
    (140 - 56) * w / (72 * 0.8) * if (male) 1 else 0.85
  }
  exp((3 * log(one(TRUE)) + 9 * log(one(FALSE))) / 12)
}
# The reference man's own, at the assumed 0.9 mg/dL: (140 - 35) x 70 / (72 x 0.9)
referenceCrcl <- 105 * 70 / (72 * 0.9)

# The reference man's parameters: V1, V3, CL2, CL3 anchored at Kaneda's two
# dose groups (Table I), V2 at his 87 kg typical patient, and CL1 Kaneda's
# 0.0683 L/min (Table IV) at the creatinine clearance of the patients it was
# measured in, the 1.0 g/kg group (since 2026-12-26; 0.07 at his own until
# then).
mannitolReferenceSet <- function() {
  k <- kanedaCohort()
  list(v1 = 2.80 / k$volume, v2 = 8.86 * 54.475206 / 52.692510, v3 = 12.0 / k$volume,
       cl1 = 0.0683 * referenceCrcl / kanedaCrcl(),
       cl2 = 2.07 / k$clearance, cl3 = 0.16 / k$clearance)
}

test_that("CL1 is Kaneda's clearance at the creatinine clearance of Kaneda's own patients", {
  # Steven L. Shafer, 2026-12-26 ("Build both"): the cohort rule, applied to
  # CL1 through its Cockcroft-Gault term.  Kaneda 2010's 1.0 g/kg group, the
  # one whose clearance the model uses, cleared 0.0683 L/min (Table IV).
  # The creatinine clearance the model gives those patients, against the
  # computation above, which shares no code with it: 90.03 mL/min
  expect_equal(mannitolCohortCrcl(), kanedaCrcl(), tolerance = 1e-9)
  expect_equal(kanedaCrcl(), 90.032, tolerance = 1e-5)
  # so a patient like them receives the clearance measured in them: the
  # geometric mean of the cohort's man and woman, weighted as the cohort was
  one <- function(sex, ...) mannitol(93, 168, 56, sex, creatinine = 0.8, ...)$PK$default$cl1
  cohort <- function(...) exp((3 * log(one("male", ...)) + 9 * log(one("female", ...))) / 12)
  expect_equal(cohort(), 0.0683, tolerance = 1e-9)
  # and the reference man, whose creatinine clearance is 113.43, receives
  # 0.0683 x 113.43 / 90.03 = 0.0860 L/min, where he had 0.07
  expect_equal(mannitol(70, 170, 35, "male")$PK$default$cl1, 0.0860469, tolerance = 1e-6)
  # Until 2026-12-26 the 0.07 was his, and Kaneda's own patients received 81%
  # of what was measured in them
  expect_equal(0.07 * kanedaCrcl() / referenceCrcl / 0.0683, 0.8135, tolerance = 1e-3)
  # With the switch off nothing changed: the printed 0.07 at the reference
  # man's creatinine clearance, on total weight ...
  expect_equal(mannitol(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default$cl1, 0.07)
  expect_equal(cohort(adjustToFFM = FALSE), 0.07 * kanedaCrcl(fatFree = FALSE) / referenceCrcl,
               tolerance = 1e-9)
  # ... on which Kaneda's patients' Cockcroft-Gault is the 120 mL/min the
  # paper's own Table I prints (120 +/- 48), so they are within 9% of 0.0683
  expect_equal(kanedaCrcl(fatFree = FALSE), 120, tolerance = 0.005)
  expect_equal(cohort(adjustToFFM = FALSE) / 0.0683, 1.085, tolerance = 1e-3)
  # The renal factor still does everything else it did: twice the creatinine
  # is half the clearance, in either position of the switch
  for (ffm in c(TRUE, FALSE))
    expect_equal(mannitol(80, 175, 60, "female", adjustToFFM = ffm, creatinine = 1.6)$PK$default$cl1,
                 mannitol(80, 175, 60, "female", adjustToFFM = ffm, creatinine = 0.8)$PK$default$cl1 / 2)
})

test_that("scales to fat-free mass for a 120 kg man", {
  # 120 kg, 170 cm, 50 y male: volumes x 1.3049067, distribution clearances
  # x 1.2209126 (the factors pinned in test-drugs-alfentanil.R, worked out by
  # hand).  CL1 is renal: Cockcroft-Gault at the pharmacokinetic weight
  # 70 x 1.3049067 = 91.343 kg, (140 - 50) x 91.343 / (72 x 0.9) = 126.87
  # mL/min, over the 90.032 of Kaneda's own 1.0 g/kg patients, so
  # CL1 = 0.0683 x 1.409113 (until 2026-12-26: over the reference man's
  # 113.43, CL1 = 0.07 x 1.118491 = 0.078294402).
  # V2 is first re-anchored from Kaneda's 87 kg typical patient to the
  # reference man: 8.86 x 54.475206 / 52.692510 (R/drugs_mannitol.R).
  # The size-free V1, V3, CL2, CL3 are over Kaneda's cohort's factors.
  k <- kanedaCohort()
  actual <- mannitol(120, 170, 50, "male")
  expected <- list(
    v1 = 3.6537388 / k$volume,
    v2 = 8.86 * 54.475206 / 52.692510 * 1.3049067,
    v3 = 15.658880 / k$volume,
    cl1 = 0.09624277,
    cl2 = 2.5272891 / k$clearance,
    cl3 = 0.19534602 / k$clearance
  )
  expect_equal_rounded(actual$PK$default[names(expected)], expected)
})

test_that("the reference man receives the cohort-anchored parameters, V2 at 87 kg", {
  # Kaneda's means: his fat-free mass is the reference.  CL1 is Kaneda's at
  # the creatinine clearance of Kaneda's own patients, so his, at 113.43
  # mL/min, is 0.0860 (the test above).  V2 is re-anchored from Kaneda's 87 kg
  # typical patient (167.5 cm, 56 y, 6 men to 16 women) by fat-free mass,
  # worked by hand from the Al-Sallami formula: men 60.284918, women
  # 49.845357, weighted 52.692510 kg, against the reference man's 54.475206.
  # Since 2026-11-18 V1, V3, CL2 and CL3 are anchored at Kaneda's cohort too.
  published <- list(v1 = 2.80, v2 = 8.86, v3 = 12.0, cl1 = 0.07, cl2 = 2.07, cl3 = 0.16)
  actual <- mannitol(70, 170, 35, "male")
  expect_equal_rounded(actual$PK$default, mannitolReferenceSet())
  expect_equal(actual$PK$default$v2, 9.16, tolerance = 0.001)
  # With the switch off, every value is Kaneda's as published, V2 included.
  expect_equal_rounded(
    mannitol(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default, published)
})

test_that("carries the baseline osmolality it is given", {
  expect_identical(mannitol(70, 170, 35, "male", osmolality = 305)$osmotic$baseline, 305)
})

test_that("the CSV row matches the model's units and band", {
  defaults <- getDrugDefaults("mannitol")
  expect_identical(defaults$Concentration.Units, "mOsm")
  # Infusion only: mannitol is run in over 15 to 60 minutes, never pushed, so
  # the library offers no instantaneous bolus unit.  Beside the rates it
  # offers a dose over 30 minutes, in grams, alone or repeated every 8, 6 or 4
  # hours (since 2026-12-26; test-finite-infusion.R), and since 2026-12-30 the
  # same over 15 minutes and, as one dose, over 5 minutes, the fastest it is
  # offered (a "bolus", for teaching what a fast infusion does).
  expect_true(is.na(defaults$Bolus.Units) || !nzchar(defaults$Bolus.Units))
  expect_identical(defaults$Infusion.Units, "g/hr")
  expect_identical(defaults$Default.Units, "g/hr")
  expect_identical(defaults$Units[[1]],
                   c("g/hr", "g/kg/hr",
                     "g over 30 min", paste("g over 30 min", c("tid", "qid", "q4h")),
                     "g/kg over 30 min", paste("g/kg over 30 min", c("tid", "qid", "q4h")),
                     "g over 15 min", paste("g over 15 min", c("tid", "qid", "q4h")),
                     "g/kg over 15 min", paste("g/kg over 15 min", c("tid", "qid", "q4h")),
                     "g over 5 min", "g/kg over 5 min"))
  expect_true(all(defaults$Units[[1]] %in% c(allUnits, scheduledUnits)))
  expect_identical(defaults$MEAC, 0)
  expect_identical(c(defaults$Lower, defaults$Typical, defaults$Upper), c(300, 310, 320))
})

events <- data.frame(Time = double(), Event = character())

simulateMannitol <- function(dose, osmolality = OSMOLALITY_DEFAULT, maximum = 480) {
  # The reference man, so the published parameters apply unscaled, except
  # V2, re-anchored to him from Kaneda's 87 kg typical patient (9.159752 L).
  simulateDrugsWithCovariates(dose, events, 70, 170, 35, "male", maximum, FALSE,
                              osmolality = osmolality)$mannitol$wide
}

at <- function(wide, time) wide$Plasma[wide$Time == time]

test_that("predicts serum osmolality after 1 g/kg over 30 minutes", {
  # 70 g over 30 minutes is 384.26 mOsm.  Plasma mannitol at 30 and 480
  # minutes, 26.190811 and 3.7472890 mOsm/L, from an independent matrix
  # exponential solution of the three-compartment model (not this code), with
  # V2 9.159752 L.  (With the published 8.86 L it gave 26.622358 and
  # 3.7288398.)
  dose <- data.frame(Drug = "mannitol", Time = c(0, 30), Dose = c(140, 0), Units = "g/hr")
  wide <- simulateMannitol(dose)

  # The default baseline, 280 mOsm/kg
  expect_equal(at(wide, 0), 280)
  # Since 2026-11-18 the parameters are anchored at Kaneda's cohort, so the
  # independent solution is recomputed here with them (mammillaryReference(),
  # helpers.R; the 26.19 and 3.747 above were at the unanchored V1 and V3).
  ref <- mammillaryReference(mannitolReferenceSet(), c(30, 480), rate = 384.26 / 30, tStop = 30)
  expect_equal(at(wide, 30),  280 + 0.55483249 * ref[1], tolerance = 1e-5)
  expect_equal(at(wide, 480), 280 + 0.55483249 * ref[2], tolerance = 1e-5)
  # No effect site: the drug is plotted as plasma only.
  expect_true(all(is.na(wide$"Effect Site")))
})

test_that("the baseline osmolality shifts the curve and nothing else", {
  dose <- data.frame(Drug = "mannitol", Time = c(0, 30), Dose = c(100, 0), Units = "g/hr")
  normal <- simulateMannitol(dose, osmolality = 290)
  high   <- simulateMannitol(dose, osmolality = 310)
  expect_equal(high$Plasma - normal$Plasma, rep(20, nrow(normal)))
})

test_that("per-hour and per-kilogram-per-hour units agree", {
  perHour <- simulateMannitol(data.frame(Drug = "mannitol", Time = c(0, 30), Dose = c(140, 0), Units = "g/hr"))
  perKgHr <- simulateMannitol(data.frame(Drug = "mannitol", Time = c(0, 30), Dose = c(2, 0),   Units = "g/kg/hr"))
  expect_equal(perKgHr$Plasma, perHour$Plasma)

  # 70 g over 30 minutes is 384.26 mOsm.  The osmolality peaks when the
  # infusion stops, 0.55483249 times the 26.190811 mOsm/L above (not at the
  # 137 mOsm/L a bolus of the same amount would give in the 2.8 L central
  # volume: mannitol is never pushed, and the library offers no bolus unit).
  expect_equal(which.max(perHour$Plasma), which(perHour$Time == 30))
  expect_equal(max(perHour$Plasma), 280 + 0.55483249 * mammillaryReference(
    mannitolReferenceSet(), 30, rate = 384.26 / 30, tStop = 30), tolerance = 1e-5)
})

test_that("an invalid baseline osmolality is rejected", {
  expect_error(getDrugPK("mannitol", 70, 170, 35, "male", osmolality = 50), "Invalid osmolality")
  expect_error(getDrugPK("mannitol", 70, 170, 35, "male", osmolality = NA_real_), "Invalid osmolality")
  expect_error(getDrugPK("mannitol", 70, 170, 35, "male", osmolality = "290"), "Invalid osmolality")
})

test_that("other drugs ignore the baseline osmolality", {
  a <- getDrugPK("propofol", 70, 170, 35, "male", osmolality = 280)
  b <- getDrugPK("propofol", 70, 170, 35, "male", osmolality = 320)
  expect_identical(a, b)
  expect_null(a$osmotic)
})

test_that("plots on a serum osmolality axis that does not start at zero", {
  local_mocked_bindings(outputComments = function(...) {})
  defaults <- getDrugDefaultsGlobal(FALSE)
  dose <- data.frame(Drug = "mannitol", Time = c(0, 30), Dose = c(140, 0), Units = "g/hr")
  # The app's own path, with the patient's baseline osmolality.
  drugs <- processdoseTable(
    dose, events,
    recalculatePK(NULL, defaults, dose, 35, 70, 170, "male", osmolality = 300),
    240, FALSE
  )
  out <- simulationPlot(
    drugs = drugs, events = events,
    drugDefaults = defaults, eventDefaults = getEventDefaults(),
    xBreaks = seq(0, 240, 60), xLabels = seq(0, 240, 60),
    plotEvents = FALSE, plotRecovery = FALSE, typical = "Range"
  )
  expect_equal(min(out$plotResults$Y), 300)
  expect_match(as.character(unique(out$plotResults$Wrap)), "mOsm/kg", fixed = TRUE)

  yRange <- ggplot2::ggplot_build(out$plotObject)$layout$panel_params[[1]]$y.range
  # The floor is 10 * floor((300 - 5) / 10) = 290, not zero.
  expect_gt(yRange[1], 280)
  expect_lt(yRange[1], 300)
})

test_that("every other panel still starts at zero", {
  local_mocked_bindings(outputComments = function(...) {})
  defaults <- getDrugDefaultsGlobal(FALSE)
  dose <- data.frame(Drug = "propofol", Time = 0, Dose = 100, Units = "mg")
  drugs <- processdoseTable(
    dose, events, recalculatePK(NULL, defaults, dose, 35, 70, 170, "male"), 60, FALSE
  )
  out <- simulationPlot(
    drugs = drugs, events = events,
    drugDefaults = defaults, eventDefaults = getEventDefaults(),
    plotEvents = FALSE, plotRecovery = FALSE
  )
  yRange <- ggplot2::ggplot_build(out$plotObject)$layout$panel_params[[1]]$y.range
  expect_lte(yRange[1], 0)
})

test_that("peak normalisation scales the rise above the baseline, not the osmolality", {
  dose <- data.frame(Drug = "mannitol", Time = c(0, 30), Dose = c(140, 0), Units = "g/hr")
  out <- simulateDrugsWithCovariates(dose, events, 70, 170, 35, "male", 240, FALSE)
  norm <- out$mannitol$results
  norm <- norm[norm$Site == "CpNormCp", ]
  # Zero before the dose, 100 at the peak, whatever the baseline
  expect_equal(norm$Y[norm$Time == 0], 0)
  expect_equal(max(norm$Y), 100)
  # The unnormalised series is still the absolute osmolality
  expect_equal(out$mannitol$max$Cp, max(out$mannitol$wide$Plasma))
  expect_gt(out$mannitol$max$Cp, 280)
})


test_that("clearance follows the entered serum creatinine", {
  # A 70 kg, 170 cm, 50 y man.  Cockcroft-Gault is inversely proportional to
  # creatinine, so CL1 is too, and nothing else changes.
  normal <- mannitol(70, 170, 50, "male")
  high   <- mannitol(70, 170, 50, "male", creatinine = 2.0)
  # Blank means the assumed value, 0.9 mg/dL for a man.
  expect_equal(mannitol(70, 170, 50, "male", creatinine = SCR_ASSUMED_MALE)$PK, normal$PK)
  expect_equal(mannitol(70, 170, 50, "male", creatinine = NA)$PK, normal$PK)
  # (140 - 50) x 70 / (72 x 2) = 43.75 mL/min over the 90.032 of Kaneda's own
  # patients: CL1 = 0.0683 x 0.485938 (0.07 x 43.75 / 113.43 = 0.027 until
  # 2026-12-26)
  expect_equal_rounded(high$PK$default$cl1, 0.03318956)
  expect_equal(high$PK$default[c("v1", "v2", "v3", "cl2", "cl3")],
               normal$PK$default[c("v1", "v2", "v3", "cl2", "cl3")])
})

test_that("the Renal function slider moves all of the clearance, as the creatinine does", {
  # Steven L. Shafer, 2026-12-26 ("Build both"): mannitol's renal share is 1.
  # It was 0.8, the label's urinary recovery in three hours, which is not a
  # route: a tenth of normal renal function then left 28% of the clearance.
  expect_equal(physiologyTable()$fraction_renal[physiologyTable()$drug == "mannitol"], 1)
  cl <- function(...) getDrugPK("mannitol", 70, 170, 35, "male", ...)$PK$default$cl1
  for (renal in c(0.1, 0.5, 2))
    expect_equal(cl(physiology = c(renal = renal)) / cl(), renal, tolerance = 1e-9)
  # so the slider and the Serum creatinine field agree about one physiology:
  # a tenth of normal renal function is ten times the creatinine
  expect_equal(cl(physiology = c(renal = 0.1)), cl(creatinine = 10 * SCR_ASSUMED_MALE),
               tolerance = 1e-9)
  # and nothing but the clearance moves
  set <- function(...) getDrugPK("mannitol", 70, 170, 35, "male", ...)$PK$default
  rest <- c("v1", "v2", "v3", "cl2", "cl3")
  expect_equal(set(physiology = c(renal = 0.1))[rest], set()[rest])
  # At a tenth of normal renal function the terminal half-life is 33 hours;
  # the label reports about 36 in renal failure.  With the 0.8 it was 12
  # hours, and 17 with no renal function at all, so no setting reached 36
  # (data-raw/mannitolClearance.R).
  halfLife <- function(p) {
    K <- matrix(c(-(p$cl1 + p$cl2 + p$cl3) / p$v1, p$cl2 / p$v2, p$cl3 / p$v3,
                  p$cl2 / p$v1, -p$cl2 / p$v2, 0,
                  p$cl3 / p$v1, 0, -p$cl3 / p$v3), 3, byrow = TRUE)
    log(2) / min(abs(Re(eigen(K)$values))) / 60
  }
  expect_equal(halfLife(set(physiology = c(renal = 0.1))), 33, tolerance = 0.02)
  expect_equal(halfLife(set()), 3.8, tolerance = 0.02)
})

test_that("a high creatinine prolongs the osmolality rise", {
  dose <- data.frame(Drug = "mannitol", Time = c(0, 30), Dose = c(140, 0), Units = "g/hr")
  run <- function(creatinine) {
    w <- simulateDrugsWithCovariates(dose, events, 70, 170, 35, "male", 480, FALSE,
                                     creatinine = creatinine)$mannitol$wide
    w$Plasma[w$Time == 480]
  }
  # The reference man with a creatinine of 3.6 mg/dL, four times the assumed
  # 0.9, has a quarter of the reference creatinine clearance, so CL1 is a
  # quarter of his 0.0860 L/min (0.0175 while his was 0.07).  Eight hours after 1 g/kg over 30 minutes his plasma mannitol is
  # 10.874983 mOsm/L, from an independent matrix-exponential solution (not
  # this code, V2 9.159752 L), against 3.7472890 with normal kidneys.
  # Since 2026-11-18, with the cohort-anchored parameters (the 10.874983
  # above was at the unanchored V1 and V3), recomputed independently here.
  set <- modifyList(mannitolReferenceSet(), list(cl1 = mannitolReferenceSet()$cl1 / 4))
  expect_equal(run(4 * SCR_ASSUMED_MALE),
               280 + 0.55483249 * mammillaryReference(set, 480, rate = 384.26 / 30, tStop = 30),
               tolerance = 1e-5)
  expect_gt(run(4 * SCR_ASSUMED_MALE), run(NULL))
})

test_that("an invalid creatinine is rejected and a blank one is not", {
  expect_error(getDrugPK("mannitol", 70, 170, 35, "male", creatinine = 0), "Invalid creatinine")
  expect_error(getDrugPK("mannitol", 70, 170, 35, "male", creatinine = 50), "Invalid creatinine")
  expect_error(getDrugPK("mannitol", 70, 170, 35, "male", creatinine = "1"), "Invalid creatinine")
  expect_identical(getDrugPK("mannitol", 70, 170, 35, "male", creatinine = NA),
                   getDrugPK("mannitol", 70, 170, 35, "male"))
  expect_error(getDrugPK("mannitol", 70, 170, 35, "male", creatinine = NaN), "Invalid creatinine")
})

test_that("pregnancy: creatinine clearance x 1.5 when the creatinine is blank", {
  # A woman of 30 years, 70 kg, 165 cm, creatinine blank: the Cockcroft-Gault
  # creatinine clearance in CL1's renal factor x PREGNANCY_GFR_FACTOR, so CL1 x
  # 1.5 (R/drugs_mannitol.R, PREGNANCY); volumes and Q unchanged.
  on  <- getDrugPK("mannitol", 70, 165, 30, SEX_FEMALE, pregnant = TRUE)
  off <- getDrugPK("mannitol", 70, 165, 30, SEX_FEMALE, pregnant = FALSE)
  expect_identical(off, getDrugPK("mannitol", 70, 165, 30, SEX_FEMALE))
  a <- on$PK[[1]]; b <- off$PK[[1]]
  expect_equal(a$cl1 / b$cl1, PREGNANCY_GFR_FACTOR, tolerance = 1e-6)
  same <- c("v1", "v2", "v3", "cl2", "cl3")
  expect_true(all(same %in% names(a)))
  expect_identical(a[same], b[same])
  # A measured creatinine already carries the rise: no pregnancy change
  cr <- function(p) getDrugPK("mannitol", 70, 165, 30, SEX_FEMALE, pregnant = p,
                              creatinine = 0.6)
  expect_identical(cr(TRUE)$PK, cr(FALSE)$PK)
  expect_no_match(cr(TRUE)$reference, "Deferm", fixed = TRUE)
  expect_match(on$reference, "Deferm", fixed = TRUE)
  expect_no_match(off$reference, "Deferm", fixed = TRUE)
  # The values the model gives with the flag on
  actual <- mannitol(70, 165, 30, "female", pregnant = TRUE)$PK$default
  # V1, V3, CL2, CL3 over Kaneda's cohort's factors (since 2026-11-18)
  k <- kanedaCohort()
  expect_equal_rounded(2.257066149 / k$volume, actual$v1)
  # V2 re-anchored from Kaneda's 87 kg patient: x 54.475206 / 52.692510
  expect_equal_rounded(7.142002171 * 54.475206 / 52.692510, actual$v2)
  expect_equal_rounded(9.673140638 / k$volume, actual$v3)
  # 0.0847911234 x 0.0683 / 0.07 x 113.4259 / 90.0321 since 2026-12-26
  expect_equal_rounded(0.1042288, actual$cl1)
  expect_equal_rounded(1.761002763 / k$clearance, actual$cl2)
  expect_equal_rounded(0.1361161556 / k$clearance, actual$cl3)
})
