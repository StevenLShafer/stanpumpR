# Ampicillin (Reeder 2023), and Unasyn, the product it is given as.
#
# Every pinned number was computed from the model in this file and checked
# against the paper or the UNASYN label, both read in full on 2026-12-31.  The
# label's own figures (the 15-minute peak, the half-life, the renal half-lives)
# were NOT fitted: they are a second population's measurements, and the
# agreement with them is the point of pinning them.

test_that("the published parameters are returned at the source's own reference", {
  # Table 2: CL 10.1 L/h at a creatinine clearance of 93.4 mL/min.
  expect_equal(ampicillinClearance(AMPICILLIN_CRCL_REF), 10.1)
  # Table 2's covariate definitions, read as printed:
  #   CL * ([CLcr/93.4]^0.75) and CL * (1 + [theta*HF]), theta -0.525
  expect_equal(AMPICILLIN_CRCL_EXP, 0.75)
  expect_equal(AMPICILLIN_BSA_EXP, 1.69)
  expect_equal(AMPICILLIN_BSA_REF, 1.96)
  expect_equal(AMPICILLIN_HF_THETA, -0.525)
  # Vc + Vp is the text's own check: "The total volume of distribution
  # (Vc + Vp) are estimated to be 19.1 L for ampicillin"
  expect_equal(round(AMPICILLIN_VC + AMPICILLIN_VP, 2), 19.12)
})

test_that("heart failure multiplies clearance by 1 + theta, and nothing else", {
  cl <- ampicillinClearance(AMPICILLIN_CRCL_REF)
  hf <- ampicillinClearance(AMPICILLIN_CRCL_REF, TRUE)
  expect_equal(hf / cl, 1 + AMPICILLIN_HF_THETA)
  expect_equal(round(hf / cl, 4), 0.4750)
  # The flag off is the published model exactly
  expect_equal(ampicillinClearance(AMPICILLIN_CRCL_REF, FALSE), 10.1)
  # and only the clearance moves: the volumes are untouched
  a <- ampicillin(79.7, 175.2, 64, "male", creatinine = 0.8)$PK$default
  b <- ampicillin(79.7, 175.2, 64, "male", creatinine = 0.8,
                  heartFailure = TRUE)$PK$default
  expect_equal(a$v1, b$v1)
  expect_equal(a$v2, b$v2)
  expect_equal(a$cl2, b$cl2)
  expect_equal(b$cl1 / a$cl1, 1 + AMPICILLIN_HF_THETA)
  # and it is named in the reference string only when it applies
  expect_false(grepl("heart failure", ampicillin(70, 170, 35, "male")$reference))
  expect_true(grepl("heart failure",
                    ampicillin(70, 170, 35, "male", heartFailure = TRUE)$reference))
})

test_that("the clearance floor is the UNASYN label's 9-hour half-life", {
  # Label Table 3, the 5-14 mL/min row: a half-life of 9 h on the model's own
  # total volume of distribution.
  expect_equal(AMPICILLIN_CL_MIN, (AMPICILLIN_VC + AMPICILLIN_VP) * log(2) / 9)
  expect_equal(round(AMPICILLIN_CL_MIN, 4), 1.4726)
  # It bites only at the bottom of the range the label documents, about 7
  # mL/min, and changes nothing above it
  expect_equal(round(ampicillinClearance(10), 3), 1.890)
  expect_gt(ampicillinClearance(10), AMPICILLIN_CL_MIN)
  expect_equal(ampicillinClearance(5), AMPICILLIN_CL_MIN)
  expect_equal(ampicillinClearance(0), AMPICILLIN_CL_MIN)
  # and never a clearance of zero, whatever the creatinine (the finite guard)
  expect_gt(ampicillin(70, 170, 35, "male", creatinine = 20)$PK$default$cl1, 0)
})

test_that("the body surface area is Mosteller, within 0.5% of the printed median", {
  # The source prints no BSA formula; Mosteller is the assumption, and the
  # cohort's median weight and height are the check (printed median 1.96 m2).
  expect_equal(round(bsaMosteller(79.7, 175.2), 4), 1.9695)
  expect_lt(abs(bsaMosteller(79.7, 175.2) - 1.96) / 1.96, 0.005)
  # DuBois at the same pair is within 0.3%, so the choice moves Vc by under 2%
  expect_lt(abs(bsaDuBois(79.7, 175.2) - 1.96) / 1.96, 0.005)
  expect_lt((bsaMosteller(79.7, 175.2) / bsaDuBois(79.7, 175.2))^AMPICILLIN_BSA_EXP,
            1.02)
})

test_that("the whole returned set is pinned at the reference patient, switch off", {
  # docs/adding-a-drug.md: pin the returned values at a reference patient with
  # the switch OFF, so the published parameters are what is pinned.  Without
  # v1 pinned anywhere the BSA exponent could be dropped, or the wrong weight
  # used, and no test would fail (CodeRabbit's review of PR 1504).
  p <- ampicillin(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  # Vc 12.7 L x (BSA/1.96)^1.69, Mosteller BSA 1.818119 m2 at 70 kg and 170 cm
  expect_equal(round(p$v1, 5), 11.18543)
  expect_equal(p$v2, AMPICILLIN_VP)                 # no size term, unscaled
  expect_equal(p$v3, 1)                             # two compartments
  # CL 10.1 L/h x (CLcr/93.4)^0.75 at the assumed normal creatinine, per minute
  expect_equal(round(p$cl1, 7), 0.1947351)
  expect_equal(p$cl2, AMPICILLIN_Q / 60)            # no size term, unscaled
  expect_equal(p$cl3, 0)
  # the parts those two rest on, so a failure says which moved
  expect_equal(round(bsaMosteller(70, 170), 6), 1.818119)
  expect_equal(round(creatinineClearanceCG(70, 35, "male", 0.9), 4), 113.4259)
  # and v1 really does carry the exponent: a patient of another size moves it
  # by (BSA ratio)^1.69 and by nothing else
  q <- ampicillin(90, 180, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(q$v1 / p$v1,
               (bsaMosteller(90, 180) / bsaMosteller(70, 170))^AMPICILLIN_BSA_EXP)
})

test_that("Vp and Q are anchored at Reeder's cohort, and exact with the switch off", {
  # The anchor is the cohort's weighted geometric mean over 29 men and 11
  # women, so neither sex alone sits at the published value but their 29:11
  # geometric mean does, exactly.
  m <- ampicillin(79.7, 175.2, 64, "male",   creatinine = 0.8)$PK$default
  f <- ampicillin(79.7, 175.2, 64, "female", creatinine = 0.8)$PK$default
  gm <- function(a, b) exp((29 * log(a) + 11 * log(b)) / 40)
  expect_equal(gm(m$v2, f$v2), AMPICILLIN_VP, tolerance = 1e-6)
  expect_equal(gm(m$cl2, f$cl2) * 60, AMPICILLIN_Q, tolerance = 1e-6)
  # With the switch off they are as published, unscaled
  off <- ampicillin(79.7, 175.2, 64, "male", adjustToFFM = FALSE,
                    creatinine = 0.8)$PK$default
  expect_equal(off$v2, AMPICILLIN_VP)
  expect_equal(off$cl2 * 60, AMPICILLIN_Q)
})

test_that("the clearance is a function of the patient's own CLcr, not of the median", {
  # The published 10.1 L/h belongs to a CLcr of 93.4 mL/min, the cohort's
  # MEDIAN; the medians of weight, age and creatinine do not compose into it,
  # so the clearance at the median patient is NOT 10.1.  A property of
  # medians, not an error (the header's BODY SIZE).
  x <- ampicillin(79.7, 175.2, 64, "male", creatinine = 0.8)$PK$default
  expect_equal(round(x$cl1 * 60, 2), 10.78)
  expect_equal(round(creatinineClearanceCG(79.7, 64, "male", 0.8)), 105)
})

test_that("the model agrees with the label's 15-minute peak and half-life", {
  events <- data.frame(Time = numeric(0), Event = character(0),
                       Fill = character(0))
  # The label: "Peak ampicillin serum levels ranging from 109 to 150 mcg/mL
  # are attained after administration of 2000 mg of ampicillin plus 1000 mg
  # sulbactam", immediately after a 15-minute intravenous infusion.  Reeder's
  # median patient, 3 g of Unasyn over 15 minutes.
  dt <- data.frame(Drug = "Unasyn", Time = 0, Dose = 3,
                   Units = "g over 15 min", stringsAsFactors = FALSE)
  sim <- withOutputTimes(15, simulateDrugsWithCovariates(
    dt, events, 79.7, 175.2, 64, "male", 480, TRUE, creatinine = 0.8))
  w <- sim$ampicillin$wide
  peak <- max(w$Plasma)
  expect_equal(round(peak, 1), 134.0)
  expect_gte(peak, 109)
  expect_lte(peak, 150)
  # and the peak is AT the end of the infusion, as the label describes
  expect_equal(w$Plasma[match(15, w$Time)], peak)

  # Entered as a bolus the same dose peaks above the label's range, which is
  # why Unasyn is offered the 15-minute infusion the label and the source use
  bolus <- simulateDrugsWithCovariates(
    data.frame(Drug = "Unasyn", Time = 0, Dose = 3, Units = "g",
               stringsAsFactors = FALSE),
    events, 79.7, 175.2, 64, "male", 480, TRUE, creatinine = 0.8)
  expect_gt(max(bolus$ampicillin$wide$Plasma), 150)

  # The label's healthy volunteers: "The mean serum half-life of both drugs is
  # approximately 1 hour".  The reference man, a little longer, as parameters
  # fitted in patients with a median age of 64 would give.
  p <- getDrugPK("ampicillin", 70, 170, 35, "male")$PK$default
  expect_equal(round(log(2) / p$lambda_2 / 60, 2), 1.29)
})

test_that("the renal extrapolation is of the label's order below the studied range", {
  # Label Table 3: a half-life of 9 h at a CLcr of 5-14 mL/min and 5 h at
  # 15-29.  The model, below the 37 mL/min the source studied, is a little
  # fast at both; a check, never a fit.
  terminal <- function(crcl) {
    cl <- ampicillinClearance(crcl)
    k10 <- cl / AMPICILLIN_VC
    k12 <- AMPICILLIN_Q / AMPICILLIN_VC
    k21 <- AMPICILLIN_Q / AMPICILLIN_VP
    b <- k10 + k12 + k21
    log(2) / ((b - sqrt(b^2 - 4 * k10 * k21)) / 2)
  }
  expect_equal(round(terminal(10), 1), 7.2)   # label 9 h
  expect_equal(round(terminal(20), 1), 4.4)   # label 5 h
  expect_lt(terminal(10), 9)
  expect_lt(terminal(20), 5)
})

test_that("the source's own redosing conclusion is reproduced", {
  # "Pursuing a conservative PK/PD target of 100% fT > MIC, redosing
  # ampicillin-sulbactam every <=4 h can reach the breakpoint of 2 mg/L for
  # ampicillin in all populations", and 8-hourly dosing does not.  In the
  # median patient the free trough before the fourth dose, at the MIC table's
  # free fraction of 0.82.
  events <- data.frame(Time = numeric(0), Event = character(0),
                       Fill = character(0))
  fu <- antibioticMic("ampicillin")$FreeFraction
  trough <- function(interval) {
    times <- seq(0, by = interval, length.out = 4)
    dt <- data.frame(Drug = "Unasyn", Time = times, Dose = 3,
                     Units = "g over 15 min", stringsAsFactors = FALSE)
    at <- max(times) - 0.1
    w <- withOutputTimes(at, simulateDrugsWithCovariates(
      dt, events, 79.7, 175.2, 64, "male", max(times), TRUE,
      creatinine = 0.8))$ampicillin$wide
    w$Plasma[match(at, w$Time)] * fu
  }
  expect_equal(round(trough(120), 1), 37.1)
  expect_equal(round(trough(240), 1), 10.9)
  expect_equal(round(trough(360), 2), 3.87)
  expect_equal(round(trough(480), 2), 1.47)
  # above the 2 mg/L target through 6-hourly dosing, below it at 8-hourly
  expect_gt(trough(240), 2)
  expect_gt(trough(360), 2)
  expect_lt(trough(480), 2)
})

test_that("the MIC line is the source's own 2 mg/L of free drug", {
  m <- antibioticMic("ampicillin")
  expect_equal(m$MIC, 2)
  expect_equal(m$FreeFraction, 0.82)
  expect_equal(m$Plotted, "total")
  expect_false(m$Saturable)
  # 2 mg/L free on a curve of total ampicillin, which is the library row's endCe
  expect_equal(round(antibioticPlottedConcentration("ampicillin", 2), 1), 2.4)
  expect_equal(getDrugPK("ampicillin", 70, 170, 35, "male")$endCe, 2.4)
  # and there is no band: no MBC source has been read
  expect_true("ampicillin" %in% antibioticNoBands()$Drug)
  expect_false("ampicillin" %in% antibioticMbcBandDrugs())
  entry <- ampicillin(70, 170, 35, "male")
  expect_equal(entry$typical, 0)
  expect_equal(entry$lowerTypical, 0)
  expect_equal(entry$upperTypical, 0)
})

test_that("Unasyn is dosed as the label doses it and draws ampicillin alone", {
  # "UNASYN 1.5 g (ampicillin 1 g and sulbactam 0.5 g) to 3 g (ampicillin 2 g
  # and sulbactam 1 g)": two thirds of the pair's weight is ampicillin, and
  # sulbactam is not drawn.
  expect_equal(unname(COMBINATION_PRODUCTS$Unasyn$shares[["ampicillin"]]), 2 / 3)
  expect_equal(names(COMBINATION_PRODUCTS$Unasyn$shares), "ampicillin")
  out <- expandCombinationProducts(
    data.frame(Drug = "Unasyn", Time = 0, Dose = 3, Units = "g",
               stringsAsFactors = FALSE))
  expect_equal(out$Drug, "ampicillin")
  expect_equal(out$Dose, 2)
  expect_equal(out$Units, "g")
  # the 15-minute infusion passes through with the dose scaled by the share
  fifteen <- expandCombinationProducts(
    data.frame(Drug = "Unasyn", Time = 0, Dose = 3, Units = "g over 15 min",
               stringsAsFactors = FALSE))
  expect_equal(fifteen$Dose, 2)
  expect_equal(fifteen$Units, "g over 15 min")
  # ampicillin is a component: drawn, not dosable on its own
  lib <- getDrugDefaultsGlobal()
  amp <- lib[lib$Drug == "ampicillin", ]
  expect_equal(nrow(amp), 1)
  # getDrugDefaultsGlobal() splits Units into a list and reads an empty cell
  # as NA, so a component row carries NA for both
  expect_true(is.na(amp$Units[[1]]))
  expect_true(is.na(amp$Category))
  expect_false("ampicillin" %in% visibleDrugNames(lib))
  uny <- lib[lib$Drug == "Unasyn", ]
  expect_equal(uny$Category, "Antibiotics")
  expect_true("Unasyn" %in% visibleDrugNames(lib))
  # every unit Unasyn is offered is one the expansion accepts, and the other
  # way round, so nothing can be chosen in the grid that the engine refuses
  offered <- uny$Units[[1]]
  expect_setequal(offered, COMBINATION_PRODUCTS$Unasyn$doseUnits)
  for (u in offered)
    expect_true(isTRUE(combinationUnitOk("Unasyn", u)), info = u)
})

test_that("the published between-patient variability is read, and lets the share be computed", {
  # Table 2: IIV_CL 32.7% and IIV_Vc 25.8%, printed as per cents with no CV
  # convention stated, so recorded cv_percent (the amikacin precedent).  Vp and
  # Q had no estimable IIV, so only cl1 and v1 come back.
  omega <- pkVariabilityOmega("ampicillin")
  expect_named(omega, c("cl1", "v1"))
  expect_equal(unname(omega[["cl1"]]), bayesianSD(32.7))
  expect_equal(unname(omega[["v1"]]), bayesianSD(25.8))
  # no off-diagonal is printed, so the draw is independent: the Omega matrix
  # is diagonal
  m <- pkVariabilityOmegaMatrix("ampicillin")
  expect_equal(m[1, 2], 0)
  expect_equal(m[2, 1], 0)
  # and the probability of target attainment can therefore be computed, which
  # is what the drug was added for
  expect_null(targetAttainmentProblem("ampicillin"))
  expect_true("ampicillin" %in% targetAttainmentCandidates("ampicillin"))
})

test_that("the pregnancy rise reaches the creatinine clearance only when it is blank", {
  blank  <- ampicillin(70, 170, 30, "female")$PK$default$cl1
  preg   <- ampicillin(70, 170, 30, "female", pregnant = TRUE)$PK$default$cl1
  expect_equal(preg / blank, PREGNANCY_GFR_FACTOR^AMPICILLIN_CRCL_EXP)
  # a measured creatinine already carries the rise, so the flag changes nothing
  measured <- ampicillin(70, 170, 30, "female", creatinine = 0.5)$PK$default$cl1
  withFlag <- ampicillin(70, 170, 30, "female", creatinine = 0.5,
                         pregnant = TRUE)$PK$default$cl1
  expect_equal(measured, withFlag)
})

test_that("the Heart failure field is shown for a dose table that holds Unasyn", {
  # The dose table names the PRODUCT, and the component's model is what reads
  # the field, so the app expands the names first (app_server()).
  expect_equal(patientFieldReaders("heartFailure"), "ampicillin")
  shown <- relevantFields(combinationExpandDrugNames("Unasyn"))
  expect_true(shown[["heartFailure"]])
  expect_true(shown[["creatinine"]])
})

test_that("the reference gives the age's own assumed creatinine, not its adult equivalent", {
  # `scr` is what Cockcroft-Gault was fed, which below 18 is the assumption put
  # on the ADULT scale, so printing it as "the assumed normal serum creatinine"
  # stated a number that is not the assumption at all (CodeRabbit's review of
  # PR 1504).  The two coincide from 18 years.
  adult <- ampicillin(70, 170, 35, "male")$reference
  expect_match(adult, "assumed normal serum creatinine 0.9 mg/dL", fixed = TRUE)
  expect_false(grepl("adult scale", adult, fixed = TRUE))

  # a 5-year-old's assumption is 0.353 mg/dL and reaches the equation as 0.9:
  # the note gives both, so the printed clearance can be reproduced
  child <- ampicillin(20, 110, 5, "male")$reference
  own <- patientCreatinine(NULL, 5, "male")
  expect_lt(own, adultEquivalentCreatinine(NULL, 5, "male"))
  expect_match(child, paste0("assumed normal serum creatinine ",
                             format(signif(own, 3)), " mg/dL"), fixed = TRUE)
  expect_match(child, "takes as 0.9 mg/dL on the adult scale", fixed = TRUE)
  # and it is the adult-scale value the clearance really came from
  expect_equal(ampicillin(20, 110, 5, "male")$PK$default$cl1,
               ampicillinClearance(creatinineClearanceCG(
                 pkSizeFactors(20, 110, 5, "male", TRUE)$pkWeight, 5, "male",
                 adultEquivalentCreatinine(NULL, 5, "male"))) / 60)

  # a creatinine the user entered is printed as entered, with no second value
  entered <- ampicillin(70, 170, 35, "male", creatinine = 1.4)$reference
  expect_match(entered, "serum creatinine 1.4 mg/dL", fixed = TRUE)
  expect_false(grepl("assumed", entered, fixed = TRUE))
})
