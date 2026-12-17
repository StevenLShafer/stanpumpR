# Furosemide (R/drugs_furosemide.R), Van Wart 2014.  As for
# hydrochlorothiazide, the test that earns its keep is the oral one: the
# source's Weibull input is discretised into pulses of the default oral form,
# so the plotted curve is checked against a numerical integration of the
# exact Weibull system, written out here independently of the package.

events <- data.frame(Time = numeric(0), Event = character(0))
scrFor <- function(crcl, weight = 70, age = 50) (140 - age) * weight / (72 * crcl)

test_that("Table 2, with the switch off", {
  set <- getDrugPK("furosemide", 70, 175, 50, "male", adjustToFFM = FALSE,
                   creatinine = scrFor(102))$PK[[PK_EVENT_DEFAULT]]
  expect_equal(set$v1, 5.97)
  expect_equal(set$v2, 18.1)
  expect_equal(set$v3, 3.01)
  expect_equal(set$cl1 * 60, 3.97 + 2.02, tolerance = 1e-9)
  expect_equal(set$cl2 * 60, 1.10, tolerance = 1e-9)
  expect_equal(set$cl3 * 60, 2.55, tolerance = 1e-9)
  expect_equal(set$bioavailability_PO, 0.591)
  expect_equal(set$tlag_PO, 0)
  # the depot each pulse is absorbed through runs at the Weibull's limit, 1 /h
  # (getDrugPK() may nudge it off an eigenvalue)
  expect_equal(set$ka_PO, 1 / 60, tolerance = 1e-6)
  PK <- getDrugPK("furosemide", 70, 175, 50, "male", adjustToFFM = FALSE)
  expect_equal(c(PK$tPeak, PK$MEAC, PK$typical, PK$upperTypical, PK$lowerTypical),
               rep(0, 5))
  # nothing but the renal term depends on size with the switch off
  a <- getDrugPK("furosemide", 50, 160, 50, "male", adjustToFFM = FALSE)$PK$default
  b <- getDrugPK("furosemide", 110, 190, 50, "male", adjustToFFM = FALSE)$PK$default
  expect_identical(a[c("v1", "v2", "v3", "cl2", "cl3")], b[c("v1", "v2", "v3", "cl2", "cl3")])
  expect_gt(b$cl1, a$cl1)
})

test_that("renal clearance: the abstract's ladder", {
  # 4.67, 3.11, 1.95 and 1.17 L/h at Cockcroft-Gault clearances of 120, 80,
  # 50 and 30 mL/min, over a non-renal 2.02 L/h; each patient entered through
  # the creatinine Cockcroft-Gault maps to that clearance
  for (i in 1:4) {
    crcl <- c(120, 80, 50, 30)[i]
    cl <- getDrugPK("furosemide", 70, 175, 50, "male", adjustToFFM = FALSE,
                    creatinine = scrFor(crcl))$PK$default$cl1 * 60
    expect_equal(cl - 2.02, c(4.67, 3.11, 1.95, 1.17)[i], tolerance = 0.005,
                 label = paste("CLR at", crcl))
  }
  # a blank creatinine is the assumed normal value, not impairment
  blank <- getDrugPK("furosemide", 70, 175, 50, "male")$PK$default$cl1
  typed <- getDrugPK("furosemide", 70, 175, 50, "male",
                     creatinine = SCR_ASSUMED_MALE)$PK$default$cl1
  expect_equal(blank, typed)
  # the non-renal floor holds at the Patient Profile's highest creatinine
  anuric <- getDrugPK("furosemide", 70, 175, 50, "male", adjustToFFM = FALSE,
                      creatinine = 15)$PK$default$cl1 * 60
  expect_gt(anuric, 2.02)
  expect_lt(anuric, 2.4)
})

test_that("with the switch on, FFM scaling from the reference man", {
  ref <- getDrugPK("furosemide", 70, 170, 35, "male")$PK$default
  off <- getDrugPK("furosemide", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(ref[c("v1", "v2", "v3", "cl2", "cl3")], off[c("v1", "v2", "v3", "cl2", "cl3")])
  size <- pkSizeFactors(120, 165, 60, SEX_FEMALE, TRUE, legacyVolume = 1, legacyClearance = 1)
  p <- getDrugPK("furosemide", 120, 165, 60, SEX_FEMALE, creatinine = 1)$PK$default
  crcl <- creatinineClearanceCG(size$pkWeight, 60, SEX_FEMALE, 1)
  expect_equal(p$v1, 5.97 * size$volume)
  expect_equal(p$cl3, 2.55 / 60 * size$clearance)
  expect_equal(p$cl1, (3.97 * crcl / 102 + 2.02 * size$clearance) / 60)
  for (ffm in c(TRUE, FALSE))
    expect_true(all(vapply(getDrugPK("furosemide", 0.5, 40, 0, SEX_FEMALE,
                                     adjustToFFM = ffm)$PK$default[c("v1", "cl1", "cl2")],
                           function(x) is.finite(x) && x > 0, logical(1))))
})

test_that("the oral dose is given as pulses of the default oral form", {
  p <- getDrugPK("furosemide", 70, 175, 50, "male")$oralPulses
  expect_named(p, ORAL_PULSE_DEFAULT_FORM)
  p <- p[[ORAL_PULSE_DEFAULT_FORM]]
  expect_equal(sum(p$fraction), 1, tolerance = 1e-6)
  expect_true(all(p$fraction > 0))
  expect_equal(p$delay, sort(p$delay))
  expect_length(p$fraction, 88)
  expect_length(p$delay, 88)
  expect_lt(max(p$delay), 180)
  expect_equal(FUROSEMIDE_WEIBULL_SCALE, 1.28)
  expect_equal(FUROSEMIDE_WEIBULL_SHAPE, 1.56)
})

# The exact system: Table 2's three compartments behind the Weibull depot,
# dA/dt = -(1 - exp(-(ka t)^gamma)) A with t in hours, by classical RK4
exactCp <- function(times, clR, F = 0.591, dose = 40, h = 1 / 4000) {
  ka <- 1.28; gam <- 1.56; V1 <- 5.97
  k10 <- (clR + 2.02) / V1; k12 <- 1.10 / V1; k21 <- 1.10 / 18.1
  k13 <- 2.55 / V1; k31 <- 2.55 / 3.01
  f <- function(t, A) {
    w <- 1 - exp(-((ka * t)^gam))
    c(-w * A[1], w * A[1] - (k10 + k12 + k13) * A[2] + k21 * A[3] + k31 * A[4],
      k12 * A[2] - k21 * A[3], k13 * A[2] - k31 * A[4])
  }
  A <- c(dose * F, 0, 0, 0); t <- 0
  out <- numeric(length(times)); j <- 1
  while (j <= length(times) && times[j] <= 0) j <- j + 1
  for (i in seq_len(ceiling(max(times) / h))) {
    k1 <- f(t, A); k2 <- f(t + h / 2, A + h / 2 * k1)
    k3 <- f(t + h / 2, A + h / 2 * k2); k4 <- f(t + h, A + h * k3)
    A <- A + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4); t <- t + h
    while (j <= length(times) && t >= times[j] - h / 2) {
      out[j] <- A[2] / V1; j <- j + 1                       # mcg/mL
    }
  }
  out
}

test_that("the pulses reproduce the exact Weibull system at every renal function", {
  # The pulses were fitted every 5 mL/min from 10 to 200; these are the
  # clearances BETWEEN those, where a peak read on the package's grid can
  # move (Devin on #1115), with the two it found missed by the earlier fits.
  # The bounds ARE the documented standard (0.53% of the peak over the curve,
  # 0.01% at the peak), read on the package's own output grid, which has a
  # point at every pulse time, where the approximation kinks.
  for (crcl in c(seq(12.5, 197.5, by = 10), 100, 135)) {
    w <- simulateDrugsWithCovariates(
      data.frame(Drug = "furosemide", Time = 0, Dose = 40, Units = "mg PO"),
      events, 70, 175, 50, "male", 12 * 60, FALSE,
      adjustToFFM = FALSE, creatinine = scrFor(crcl))$furosemide$wide
    ex <- exactCp(w$Time / 60, 3.97 * crcl / 102)
    peak <- max(ex)
    expect_lt(max(abs(w$Plasma - ex)) / peak, 0.0053, label = paste("curve", crcl))
    expect_lt(abs(max(w$Plasma) - peak) / peak, 0.0001, label = paste("peak", crcl))
  }
})

test_that("an intravenous bolus is the exact triexponential", {
  crcl <- 102
  PK <- getDrugPK("furosemide", 70, 175, 50, "male", adjustToFFM = FALSE,
                  creatinine = scrFor(crcl))
  w <- simCpCe(data.frame(Drug = "furosemide", Time = 0, Dose = 40, Units = "mg"),
               events, PK, 12 * 60, FALSE)$wide
  V1 <- 5.97; k10 <- 5.99 / V1 / 60; k12 <- 1.10 / V1 / 60; k21 <- 1.10 / 18.1 / 60
  k13 <- 2.55 / V1 / 60; k31 <- 2.55 / 3.01 / 60
  K <- matrix(c(-(k10 + k12 + k13), k12, k13, k21, -k21, 0, k31, 0, -k31), 3)
  e <- eigen(K); Vinv <- solve(e$vectors)
  ref <- vapply(w$Time[w$Time > 0], function(t)
    Re(e$vectors %*% (exp(e$values * t) * (Vinv %*% c(40, 0, 0))))[1] / V1,
    numeric(1))
  got <- w$Plasma[w$Time > 0]
  expect_lt(max(abs(got - ref)) / max(ref), 1e-6)
  # 40 mg into 5.97 L: 6.7 mcg/mL at time 0
  expect_equal(w$Plasma[w$Time > 0][1], 40 / V1, tolerance = 0.05)
})

test_that("the oral curve against the label and the source", {
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "furosemide", Time = 0, Dose = 40, Units = "mg PO"),
    events, 70, 175, 50, "male", 48 * 60, FALSE,
    adjustToFFM = FALSE, creatinine = scrFor(120))$furosemide$wide
  # peak 1.0 mcg/mL at 1.6 h after 40 mg (the header and help page)
  expect_equal(max(w$Plasma), 1.005, tolerance = 0.01)
  tmax <- w$Time[which.max(w$Plasma)] / 60
  expect_gt(tmax, 1.4)
  expect_lt(tmax, 1.8)
  # the whole dose, times F, is given: AUC = F dose / CL
  auc <- sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60
  expect_equal(auc, 0.591 * 40 / (4.67 + 2.02), tolerance = 0.02)
})

test_that("pregnancy: oral bioavailability x 0.528, nothing else", {
  on  <- getDrugPK("furosemide", 70, 165, 30, SEX_FEMALE, pregnant = TRUE)
  off <- getDrugPK("furosemide", 70, 165, 30, SEX_FEMALE, pregnant = FALSE)
  expect_identical(off, getDrugPK("furosemide", 70, 165, 30, SEX_FEMALE))
  expect_equal(on$PK$default$bioavailability_PO / off$PK$default$bioavailability_PO,
               0.528)
  expect_equal(FUROSEMIDE_PREGNANCY_F, 1155.2 / 2189.4, tolerance = 0.001)
  keep <- c("v1", "v2", "v3", "cl1", "cl2", "cl3", "ka_PO", "tlag_PO")
  expect_identical(on$PK$default[keep], off$PK$default[keep])
  expect_identical(on$oralPulses, off$oralPulses)
  expect_match(on$reference, "pregnancy", fixed = TRUE)
  expect_no_match(off$reference, "pregnancy", fixed = TRUE)
})

test_that("units: intravenous and oral, an antihypertensive with no band", {
  d <- getDrugDefaults("furosemide")
  expect_equal(d$Units[[1]], c("mg", "mg/kg", "mg/hr", "mg/kg/hr", "mg qd", "mg bid",
                               "mg PO", "mg PO qd", "mg PO bid"))
  expect_equal(d$Category, "Antihypertensives")
  expect_equal(c(d$Lower, d$Upper, d$Typical, d$MEAC), c(0, 0, 0, 0))
})
