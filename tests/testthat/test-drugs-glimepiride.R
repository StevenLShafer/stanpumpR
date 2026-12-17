# Glimepiride (R/drugs_glimepiride.R), from Yoo 2011.
# Drafted by Claude Code, 2026-12-12, at the request of Steven L. Shafer.
#
# The test this drug exists for is the one against an independent numerical
# integration of Yoo's exact Weibull system: the source's oral input is
# discretised into pulses of the default oral form, and an approximation is
# allowed only if what it costs is measured (as hydrochlorothiazide's is).

events <- data.frame(Time = numeric(0), Event = character(0))

# The creatinine that Cockcroft-Gault maps to a creatinine clearance, for a
# 70 kg, 50-year-old man with the size switch off
scrFor <- function(crcl) (140 - 50) * 70 / (72 * crcl)

test_that("Yoo's published parameters are carried unchanged with the switch off", {
  PK <- getDrugPK("glimepiride", 70, 175, 50, "male", adjustToFFM = FALSE,
                  creatinine = scrFor(105.3))
  set <- PK$PK[[PK_EVENT_DEFAULT]]
  expect_equal(set$v1, 2.34)
  expect_equal(set$v2, 4.15)
  expect_equal(set$cl2 * 60, 0.434)
  expect_equal(set$cl1 * 60, 1.84, tolerance = 1e-9)
  expect_equal(set$bioavailability_PO, 1)
  expect_equal(set$tlag_PO, 0)
  expect_equal(set$ka_PO * 60, 1.0, tolerance = 1e-6)   # the Weibull's limit
  expect_equal(c(PK$MEAC, PK$typical, PK$upperTypical, PK$lowerTypical), c(0, 0, 0, 0))
  expect_equal(PK$tPeak, 0)
})

test_that("CL/F: the CYP2C9 term is additive, and CrCL is held to Yoo's studied range", {
  expect_equal(glimepirideClearance(105.3), 1.84)
  # the Discussion's 1.15 L/h for *1/*3 (1.84 - 0.694)
  expect_equal(glimepirideClearance(105.3, "*1/*3"), 1.146)
  expect_equal(round(glimepirideClearance(105.3, "*1/*3"), 2), 1.15)
  # genotypes Yoo did not fit are the reference
  for (g in setdiff(CYP2C9_VALUES, "*1/*3"))
    expect_equal(glimepirideClearance(105.3, g), 1.84, label = g)
  # the power of CrCL inside the range, held at its ends outside it
  expect_equal(glimepirideClearance(150), 1.84 * (150 / 105.3)^0.371)
  expect_equal(glimepirideClearance(20), glimepirideClearance(70.08))
  expect_equal(glimepirideClearance(400), glimepirideClearance(196.8))
  # through getDrugPK: severe renal impairment does not raise the curve
  normal <- getDrugPK("glimepiride", 70, 175, 50, "male", adjustToFFM = FALSE,
                      creatinine = scrFor(70.08))$PK$default$cl1
  severe <- getDrugPK("glimepiride", 70, 175, 50, "male", adjustToFFM = FALSE,
                      creatinine = 6)$PK$default$cl1
  expect_equal(severe, normal)
  expect_error(glimepiride(70, 175, 50, "male", cyp2c9 = "*4/*4"), "Invalid cyp2c9")
})

test_that("the dose is given as pulses of the default oral form", {
  p <- glimepiride(70, 175, 50, "male")$oralPulses[[ORAL_PULSE_DEFAULT_FORM]]
  expect_equal(sum(p$fraction), 1, tolerance = 1e-12)
  expect_true(all(p$fraction > 0))
  expect_equal(p$delay, sort(p$delay))
  expect_equal(length(p$fraction), length(p$delay))
  expect_equal(GLIMEPIRIDE_WEIBULL_KA, 0.434)
  expect_equal(GLIMEPIRIDE_WEIBULL_SHAPE, 1.47)
})

test_that("the pulses reproduce the exact Weibull system, both genotypes, across renal function", {
  # An independent midpoint integration of Yoo's equations (p. 893),
  #     dA1/dt = -WB A1,  WB = 1 - exp(-(Ka t)^gamma)
  #     dA2/dt =  WB A1 + K32 A3 - (K20 + K23) A2
  #     dA3/dt =  K23 A2 - K32 A3
  # against what the package plots, at the package's own time points (which
  # include every pulse time, where the approximation kinks).
  exactCp <- function(times, cl, dose = 2, h = 1 / 2000) {
    ka <- 0.434; gam <- 1.47
    k20 <- cl / 2.34; k23 <- 0.434 / 2.34; k32 <- 0.434 / 4.15
    A1 <- dose; A2 <- 0; A3 <- 0; t <- 0
    out <- numeric(length(times)); j <- 1
    for (i in seq_len(ceiling(max(times) / h))) {
      w  <- 1 - exp(-((ka * t)^gam))
      w2 <- 1 - exp(-((ka * (t + h / 2))^gam))
      A1m <- A1 + h / 2 * (-w * A1)
      A2m <- A2 + h / 2 * (w * A1 + k32 * A3 - (k20 + k23) * A2)
      A3m <- A3 + h / 2 * (k23 * A2 - k32 * A3)
      A1n <- A1 + h * (-w2 * A1m)
      A2n <- A2 + h * (w2 * A1m + k32 * A3m - (k20 + k23) * A2m)
      A3  <- A3 + h * (k23 * A2m - k32 * A3m)
      A1 <- A1n; A2 <- A2n; t <- t + h
      while (j <= length(times) && t >= times[j] - h / 2) {
        out[j] <- A2 / 2.34 * 1000; j <- j + 1      # ng/mL
      }
    }
    out
  }
  for (g in c("*1/*1", "*1/*3")) for (crcl in c(70.08, 105.3, 196.8)) {
    w <- simulateDrugsWithCovariates(
      data.frame(Drug = "glimepiride", Time = 0, Dose = 2, Units = "mg PO"),
      events, 70, 175, 50, "male", 24 * 60, FALSE,
      adjustToFFM = FALSE, creatinine = scrFor(crcl), cyp2c9 = g)$glimepiride$wide
    w <- w[w$Time > 0, ]
    ex <- exactCp(w$Time / 60, glimepirideClearance(crcl, g))
    peak <- max(ex)
    lab <- paste(g, crcl)
    # The documented standard (docs/adding-a-drug.md): 0.53% of the peak over
    # the curve and 0.01% at the peak
    expect_lt(max(abs(w$Plasma - ex)) / peak, 0.0053, label = paste("curve", lab))
    expect_lt(abs(max(w$Plasma) - peak) / peak, 0.0001, label = paste("peak", lab))
  }
})

test_that("the curve against what was observed, which the model was not fitted to here", {
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "glimepiride", Time = 0, Dose = 2, Units = "mg PO"),
    events, 67.6, 173.2, 23.1, "male", 24 * 60, FALSE,
    adjustToFFM = FALSE, creatinine = (140 - 23.1) * 67.6 / (72 * 105.3))$glimepiride$wide
  tPeak <- w$Time[which.max(w$Plasma)] / 60
  # the label: peak 2 to 3 hours after a dose
  expect_gte(tPeak, 2); expect_lte(tPeak, 3.5)
  # Yoo's observed peaks after 2 mg: 118.6 to 489.5 ng/mL, mean 264.4 (*1/*1)
  expect_gt(max(w$Plasma), 118.6); expect_lt(max(w$Plasma), 489.5)
})

test_that("body size: volumes and Q scale about Yoo's cohort, CL/F carries only Cockcroft-Gault", {
  cohort <- glimepiride(67.6, 173.2, 23.1, "male")$PK$default
  expect_equal(cohort$v1, 2.34, tolerance = 1e-6)
  expect_equal(cohort$cl2 * 60, 0.434, tolerance = 1e-6)
  big <- glimepiride(110, 185, 40, "male")$PK$default
  expect_gt(big$v1, cohort$v1)
  off <- glimepiride(110, 185, 40, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(off$v1, 2.34)
})

test_that("a once-daily dose does not accumulate, as the label says", {
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "glimepiride", Time = 0, Dose = 4, Units = "mg PO qd"),
    events, 70, 175, 50, "male", 5 * 1440, FALSE, adjustToFFM = FALSE)$glimepiride$wide
  day1 <- max(w$Plasma[w$Time <= 1440])
  day5 <- max(w$Plasma[w$Time >= 4 * 1440])
  expect_lt(day5 / day1, 1.1)
})
