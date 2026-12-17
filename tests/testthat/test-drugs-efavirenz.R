# Efavirenz (R/drugs_efavirenz.R): Csajka 2003, Table III, with Vucicevic
# 2025's CYP2B6 516GT ratio.  Drafted by Claude Code, 2026-12-01.
# Expectations are computed here from the papers and the label, not from the
# drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
efvRun <- function(cyp2b6 = CYP2B6_DEFAULT, days = 21)
  simulateDrugsWithCovariates(
    data.frame(Drug = "efavirenz", Time = 0, Dose = 600, Units = "mg PO qd",
               stringsAsFactors = FALSE),
    ev, 70, 170, 40, "male", days * 1440, FALSE,
    adjustToFFM = FALSE, cyp2b6 = cyp2b6)$efavirenz$wide
lastDay <- function(w, days = 21) w[w$Time >= (days - 1) * 1440 & w$Time <= days * 1440, ]
aucOf <- function(w) sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60

test_that("switch off: Table III, one compartment, no covariates", {
  e <- efavirenz(70, 170, 40, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(e$cl1 * 60, e$v1, e$ka_PO * 60), c(9.4, 252, 0.30))
  expect_equal(c(e$bioavailability_PO, e$tlag_PO, e$cl2, e$cl3), c(1, 0, 0, 0))
  # weight does not enter with the switch off
  expect_equal(efavirenz(110, 170, 40, "male", adjustToFFM = FALSE)$PK$default, e)
})

test_that("CYP2B6: intermediate is 516GT (x 0.636), poor 516TT (x 0.636^2)", {
  cl <- function(g) efavirenz(70, 170, 40, "male", adjustToFFM = FALSE,
                              cyp2b6 = g)$PK$default$cl1 * 60
  expect_equal(cl("normal"), 9.4)
  expect_equal(cl("rapid"), 9.4)
  expect_equal(cl("ultrarapid"), 9.4)
  expect_equal(cl("intermediate"), 9.4 * (1 - 0.364))
  expect_equal(cl("poor"), 9.4 * (1 - 0.364)^2)
  expect_error(efavirenz(70, 170, 40, "male", cyp2b6 = "fast"), "cyp2b6")
  # a factor is read by its label, not its integer code
  expect_equal(efavirenz(70, 170, 40, "male", adjustToFFM = FALSE,
                         cyp2b6 = factor("normal"))$PK$default$cl1 * 60, 9.4)
})

test_that("switch on: the fat-free-mass factors anchored at Csajka's cohort", {
  cohort <- cohortFactorsIndependent(list(weight = 66, height = 172, age = 38,
                                          men = 170, women = 65))
  size <- pkSizeFactors(110, 180, 50, "female", TRUE, legacyVolume = 1, legacyClearance = 1)
  e <- efavirenz(110, 180, 50, "female")$PK$default
  expect_equal(e$cl1 * 60, 9.4 * size$clearance / cohort$clearance, tolerance = 1e-8)
  expect_equal(e$v1, 252 * size$volume / cohort$volume, tolerance = 1e-8)
  # pinned, so a change in the factors shows here as well
  expect_equal_rounded(c(cl = 10.776739, v = 302.37546), c(cl = e$cl1 * 60, v = e$v1))
})

test_that("600 mg once daily at steady state against Csajka and the label", {
  w <- lastDay(efvRun())
  # AUC = dose/CL = 63.8 mg.h/L; the label's 184 uM.h is 58.1 mg.h/L
  expect_equal(aucOf(w), 600 / 9.4, tolerance = 5e-3)
  expect_lt(abs(aucOf(w) / (184 * 315.68 / 1000) - 1), 0.12)
  # trough: Csajka's population trough, 1876 ug/L
  expect_equal(min(w$Plasma), 1.876, tolerance = 5e-3)
  # peak: 3.23 mg/L against the label's 12.9 uM (4.07 mg/L)
  expect_equal(max(w$Plasma), 3.225, tolerance = 5e-3)
})

test_that("CYP2B6 *6/*6: the peak about 2.25-fold *1/*1's, as the label's QT study", {
  normal <- max(lastDay(efvRun("normal"))$Plasma)
  poor <- max(lastDay(efvRun("poor"))$Plasma)
  expect_equal(poor / normal, 2.209, tolerance = 5e-3)
  expect_lt(abs(poor / normal / 2.25 - 1), 0.05)
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "efavirenz", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO qd"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
  expect_equal(c(row$Lower, row$Upper, row$Typical), c(1, 4, 2.5))
})
