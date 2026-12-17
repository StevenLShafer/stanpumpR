# Lopinavir (R/drugs_lopinavir.R), drawn for Kaletra: Schipani 2012, Table 1.
# Drafted by Claude Code, 2026-12-01.  Expectations are computed here from the
# paper and the Kaletra label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
kalRun <- function(dose = 400, units = "mg PO bid", days = 7)
  simulateDrugsWithCovariates(
    data.frame(Drug = "Kaletra", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, 72, 175, 40, "male", days * 1440, FALSE, adjustToFFM = FALSE)

test_that("switch off: Table 1's final model, weight additive about 72 kg", {
  e <- lopinavir(72, 175, 40, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(e$cl1 * 60, e$v1, e$ka_PO * 60), c(5.67, 45.5, 0.20))
  expect_equal(c(e$bioavailability_PO, e$tlag_PO, e$cl2, e$cl3), c(1, 0, 0, 0))
  cl <- function(w) lopinavir(w, 175, 40, "male", adjustToFFM = FALSE)$PK$default$cl1 * 60
  expect_equal(cl(100), 5.67 + 0.0457 * 28)
  expect_equal(cl(45), 5.67 - 0.0457 * 27)
  # held to the studied 45-117 kg, and below 45 kg by weight^0.75
  expect_equal(cl(150), 5.67 + 0.0457 * 45)
  expect_equal(cl(30), (5.67 - 0.0457 * 27) * (30 / 45)^0.75)
  # the volume does not move with weight when the switch is off
  expect_equal(lopinavir(100, 175, 40, "male", adjustToFFM = FALSE)$PK$default$v1, 45.5)
})

test_that("switch on: weight at pkWeight, volume anchored at Schipani's cohort", {
  cohort <- cohortFactorsIndependent(list(groups = list(
    list(weight = 72, age = 40, men = 308, women = 0, height = 176.5),
    list(weight = 72, age = 40, men = 0, women = 67, height = 163.0))))
  size <- pkSizeFactors(110, 180, 50, "female", TRUE, legacyVolume = 1, legacyClearance = 1)
  e <- lopinavir(110, 180, 50, "female")$PK$default
  w <- min(max(size$pkWeight, 45), 117)
  expect_equal(e$cl1 * 60, 5.67 + 0.0457 * (w - 72), tolerance = 1e-10)
  expect_equal(e$v1, 45.5 * size$volume / cohort$volume, tolerance = 1e-8)
  expect_equal_rounded(c(cl = 5.929178, v = 50.40579), c(cl = e$cl1 * 60, v = e$v1))
})

test_that("pregnancy: CL/F x 1.39, nothing else", {
  a <- lopinavir(60, 165, 30, "female", adjustToFFM = FALSE, pregnant = TRUE)$PK$default
  b <- lopinavir(60, 165, 30, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(a$cl1 / b$cl1, 1.39)
  expect_equal(a$v1, b$v1)
})

test_that("400 mg twice daily at steady state against the Kaletra label", {
  w <- kalRun()$lopinavir$wide
  last <- w[w$Time >= 6.5 * 1440 & w$Time <= 7 * 1440, ]
  auc <- sum(diff(last$Time) * (head(last$Plasma, -1) + tail(last$Plasma, -1)) / 2) / 60
  # AUCtau = dose/CL = 400/5.67 = 70.5 mcg.h/mL; the label's 92.6 +/- 36.7
  expect_equal(auc, 400 / 5.67, tolerance = 5e-3)
  expect_lt(abs(auc - 92.6), 36.7)
  # trough 4.41 against the label's 5.5 +/- 2.7; peak 6.74 against 9.8 +/- 3.7
  expect_equal(min(last$Plasma), 4.412, tolerance = 5e-3)
  expect_lt(abs(min(last$Plasma) - 5.5), 2.7)
  expect_equal(max(last$Plasma), 6.737, tolerance = 5e-3)
  # half-life 45.5 ln 2 / 5.67 = 5.6 h against the label's 6.9 +/- 2.2 h
  expect_lt(abs(45.5 * log(2) / 5.67 - 6.9), 2.2)
})

test_that("Kaletra is dosed in mg of lopinavir and draws only lopinavir", {
  expect_setequal(combinationComponents("Kaletra"), "lopinavir")
  out <- expandCombinationProducts(data.frame(Drug = "Kaletra", Time = 0, Dose = 400,
                                              Units = "mg PO bid", stringsAsFactors = FALSE))
  expect_identical(out$Drug, "lopinavir")
  expect_identical(out$Units, "mg PO bid")
  expect_equal(out$Dose, 400)
  expect_true(all(combinationUnitOk("Kaletra", c("mg PO", "mg PO bid", "mg PO qd"))))
  expect_false(any(combinationUnitOk("Kaletra", c("mg", "mg/hr", "tablet PO"))))
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "Kaletra", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid", "mg PO qd"))
  expect_identical(row$Category, "Other")
  comp <- lab[lab$Drug == "lopinavir", ]
  expect_identical(comp$Concentration.Units, "mcg")
  expect_true(is.na(comp$Category) || comp$Category == "")
})
