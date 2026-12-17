# moxifloxacin: Willmann 2019 (children 3 months to under 18 years, IV and
# oral), offered at every age; see R/drugs_moxifloxacin.R.

events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))

test_that("Supplementary Table S2: every clearance x weight^0.75, every volume x weight", {
  pk <- moxifloxacin(20, 115, 6, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(pk$v1, pk$v2, pk$v3), c(0.906, 0.732, 0.615) * 20)
  expect_equal(c(pk$cl1, pk$cl2, pk$cl3) * 60, c(0.45, 1.74, 0.0889) * 20^0.75)
  expect_equal(pk$ka_PO * 60, 0.537)
  expect_equal(pk$bioavailability_PO, 0.866)
  expect_equal(pk$tlag_PO, 0)
})

test_that("the switch: pharmacokinetic weight on, total weight off", {
  w <- pkSizeFactors(110, 170, 40, "male", TRUE)$pkWeight
  expect_equal(moxifloxacin(110, 170, 40, "male")$PK$default$v1, 0.906 * w)
  expect_equal(moxifloxacin(110, 170, 40, "male", FALSE)$PK$default$v1, 0.906 * 110)
  expect_match(moxifloxacin(110, 170, 40, "male")$reference, "pharmacokinetic weight", fixed = TRUE)
  expect_match(moxifloxacin(110, 170, 40, "male", FALSE)$reference, "total weight 110 kg", fixed = TRUE)
})

test_that("adult check at 70 kg: CL 10.9 L/h, Vss 2.25 L/kg, within the label's 1.7-2.7", {
  pk <- moxifloxacin(70, 170, 35, "male")$PK$default
  expect_equal(pk$cl1 * 60, 0.45 * 70^0.75, tolerance = 1e-12)
  expect_equal(round(pk$cl1 * 60, 2), 10.89)
  vss <- (pk$v1 + pk$v2 + pk$v3) / 70
  expect_equal(round(vss, 3), 2.253)
  expect_true(vss > 1.7 && vss < 2.7)
})

test_that("400 mg IV over 1 h and 400 mg PO against the label's Tables 7 and 8", {
  sim <- function(dt) {
    w <- simulateDrugsWithCovariates(dt, events, 70, 170, 35, "male", 10080, FALSE)$moxifloxacin$wide
    list(cmax = max(w$Plasma), tmax = w$Time[which.max(w$Plasma)],
         auc = sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60)
  }
  iv <- sim(data.frame(Drug = "moxifloxacin", Time = c(0, 60), Dose = c(400, 0), Units = "mg/hr"))
  po <- sim(data.frame(Drug = "moxifloxacin", Time = 0, Dose = 400, Units = "mg PO"))
  pk <- moxifloxacin(70, 170, 35, "male")$PK$default
  # AUC over 7 days is dose / CL, less what is left after a week
  expect_equal(iv$auc, 400 / (pk$cl1 * 60), tolerance = 0.01)
  expect_equal(po$auc, 0.866 * 400 / (pk$cl1 * 60), tolerance = 0.01)
  # label: IV Cmax 3.9 +/- 0.9, AUC 39.3 +/- 8.6; PO Cmax 3.1 +/- 1, AUC 36.1 +/- 9.1
  expect_equal(round(iv$cmax, 2), 4.53)
  expect_true(abs(iv$auc - 39.3) < 8.6)
  expect_equal(round(po$cmax, 2), 2.02)
  expect_true(abs(po$auc - 36.1) < 9.1)
  expect_true(po$tmax > 120 && po$tmax < 200)
})

test_that("Colin 2014, the post-bypass cross-check, clears a fifth less than the label", {
  lbm <- lbmJames(70, 170, "male")
  colinCL <- 8.60 * (lbm / 60)^0.75
  labelCL <- 400 / 39.3
  expect_equal(round(colinCL / labelCL, 2), 0.79)
  expect_equal(round(moxifloxacin(70, 170, 35, "male")$PK$default$cl1 * 60 / labelCL, 2), 1.07)
})

test_that("library row, threshold 0.83 mg/L total, no band, pregnancy unquantified", {
  x <- moxifloxacin(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC, x$tPeak), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "moxifloxacin", ]
  expect_equal(r$Category, "Antibiotics")
  expect_equal(r$endCe, 0.83)
  expect_true(all(c("mg", "mg/kg", "mg/hr", "mg PO", "mg PO qd", "mg/kg PO bid") %in%
                    unlist(r$Units)))
  m <- antibioticMic("moxifloxacin")
  expect_equal(c(m$MIC, m$FreeFraction), c(0.5, 0.60))
  expect_equal(round(antibioticPlottedConcentration("moxifloxacin", 0.5), 2), 0.83)
  expect_true("moxifloxacin" %in% antibioticNoBands()$Drug)
  reg <- pregnancyRegistry()
  expect_equal(reg$group[reg$drug == "moxifloxacin"], "unquantified")
})
