# Nirmatrelvir (R/drugs_nirmatrelvir.R), drawn for Paxlovid: Chan 2023, Table 3.
# Drafted by Claude Code, 2026-12-01.  Expectations are computed here from the
# paper and the Paxlovid label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
paxRun <- function(dose, units, minutes, creatinine = 0.9)
  simulateDrugsWithCovariates(
    data.frame(Drug = "Paxlovid", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, 70, 170, 45, "male", minutes, FALSE, adjustToFFM = FALSE,
    creatinine = creatinine)

# BSA-normalised Cockcroft-Gault, Mosteller's BSA
ncrcl <- function(w, h, a, male, scr)
  (140 - a) * w / (72 * scr) * (if (male) 1 else 0.85) * 1.73 / sqrt(w * h / 3600)

test_that("switch off: Table 3, with COVID-19 and the 150-mg tablet", {
  for (p in list(c(70, 170, 45), c(100, 185, 70), c(50, 160, 20))) {
    set <- nirmatrelvir(p[1], p[2], p[3], "male", adjustToFFM = FALSE, creatinine = 0.5)$PK$default
    w <- p[1] / 70
    expect_equal(set$cl1 * 60, 9.09 * w^0.75 * (1 - 0.341))
    expect_equal(set$v1, 56.9 * w * (max(p[3], 18) / 45)^-0.425)
    expect_equal(set$cl2 * 60, 1.28 * w^0.75)
    expect_equal(set$v2, 12.8 * w)
    expect_equal(set$ka_PO * 60, 0.873)
    expect_equal(set$bioavailability_PO, 1 - 0.379)
  }
  # age held at the youngest studied, 18 years
  young <- nirmatrelvir(50, 160, 12, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(young$v1, 56.9 * (50 / 70) * (18 / 45)^-0.425)
})

test_that("the renal term: (nCLCR/70.1)^1.05 below the breakpoint, none above it", {
  for (scr in c(0.8, 2, 4)) {
    n <- ncrcl(70, 170, 70, TRUE, scr)
    set <- nirmatrelvir(70, 170, 70, "male", adjustToFFM = FALSE, creatinine = scr)$PK$default
    expect_equal(set$cl1 * 60, 9.09 * 0.659 * min(1, n / 70.1)^1.05, tolerance = 1e-10)
  }
  expect_lt(ncrcl(70, 170, 70, TRUE, 2), 70.1)
  expect_gt(ncrcl(70, 170, 70, TRUE, 0.8), 70.1)
})

test_that("switch on: the weights are the fat-free-mass equivalent weight", {
  size <- pkSizeFactors(110, 175, 50, "female", TRUE, legacyVolume = 1, legacyClearance = 1)
  w <- size$pkWeight / 70
  set <- nirmatrelvir(110, 175, 50, "female", creatinine = 0.6)$PK$default
  expect_equal(set$v1, 56.9 * w * (50 / 45)^-0.425, tolerance = 1e-10)
  expect_equal(set$cl1 * 60, 9.09 * w^0.75 * 0.659, tolerance = 1e-10)
  expect_equal(set$v2, 12.8 * w, tolerance = 1e-10)
})

test_that("the dose term on F1, held within the 75-750 mg studied", {
  sat <- nirmatrelvir(70, 170, 45, "male")$oralSaturation
  f <- oralSaturationFraction(c(50, 75, 150, 300, 600, 750, 1000), sat)
  expect_equal(f, (pmin(pmax(c(50, 75, 150, 300, 600, 750, 1000), 75), 750) / 300)^-0.409)
  expect_equal_rounded(1.32776520, f[3])
  expect_equal(f[1], f[2])
  expect_equal(f[6], f[7])
  expect_error(validateOralSaturation(list(form = "power", exponent = -0.4, Dref = 300,
                                           doseRange = c(0, 750)), "x"))
})

test_that("300 mg b.i.d. against Chan's Table 4 and the Paxlovid label's Table 4", {
  r <- paxRun(300, "mg PO bid", 6 * 1440)
  expect_identical(names(r), "nirmatrelvir")
  w <- r$nirmatrelvir$wide
  at <- function(t) approx(w$Time, w$Plasma, t)$y
  # Chan Table 4 (150-mg tablets, COVID-19, normal renal function): median
  # trough 827 ng/mL after the first dose and 1417 on day 5
  expect_lt(abs(at(720 - 1e-6) / 827 - 1), 0.15)
  expect_lt(abs(at(10 * 720 - 1e-6) / 1417 - 1), 0.10)
  # the label: day-5 geometric means Cmax 3.29 ug/mL, AUCtau 28.3, Cmin 1.40
  s <- w$Time >= 9 * 720 & w$Time <= 10 * 720
  auc <- sum(diff(w$Time[s]) * (head(w$Plasma[s], -1) + tail(w$Plasma[s], -1)) / 2) / 60 / 1000
  expect_equal(auc, 300 * 0.621 / (9.09 * 0.659), tolerance = 2e-3)
  expect_lt(abs(auc / 28.3 - 1), 0.15)
  expect_lt(abs(max(w$Plasma[s]) / 3290 - 1), 0.15)
  expect_lt(abs(min(w$Plasma[s]) / 1400 - 1), 0.15)
})

test_that("Paxlovid is dosed in mg of nirmatrelvir and draws only nirmatrelvir", {
  expect_setequal(combinationComponents("Paxlovid"), "nirmatrelvir")
  out <- expandCombinationProducts(data.frame(Drug = "Paxlovid", Time = 0, Dose = 300,
                                              Units = "mg PO bid", stringsAsFactors = FALSE))
  expect_identical(out$Drug, "nirmatrelvir")
  expect_identical(out$Units, "mg PO bid")
  expect_equal(out$Dose, 300)
  expect_true(all(combinationUnitOk("Paxlovid", c("mg PO", "mg PO bid", "mg PO qd"))))
  expect_false(any(combinationUnitOk("Paxlovid", c("mg", "mg/hr", "tablet PO"))))
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "Paxlovid", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid", "mg PO qd"))
  expect_identical(row$Category, "Other")
  comp <- lab[lab$Drug == "nirmatrelvir", ]
  expect_identical(comp$Concentration.Units, "ng")
  expect_true(is.na(comp$Category) || comp$Category == "")
})
