# Chloroquine (R/drugs_chloroquine.R): Abd-Rahman 2020, Table 2, whole blood.
# Drafted by Claude Code, 2026-11-29.  Expectations are computed here from the
# paper and the label, not from the drug file.

cqSim <- function(doses, minutes, weight = 70, height = 170, age = 35,
                  sex = "male", units = "mg PO", ...) {
  dt <- data.frame(Drug = "chloroquine", Time = doses$time, Dose = doses$dose,
                   Units = units)
  events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  simulateDrugsWithCovariates(dt, events, weight, height, age, sex, minutes, FALSE,
                              ...)$chloroquine$wide
}

test_that("Abd-Rahman 2020, Table 2 (whole blood), switch off: the published values", {
  for (w in c(45, 70, 130)) for (sex in c("male", "female")) {
    set <- chloroquine(w, 165, 60, sex, adjustToFFM = FALSE)$PK$default
    expect_equal(set$cl1, 8.96 / 60)
    expect_equal(set$v1, 560)
    expect_equal(set$cl2, 38.5 / 60)
    expect_equal(set$v2, 1230)
    expect_equal(c(set$v3, set$cl3), c(1, 0))
    expect_equal(set$ka_PO, 0.574 / 60)
    expect_equal(set$tlag_PO, 0)
    # doses as the phosphate; the paper's base = phosphate x 0.62
    expect_equal(set$bioavailability_PO, 0.62)
  }
})

test_that("switch on: anchored at Abd-Rahman's cohort (Table 1)", {
  cohort <- list(weight = 73.3, height = 175.8, age = 25.6, men = 13, women = 11)
  expect_equal(CHLOROQUINE_COHORT, cohort)
  kc <- cohortFactorsIndependent(cohort)
  set <- chloroquine(70, 170, 35, "male")$PK$default
  expect_equal(set$v1, 560 / kc$volume)
  expect_equal(set$v2, 1230 / kc$volume)
  expect_equal(set$cl1, 8.96 / 60 / kc$clearance)
  expect_equal(set$cl2, 38.5 / 60 / kc$clearance)
  expect_equal_rounded(set$v1, 577.8773)
  expect_equal_rounded(set$cl1 * 60, 9.173683)
  # a patient like the cohort's typical one is close to the published values
  # (a man is a little larger than the cohort of 13 men and 11 women)
  f <- chloroquine(73, 176, 26, "male")$PK$default
  expect_lt(abs(f$v1 / 560 - 1), 0.1)
  # ka and F are not size quantities
  expect_equal(c(set$ka_PO, set$bioavailability_PO), c(0.574 / 60, 0.62))
})

test_that("a single dose against an independent closed form", {
  ka <- 0.574; cl <- 8.96; vc <- 560; q <- 38.5; vp <- 1230
  k10 <- cl / vc; k12 <- q / vc; k21 <- q / vp
  s <- k10 + k12 + k21
  l1 <- (s + sqrt(s^2 - 4 * k10 * k21)) / 2
  l2 <- (s - sqrt(s^2 - 4 * k10 * k21)) / 2
  dose <- 1000 * 0.62 * 1e3               # ug of base from 1000 mg phosphate
  ref <- function(t) dose * ka / vc * (
    (k21 - l1) / ((ka - l1) * (l2 - l1)) * exp(-l1 * t) +
    (k21 - l2) / ((ka - l2) * (l1 - l2)) * exp(-l2 * t) +
    (k21 - ka) / ((l1 - ka) * (l2 - ka)) * exp(-ka * t))
  x <- cqSim(list(time = 0, dose = 1000), 7 * 1440, adjustToFFM = FALSE)
  expect_equal(x$Plasma, ref(x$Time / 60), tolerance = 1e-6)
  # the terminal half-life, 154 h, against the paper's post hoc median 156 h
  expect_equal(round(log(2) / l2), 154)
  # the first peak at 4.0 h, as the paper's median tmax of 4.0 h
  peak <- optimize(ref, c(1, 10), maximum = TRUE)
  expect_equal(round(peak$maximum, 1), 4.0)
  expect_equal(round(peak$objective), 802)
  expect_lt(abs(max(x$Plasma) / peak$objective - 1), 0.001)
})

test_that("the paper's regimen: AUC 1550 mg / 8.96 L/h, linear in the dose", {
  # 1000 mg phosphate, then 500 mg at 6, 24 and 48 h: 620 + 3 x 310 mg base
  regimen <- list(time = c(0, 360, 1440, 2880), dose = c(1000, 500, 500, 500))
  expect_equal(sum(regimen$dose) * 0.62, 1550)
  # AUC to infinity 173 mg.h/L, 541 umol.h/L at 319.8 g/mol (paper: median 509)
  expect_equal(round(1550 / 8.96 / 319.8 * 1e3), 541)
  x <- cqSim(regimen, 120 * 1440, adjustToFFM = FALSE)
  h <- x$Time / 60
  auc <- sum(diff(h) * (head(x$Plasma, -1) + tail(x$Plasma, -1)) / 2) / 1e3
  expect_lt(abs(auc / (1550 / 8.96) - 1), 0.01)
  # the highest level: 1029 ng/mL at 8.4 h, after the second dose
  expect_lt(abs(max(x$Plasma) / 1029 - 1), 0.002)
  full <- cqSim(regimen, 7 * 1440, adjustToFFM = FALSE)
  halved <- cqSim(list(time = regimen$time, dose = regimen$dose / 2), 7 * 1440,
                  adjustToFFM = FALSE)
  expect_equal(halved$Plasma, full$Plasma / 2, tolerance = 1e-9)
})

test_that("no band, no effect site, whole blood", {
  X <- chloroquine(70, 170, 35, "male")
  expect_equal(c(X$tPeak, X$MEAC, X$typical, X$lowerTypical, X$upperTypical), rep(0, 5))
  expect_match(X$reference, "whole blood")
})
