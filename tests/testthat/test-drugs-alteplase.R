# alteplase: see R/drugs_alteplase.R (Tanswell 1992, Table 1, antigen).
noEvents <- data.frame(Time = numeric(0), Event = character(0))

micro <- function(pk) {
  k10 <- pk$cl1 / pk$v1; k12 <- pk$cl2 / pk$v1; k21 <- pk$cl2 / pk$v2
  s <- k10 + k12 + k21
  root <- sqrt(s^2 - 4 * k10 * k21)
  list(k10 = k10, k12 = k12, k21 = k21, alpha = (s + root) / 2, beta = (s - root) / 2)
}

test_that("switch off: Table 1's four means, closed into two compartments", {
  pk <- alteplase(79, 172, 56, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(pk$cl1, 0.572)
  expect_equal(pk$v1, 3.4)
  expect_equal(pk$v1 + pk$v2, 8.4)
  m <- micro(pk)
  expect_equal(log(2) / m$beta, 72, tolerance = 1e-10)
  # the published values are absolute: no scaling with the switch off
  expect_equal(alteplase(50, 160, 30, "female", FALSE)$PK$default, pk)
  expect_equal_rounded(c(v2 = 5.0, cl2 = 0.0528529), c(v2 = pk$v2, cl2 = pk$cl2))
})

test_that("the model predicts what it was not given", {
  m <- micro(alteplase(79, 172, 56, "male", FALSE)$PK$default)
  # alpha half-life 3.75 min (printed 3.5 +/- 1.4)
  expect_equal(round(log(2) / m$alpha, 2), 3.75)
  # the alpha phase's share of a bolus's area, 91% (printed 85 +/- 15)
  a <- (m$k21 - m$alpha) / (m$beta - m$alpha)
  b <- (m$k21 - m$beta) / (m$alpha - m$beta)
  expect_equal(round((a / m$alpha) / (a / m$alpha + b / m$beta), 3), 0.906)
})

test_that("the accelerated regimen's plateau is near the measured 3.2 mcg/mL", {
  dt <- data.frame(Drug = "alteplase", Time = c(0, 0, 30, 90),
                   Dose = c(15, 100, 35, 0), Units = c("mg", "mg/hr", "mg/hr", "mg/hr"))
  o <- simulateDrugsWithCovariates(dt, noEvents, 79, 172, 56, "male", 180, FALSE,
                                   adjustToFFM = FALSE)
  w <- o$alteplase$wide
  at <- function(t) approx(w$Time, w$Plasma, t)$y
  # 50 mg over 30 min at CL 572 mL/min approaches 2.91 mcg/mL; the paper's
  # mean of ten patients was 3.2 +/- 0.84 (the mean of 1/CL exceeds 1/mean CL)
  expect_gt(at(29), 2.6)
  expect_lt(at(29), 2.91)
  expect_lt(abs(at(29) - 3.2), 0.84)
  # after the infusions stop the concentration falls fast: alpha phase dominant
  expect_lt(at(120), 0.1 * at(89))
})

test_that("switch on: the study's typical patient takes the published values", {
  cohort <- do.call(cohortSizeFactors, ALTEPLASE_COHORT)
  for (sex in c("male", "female")) {
    size <- pkSizeFactors(110, 180, 56, sex, TRUE, cohort = cohort)
    pk <- alteplase(110, 180, 56, sex)$PK$default
    expect_equal(pk$v1, 3.4 * size$volume)
    expect_equal(pk$cl1, 0.572 * size$clearance)
  }
  # the cohort's own men: within 3% of the published values (the anchor is
  # the geometric mean of 9 men and 1 woman, so a man sits a little above it)
  pk <- alteplase(79, 172.6, 56, "male")$PK$default
  expect_equal(pk$cl1, 0.572, tolerance = 0.03)
  expect_gt(pk$cl1, 0.572)
  expect_equal_rounded(c(v1 = 4.30164, cl1 = 0.682358),
                       unlist(alteplase(110, 180, 56, "male")$PK$default[c("v1", "cl1")]))
})

test_that("no covariate fields, no band, mcg/mL, Anticoagulants", {
  expect_setequal(names(formals(alteplase)),
                  c("weight", "height", "age", "sex", "adjustToFFM"))
  x <- alteplase(70, 170, 35, "male")
  expect_equal(c(x$tPeak, x$MEAC, x$typical), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "alteplase", ]
  expect_equal(r$Concentration.Units, "mcg")
  expect_equal(r$Category, "Anticoagulants")
  expect_setequal(unlist(r$Units), c("mg", "mg/kg", "mg/min", "mg/hr", "mg/kg/hr"))
})
