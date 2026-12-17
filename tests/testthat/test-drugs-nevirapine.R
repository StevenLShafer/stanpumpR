# Nevirapine (R/drugs_nevirapine.R): Schipani 2011, Table 2, with the
# autoinduction derived from the label.  Drafted by Claude Code, 2026-11-30.
# Expectations are computed here from the paper and the label, not from the
# drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
nvpRun <- function(dose, units, times, days, weight = 72.5, height = 170, age = 42,
                   adjustToFFM = FALSE, ...)
  simulateDrugsWithCovariates(
    data.frame(Drug = "nevirapine", Time = times, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, weight, height, age, "male", days * 1440, FALSE,
    adjustToFFM = adjustToFFM, ...)$nevirapine$wide

fold <- 45 / (150 * log(2) / 3.51)          # the label's 45 h over Schipani's half-life

test_that("switch off: Table 2's induced clearance divided by the label's fold", {
  expect_equal(round(fold, 3), 1.519)
  for (p in list(c(72.5, 42), c(100, 60), c(50, 25))) {
    x <- nevirapine(p[1], 170, p[2], "male", adjustToFFM = FALSE)
    set <- x$PK$default
    clInduced <- 3.51 + 0.018 * (p[1] - 72.5)
    expect_equal(set$cl1 * 60, clInduced / fold, tolerance = 1e-12)
    expect_equal(x$michaelisMenten$autoinduction$cl, set$cl1)
    expect_equal(set$v1, 150)
    expect_equal(set$ka_PO * 60, 1.20)
  }
})

test_that("the induced steady state is Schipani's clearance at the label's trough", {
  ai <- nevirapine(72.5, 170, 42, "male", adjustToFFM = FALSE)$michaelisMenten$autoinduction
  E <- 1 + ai$emax * 4.5 / (ai$ec50 + 4.5)
  expect_equal(ai$cl * E * 60, 3.51, tolerance = 1e-12)
  expect_equal(ai$ec50, 0.1)
  # the enzyme reaches 90% of its change 21 days after a constant stimulus
  expect_equal(1 - exp(-ai$kEnz * 21 * 1440), 0.9, tolerance = 1e-12)
})

test_that("CYP2B6: intermediate is 516GT, poor 516TT", {
  cl <- function(g) nevirapine(72.5, 170, 42, "male", adjustToFFM = FALSE,
                               cyp2b6 = g)$PK$default$cl1 * 60 * fold
  expect_equal(cl("normal"), 3.51, tolerance = 1e-12)
  expect_equal(cl("intermediate"), 3.01, tolerance = 1e-12)
  expect_equal(cl("poor"), 2.21, tolerance = 1e-12)
  expect_equal(cl("rapid"), 3.51, tolerance = 1e-12)
  expect_equal(cl("ultrarapid"), 3.51, tolerance = 1e-12)
  expect_error(nevirapine(72.5, 170, 42, "male", cyp2b6 = "fast"), "cyp2b6")
})

test_that("weight: held to 47-132 kg, allometric below 47", {
  cl <- function(w) nevirapine(w, 170, 42, "male", adjustToFFM = FALSE)$PK$default$cl1 * 60 * fold
  at47 <- 3.51 + 0.018 * (47 - 72.5)
  expect_equal(cl(47), at47, tolerance = 1e-12)
  expect_equal(cl(150), 3.51 + 0.018 * (132 - 72.5), tolerance = 1e-12)
  expect_equal(cl(14.5), at47 * (14.5 / 47)^0.75, tolerance = 1e-12)
  # Bienczak 2017's typical 14.5 kg child, an extensive metaboliser: 1.31 L/h
  expect_equal(cl(14.5), 1.31, tolerance = 0.04)
  expect_gt(cl(0.5), 0)
})

test_that("switch on: the weight term at the pharmacokinetic weight, V anchored at the cohort", {
  # Al-Sallami's fat-free mass, written out here; the clearance's own weight
  # term is evaluated at the pharmacokinetic weight, pinned elsewhere
  ffm <- function(w, h, a, male) {
    bmi <- w / (h / 100)^2
    if (male) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
    else (1.11 - 0.11 / (1 + (a / 7.1)^(-1.1))) * 9270 * w / (8780 + 244 * bmi)
  }
  ref <- ffm(70, 170, 35, TRUE)
  cohort <- exp((161 * log(ffm(72.5, 176.9, 42, TRUE) / ref) +
                   114 * log(ffm(72.5, 163.9, 42, FALSE) / ref)) / 275)
  set <- nevirapine(90, 180, 50, "female")$PK$default
  expect_equal(set$v1, 150 * ffm(90, 180, 50, FALSE) / ref / cohort, tolerance = 1e-10)
  pkW <- pkSizeFactors(90, 180, 50, "female")$pkWeight
  expect_equal(set$cl1 * 60 * fold, 3.51 + 0.018 * (pkW - 72.5), tolerance = 1e-12)
})

test_that("one 200 mg dose against the label: the volume makes the peak low", {
  w <- nvpRun(200, "mg PO", 0, 6)
  pk <- max(w$Plasma)
  expect_equal(pk, 1.26, tolerance = 0.01)            # label 2 +/- 0.4 at 4 h
  expect_lt(pk, 200 / 150)                            # cannot exceed dose / V
  expect_equal(w$Time[which.max(w$Plasma)] / 60, 3.7, tolerance = 0.03)
  f <- function(t) approx(w$Time, w$Plasma, t * 60)$y
  # the enzyme rises while drug is present, so a little under the label's 45 h
  expect_equal(72 * log(2) / log(f(24) / f(96)), 40.5, tolerance = 0.01)
})

test_that("steady state against the label and the induction over time", {
  w <- nvpRun(200, c("mg PO qd", "mg PO bid"), c(0, 14 * 1440), 42)
  d <- w$Time >= 41 * 1440
  expect_equal(min(w$Plasma[d]), 4.21, tolerance = 0.01)   # label 4.5 +/- 1.9
  w <- nvpRun(400, "mg PO qd", 0, 42)
  trough <- function(day) {
    dd <- w$Time >= (day - 1) * 1440 & w$Time <= day * 1440
    min(w$Plasma[dd])
  }
  expect_equal(trough(42), 3.63, tolerance = 0.01)
  # the troughs fall as the enzyme is induced
  expect_gt(trough(7), trough(14))
  expect_gt(trough(14), trough(28))
})

test_that("children on 150 mg/m2 are within the label's 4 to 6 mcg/mL", {
  for (p in list(c(9, 75, 1), c(18, 108, 5), c(30, 135, 10))) {
    w <- nvpRun(150, c("mg/m2 PO qd", "mg/m2 PO bid"), c(0, 14 * 1440), 42,
                weight = p[1], height = p[2], age = p[3], adjustToFFM = TRUE)
    d <- w$Time >= 41 * 1440
    expect_gte(min(w$Plasma[d]), 4)
    expect_lte(min(w$Plasma[d]), 6)
  }
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "nevirapine", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO qd", "mg PO bid", "mg/kg PO",
                                       "mg/kg PO qd", "mg/kg PO bid", "mg/m2 PO",
                                       "mg/m2 PO qd", "mg/m2 PO bid"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
  expect_true(drugOnSaturableEngine("nevirapine"))
})
