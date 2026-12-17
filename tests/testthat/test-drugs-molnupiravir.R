# Molnupiravir (R/drugs_molnupiravir.R), plotted as NHC: Bihorel 2023, Table 2.
# Drafted by Claude Code, 2026-12-01.  Expectations are computed here from the
# paper and the Lagevrio fact sheet, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
mw <- 259.2 / 329.31
molRun <- function(dose, units, minutes, w = 80, h = 169, sex = "male")
  simulateDrugsWithCovariates(
    data.frame(Drug = "molnupiravir", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, w, h, 46, sex, minutes, FALSE, adjustToFFM = FALSE)

test_that("switch off: Table 2, molar", {
  for (p in list(c(80, 169, "male"), c(120, 180, "female"), c(50, 160, "male"))) {
    w <- as.numeric(p[1]); h <- as.numeric(p[2])
    set <- molnupiravir(w, h, 46, p[3], adjustToFFM = FALSE)$PK$default
    expect_equal(set$cl1 * 60, 70.6 * (w / 80)^0.412)
    expect_equal(set$v1, 63.9 * ((w / (h / 100)^2) / 28)^0.997 * (if (p[3] == "female") 0.67 else 1))
    expect_equal(set$cl2 * 60, 2.99)
    expect_equal(set$v2, 68.3)
    expect_equal(set$ka_PO * 60, 0.797)
    expect_equal(set$bioavailability_PO, mw)
  }
  ref <- molnupiravir(80, 169, 46, "female", adjustToFFM = FALSE)$PK$default
  expect_equal_rounded(c(v1 = 42.8286, cl1 = 1.17667), c(v1 = ref$v1, cl1 = ref$cl1))
})

test_that("the transit chain: an Erlang of shape 9 with the source's mean transit time", {
  tc <- molnupiravir(80, 169, 46, "male")$transitChain
  expect_identical(tc$n, 10L)
  expect_equal(9 / tc$ktr, 0.435 * 60)      # minutes
  expect_equal(tc$kMetabolic, 0)
})

test_that("the chain stands for the source's 7.84 compartments to 0.1% of the peak", {
  # an independent RK4 integration of the Savic input, a gamma density of
  # shape NN + 1 = 8.84 and mean MTT, into the depot of the same disposition
  sim <- withOutputTimes(seq(0, 1440, by = 1), molRun(800, "mg PO", 1440))
  w <- sim$molnupiravir$wide
  k10 <- 70.6 / 63.9; k12 <- 2.99 / 63.9; k21 <- 2.99 / 68.3; ka <- 0.797     # /h
  D <- 800 * mw; shape <- 8.84; rate <- shape / 0.435
  f <- function(t, y) c(D * stats::dgamma(t, shape, rate) - ka * y[1],
                        ka * y[1] - (k10 + k12) * y[2] + k21 * y[3],
                        k12 * y[2] - k21 * y[3])
  dt <- 1 / 600; y <- c(0, 0, 0); tt <- seq(0, 24, by = dt); cp <- numeric(length(tt))
  for (i in seq_along(tt)) {
    cp[i] <- y[2] / 63.9 * 1000
    t <- tt[i]
    a <- f(t, y); b <- f(t + dt / 2, y + dt / 2 * a)
    c <- f(t + dt / 2, y + dt / 2 * b); d <- f(t + dt, y + dt * c)
    y <- y + dt / 6 * (a + 2 * b + 2 * c + d)
  }
  ref <- stats::approx(tt * 60, cp, w$Time)$y
  expect_lt(max(abs(w$Plasma - ref)) / max(ref), 0.0015)
  expect_equal(max(w$Plasma), max(ref), tolerance = 5e-4)
})

test_that("switch on: Q/F and Vp/F anchored at the cohort, the size covariates at pkWeight", {
  cohort <- cohortSizeFactors(weight = 85, age = 46, men = 624, women = 583, bmi = 30.4)
  size <- pkSizeFactors(110, 175, 46, "female", TRUE, legacyVolume = 1,
                        legacyClearance = 1, cohort = cohort)
  set <- molnupiravir(110, 175, 46, "female")$PK$default
  expect_equal(set$v2, 68.3 * size$volume, tolerance = 1e-10)
  expect_equal(set$cl2 * 60, 2.99 * size$clearance, tolerance = 1e-10)
  expect_equal(set$cl1 * 60, 70.6 * (size$pkWeight / 80)^0.412, tolerance = 1e-10)
  expect_equal(set$v1, 63.9 * (size$pkWeight / 1.75^2 / 28)^0.997 * 0.67, tolerance = 1e-10)
})

test_that("800 mg every 12 hours against the Lagevrio fact sheet and the source", {
  w <- molRun(800, "mg PO bid", 6 * 1440)$molnupiravir$wide
  s <- w$Time >= 9 * 720 & w$Time <= 10 * 720
  auc <- sum(diff(w$Time[s]) * (head(w$Plasma[s], -1) + tail(w$Plasma[s], -1)) / 2) / 60
  # at steady state the AUC over a dose interval is the dose of NHC over CL/F
  expect_equal(auc, 800 * mw / 70.6 * 1000, tolerance = 5e-3)
  # the fact sheet's patients: AUC0-12h 8260 ng.h/mL, Cmax 2330 ng/mL (healthy 2970)
  expect_lt(abs(auc / 8260 - 1), 0.10)
  expect_lt(abs(max(w$Plasma[s]) / 2970 - 1), 0.05)
  # Bihorel's reference man, 78 kg and BMI 28: a peak of about 11,400 nmol/L
  # about 1.5 h after the dose
  r <- molRun(800, "mg PO bid", 6 * 1440, w = 78, h = 167)$molnupiravir$wide
  s <- r$Time >= 9 * 720 & r$Time <= 10 * 720
  expect_lt(abs(max(r$Plasma[s]) / 0.2592 / 11400 - 1), 0.03)
  expect_lt(abs((r$Time[s][which.max(r$Plasma[s])] - 9 * 720) / 60 - 1.5), 0.25)
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "molnupiravir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid"))
  expect_identical(row$Concentration.Units, "ng")
  expect_identical(row$Category, "Other")
})
