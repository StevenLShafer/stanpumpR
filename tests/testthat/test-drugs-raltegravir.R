# Raltegravir (R/drugs_raltegravir.R): Gurjar 2023, Table 2.  Drafted by
# Claude Code, 2026-11-30.  Expectations are computed here from the paper and
# the label, not from the drug file.

test_that("switch off: Table 2 as printed", {
  for (p in list(c(70, 170, 35, 1), c(135, 190, 70, 1), c(45, 155, 25, 0))) {
    set <- raltegravir(p[1], p[2], p[3], if (p[4] == 1) "male" else "female",
                       adjustToFFM = FALSE)$PK$default
    expect_equal(set$cl1 * 60, 55.8)
    expect_equal(set$v1, 194)
    expect_equal(set$cl2 * 60, 13.0)
    expect_equal(set$v2, 117)
    expect_equal(set$ka_PO * 60, 1.12)
    expect_equal(set$bioavailability_PO, 1)
    expect_equal(set$tlag_PO, 0)
  }
})

test_that("switch on: every parameter anchored at Gurjar's cohort", {
  cohort <- cohortFactorsIndependent(list(groups = list(
    list(weight = 72, height = 176.8, age = 37, men = 306, women = 0),
    list(weight = 72, height = 163.5, age = 37, men = 0, women = 43))))
  # the patient's own factors, from Al-Sallami's fat-free mass written out here
  ffmMale <- function(w, h, a) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) *
    9270 * w / (6680 + 216 * w / (h / 100)^2)
  ratio <- ffmMale(80, 180, 40) / ffmMale(70, 170, 35)
  f <- list(volume = ratio, clearance = ratio^0.75)
  set <- raltegravir(80, 180, 40, "male")$PK$default
  expect_equal(set$v1, 194 * f$volume / cohort$volume, tolerance = 1e-10)
  expect_equal(set$v2, 117 * f$volume / cohort$volume, tolerance = 1e-10)
  expect_equal(set$cl1 * 60, 55.8 * f$clearance / cohort$clearance, tolerance = 1e-10)
  expect_equal(set$cl2 * 60, 13.0 * f$clearance / cohort$clearance, tolerance = 1e-10)
  # a man like the cohort's typical man receives close to the published values
  typical <- raltegravir(72, 176.8, 37, "male")$PK$default
  expect_equal(typical$cl1 * 60, 55.8, tolerance = 0.03)
})

test_that("pregnancy: Blonk 2015's paired exposure ratio on CL/F", {
  off <- raltegravir(70, 165, 30, "female")
  on  <- raltegravir(70, 165, 30, "female", pregnant = TRUE)
  expect_equal(on$PK$default$cl1 / off$PK$default$cl1, 1.41)
  expect_equal(round(1 / 0.71, 2), 1.41)
  expect_equal(on$PK$default$v1, off$PK$default$v1)
  expect_match(on$reference, "Clin Infect Dis 2015;61:809-816", fixed = TRUE)
  expect_false(grepl("Clin Infect Dis", off$reference, fixed = TRUE))
})

test_that("the header's checks: steady state on 400 mg twice daily", {
  # an independent matrix exponential of Table 2
  ka <- 1.12; k10 <- 55.8 / 194; k12 <- 13 / 194; k21 <- 13 / 117
  A <- matrix(c(-ka, 0, 0,  ka, -(k10 + k12), k21,  0, k12, -k21), 3, byrow = TRUE)
  ex <- function(t) { e <- eigen(A); Re(e$vectors %*% diag(exp(e$values * t)) %*% solve(e$vectors)) }
  x <- c(0, 0, 0); for (i in 1:100) x <- ex(12) %*% (x + c(400, 0, 0))
  tt <- seq(0, 12, by = 0.01)
  conc <- sapply(tt, function(t) (ex(t) %*% (x + c(400, 0, 0)))[2] / 194)
  expect_equal(round(400 / 55.8, 2), 7.17)
  expect_equal(round(max(conc), 2), 1.34)
  expect_equal(round(conc[length(conc)], 3), 0.148)
  s <- k10 + k12 + k21; p <- k10 * k21
  expect_equal(round(log(2) / ((s - sqrt(s^2 - 4 * p)) / 2), 1), 8.3)
  # and the engine, from the dose table, at the reference patient with the switch off
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- withOutputTimes(seq(6 * 1440, 6 * 1440 + 720, by = 1), simulateDrugsWithCovariates(
    data.frame(Drug = "raltegravir", Time = 0, Dose = 400, Units = "mg PO bid",
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", 7 * 1440, FALSE, adjustToFFM = FALSE))
  w <- sim$raltegravir$wide
  inDose <- w$Time >= 6 * 1440 & w$Time <= 6 * 1440 + 720
  expect_equal(max(w$Plasma[inDose]), max(conc), tolerance = 2e-3)
  expect_equal(approx(w$Time, w$Plasma, 6 * 1440 + 720 - 1e-6)$y, conc[length(conc)],
               tolerance = 2e-3)
})

test_that("the library row offers the 400 mg tablet's units only", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "raltegravir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
})
