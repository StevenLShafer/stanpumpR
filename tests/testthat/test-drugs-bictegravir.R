# Bictegravir (R/drugs_bictegravir.R), Ekobena 2025 Table 2, and Biktarvy
# (R/combination-products.R).  Drafted by Claude Code, 2026-11-30.
# Expectations are computed here from the paper and the label, not from the
# drug file.

clOf <- function(w, age) 0.46 * exp(0.35 * log(w / 70) - 0.20 * (max(age, 18) - 51) / 51)

test_that("switch off: Table 2 as printed", {
  set <- bictegravir(70, 170, 51, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(set$v1, 10.9)
  expect_equal(set$cl1 * 60, 0.46)
  expect_equal(set$ka_PO * 60, 0.64)
  expect_equal(set$bioavailability_PO, 1)
  big <- bictegravir(135, 170, 20, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(big$cl1 * 60, clOf(135, 20))
  kid <- bictegravir(30, 140, 10, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(kid$cl1 * 60, clOf(30, 18))     # age held at 18
})

test_that("switch on: the weight term at the pharmacokinetic weight, V anchored", {
  ffm <- function(w, h, a, male = TRUE) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) *
    (if (male) 9270 * w / (6680 + 216 * w / (h / 100)^2) else 9270 * w / (8780 + 244 * w / (h / 100)^2))
  cohort <- cohortFactorsIndependent(list(weight = 74, height = 173, age = 51,
                                          men = 396, women = 176))
  set <- bictegravir(80, 180, 40, "male")$PK$default
  expect_equal(set$v1, 10.9 * ffm(80, 180, 40) / ffm(70, 170, 35) / cohort$volume,
               tolerance = 1e-10)
  pkW <- pkSizeFactors(80, 180, 40, "male")$pkWeight
  expect_equal(set$cl1 * 60, clOf(pkW, 40), tolerance = 1e-10)
})

test_that("pregnancy: Powis 2025's paired third-trimester ratios", {
  off <- bictegravir(70, 165, 30, "female")$PK$default
  on  <- bictegravir(70, 165, 30, "female", pregnant = TRUE)$PK$default
  expect_equal(on$cl1 / off$cl1, 2.07)
  expect_equal(on$v1 / off$v1, 1.30)
  expect_match(bictegravir(70, 165, 30, "female", pregnant = TRUE)$reference,
               "J Acquir Immune Defic Syndr 2025", fixed = TRUE)
})

test_that("the label's checks, as the header states them", {
  expect_equal(round(50 / 0.46), 109)
  expect_equal(round(log(2) * 10.9 / 0.46, 1), 16.4)
  # steady-state trough, one compartment with first-order absorption, 24 h
  ka <- 0.64; k <- 0.46 / 10.9; tau <- 24
  trough <- 50 * ka / (10.9 * (ka - k)) *
    (exp(-k * tau) / (1 - exp(-k * tau)) - exp(-ka * tau) / (1 - exp(-ka * tau)))
  expect_equal(round(trough, 2), 2.80)
  # and the engine at day 14 of Biktarvy once daily
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- withOutputTimes(seq(13 * 1440, 14 * 1440, by = 10), simulateDrugsWithCovariates(
    data.frame(Drug = "Biktarvy", Time = 0, Dose = 1, Units = "tablet PO qd",
               stringsAsFactors = FALSE),
    ev, 70, 170, 51, "male", 14 * 1440, FALSE, adjustToFFM = FALSE))
  b <- sim$bictegravir$wide
  expect_equal(approx(b$Time, b$Plasma, 14 * 1440 - 1e-6)$y, trough, tolerance = 2e-3)
})

test_that("Biktarvy is one tablet of three components, all drawn", {
  expect_true(isCombinationProduct("Biktarvy"))
  expect_identical(combinationComponents("Biktarvy"),
                   c("bictegravir", "emtricitabine", "tenofovirAlafenamide"))
  z <- expandCombinationProducts(data.frame(Drug = "Biktarvy", Time = 0, Dose = 0.6,
                                            Units = "tablet PO qd", stringsAsFactors = FALSE))
  expect_identical(z$Drug, c("bictegravir", "emtricitabine", "tenofovirAlafenamide"))
  expect_equal(z$Dose, c(30, 120, 15))        # the children's tablet
  expect_true(all(z$Units == "mg PO qd"))
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- simulateDrugsWithCovariates(
    data.frame(Drug = "Biktarvy", Time = 0, Dose = 1, Units = "tablet PO",
               stringsAsFactors = FALSE),
    ev, 70, 170, 51, "male", 2 * 1440, FALSE)
  for (d in c("bictegravir", "emtricitabine", "tenofovirAlafenamide", "tenofovir"))
    expect_gt(max(sim[[d]]$wide$Plasma), 0, label = d)
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "Biktarvy", ]
  expect_true(all(c("tablet PO", "tablet PO qd") %in% unlist(row$Units)))
  met <- lab[lab$Drug == "bictegravir", ]
  expect_true(is.na(met$Category) || met$Category == "")
})

test_that("a switch from Biktarvy to a standalone component at the same time keeps the new schedule", {
  # Devin on #1068: Biktarvy's stop, expanded after the standalone start at
  # the same time, was the last entered and cancelled the new regimen
  dt <- data.frame(Drug = c("Biktarvy", "Biktarvy", "tenofovirAlafenamide"),
                   Time = c(0, 7, 7) * 1440, Dose = c(1, 0, 25),
                   Units = c("tablet PO qd", "tablet PO qd", "mg PO qd"),
                   stringsAsFactors = FALSE)
  z <- expandCombinationProducts(dt)
  taf <- z[z$Drug == "tenofovirAlafenamide", ]
  expect_equal(taf$Dose, c(25, 25))          # the product's 0 at day 7 is dropped
  expect_true(any(z$Drug == "bictegravir" & z$Dose == 0))   # the others stop
  expect_true(any(z$Drug == "emtricitabine" & z$Dose == 0))
  ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
  sim <- simulateDrugsWithCovariates(dt, ev, 70, 170, 51, "male", 14 * 1440, FALSE)
  w <- sim$tenofovir$wide
  at <- approx(w$Time, w$Plasma, c(7, 14) * 1440)$y
  expect_gt(at[2], 0.8 * at[1])              # still dosed, not washing out
  b <- sim$bictegravir$wide
  expect_lt(approx(b$Time, b$Plasma, 14 * 1440)$y, 0.01 * approx(b$Time, b$Plasma, 7 * 1440)$y)
})

test_that("a product's stop survives a standalone row in another stream at the same time", {
  # CodeRabbit on #1068: only a standalone row in the product's own units
  # restarts the stream; a one-off dose does not end the schedule, so the
  # product's stop must be kept
  dt <- data.frame(Drug = c("Biktarvy", "Biktarvy", "tenofovirAlafenamide"),
                   Time = c(0, 7, 7) * 1440, Dose = c(1, 0, 25),
                   Units = c("tablet PO qd", "tablet PO qd", "mg PO"),
                   stringsAsFactors = FALSE)
  z <- expandCombinationProducts(dt)
  taf <- z[z$Drug == "tenofovirAlafenamide", ]
  expect_true(any(taf$Dose == 0 & taf$Units == "mg PO qd"))
  expect_true(any(taf$Dose == 25 & taf$Units == "mg PO"))
})
