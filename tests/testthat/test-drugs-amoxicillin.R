# amoxicillin: Dalla Rosa 2025 (oral, adults); see R/drugs_amoxicillin.R.

events <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))

test_that("Table 2 and the Monolix code: ABW scaling, age on CL, the absorption", {
  # 80 kg, 175 cm man of 50, switch off: ABW on total weight
  ibw <- 50 + 2.3 * (175 / 2.54 - 60)
  abw <- ibw + 0.4 * (80 - ibw)
  pk <- amoxicillin(80, 175, 50, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(pk$v1, 23.57 * abw / 66)
  expect_equal(pk$cl1 * 60, 27.01 * abw / 66 * (50 / 35.7727)^-0.67)
  expect_equal(pk$ka_PO * 60, 0.98)
  expect_equal(pk$tlag_PO, (0.39 + 1.1) * 60)
  expect_equal(pk$bioavailability_PO, 1)
  z <- amoxicillin(80, 175, 50, "male")$zeroOrderPO
  expect_equal(c(z$duration, z$fraction, z$lag), c(66, 0.49, 23.4))
  expect_equal(z$into, "central")
})

test_that("obesity: relative F 0.92 at a BMI of 30 or more", {
  expect_equal(amoxicillin(95, 170, 40, "female")$PK$default$bioavailability_PO, 0.92)
  expect_equal(amoxicillin(80, 170, 40, "female")$PK$default$bioavailability_PO, 1)
})

test_that("the age term floors at 18; children are scaled on weight", {
  a <- amoxicillin(70, 170, 10, "male", FALSE)$PK$default
  expect_equal(a$cl1 * 60, 27.01 * 70 / 66 * (18 / 35.7727)^-0.67)
  expect_equal(a$v1, 23.57 * 70 / 66)
  expect_true(all(is.finite(unlist(amoxicillin(3, 50, 0, "female")$PK$default))))
})

test_that("the switch: ABW from the pharmacokinetic weight on, total weight off", {
  w <- pkSizeFactors(120, 170, 40, "male", TRUE)$pkWeight
  on <- amoxicillin(120, 170, 40, "male")$PK$default$v1
  expect_equal(on, 23.57 * adjustedBodyWeight(w, 170, "male") / 66)
  expect_equal(amoxicillin(120, 170, 40, "male", FALSE)$PK$default$v1,
               23.57 * adjustedBodyWeight(120, 170, "male") / 66)
})

test_that("the zero-order share starts after its own lag; the AUC is dose / CL", {
  sim <- function(dt, wt = 70, ht = 170, age = 35.7727, sex = "male")
    simulateDrugsWithCovariates(dt, events, wt, ht, age, sex, 1440, FALSE)$amoxicillin$wide
  w <- sim(data.frame(Drug = "amoxicillin", Time = 0, Dose = 875, Units = "mg PO"))
  expect_true(all(w$Plasma[w$Time < 23.4 - 1e-9] == 0))
  expect_true(w$Plasma[which.min(abs(w$Time - 60))] > 0)
  set <- amoxicillin(70, 170, 35.7727, "male")$PK$default
  auc <- sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60
  expect_equal(auc, 875 / (set$cl1 * 60), tolerance = 0.01)
})

test_that("the label's 875 mg AUC and de Velde's 500 mg exposure", {
  # A patient whose ABW is the source's 66 kg, at its centring age
  ibw <- 50 + 2.3 * (175 / 2.54 - 60)
  tbw <- ibw + (66 - ibw) / 0.4
  pk <- amoxicillin(tbw, 175, 35.7727, "male", FALSE)$PK$default
  expect_equal(pk$cl1 * 60, 27.01)
  expect_equal_rounded(875 / 27.01, 32.4, 1)
  expect_true(abs(875 / 27.01 - 35.4) < 8.1)       # label, 35.4 +/- 8.1
  expect_true(abs(500 / 27.01 - 34.33 / 2) / (34.33 / 2) < 0.1)   # de Velde Table 2
})

test_that("library row, threshold 1.25 mg/L total, no band, pregnancy unchanged", {
  x <- amoxicillin(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC, x$tPeak), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "amoxicillin", ]
  expect_equal(r$Category, "Antibiotics")
  expect_equal(r$endCe, 1.25)
  expect_true(all(c("mg PO", "mg PO tid", "mg/kg PO bid") %in% unlist(r$Units)))
  m <- antibioticMic("amoxicillin")
  expect_equal(c(m$MIC, m$FreeFraction), c(1, 0.80))
  expect_equal(antibioticPlottedConcentration("amoxicillin", 1), 1.25)
  expect_true("amoxicillin" %in% antibioticNoBands()$Drug)
  reg <- pregnancyRegistry()
  expect_equal(reg$group[reg$drug == "amoxicillin"], "unchanged")
})

test_that("zeroOrderPO's lag is refused on a release into the gut and when negative", {
  X <- list(PK = list(default = list(ka_PO = 0.01)))
  expect_error(validateZeroOrderPO(list(duration = 60, lag = 5), X, "x"), "oral lag")
  expect_error(validateZeroOrderPO(list(duration = 60, into = "central", fraction = 0.5, lag = -1), X, "x"),
               "0 or more")
  expect_equal(validateZeroOrderPO(list(duration = 60, into = "central", fraction = 0.5), X, "x")$lag, 0)
})

test_that("Mellon 2020, unfitted, obese adults: within a fifth with the switch on", {
  h <- 100 * sqrt(109.3 / 40.6)
  mellonClF <- 14.6 / 0.797
  on  <- amoxicillin(109.3, h, 51.7, "female")$PK$default
  off <- amoxicillin(109.3, h, 51.7, "female", FALSE)$PK$default
  expect_equal_rounded(on$cl1 * 60 / on$bioavailability_PO / mellonClF, 1.17, 2)
  expect_equal_rounded(off$cl1 * 60 / off$bioavailability_PO / mellonClF, 1.47, 2)
  expect_equal_rounded(on$v1 / ((9.0 + 6.4) / 0.797), 1.14, 2)
})
