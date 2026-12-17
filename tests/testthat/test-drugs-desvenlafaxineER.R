# Desvenlafaxine extended-release (R/drugs_desvenlafaxineER.R), Nichols 2018,
# healthy adults' values.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("the paper's reference: 70 kg man, CrCl 110 mL/min, switch off", {
  # a creatinine giving Cockcroft-Gault 110 mL/min at 70 kg and 35 years
  scr <- (140 - 35) * 70 / (72 * 110)
  p <- getDrugPK("desvenlafaxineER", 70, 170, 35, "male", adjustToFFM = FALSE,
                 creatinine = scr)$PK$default
  # the dose term is held at 50 mg: x (50/100)^0.063 against the paper's 100 mg
  expect_equal(p$cl1 * 60 / 0.5^0.063, 19.53, tolerance = 1e-9)
  expect_equal(p$v1, 282)
  expect_equal(p$ka_PO * 60, 0.486)
  expect_equal(p$tlag_PO, 0.177 * 60)
  expect_equal(p$bioavailability_PO, 1)
  # half-life about 10 h at the reference (label: about 11 h)
  expect_equal(log(2) * 282 / 19.53, 10.0, tolerance = 0.01)
})

test_that("the parallel zero-order share", {
  X <- getDrugPK("desvenlafaxineER", 70, 170, 35, "male")
  expect_equal(X$zeroOrderSC$into, "central")
  expect_equal(X$zeroOrderSC$duration, 25.6 * 60)
  expect_equal(X$zeroOrderSC$fraction, 1 - 0.727, tolerance = 1e-12)
})

test_that("covariates: creatinine clearance on the renal part, sex, weight", {
  at <- function(...) getDrugPK("desvenlafaxineER", ..., adjustToFFM = FALSE)$PK$default
  a <- at(70, 170, 35, "male", creatinine = 1)
  b <- at(70, 170, 35, "male", creatinine = 2)
  crcl <- function(s) (140 - 35) * 70 / (72 * s)
  expect_equal(a$cl1 - b$cl1, 7.23 * (crcl(1) - crcl(2)) / 110 * 0.5^0.063 / 60, tolerance = 1e-9)
  f <- at(70, 170, 35, "female", creatinine = 1)
  expect_equal(f$cl1 / ((7.23 * 0.85 * crcl(1) / 110 + 12.3) * 0.5^0.063 / 60), 1 - 0.169,
               tolerance = 1e-9)
  h <- at(140, 170, 35, "male", creatinine = 1)
  expect_equal(h$v1 / a$v1, 2^0.872, tolerance = 1e-12)
  # with the switch on, the weight terms read the pharmacokinetic weight
  s <- pkSizeFactors(95, 160, 60, "female", TRUE)
  on <- getDrugPK("desvenlafaxineER", 95, 160, 60, "female", creatinine = 1)$PK$default
  expect_equal(on$v1, 282 * (s$pkWeight / 70)^0.872, tolerance = 1e-12)
  # and so does Cockcroft-Gault, as in the library's other CG models
  # (CodeRabbit on #1158: total weight gave a 120 kg man 12% more clearance)
  scr <- adultEquivalentCreatinine(1, 60, "female")
  cg <- creatinineClearanceCG(s$pkWeight, 60, "female", scr)
  expect_equal(on$cl1, ((7.23 * cg / 110 + 12.3) * (s$pkWeight / 70)^0.219 *
                          0.5^0.063 * (1 - 0.169)) / 60, tolerance = 1e-9)
})

test_that("pregnancy: CrCl x 1.5 with a blank creatinine only", {
  a <- getDrugPK("desvenlafaxineER", 70, 165, 30, "female")$PK$default
  b <- getDrugPK("desvenlafaxineER", 70, 165, 30, "female", pregnant = TRUE)$PK$default
  expect_gt(b$cl1, a$cl1)
  expect_equal(b$v1, a$v1)
  m <- getDrugPK("desvenlafaxineER", 70, 165, 30, "female", creatinine = 0.6, pregnant = TRUE)$PK$default
  n <- getDrugPK("desvenlafaxineER", 70, 165, 30, "female", creatinine = 0.6)$PK$default
  expect_equal(m$cl1, n$cl1)
})

test_that("50 mg once daily: the steady-state trough sits below the AGNP band's floor", {
  # 24 h after a dose, the time the band (85-380 ng/mL) is defined at; the band
  # is O-desmethylvenlafaxine in venlafaxine-treated patients (Lense 2024, via
  # Hart 2026). On the healthy volunteers' values 50 mg falls below 85 and
  # 100 mg within it; the help page says so (Devin on #1158: the test's name
  # had promised the band, its bound 30).
  trough <- function(dose) {
    r <- simulateDrugsWithCovariates(
      data.frame(Drug = "desvenlafaxineER", Time = 0, Dose = dose, Units = "mg PO qd"),
      events, 70, 170, 35, "male", 10 * 1440, FALSE)$desvenlafaxineER$wide
    r$Plasma[which.min(abs(r$Time - (10 * 1440 - 1)))]
  }
  expect_equal(trough(50), 66.8, tolerance = 0.002)
  expect_lt(trough(50), 85)
  expect_gt(trough(100), 85); expect_lt(trough(100), 380)
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "desvenlafaxineER", Time = 0, Dose = 50, Units = "mg PO qd"),
    events, 70, 170, 35, "male", 10 * 1440, FALSE)$desvenlafaxineER$wide
  # the curve is the closed form of one compartment with parallel inputs
  p <- getDrugPK("desvenlafaxineER", 70, 170, 35, "male")$PK$default
  k <- p$cl1 / p$v1; ka <- p$ka_PO; lag <- p$tlag_PO; D2 <- 25.6 * 60
  one <- function(t) {                          # one 50 mg dose at 0, ng/mL
    tf <- pmax(t - lag, 0)
    first <- 50 * 0.727 * ka / (p$v1 * (ka - k)) * (exp(-k * tf) - exp(-ka * tf))
    rate <- 50 * (1 - 0.727) / D2
    zero <- ifelse(t <= D2, rate / (p$v1 * k) * (1 - exp(-k * t)),
                   rate / (p$v1 * k) * (1 - exp(-k * D2)) * exp(-k * (t - D2)))
    (first + zero) * 1000
  }
  ref <- rowSums(sapply(0:9 * 1440, function(d) ifelse(r$Time >= d, one(r$Time - d), 0)))
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-6)
})

test_that("units, category, band", {
  d <- getDrugDefaults("desvenlafaxineER")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO qd"))
  expect_equal(d$Category, "Antidepressants")
  PK <- desvenlafaxineER(70, 170, 35, "male")
  expect_equal(c(PK$lowerTypical, PK$typical, PK$upperTypical), c(85, 230, 380))
})
