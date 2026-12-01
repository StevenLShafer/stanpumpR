# Baclofen (R/drugs_baclofen.R), Vourc'h 2019.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 4 at eGFR 103 for a man like the cohort, with the switch off", {
  # a creatinine that gives eGFR 103 at 60.1 years
  scr <- uniroot(function(s) egfrCKDEPI2009(60.1, "male", s) - 103, c(0.3, 2), tol = 1e-12)$root
  p <- getDrugPK("baclofen", 80, 180, 60.1, "male", adjustToFFM = FALSE,
                 creatinine = scr)$PK$default
  expect_equal(p$cl1 * 60, 13.5, tolerance = 1e-6)
  expect_equal(p$v1, 105, tolerance = 1e-9)
  expect_equal(p$ka_PO * 60, 2.2)
  expect_equal(p$tlag_PO, 0.37 * 60)
  expect_equal(p$bioavailability_PO, 1)
})

test_that("the cohort's man takes the published volume with the switch on", {
  co <- BACLOFEN_COHORT
  p <- getDrugPK("baclofen", co$weight, co$height, co$age, "male")$PK$default
  expect_equal(p$v1, 105, tolerance = 1e-9)
  e <- egfrCKDEPI2009(co$age, "male", adultEquivalentCreatinine(NULL, co$age, "male"))
  expect_equal(p$cl1 * 60, 13.5 * (e / 103)^0.839, tolerance = 1e-9)
})

test_that("eGFR on clearance: power 0.839, the volume unchanged", {
  a <- getDrugPK("baclofen", 70, 170, 35, "male", creatinine = 1)$PK$default
  b <- getDrugPK("baclofen", 70, 170, 35, "male", creatinine = 2)$PK$default
  ratio <- (egfrCKDEPI2009(35, "male", 2) / egfrCKDEPI2009(35, "male", 1))^0.839
  expect_equal(b$cl1 / a$cl1, ratio, tolerance = 1e-12)
  expect_equal(b$v1, a$v1)
  # the help page's numbers
  expect_equal(b$cl1 * 60, 6.2, tolerance = 0.01)
  expect_equal(log(2) / (b$cl1 / b$v1) / 60, 11.4, tolerance = 0.01)
  r <- getDrugPK("baclofen", 70, 170, 35, "male")$PK$default
  expect_equal(r$cl1 * 60, 14.0, tolerance = 0.01)
  expect_equal(log(2) / (r$cl1 / r$v1) / 60, 5.05, tolerance = 0.01)
})

test_that("20 mg by mouth matches the closed form of one compartment", {
  p <- getDrugPK("baclofen", 70, 170, 35, "male")$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "baclofen", Time = 0, Dose = 20, Units = "mg PO"),
    events, 70, 170, 35, "male", 24 * 60, FALSE)$baclofen$wide
  ka <- p$ka_PO; k <- p$cl1 / p$v1; t <- pmax(r$Time - p$tlag_PO, 0)
  ref <- 20 * ka / (p$v1 * (ka - k)) * (exp(-k * t) - exp(-ka * t)) * 1000  # ng/mL
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-6)
})

test_that("pregnancy: the eGFR x 1.5 with a blank creatinine, not a measured one", {
  a <- getDrugPK("baclofen", 70, 165, 30, "female")$PK$default
  b <- getDrugPK("baclofen", 70, 165, 30, "female", pregnant = TRUE)$PK$default
  expect_equal(b$cl1 / a$cl1, 1.5^0.839, tolerance = 1e-12)
  expect_equal(b$v1, a$v1)
  m <- getDrugPK("baclofen", 70, 165, 30, "female", creatinine = 0.6,
                 pregnant = TRUE)$PK$default
  n <- getDrugPK("baclofen", 70, 165, 30, "female", creatinine = 0.6)$PK$default
  expect_equal(m$cl1, n$cl1)
})

test_that("units, category, no band", {
  d <- getDrugDefaults("baclofen")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO tid", "mg PO qid", "mg PO q4h"))
  expect_equal(d$Category, "Other")
  PK <- baclofen(70, 170, 35, "male")
  expect_equal(c(PK$lowerTypical, PK$typical, PK$upperTypical), c(0, 0, 0))
  expect_equal(PK$tPeak, 0)
})
