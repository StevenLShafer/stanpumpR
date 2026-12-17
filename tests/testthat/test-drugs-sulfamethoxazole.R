# Sulfamethoxazole (R/drugs_sulfamethoxazole.R), a component of Bactrim,
# Leegwater 2024.  The product is tested in test-drugs-trimethoprim.R.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 3 at eGFR 68, with the switch off", {
  scr <- uniroot(function(s) egfrCKDEPI2009(58, "male", s) - 68, c(0.5, 3), tol = 1e-12)$root
  p <- getDrugPK("sulfamethoxazole", 90, 180, 58, "male", adjustToFFM = FALSE,
                 creatinine = scr)$PK$default
  expect_equal(p$cl1 * 60, 0.97, tolerance = 1e-6)
  expect_equal(p$v1, 37.0, tolerance = 1e-9)
  expect_equal(p$ka_PO * 60, 0.978)
  expect_equal(p$bioavailability_PO, 1)
  q <- getDrugPK("sulfamethoxazole", 90, 180, 58, "male", adjustToFFM = FALSE,
                 creatinine = 2 * scr)$PK$default
  expect_equal(q$cl1 / p$cl1, (egfrCKDEPI2009(58, "male", 2 * scr) / 68)^0.27,
               tolerance = 1e-9)
})

test_that("800 mg by mouth matches the closed form", {
  p <- getDrugPK("sulfamethoxazole", 70, 170, 35, "male")$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "Bactrim", Time = 0, Dose = 160, Units = "mg PO"),
    events, 70, 170, 35, "male", 48 * 60, FALSE)$sulfamethoxazole$wide
  ka <- p$ka_PO; k <- p$cl1 / p$v1; t <- r$Time
  ref <- 800 * ka / (p$v1 * (ka - k)) * (exp(-k * t) - exp(-ka * t))
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-6)
  # the help page: CL 1.1 L/h and a half-life of 23 h for the reference man
  expect_equal(p$cl1 * 60, 1.10, tolerance = 0.01)
  expect_equal(log(2) / (p$cl1 / p$v1) / 60, 23.2, tolerance = 0.01)
})

test_that("pregnancy: the eGFR x 1.5 with a blank creatinine", {
  a <- getDrugPK("sulfamethoxazole", 70, 165, 30, "female")$PK$default
  b <- getDrugPK("sulfamethoxazole", 70, 165, 30, "female", pregnant = TRUE)$PK$default
  expect_equal(b$cl1 / a$cl1, 1.5^0.27, tolerance = 1e-12)
})
