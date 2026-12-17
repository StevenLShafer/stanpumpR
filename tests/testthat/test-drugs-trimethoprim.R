# Trimethoprim (R/drugs_trimethoprim.R) and the product Bactrim, Leegwater 2024.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 2 at eGFR 68, with the switch off", {
  scr <- uniroot(function(s) egfrCKDEPI2009(58, "male", s) - 68, c(0.5, 3), tol = 1e-12)$root
  p <- getDrugPK("trimethoprim", 90, 180, 58, "male", adjustToFFM = FALSE,
                 creatinine = scr)$PK$default
  expect_equal(p$cl1 * 60, 4.21, tolerance = 1e-6)
  expect_equal(p$v1, 134, tolerance = 1e-9)
  expect_equal(p$ka_PO * 60, 0.337)
  expect_equal(p$bioavailability_PO, 1)
  expect_equal(p$tlag_PO, 0)
  # eGFR to the power 0.317
  q <- getDrugPK("trimethoprim", 90, 180, 58, "male", adjustToFFM = FALSE,
                 creatinine = 2 * scr)$PK$default
  ratio <- (egfrCKDEPI2009(58, "male", 2 * scr) / 68)^0.317
  expect_equal(q$cl1 / p$cl1, ratio, tolerance = 1e-9)
})

test_that("each component's own cohort takes the published volume with the switch on", {
  # trimethoprim: the 52 with trimethoprim levels, 33 men and 19 women
  co <- TRIMETHOPRIM_COHORT
  m <- getDrugPK("trimethoprim", co$weight, co$height, co$age, "male")$PK$default
  f <- getDrugPK("trimethoprim", co$weight, co$height, co$age, "female")$PK$default
  expect_equal(exp((33 * log(m$v1) + 19 * log(f$v1)) / 52), 134, tolerance = 1e-9)
  # sulfamethoxazole: all 168, 108 men and 60 women
  co <- COTRIMOXAZOLE_COHORT
  m <- getDrugPK("sulfamethoxazole", co$weight, co$height, co$age, "male")$PK$default
  f <- getDrugPK("sulfamethoxazole", co$weight, co$height, co$age, "female")$PK$default
  expect_equal(exp((108 * log(m$v1) + 60 * log(f$v1)) / 168), 37.0, tolerance = 1e-9)
})

test_that("a non-reference patient: published values with the switch off, scaled from the cohort with it on", {
  # 95 kg, 160 cm, 72-year-old woman, creatinine 1.1 mg/dL
  e <- egfrCKDEPI2009(72, "female", 1.1)
  off <- getDrugPK("trimethoprim", 95, 160, 72, "female", adjustToFFM = FALSE,
                   creatinine = 1.1)$PK$default
  expect_equal(off$v1, 134, tolerance = 1e-9)
  expect_equal(off$cl1 * 60, 4.21 * (e / 68)^0.317, tolerance = 1e-9)
  # the size factors, computed here from pkSizeFactors() and the cohort
  # rather than read back from the model
  cohort <- do.call(cohortSizeFactors, TRIMETHOPRIM_COHORT)
  f <- pkSizeFactors(95, 160, 72, "female", TRUE)
  on <- getDrugPK("trimethoprim", 95, 160, 72, "female", creatinine = 1.1)$PK$default
  expect_equal(on$v1, 134 * f$volume / cohort$volume, tolerance = 1e-9)
  expect_equal(on$cl1 * 60, 4.21 * (e / 68)^0.317 * f$clearance / cohort$clearance,
               tolerance = 1e-9)
})

test_that("Bactrim is dosed in mg of trimethoprim and draws both components", {
  expect_true(isCombinationProduct("Bactrim"))
  expect_setequal(combinationComponents("Bactrim"), c("trimethoprim", "sulfamethoxazole"))
  x <- expandCombinationProducts(data.frame(Drug = "Bactrim", Time = 0, Dose = 160,
                                            Units = "mg PO bid"))
  expect_equal(x$Dose[x$Drug == "trimethoprim"], 160)
  expect_equal(x$Dose[x$Drug == "sulfamethoxazole"], 800)
  expect_equal(unique(as.character(x$Units)), "mg PO bid")
  d <- getDrugDefaults("Bactrim")
  expect_equal(d$Category, "Antibiotics")
  expect_setequal(d$Units[[1]], COMBINATION_PRODUCTS$Bactrim$doseUnits)
})

test_that("one compartment, matched against the closed form", {
  p <- getDrugPK("trimethoprim", 70, 170, 35, "male")$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "Bactrim", Time = 0, Dose = 160, Units = "mg PO"),
    events, 70, 170, 35, "male", 48 * 60, FALSE)$trimethoprim$wide
  ka <- p$ka_PO; k <- p$cl1 / p$v1; t <- r$Time
  ref <- 160 * ka / (p$v1 * (ka - k)) * (exp(-k * t) - exp(-ka * t))
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-6)
})

test_that("the label's steady state at 160/800 mg twice daily, as the header gives it", {
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "Bactrim", Time = 0, Dose = 160, Units = "mg PO bid"),
    events, 70, 170, 35, "male", 10 * 1440, FALSE)
  avg <- function(d) {
    w <- r[[d]]$wide; i <- w$Time >= 9 * 1440
    sum(diff(w$Time[i]) * (head(w$Plasma[i], -1) + tail(w$Plasma[i], -1)) / 2) /
      diff(range(w$Time[i]))
  }
  # label: trimethoprim 1.72, sulfamethoxazole 57.4 mcg/mL unacetylated (68.0 with its metabolite)
  expect_equal(avg("trimethoprim"), 2.7, tolerance = 0.04)
  expect_equal(avg("sulfamethoxazole"), 60, tolerance = 0.04)
})

test_that("pregnancy: the eGFR x 1.5 with a blank creatinine", {
  a <- getDrugPK("trimethoprim", 70, 165, 30, "female")$PK$default
  b <- getDrugPK("trimethoprim", 70, 165, 30, "female", pregnant = TRUE)$PK$default
  expect_equal(b$cl1 / a$cl1, 1.5^0.317, tolerance = 1e-12)
  expect_equal(b$v1, a$v1)
})

test_that("no band and no effect site; each component's MIC line is its share of CLSI's 2/38", {
  PK <- trimethoprim(70, 170, 35, "male")
  expect_equal(c(PK$lowerTypical, PK$typical, PK$upperTypical), c(0, 0, 0))
  expect_equal(PK$tPeak, 0)
  # Shafer, 2026-12-12: draw the lines; the combination is tested at 1:19
  tmp <- antibioticMic("trimethoprim"); smx <- antibioticMic("sulfamethoxazole")
  expect_equal(c(tmp$MIC, smx$MIC), c(2, 38))
  expect_equal(smx$MIC / tmp$MIC, 19)
  expect_equal(c(tmp$FreeFraction, smx$FreeFraction), c(0.56, 0.30))   # the label: 44% and 70% bound
  dd <- getDrugDefaultsGlobal()
  expect_equal(dd$endCe[dd$Drug == "trimethoprim"], 3.6)
  expect_equal(dd$endCe[dd$Drug == "sulfamethoxazole"], 127)
  expect_true(all(c("trimethoprim", "sulfamethoxazole") %in% antibioticNoBands()$Drug))
})
