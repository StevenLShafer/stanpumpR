# ciprofloxacin: Guo 2022 (intravenous, ICU adults); see R/drugs_ciprofloxacin.R.

test_that("Equations 3-6 and Table 2, switch off", {
  egfr <- egfrMDRD(67, "male", adultEquivalentCreatinine(1.1, 67, "male"))
  pk <- ciprofloxacin(80, 175, 67, "male", adjustToFFM = FALSE, creatinine = 1.1)$PK$default
  w <- 80 / 70
  expect_equal(pk$cl1 * 60, 14.7 * w^0.75 * (1 + 0.008 * (egfr - 58.64)))
  expect_equal(pk$v1, 61.2 * w)
  expect_equal(pk$cl2 * 60, 44.9 * w^0.75)
  expect_equal(pk$v2, 71.6 * w)
  expect_equal(pk$cl3, 0)
})

test_that("the reference man: eGFR 96, CL 19.1 L/h, 65% above the label's 31.5 L/h exposure", {
  pk <- ciprofloxacin(70, 170, 35, "male")$PK$default
  expect_equal_rounded(pk$cl1 * 60, 19.1, 1)
  # label: 400 mg q12h, AUC0-24 25.4 mg h/L at steady state
  expect_equal_rounded(800 / 25.4 / (pk$cl1 * 60), 1.65, 2)
})

test_that("the switch: weight terms on the pharmacokinetic weight on, total weight off", {
  w <- pkSizeFactors(120, 170, 40, "male", TRUE)$pkWeight
  expect_equal(ciprofloxacin(120, 170, 40, "male")$PK$default$v1, 61.2 * w / 70)
  expect_equal(ciprofloxacin(120, 170, 40, "male", FALSE)$PK$default$v1, 61.2 * 120 / 70)
})

test_that("pregnancy raises the eGFR 1.5-fold only with the creatinine blank", {
  a <- ciprofloxacin(70, 165, 30, "female")$PK$default$cl1
  b <- ciprofloxacin(70, 165, 30, "female", pregnant = TRUE)$PK$default$cl1
  egfr <- egfrMDRD(30, "female", adultEquivalentCreatinine(NULL, 30, "female"))
  expect_equal(b / a, (1 + 0.008 * (1.5 * egfr - 58.64)) / (1 + 0.008 * (egfr - 58.64)))
  expect_equal(ciprofloxacin(70, 165, 30, "female", creatinine = 0.7, pregnant = TRUE)$PK$default$cl1,
               ciprofloxacin(70, 165, 30, "female", creatinine = 0.7)$PK$default$cl1)
})

test_that("finite for extreme patients", {
  for (cr in list(NULL, 0.1, 15))
    expect_true(all(is.finite(unlist(ciprofloxacin(3, 50, 0, "female", creatinine = cr)$PK$default))))
  expect_true(ciprofloxacin(70, 170, 90, "male", creatinine = 15)$PK$default$cl1 > 0)
})

test_that("library row, threshold 0.71 mg/L total, no band, IV only", {
  x <- ciprofloxacin(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC, x$tPeak), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "ciprofloxacin", ]
  expect_equal(r$Category, "Antibiotics")
  expect_equal(r$endCe, 0.71)
  expect_false(any(grepl("PO", unlist(r$Units))))
  m <- antibioticMic("ciprofloxacin")
  expect_equal(c(m$MIC, m$FreeFraction), c(0.5, 0.70))
  expect_equal(round(antibioticPlottedConcentration("ciprofloxacin", 0.5), 2), 0.71)
  expect_true("ciprofloxacin" %in% antibioticNoBands()$Drug)
  reg <- pregnancyRegistry()
  expect_equal(reg$gfr_factor[reg$drug == "ciprofloxacin"], 1.5)
})
