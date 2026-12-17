# polymyxinB: Tang 2023 (intravenous, ICU adults); see R/drugs_polymyxinB.R.

test_that("Table 2 with the switch off: the published values", {
  pk <- polymyxinB(80, 175, 40, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(c(pk$cl1 * 60, pk$v1, pk$cl2 * 60, pk$v2), c(1.56, 12.5, 2.41, 29.9))
  expect_equal(pk$cl3, 0)
})

test_that("anchored at the cohort: its typical man and woman get close to the published values", {
  m <- polymyxinB(55, 165, 65, "male")$PK$default
  w <- polymyxinB(55, 154, 65, "female")$PK$default
  # the cohort factor is the geometric mean, weighted 76 men : 29 women
  expect_equal(exp((76 * log(m$cl1 * 60 / 1.56) + 29 * log(w$cl1 * 60 / 1.56)) / 105), 1,
               tolerance = 1e-8)
  expect_equal(exp((76 * log(m$v1 / 12.5) + 29 * log(w$v1 / 12.5)) / 105), 1, tolerance = 1e-8)
})

test_that("the reference man, and Sandri 2013's total-weight clearance", {
  pk <- polymyxinB(70, 170, 35, "male")$PK$default
  expect_equal(round(pk$cl1 * 60, 2), 1.86)
  expect_equal(round(0.0276 * 55, 2), 1.52)                 # Sandri at Tang's median 55 kg
  expect_true(abs(pk$cl1 * 60 / (0.0276 * 70) - 1) < 0.05)   # within 5% at 70 kg
})

test_that("finite for extreme patients", {
  expect_true(all(is.finite(unlist(polymyxinB(3, 50, 0, "female")$PK$default))))
  expect_true(all(is.finite(unlist(polymyxinB(250, 200, 90, "male")$PK$default))))
})

test_that("library row, threshold 4.8 mg/L total, no band, pregnancy unknown", {
  x <- polymyxinB(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC, x$tPeak), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "polymyxinB", ]
  expect_equal(r$Category, "Antibiotics")
  expect_equal(r$endCe, 4.8)
  expect_true(all(c("mg", "mg/kg bid") %in% unlist(r$Units)))
  m <- antibioticMic("polymyxinB")
  expect_equal(c(m$MIC, m$FreeFraction), c(2, 0.42))
  expect_true("polymyxinB" %in% antibioticNoBands()$Drug)
  reg <- pregnancyRegistry()
  expect_equal(reg$group[reg$drug == "polymyxinB"], "unknown")
})

test_that("the help page does not call the anchored reference man unchanged (Devin's QA of #1134)", {
  h <- as.character(helpDrugPageHTML("polymyxinB"))
  expect_false(grepl("reference man is unchanged", h, fixed = TRUE))
  expect_true(grepl("typical patient of its source", h, fixed = TRUE))
  expect_true(grepl("reference man is unchanged", as.character(helpDrugPageHTML("moxifloxacin")), fixed = TRUE))
})
