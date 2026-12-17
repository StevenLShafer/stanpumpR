# fosfomycin: Edwina 2023 (intravenous, healthy men); see R/drugs_fosfomycin.R.

test_that("Table 2 with the switch off", {
  egfr <- egfrDeindexed(80, 180, 40, "male", adultEquivalentCreatinine(1.0, 40, "male"))
  pk <- fosfomycin(80, 180, 40, "male", adjustToFFM = FALSE, creatinine = 1.0)$PK$default
  expect_equal(pk$cl1 * 60, 6.34 * (egfr / 120)^0.774)
  expect_equal(c(pk$v1, pk$cl2 * 60, pk$v2), c(10.2, 11.8, 9.74))
  expect_equal(pk$cl3, 0)
})

test_that("the cohort's typical man gets the published volumes", {
  pk <- fosfomycin(83.5, 181, 36.5, "male")$PK$default
  expect_equal(c(pk$v1, pk$v2, pk$cl2 * 60), c(10.2, 9.74, 11.8), tolerance = 1e-8)
})

test_that("the reference man, and the CONTEPO label's 8.5 L/h", {
  pk <- fosfomycin(70, 170, 35, "male")$PK$default
  expect_equal(round(pk$cl1 * 60, 1), 6.1)
  expect_equal(round(6000 / 734, 1), 8.2)                     # the label's 6 g AUC
  expect_true(pk$cl1 * 60 / 8.5 > 0.7 && pk$cl1 * 60 / 8.5 < 0.8)
})

test_that("pregnancy raises the eGFR 1.5-fold only with the creatinine blank", {
  a <- fosfomycin(70, 165, 30, "female")$PK$default$cl1
  b <- fosfomycin(70, 165, 30, "female", pregnant = TRUE)$PK$default$cl1
  expect_equal(b / a, 1.5^0.774)
  expect_equal(fosfomycin(70, 165, 30, "female", creatinine = 0.7, pregnant = TRUE)$PK$default$cl1,
               fosfomycin(70, 165, 30, "female", creatinine = 0.7)$PK$default$cl1)
})

test_that("finite for extreme patients", {
  for (cr in list(NULL, 0.1, 15))
    expect_true(all(is.finite(unlist(fosfomycin(3, 50, 0, "female", creatinine = cr)$PK$default))))
  expect_true(fosfomycin(70, 170, 90, "male", creatinine = 15)$PK$default$cl1 > 0)
})

test_that("library row, threshold 8 mg/L, no band, gram units", {
  x <- fosfomycin(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC, x$tPeak), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "fosfomycin", ]
  expect_equal(r$Category, "Antibiotics")
  expect_equal(r$endCe, 8)
  expect_true(all(c("g", "g tid", "mg/kg tid") %in% unlist(r$Units)))
  expect_false(any(grepl("PO", unlist(r$Units))))
  m <- antibioticMic("fosfomycin")
  expect_equal(c(m$MIC, m$FreeFraction), c(8, 1))
  expect_true("fosfomycin" %in% antibioticNoBands()$Drug)
  reg <- pregnancyRegistry()
  expect_equal(reg$gfr_factor[reg$drug == "fosfomycin"], 1.5)
})
