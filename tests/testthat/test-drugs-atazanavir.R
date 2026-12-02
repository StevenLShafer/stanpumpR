# atazanavir: Hong 2011, boosted with ritonavir; see R/drugs_atazanavir.R.

test_that("Table 4 with ritonavir, a 70 kg man, switch off", {
  pk <- atazanavir(70, 175, 18, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(pk$cl1 * 60, 34.6 * (1 - 0.409) / 2.32)
  expect_equal(pk$v1, 266 / 2.32)
  expect_equal(pk$ka_PO * 60, 2.04)
  expect_equal(pk$tlag_PO, 0.913 * 60)
  expect_equal(pk$bioavailability_PO, 1)
  expect_equal(c(pk$cl2, pk$cl3), c(0, 0))
  # the paper's half-life with ritonavir, 9.0 h
  expect_equal(round(log(2) * pk$v1 / pk$cl1 / 60, 1), 9.0)
})

test_that("weight, sex and age terms", {
  m <- atazanavir(35, 140, 10, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(m$cl1 * 60, 34.6 * 0.5^0.6 * 0.591 / 2.32)
  expect_equal(m$v1, 266 * 0.5^0.706 / 2.32)
  expect_equal(m$ka_PO * 60, 2.04 * (10 / 18)^-0.822)
  w <- atazanavir(70, 165, 40, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(w$cl1 * 60, 34.6 * (1 - 0.115) * 0.591 / 2.32)
  # the age term is floored at the youngest patient studied
  expect_equal(atazanavir(5, 60, 0, "female")$PK$default$ka_PO,
               atazanavir(5, 60, 0.33, "female")$PK$default$ka_PO)
})

test_that("the label's check: AUC over a dosing interval at steady state", {
  pk <- atazanavir(70, 175, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(round(300 / (pk$cl1 * 60), 1), 34.0)   # label 46.1 in patients with HIV
})

test_that("finite for extreme patients", {
  expect_true(all(is.finite(unlist(atazanavir(0.5, 40, 0, "female")$PK$default))))
  expect_true(all(is.finite(unlist(atazanavir(250, 200, 90, "male")$PK$default))))
})

test_that("library row, no band, label, pregnancy unquantified", {
  x <- atazanavir(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC, x$tPeak), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "atazanavir", ]
  expect_equal(r$Category, "Other")
  expect_true(all(c("mg PO qd", "mg/kg PO qd") %in% unlist(r$Units)))
  reg <- pregnancyRegistry()
  expect_equal(reg$group[reg$drug == "atazanavir"], "unquantified")
})
