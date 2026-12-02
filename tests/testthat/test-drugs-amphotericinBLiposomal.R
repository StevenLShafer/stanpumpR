# amphotericinBLiposomal: Hope 2012 (AmBisome); see R/drugs_amphotericinBLiposomal.R.

# Hope's catenary system, solved independently by matrix exponential.
hopeCatenaryBolus <- function(t, dose = 1) {
  p <- list(v = 20.61, k12 = 1.94, k21 = 15.34, cl = 1.60, k23 = 11.35, k32 = 5.69)
  a <- matrix(c(-(p$cl / p$v + p$k12), p$k21, 0,
                p$k12, -(p$k21 + p$k23), p$k32,
                0, p$k23, -p$k32), 3, byrow = TRUE)
  sapply(t, function(tt) (expmPade(a * tt) %*% c(dose, 0, 0))[1] / p$v)
}

test_that("the mammillary equivalent gives Hope's catenary curve", {
  pk <- amphotericinBLiposomal(80, 175, 40, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(pk$v1, 20.61, tolerance = 1e-8)
  expect_equal(pk$cl1 * 60, 1.60, tolerance = 1e-8)
  expect_equal(pk$v1 + pk$v2 + pk$v3,
               20.61 * (1 + 1.94 / 15.34 * (1 + 11.35 / 5.69)), tolerance = 1e-8)
  # the mammillary bolus response against the catenary one
  k10 <- pk$cl1 / pk$v1; k12 <- pk$cl2 / pk$v1; k21 <- pk$cl2 / pk$v2
  k13 <- pk$cl3 / pk$v1; k31 <- pk$cl3 / pk$v3
  a <- matrix(c(-(k10 + k12 + k13), k21, k31,
                k12, -k21, 0,
                k13, 0, -k31), 3, byrow = TRUE)
  t <- c(0.5, 2, 10, 60, 240, 1440, 4320)
  mam <- sapply(t, function(tt) (expmPade(a * tt) %*% c(100, 0, 0))[1] / pk$v1)
  expect_equal(mam, hopeCatenaryBolus(t / 60, 100), tolerance = 1e-8)
})

test_that("anchored at the cohort: its typical man and woman get the published values", {
  m <- amphotericinBLiposomal(68, 170, 37, "male")$PK$default
  w <- amphotericinBLiposomal(68, 158, 37, "female")$PK$default
  expect_equal(exp((22 * log(m$cl1 * 60 / 1.60) + 8 * log(w$cl1 * 60 / 1.60)) / 30), 1,
               tolerance = 1e-8)
  expect_equal(exp((22 * log(m$v1 / 20.61) + 8 * log(w$v1 / 20.61)) / 30), 1, tolerance = 1e-8)
})

test_that("the header's checks: Figure 3B's peak and the label's 5 mg/kg", {
  run <- function(mgkg) {
    dt <- data.frame(Drug = "amphotericinBLiposomal", Time = c(0, 120),
                     Dose = c(mgkg * 68 / 2, 0), Units = "mg/hr")
    simulateDrugsWithCovariates(dt, data.frame(Time = numeric(0), Event = character(0)),
                                68, 170, 37, "male", 1440, FALSE,
                                adjustToFFM = FALSE)$amphotericinBLiposomal$wide
  }
  expect_equal(round(max(run(10)$Plasma), 1), 23.5)
  w <- run(5)
  expect_equal(round(max(w$Plasma), 1), 11.7)
  auc <- sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60
  expect_equal(round(auc), 154)
})

test_that("finite for extreme patients", {
  expect_true(all(is.finite(unlist(amphotericinBLiposomal(3, 50, 0, "female")$PK$default))))
  expect_true(all(is.finite(unlist(amphotericinBLiposomal(250, 200, 90, "male")$PK$default))))
})

test_that("library row, no band, label, pregnancy unknown", {
  x <- amphotericinBLiposomal(70, 170, 35, "male")
  expect_equal(c(x$typical, x$MEAC, x$tPeak), c(0, 0, 0))
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "amphotericinBLiposomal", ]
  expect_equal(r$Category, "Other")
  expect_equal(r$endCe, 0)
  expect_true(all(c("mg/kg", "mg/kg/hr", "mg/kg qd") %in% unlist(r$Units)))
  reg <- pregnancyRegistry()
  expect_equal(reg$group[reg$drug == "amphotericinBLiposomal"], "unknown")
})
