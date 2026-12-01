# Azithromycin (R/drugs_azithromycin.R), Chotsiri 2022.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 1 at 80.8 kg, with the switch off", {
  p <- getDrugPK("azithromycin", 80.8, 175, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(p$v1, p$v2, p$v3), c(451, 2510, 824), tolerance = 1e-9)
  expect_equal(c(p$cl1, p$cl2, p$cl3) * 60, c(101, 80.6, 343), tolerance = 1e-9)
  expect_equal(p$ka_PO * 60, 1.59)
  expect_equal(p$bioavailability_PO, 1)
  expect_equal(p$tlag_PO, 0)
})

test_that("allometric on weight: total weight off, the pharmacokinetic weight on", {
  off <- getDrugPK("azithromycin", 100, 180, 50, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(off$cl1 * 60, 101 * (100 / 80.8)^0.75, tolerance = 1e-9)
  expect_equal(off$v2, 2510 * 100 / 80.8, tolerance = 1e-9)
  w <- pkSizeFactors(100, 180, 50, "male", TRUE)$pkWeight
  on <- getDrugPK("azithromycin", 100, 180, 50, "male")$PK$default
  expect_equal(on$cl1 * 60, 101 * (w / 80.8)^0.75, tolerance = 1e-9)
  expect_equal(on$v1, 451 * w / 80.8, tolerance = 1e-9)
})

# The three compartments written out independently, by classical RK4
odeRef <- function(p, dose, times, h = 0.001) {
  ka <- p$ka_PO * 60
  v1 <- p$v1; v2 <- p$v2; v3 <- p$v3
  cl <- p$cl1 * 60; q1 <- p$cl2 * 60; q2 <- p$cl3 * 60
  f <- function(A) c(-ka * A[1],
                     ka * A[1] - (cl + q1 + q2) / v1 * A[2] + q1 / v2 * A[3] + q2 / v3 * A[4],
                     q1 / v1 * A[2] - q1 / v2 * A[3],
                     q2 / v1 * A[2] - q2 / v3 * A[4])
  A <- c(dose, 0, 0, 0); t <- 0; out <- numeric(length(times))
  for (j in seq_along(times)) {
    span <- times[j] - t; n <- max(1, ceiling(span / h))
    if (span > 0) for (i in seq_len(n)) {
      dt <- span / n
      k1 <- f(A); k2 <- f(A + dt / 2 * k1); k3 <- f(A + dt / 2 * k2); k4 <- f(A + dt * k3)
      A <- A + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    }
    t <- times[j]; out[j] <- A[2] / v1
  }
  out
}

test_that("500 mg: the curve matches an independent integration", {
  p <- getDrugPK("azithromycin", 70, 170, 35, "male")$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "azithromycin", Time = 0, Dose = 500, Units = "mg PO"),
    events, 70, 170, 35, "male", 24 * 60, FALSE)$azithromycin$wide
  ref <- odeRef(p, 500, r$Time / 60)
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-5)
})

test_that("the Zithromax label's numbers, as the help page gives them", {
  p <- getDrugPK("azithromycin", 70, 170, 35, "male")$PK$default
  expect_equal(p$cl1 * 60, 90.7, tolerance = 0.001)
  # the 3-day course, 1,500 mg in all: label 17.4 mcg.h/mL, model 16.5
  expect_equal(1500 / (p$cl1 * 60), 16.5, tolerance = 0.003)
  expect_equal(1500 / (p$cl1 * 60), 17.4, tolerance = 0.06)
  # 500 mg: label Cmax 0.5 mcg/mL at 2.2 h; the model peaks higher and earlier
  tt <- seq(0.3, 3, by = 0.01); fine <- odeRef(p, 500, tt)
  expect_equal(max(fine), 0.559, tolerance = 0.002)
  expect_equal(tt[which.max(fine)], 0.79)
  # AUC over 72 h: label 4.3, model 4.6
  t72 <- seq(0, 72, by = 0.05); c72 <- odeRef(p, 500, t72)
  auc <- sum(diff(t72) * (head(c72, -1) + tail(c72, -1)) / 2)
  expect_equal(auc, 4.57, tolerance = 0.005)
})

test_that("units, category, the MIC line through saturable binding, no band", {
  d <- getDrugDefaults("azithromycin")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO qd"))
  expect_equal(d$Category, "Antibiotics")
  tab <- antibioticMicTable()
  m <- tab[tab$Drug == "azithromycin", ]
  expect_equal(m$MIC, 0.25)
  expect_true(m$Saturable)
  # the one site goes through the label's two points
  bound <- function(free) m$BindingCapacity * free / (m$BindingKd + free)
  frac <- function(free) bound(free) / (free + bound(free))
  expect_equal(frac(0.02 * 0.49), 0.51, tolerance = 0.01)
  expect_equal(frac(2 * 0.93), 0.07, tolerance = 0.02)
  expect_equal(0.25 + bound(0.25), m$Threshold, tolerance = 0.01)
  expect_true("azithromycin" %in% antibioticNoBands()$Drug)
})
