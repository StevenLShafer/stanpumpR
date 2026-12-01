# Adalimumab (R/drugs_adalimumab.R), Kang 2020 phase 3, no antidrug antibodies.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 3 at 70 kg and the reference albumin, switch off", {
  p <- getDrugPK("adalimumab", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(p$cl1 * 60, 0.0244 * 0.560, tolerance = 1e-12)
  expect_equal(p$v1, 2.96)
  expect_equal(p$v2, 4.27)
  expect_equal(p$cl2 * 60, 0.0766, tolerance = 1e-12)
  expect_equal(p$ka_RA * 60, 0.0117, tolerance = 1e-6)
  expect_equal(p$bioavailability_RA, 1)
})

test_that("the weight terms, as fitted", {
  a <- getDrugPK("adalimumab", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  b <- getDrugPK("adalimumab", 140, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(b$cl1 / a$cl1, 2^0.75, tolerance = 1e-12)
  expect_equal(b$cl2 / a$cl2, 2^0.75, tolerance = 1e-12)
  expect_equal(b$v1 / a$v1, 2, tolerance = 1e-12)
  expect_equal(b$v2 / a$v2, 2, tolerance = 1e-12)
  # switch on: the same terms at the pharmacokinetic weight
  s <- pkSizeFactors(95, 160, 60, "female", TRUE)
  c <- getDrugPK("adalimumab", 95, 160, 60, "female")$PK$default
  expect_equal(c$v1, 2.96 * s$pkWeight / 70, tolerance = 1e-12)
  expect_equal(c$cl1 * 60, 0.0244 * 0.560 * (s$pkWeight / 70)^0.75, tolerance = 1e-12)
})

test_that("albumin on clearance, held to the studied 32-52 g/L", {
  ref <- getDrugPK("adalimumab", 70, 170, 35, "male")$PK$default$cl1
  at  <- function(a) getDrugPK("adalimumab", 70, 170, 35, "male", albumin = a)$PK$default$cl1
  expect_equal(at(4.3), ref, tolerance = 1e-12)
  expect_equal(at(3.5) / ref, (35 / 43)^-0.693, tolerance = 1e-12)
  expect_equal(at(1.0), at(3.2))
  expect_equal(at(6.0), at(5.2))
  expect_true("adalimumab" %in% patientFieldReaders("albumin"))
})

test_that("the zero-order fill of the depot over D1", {
  X <- getDrugPK("adalimumab", 70, 170, 35, "male")
  expect_equal(X$zeroOrderSC$into, "depot")
  expect_equal(X$zeroOrderSC$duration, 2.82 * 60)
})

test_that("40 mg q2wk: the label's trough with methotrexate and a half-life of about 2 weeks", {
  p <- getDrugPK("adalimumab", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "adalimumab", Time = 0, Dose = 40, Units = "mg SC q2wk"),
    events, 70, 170, 35, "male", 26 * 7 * 1440, FALSE, adjustToFFM = FALSE)$adalimumab$wide
  trough <- r$Plasma[which.min(abs(r$Time - 26 * 7 * 1440))]
  expect_equal(trough, 6.99, tolerance = 0.01)
  expect_gt(trough, 6); expect_lt(trough, 10)   # label 8-9 mcg/mL with methotrexate
  k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2
  s <- k10 + k12 + k21
  beta <- (s - sqrt(s^2 - 4 * k10 * k21)) / 2
  expect_equal(log(2) / beta / 1440, 16.3, tolerance = 0.01)
})

test_that("a single dose matches an independent matrix-exponential solution", {
  p <- getDrugPK("adalimumab", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "adalimumab", Time = 0, Dose = 40, Units = "mg SC"),
    events, 70, 170, 35, "male", 28 * 1440, FALSE, adjustToFFM = FALSE)$adalimumab$wide
  ka <- p$ka_RA; D1 <- 2.82 * 60
  A <- rbind(c(-ka, 0, 0),
             c(ka, -(p$cl1 + p$cl2) / p$v1, p$cl2 / p$v2),
             c(0, p$cl2 / p$v1, -p$cl2 / p$v2))
  expA <- function(t) { e <- eigen(A); Re(e$vectors %*% diag(exp(e$values * t)) %*% solve(e$vectors)) }
  b <- c(40 / D1, 0, 0)
  x1 <- solve(A, (expA(D1) - diag(3)) %*% b)          # at the end of the fill
  ref <- vapply(r$Time, function(t) {
    x <- if (t <= D1) solve(A, (expA(t) - diag(3)) %*% b) else expA(t - D1) %*% x1
    x[2] / p$v1
  }, numeric(1))
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-6)
  # the label's single 40 mg dose in healthy subjects: Cmax 4.7 +/- 1.6 at 5.5 days
  expect_gt(max(r$Plasma), 3); expect_lt(max(r$Plasma), 6.5)
})

test_that("units, category, no band", {
  d <- getDrugDefaults("adalimumab")
  expect_equal(d$Units[[1]], c("mg SC", "mg SC qwk", "mg SC q2wk"))
  expect_equal(d$Category, "Other")
  PK <- adalimumab(70, 170, 35, "male")
  expect_equal(c(PK$lowerTypical, PK$typical, PK$upperTypical), c(0, 0, 0))
  expect_equal(PK$tPeak, 0)
})
