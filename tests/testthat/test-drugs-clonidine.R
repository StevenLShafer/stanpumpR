# Clonidine (R/drugs_clonidine.R), Davies 1977 with Keranen 1978's absorption.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("the mean of the five subjects' fits returns the paper's mean CL and Vdss", {
  p <- clonidineTypicalPerKg()
  expect_equal(p[["cl1"]] * 1000, 3.048, tolerance = 1e-9)   # mL/min/kg; printed 3.05
  expect_equal(p[["v1"]] + p[["v2"]], 2.094, tolerance = 1e-9) # L/kg; printed 2.09
  expect_equal(p[["v1"]], 0.508, tolerance = 1e-9)
  expect_equal(p[["cl2"]], mean(c(0.151 * 0.36, 0.049 * 0.67, 0.045 * 0.44,
                                  0.267 * 0.23, 0.012 * 0.84)), tolerance = 1e-12)
})

test_that("per kilogram: total weight off, the pharmacokinetic weight on", {
  off <- getDrugPK("clonidine", 90, 180, 50, "male", adjustToFFM = FALSE)$PK$default
  crcl <- creatinineClearanceCG(90, 50, "male", 0.9)
  expect_equal(off$cl1, 0.001228 * 90 + 0.00182 * 71.62 * crcl / 119.3667, tolerance = 1e-6)
  expect_equal(off$v2, 1.586 * 90, tolerance = 1e-9)
  w <- pkSizeFactors(90, 180, 50, "male", TRUE)$pkWeight
  on <- getDrugPK("clonidine", 90, 180, 50, "male")$PK$default
  expect_equal(on$v1, 0.508 * w, tolerance = 1e-9)
  expect_equal(on$ka_PO * 60, log(2) / 0.6)
  expect_equal(on$bioavailability_PO, 0.752 * 230.09 / 266.55, tolerance = 1e-12)
  expect_equal(on$tlag_PO, 0)
})

test_that("300 mcg by mouth: an independent integration, and the help page's numbers", {
  w <- 71.6
  p <- getDrugPK("clonidine", w, 175, 32, "male", adjustToFFM = FALSE)$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "clonidine", Time = 0, Dose = 300, Units = "mcg PO"),
    events, w, 175, 32, "male", 24 * 60, FALSE, adjustToFFM = FALSE)$clonidine$wide
  # depot -> V1 <-> V2 by RK4, in minutes, ng/mL = mcg/L
  ka <- p$ka_PO; k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2
  f <- function(A) c(-ka * A[1], ka * A[1] - (k10 + k12) * A[2] + k21 * A[3],
                     k12 * A[2] - k21 * A[3])
  A <- c(300 * p$bioavailability_PO, 0, 0); t <- 0; h <- 0.05
  ref <- numeric(nrow(r))
  for (j in seq_len(nrow(r))) {
    span <- r$Time[j] - t; n <- max(1, ceiling(span / h))
    if (span > 0) for (i in seq_len(n)) {
      dt <- span / n
      k1 <- f(A); k2 <- f(A + dt / 2 * k1); k3 <- f(A + dt / 2 * k2); k4 <- f(A + dt * k3)
      A <- A + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    }
    t <- r$Time[j]; ref[j] <- A[2] / p$v1
  }
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-5)
  expect_equal(approx(r$Time, r$Plasma, 60)$y, 1.09, tolerance = 0.01)
  k10h <- k10 * 60; k12h <- k12 * 60; k21h <- k21 * 60; a <- k10h + k12h + k21h
  expect_equal(log(2) / ((a - sqrt(a^2 - 4 * k10h * k21h)) / 2), 8.33, tolerance = 0.002)
})

test_that("pregnancy: clearance x 1.80 (Buchanan 2009), nothing else", {
  a <- getDrugPK("clonidine", 70, 165, 30, "female")$PK$default
  b <- getDrugPK("clonidine", 70, 165, 30, "female", pregnant = TRUE)$PK$default
  expect_equal(b$cl1 / a$cl1, 440 / 245, tolerance = 1e-12)
  expect_equal(c(b$v1, b$v2, b$cl2), c(a$v1, a$v2, a$cl2))
})

test_that("units, category and the label's band", {
  d <- getDrugDefaults("clonidine")
  expect_equal(d$Units[[1]], c("mcg PO", "mcg PO bid", "mcg PO tid"))
  expect_equal(d$Category, "Antihypertensives")
  PK <- clonidine(70, 170, 35, "male")
  expect_equal(c(PK$lowerTypical, PK$typical, PK$upperTypical), c(0.2, 1.1, 2.0))
  expect_equal(PK$tPeak, 0)
})

test_that("the renal term: Davies's mean man is his mean, the renal 60% follows Cockcroft-Gault", {
  # Table I's mean man (71.62 kg, 32 years) at an assumed creatinine of 0.9 mg/dL
  d <- clonidine(71.62, 175, 32, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(d$cl1 * 1000 / 71.62, 3.048, tolerance = 1e-9)
  expect_equal(creatinineClearanceCG(71.62, 32, "male", 0.9), 119.37, tolerance = 1e-4)
  # the non-renal 1.228 mL/min/kg is all that is left with no renal function
  expect_equal(clonidineClearance(70, 0) * 1000 / 70, 3.048 - 1.82, tolerance = 1e-9)
  # a creatinine clearance of about 12 mL/min: 47% of normal, half-life about 17.5 h
  ref <- clonidine(70, 170, 35, "male")
  low <- clonidine(70, 170, 35, "male", creatinine = 8.6)
  expect_equal(low$PK$default$cl1 / ref$PK$default$cl1, 0.471, tolerance = 0.002)
  terminal <- function(p) {
    k10 <- p$cl1 / p$v1; k12 <- p$cl2 / p$v1; k21 <- p$cl2 / p$v2; a <- k10 + k12 + k21
    log(2) / ((a - sqrt(a^2 - 4 * k10 * k21)) / 2) / 60
  }
  expect_equal(terminal(low$PK$default), 17.5, tolerance = 0.005)
  expect_equal(c(low$PK$default$v1, low$PK$default$v2, low$PK$default$cl2),
               c(ref$PK$default$v1, ref$PK$default$v2, ref$PK$default$cl2))
  expect_match(ref$reference, "serum creatinine assumed normal", fixed = TRUE)
  # getDrugPK passes the Patient Profile's creatinine
  expect_equal(getDrugPK("clonidine", 70, 170, 35, "male", creatinine = 8.6)$PK$default$cl1,
               low$PK$default$cl1)
})
