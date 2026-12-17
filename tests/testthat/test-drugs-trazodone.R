# trazodone: see R/drugs_trazodone.R (Oggianu 2023, Supplementary Table S2).
noEvents <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table S2 with the switch off: the published apparent parameters", {
  actual <- trazodone(70, 170, 35, "male", adjustToFFM = FALSE)
  expected <- list(
    PK = list(default = list(
      v1 = 50.8, v2 = 76.9, v3 = 1,
      cl1 = 9.86 / 60, cl2 = 31.6 / 60, cl3 = 0,
      ka_PO = 3.30 / 60, bioavailability_PO = 1, tlag_PO = 0.0787 * 60
    )),
    tPeak = 0, MEAC = 0,
    typical = 1075, upperTypical = 1500, lowerTypical = 650,
    reference = paste0(
      "Oggianu L et al., Clin Transl Sci 2023;16:606-617, Supplementary Table S2 ",
      "(23 healthy volunteers, 50 mg tablets and 30-90 mg drops): two compartments, ",
      "apparent oral, CL/F 9.86 L/h, V2/F 50.8 L, Q/F 31.6 L/h, V3/F 76.9 L, ka 3.30/h, ",
      "lag 0.0787 h; dose as labelled (trazodone hydrochloride); mCPP not carried. ",
      "Band: Hart 2026 (AGNP), 650-1500 ng/mL 12 h after a dose. ",
      "https://doi.org/10.1111/cts.13472")
  )
  expect_equal_rounded(actual, expected)
  # nothing depends on size with the switch off
  expect_equal(trazodone(120, 190, 70, "female", adjustToFFM = FALSE)$PK,
               actual$PK)
})

test_that("with the switch on, anchored at the reference man", {
  expect_equal(trazodone(70, 170, 35, "male")$PK,
               trazodone(70, 170, 35, "male", adjustToFFM = FALSE)$PK)
  size <- pkSizeFactors(120, 170, 50, "female", TRUE)
  p <- trazodone(120, 170, 50, "female")$PK$default
  expect_equal(p[c("v1", "v2", "cl1", "cl2")],
               list(v1 = 50.8 * size$volume, v2 = 76.9 * size$volume,
                    cl1 = 9.86 / 60 * size$clearance, cl2 = 31.6 / 60 * size$clearance))
  expect_equal(p$ka_PO, 3.30 / 60)
  expect_equal(p$tlag_PO, 0.0787 * 60)
})

# Table S2, written out independently, solved numerically
rk4 <- function(dose, doses = 1, tau = 0, tend = 48 * 60, h = 0.05) {
  vc <- 50.8; vp <- 76.9; cl <- 9.86 / 60; q <- 31.6 / 60
  k10 <- cl / vc; k12 <- q / vc; k21 <- q / vp; ka <- 3.30 / 60; lag <- 0.0787 * 60
  f <- function(A) c(-ka * A[1], ka * A[1] - (k10 + k12) * A[2] + k21 * A[3],
                     k12 * A[2] - k21 * A[3])
  # the grid starts at the lag, so the first dose falls exactly on a point
  tt <- c(0, seq(lag, tend, by = h))
  given <- lag + (seq_len(doses) - 1) * tau
  A <- c(0, 0, 0)
  cp <- numeric(length(tt))
  for (j in seq_along(tt)) {
    if (any(abs(tt[j] - given) < h / 2)) A[1] <- A[1] + dose
    cp[j] <- A[2] / vc * 1000
    k1 <- f(A); k2 <- f(A + h / 2 * k1); k3 <- f(A + h / 2 * k2); k4 <- f(A + h * k3)
    A <- A + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  list(t = tt, cp = cp)
}
auc <- function(t, cp) sum(diff(t) * (head(cp, -1) + tail(cp, -1)) / 2) / 60

test_that("a 50 mg tablet matches a numerical solution and the phase I study", {
  PK <- getDrugPK("trazodone", 70, 170, 35, "male", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "trazodone", Time = 0, Dose = 50, Units = "mg PO"),
               noEvents, PK, 48 * 60, FALSE)$wide
  ref <- rk4(50)
  expect_lt(max(abs(w$Plasma - approx(ref$t, ref$cp, w$Time, rule = 2)$y)) / max(ref$cp), 1e-3)
  # the header's values: peak 635 ng/mL at 0.68 h, AUC0-48 4902 ng.h/mL
  # (observed means 692 and 4970, Oggianu 2020 Table 3)
  expect_equal(max(ref$cp), 635, tolerance = 0.003)
  expect_equal(ref$t[which.max(ref$cp)] / 60, 0.676, tolerance = 0.01)
  expect_equal(auc(ref$t, ref$cp), 4902, tolerance = 0.002)
  expect_true(all(w$Plasma[w$Time < 0.0787 * 60] == 0))
  expect_true(all(is.na(w$`Effect Site`)))
})

test_that("100 mg three times daily for a week: the header's area and peak", {
  ref <- rk4(100, doses = 21, tau = 8 * 60, tend = 7 * 24 * 60, h = 0.1)
  last <- ref$t >= 6 * 24 * 60
  expect_equal(auc(ref$t[last], ref$cp[last]), 30425, tolerance = 0.003)
  expect_equal(max(ref$cp[last]), 2095, tolerance = 0.003)
  # and the package, expanding one "mg PO tid" row into its lagged repeats,
  # draws the same week (Devin on PR #1110)
  PK <- getDrugPK("trazodone", 70, 170, 35, "male", adjustToFFM = FALSE)
  w <- simCpCe(data.frame(Drug = "trazodone", Time = 0, Dose = 100, Units = "mg PO tid"),
               noEvents, PK, 7 * 24 * 60, FALSE)$wide
  expect_lt(max(abs(w$Plasma - approx(ref$t, ref$cp, w$Time, rule = 2)$y)) / max(ref$cp), 2e-3)
})

test_that("half-lives", {
  k10 <- 9.86 / 50.8; k12 <- 31.6 / 50.8; k21 <- 31.6 / 76.9
  a <- k10 + k12 + k21
  hl <- log(2) / (c(a + sqrt(a^2 - 4 * k10 * k21), a - sqrt(a^2 - 4 * k10 * k21)) / 2)
  expect_equal(hl, c(0.598, 10.07), tolerance = 0.002)
})

test_that("units: oral only, an antidepressant with the AGNP band", {
  d <- getDrugDefaults("trazodone")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO qd", "mg PO bid", "mg PO tid"))
  expect_equal(d$Category, "Antidepressants")
  expect_equal(c(d$Lower, d$Upper, d$Typical), c(650, 1500, 1075))
})
