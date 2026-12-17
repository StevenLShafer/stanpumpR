# Recombinant activated factor VII, eptacog alfa (R/drugs_eptacogAlfa.R):
# Klitgaard 2006 in bleeding trauma patients.  Drafted by Claude Code,
# 2026-11-28.

noEvents <- data.frame(Time = numeric(0), Event = character(0))

halfLives <- function(cl, v1, q, v2) {
  k10 <- cl / v1; k12 <- q / v1; k21 <- q / v2
  s <- k10 + k12 + k21
  r <- c((s + sqrt(s^2 - 4 * k10 * k21)) / 2, (s - sqrt(s^2 - 4 * k10 * k21)) / 2)
  log(2) / r
}

test_that("the parameters reproduce Klitgaard's half-lives (Table 2)", {
  t <- halfLives(EPTACOG_ALFA_CL, EPTACOG_ALFA_V1, EPTACOG_ALFA_Q, EPTACOG_ALFA_V2)
  expect_equal(round(t, 1), c(0.6, 2.4))
})

test_that("the clearance equation reproduces Table 3 at 0, 20, 30 and 40 units", {
  cl <- EPTACOG_ALFA_CL * EPTACOG_ALFA_CL_RBC^(c(0, 8.7, 20, 30, 40) - EPTACOG_ALFA_RBC_REF)
  # Table 3 prints 36, 40, 47, 54, 62; the equation gives 62.5 at 40 units
  expect_true(all(abs(cl - c(36, 40, 47, 54, 62)) < 0.55))
  # and Table 3's terminal half-lives
  tb <- vapply(cl, function(x) halfLives(x, EPTACOG_ALFA_V1, EPTACOG_ALFA_Q,
                                          EPTACOG_ALFA_V2)[2], numeric(1))
  expect_equal(round(tb, 1), c(2.6, 2.4, 2.1, 1.9, 1.7))
})

test_that("the parameters are per kilogram of total weight with the switch off", {
  p <- eptacogAlfa(80, 175, 30, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(p$v1, 0.089 * 80)
  expect_equal(p$v2, 0.031 * 80)
  expect_equal(p$cl1 * 60 * 1000 / 80, 40.45)
  expect_equal(p$cl2 * 60 * 1000 / 80, 24)
})

test_that("with the switch on the 70 kg volumes and clearances scale apart", {
  size <- pkSizeFactors(120, 170, 40, "female", TRUE)
  p <- eptacogAlfa(120, 170, 40, "female")$PK$default
  expect_equal(p$v1, 0.089 * 70 * size$volume)
  expect_equal(p$v2, 0.031 * 70 * size$volume)
  expect_equal(p$cl1 * 60 * 1000, 40.45 * 70 * size$clearance)
  expect_equal(p$cl2 * 60 * 1000, 24 * 70 * size$clearance)
  # and the reference man takes the published per-kg values at 70 kg
  r <- eptacogAlfa(70, 170, 35, "male")$PK$default
  expect_equal(r$v1, 0.089 * 70)
})

test_that("the trial's regimen gives its population peak in mass", {
  # 200 mcg/kg, then 100 mcg/kg at 1 and 3 h; Klitgaard's population curve
  # peaks near 65 U/mL of FVII:C, which he equates with about 43 nM, about
  # 2150 ng/mL at the label's 50 kDa
  dt <- data.frame(Drug = "eptacogAlfa", Time = c(0, 60, 180),
                   Dose = c(200, 100, 100), Units = "mcg/kg")
  o <- simulateDrugsWithCovariates(dt, noEvents, 75, 178, 32, "male", 720, FALSE,
                                   adjustToFFM = FALSE)
  w <- o$eptacogAlfa$wide
  cmax <- max(w$Plasma)                               # ng/mL
  expect_gt(cmax, 2000)
  expect_lt(cmax, 2500)
  # the first bolus, 200 mcg/kg into 89 mL/kg, is 2247 ng/mL at time 0
  expect_equal(w$Plasma[w$Time == 0][1], 200 / 0.089, tolerance = 1e-6)
})

test_that("eptacog alfa is a reversal agent, plasma only, with no band", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "eptacogAlfa", ]
  expect_identical(row$Category, "Hemostasis and reversal")
  expect_identical(row$Concentration.Units, "ng")
  expect_equal(c(row$Lower, row$Upper, row$Typical, row$MEAC), c(0, 0, 0, 0))
  PK <- getDrugPK("eptacogAlfa", 70, 170, 35, "male")
  expect_equal(PK$tPeak, 0)
  expect_match(PK$reference, "Klitgaard")
  expect_identical(therapeuticRange("eptacogAlfa")$band_status, "not_applicable")
})

test_that("the returned parameters are pinned with the switch off and on", {
  off <- eptacogAlfa(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal_rounded(c(6.23, 2.17, 0.0471917, 0.028),
                       unname(unlist(off[c("v1", "v2", "cl1", "cl2")])), tolerance = 1e-6)
  on <- eptacogAlfa(95, 160, 72, "female", adjustToFFM = TRUE)$PK$default
  expect_equal_rounded(c(5.69218, 1.98267, 0.044102, 0.0261668),
                       unname(unlist(on[c("v1", "v2", "cl1", "cl2")])), tolerance = 1e-6)
})
