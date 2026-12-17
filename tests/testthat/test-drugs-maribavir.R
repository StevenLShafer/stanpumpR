# Maribavir (R/drugs_maribavir.R): Sun 2025, Table 2.  Drafted by Claude Code,
# 2026-12-01.  Expectations are computed here from the paper and the
# Livtencity label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))

test_that("switch off: Table 2, with the CMV factor", {
  for (w in c(40, 70, 120)) {
    m <- maribavir(w, 170, 50, "male", adjustToFFM = FALSE)$PK$default
    expect_equal(m$cl1 * 60, 3.94 * (w / 70)^0.301 * 0.678)
    expect_equal(m$v1, 17.8 * (w / 70)^0.536)
    expect_equal(m$cl2 * 60, 1.24 * (w / 70)^0.301)
    expect_equal(m$v2, 7.10 * (w / 70)^0.536)
    expect_equal(m$ka_PO * 60, 0.697 * (400 / 800)^-1.02)
    expect_equal(m$tlag_PO, 0.212 * 60)
  }
  ref <- maribavir(70, 170, 50, "male", adjustToFFM = FALSE)$PK$default
  expect_equal_rounded(c(cl = 2.67132, ka = 1.41346), c(cl = ref$cl1 * 60, ka = ref$ka_PO * 60))
})

test_that("ka by dose size, held to the 50-1600 mg studied", {
  k <- function(d) maribavir(70, 170, 50, "male", adjustToFFM = FALSE, dose = d)$PK$default$ka_PO * 60
  expect_equal(k(800), 0.697)
  expect_equal(k(200), 0.697 * (200 / 800)^-1.02)
  expect_equal(k(10), k(50))
  expect_equal(k(5000), k(1600))
  expect_true(isTRUE(maribavir(70, 170, 50, "male")$doseDependent))
})

test_that("switch on: every volume and clearance at the fat-free-mass weight", {
  w <- pkSizeFactors(110, 175, 50, "female", TRUE, legacyVolume = 1, legacyClearance = 1)$pkWeight
  m <- maribavir(110, 175, 50, "female")$PK$default
  expect_equal(c(m$cl1, m$cl2) * 60, c(3.94 * 0.678, 1.24) * (w / 70)^0.301, tolerance = 1e-10)
  expect_equal(c(m$v1, m$v2), c(17.8, 7.10) * (w / 70)^0.536, tolerance = 1e-10)
})

test_that("400 mg twice daily against Sun 2025's Table 3 and the Livtencity label", {
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "maribavir", Time = 0, Dose = 400, Units = "mg PO bid",
               stringsAsFactors = FALSE),
    ev, 70, 170, 50, "male", 4 * 1440, FALSE, adjustToFFM = FALSE)$maribavir$wide
  s <- w$Time >= 7 * 720 & w$Time <= 8 * 720
  auc <- sum(diff(w$Time[s]) * (head(w$Plasma[s], -1) + tail(w$Plasma[s], -1)) / 2) / 60
  # at steady state the AUC over a dose interval is the dose over CL/F
  expect_equal(auc, 400 / (3.94 * 0.678), tolerance = 5e-3)
  # the label's (and Table 3's) geometric means in patients with CMV:
  # AUC 142 ug.h/mL, Cmax 20.1 ug/mL
  expect_lt(abs(auc / 142 - 1), 0.10)
  expect_lt(abs(max(w$Plasma[s]) / 20.1 - 1), 0.15)
})

test_that("each dose size is its own system, and the curves add", {
  # 200 mg at 0 and 800 mg at 12 h: the sum of each dose run alone, each with
  # its own ka, so the simulator must pass each dose's size to the model
  one <- function(dose, time) simulateDrugsWithCovariates(
    data.frame(Drug = "maribavir", Time = time, Dose = dose, Units = "mg PO",
               stringsAsFactors = FALSE),
    ev, 70, 170, 50, "male", 2 * 1440, FALSE, adjustToFFM = FALSE)
  both <- simulateDrugsWithCovariates(
    data.frame(Drug = "maribavir", Time = c(0, 720), Dose = c(200, 800),
               Units = "mg PO", stringsAsFactors = FALSE),
    ev, 70, 170, 50, "male", 2 * 1440, FALSE, adjustToFFM = FALSE)
  at <- c(60, 180, 600, 780, 900, 1440, 2400)
  cp <- function(sim) stats::approx(sim$maribavir$wide$Time, sim$maribavir$wide$Plasma, at)$y
  expect_equal(cp(both), cp(one(200, 0)) + cp(one(800, 720)), tolerance = 1e-3)
  # and the 800 mg dose is absorbed more slowly than the 200 mg one: its peak
  # comes later after its own dose
  t200 <- one(200, 0)$maribavir$wide; t800 <- one(800, 0)$maribavir$wide
  expect_gt(t800$Time[which.max(t800$Plasma)], t200$Time[which.max(t200$Plasma)])
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "maribavir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
})
