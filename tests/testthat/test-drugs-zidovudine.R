# Zidovudine (R/drugs_zidovudine.R): Fauchet 2014, Table 1.  Drafted by
# Claude Code, 2026-11-30.  Expectations are computed here from the paper and
# the Retrovir label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
zdvRun <- function(dt, minutes, weight = 72, height = 164.1, age = 33, sex = "female",
                   adjustToFFM = FALSE)
  simulateDrugsWithCovariates(dt, ev, weight, height, age, sex, minutes, FALSE,
                              adjustToFFM = adjustToFFM)$zidovudine$wide
rows <- function(time, dose, units)
  data.frame(Drug = "zidovudine", Time = time, Dose = dose, Units = units,
             stringsAsFactors = FALSE)

test_that("switch off: Table 1 at every weight", {
  for (p in list(c(72, 164, 33), c(110, 180, 60), c(41, 150, 16))) {
    set <- zidovudine(p[1], p[2], p[3], "female", adjustToFFM = FALSE)$PK$default
    expect_equal(set$cl1 * 60, 131)
    expect_equal(set$v1, 188)
    expect_equal(set$ka_PO * 60, 2.86)
    expect_equal(set$bioavailability_PO, 0.56)
    expect_equal(set$cl2, 0)
  }
})

test_that("switch on: fat-free mass anchored at the source's women", {
  ffm <- function(w, h, a, male) {
    bmi <- w / (h / 100)^2
    if (male) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
    else (1.11 - 0.11 / (1 + (a / 7.1)^(-1.1))) * 9270 * w / (8780 + 244 * bmi)
  }
  anchor <- ffm(72, 164.1, 33, FALSE)
  # the cohort's typical woman gets the published values
  set <- zidovudine(72, 164.1, 33, "female")$PK$default
  expect_equal(set$cl1 * 60, 131, tolerance = 1e-10)
  expect_equal(set$v1, 188, tolerance = 1e-10)
  set <- zidovudine(90, 180, 50, "male")$PK$default
  r <- ffm(90, 180, 50, TRUE) / anchor
  expect_equal(set$v1, 188 * r, tolerance = 1e-10)
  expect_equal(set$cl1 * 60, 131 * r^0.75, tolerance = 1e-10)
})

test_that("300 mg twice daily: the source's exposure and half-life", {
  expect_equal(2 * 300 * 0.56 / 131, 2.565, tolerance = 1e-3)   # source median 2.50-2.77
  expect_equal(188 * log(2) / 131, 0.995, tolerance = 1e-3)     # source median 1 h
  w <- zdvRun(rows(0, 300, "mg PO bid"), 4 * 1440)
  d <- w$Time >= 3 * 1440 & w$Time <= 4 * 1440
  auc <- sum(diff(w$Time[d]) * (head(w$Plasma[d], -1) + tail(w$Plasma[d], -1)) / 2) / 60
  expect_equal(auc, 2 * 300 * 0.56 / 131, tolerance = 2e-3)
})

test_that("the labour infusion reaches the plateau of Figure 3A", {
  w <- zdvRun(rows(c(0, 60), c(2, 1), c("mg/kg/hr", "mg/kg/hr")), 12 * 60)
  expect_equal(tail(w$Plasma, 1), 72 / 131, tolerance = 1e-3)    # 0.55 mg/L
  # the loading hour: one compartment, 144 mg/h for 1 h
  k <- 131 / 188
  at1h <- approx(w$Time, w$Plasma, 60)$y
  expect_equal(at1h, 144 / 131 * (1 - exp(-k)), tolerance = 1e-4)
})

test_that("against the Retrovir label, Table 7", {
  set <- zidovudine(72, 164.1, 33, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(set$cl1 * 60 / 72, 1.6, tolerance = 0.15)   # label 1.6 +/- 0.6 L/h/kg
  expect_lt(abs(set$v1 / 72 - 1.6), 1.1)                   # label 1.6 +/- 0.6 L/kg; model 2.6
  expect_equal(set$bioavailability_PO, 0.64, tolerance = 0.15)
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "zidovudine", ]
  expect_setequal(unlist(row$Units), c("mg", "mg/kg", "mg/hr", "mg/kg/hr", "mg PO",
                                       "mg PO bid", "mg PO tid", "mg/kg PO",
                                       "mg/kg PO bid", "mg/kg PO tid", "mg/kg PO qid", "mg/kg PO q4h",
                                       "mg/m2 PO", "mg/m2 PO bid", "mg/m2 PO tid"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
})
