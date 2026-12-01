# Darunavir (R/drugs_darunavir.R): Stillemans 2021, Table 2 (merged set), with
# the covariate coding of Stillemans 2021 (Clin Pharmacokinet).  Drafted by
# Claude Code, 2026-12-01.  Expectations are computed here from the papers and
# the Prezista label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
drvRun <- function(dt, minutes, weight = 73, height = 176.7, age = 55, sex = "male",
                   adjustToFFM = FALSE)
  simulateDrugsWithCovariates(dt, ev, weight, height, age, sex, minutes, FALSE,
                              adjustToFFM = adjustToFFM)$darunavir$wide
rows <- function(time, dose, units)
  data.frame(Drug = "darunavir", Time = time, Dose = dose, Units = units,
             stringsAsFactors = FALSE)

# CL/F 12.4 L/h for a male CYP3A5 expressor, x (1 - 0.126) for the *3/*3
# non-expressor the model holds, x (1 - 0.151) in women; V/F 147 L; ka 0.724 /h
clMan <- 12.4 * (1 - 0.126)
clWoman <- clMan * (1 - 0.151)

test_that("switch off: Table 2's merged set, with the sex term", {
  for (p in list(c(73, 176.7, 55), c(120, 185, 70), c(45, 150, 20))) {
    man <- darunavir(p[1], p[2], p[3], "male", adjustToFFM = FALSE)$PK$default
    woman <- darunavir(p[1], p[2], p[3], "female", adjustToFFM = FALSE)$PK$default
    expect_equal(man$cl1 * 60, clMan)
    expect_equal(woman$cl1 * 60, clWoman)
    expect_equal(man$v1, 147)
    expect_equal(woman$v1, 147)
    expect_equal(man$ka_PO * 60, 0.724)
    expect_equal(man$bioavailability_PO, 1)
    expect_equal(man$cl2, 0)
  }
  expect_equal_rounded(10.8376, clMan)
  expect_equal_rounded(9.2011224, clWoman)
})

test_that("switch on: fat-free mass anchored at the source's cohort", {
  ffm <- function(w, h, a, male) {
    bmi <- w / (h / 100)^2
    if (male) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
    else (1.11 - 0.11 / (1 + (a / 7.1)^(-1.1))) * 9270 * w / (8780 + 244 * bmi)
  }
  # the cohort: learning set 85 men and 42 women at 55 y, validation set 105
  # men and 59 women at 48 y, all at 73 kg, at NCD-RisC's Belgian heights
  men <- c(log(ffm(73, 176.7, 55, TRUE)) * 85, log(ffm(73, 176.9, 48, TRUE)) * 105)
  women <- c(log(ffm(73, 163.2, 55, FALSE)) * 42, log(ffm(73, 163.4, 48, FALSE)) * 59)
  anchorMan <- exp(sum(men) / 190)
  anchorWoman <- exp(sum(women) / 101)
  anchorAll <- exp((sum(men) + sum(women)) / 291)

  set <- darunavir(90, 180, 40, "male")$PK$default
  f <- ffm(90, 180, 40, TRUE)
  expect_equal(set$v1, 147 * f / anchorAll, tolerance = 1e-10)
  expect_equal(set$cl1 * 60, clMan * (f / anchorMan)^0.75, tolerance = 1e-10)

  set <- darunavir(60, 160, 30, "female")$PK$default
  f <- ffm(60, 160, 30, FALSE)
  expect_equal(set$v1, 147 * f / anchorAll, tolerance = 1e-10)
  expect_equal(set$cl1 * 60, clWoman * (f / anchorWoman)^0.75, tolerance = 1e-10)
})

test_that("800 mg once daily at steady state: AUC 800 / CL/F, against the source and the label", {
  dt <- rows(0, 800, "mg PO qd")
  day <- 24 * 60
  out <- drvRun(dt, 15 * day)
  last <- out[out$Time >= 14 * day & out$Time <= 15 * day, ]
  auc <- sum(diff(last$Time) * (head(last$Plasma, -1) + tail(last$Plasma, -1)) / 2) / 60
  expect_equal(auc, 800 / clMan, tolerance = 2e-3)        # 73.8 mg.h/L
  # Stillemans 2021 (Clin Pharmacokinet), Table 4: median 76.2 mg.h/L;
  # the Prezista label, Table 11: median 87.9 and 87.8 (ritonavir)
  expect_lt(abs(auc / 76.2 - 1), 0.05)
  expect_lt(auc, 87.8)
  outW <- drvRun(dt, 15 * day, height = 163.2, sex = "female")
  lastW <- outW[outW$Time >= 14 * day & outW$Time <= 15 * day, ]
  aucW <- sum(diff(lastW$Time) * (head(lastW$Plasma, -1) + tail(lastW$Plasma, -1)) / 2) / 60
  expect_equal(aucW, 800 / clWoman, tolerance = 2e-3)     # 86.9 mg.h/L
  # half-life 147 ln 2 / 10.84 = 9.4 h (the label: about 15 h)
  expect_equal_rounded(9.4019, 147 * log(2) / clMan, tolerance = 1e-4)
})

test_that("the library row", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "darunavir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO qd", "mg PO bid",
                                       "mg/kg PO", "mg/kg PO qd", "mg/kg PO bid"))
  expect_identical(row$Concentration.Units, "mcg")
  expect_identical(row$Category, "Other")
})
