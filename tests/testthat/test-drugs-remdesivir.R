# Remdesivir and GS-441524 (R/drugs_remdesivir.R): Roberts 2025, Table 2 and
# the covariate equations.  Drafted by Claude Code, 2026-12-01.  Expectations
# are computed here from the paper and the Veklury label, not from the drug
# file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
day <- 1440
mwRatio <- 291.26 / 602.585
rdvRun <- function(dt, minutes, age = 70, creatinine = NULL)
  simulateDrugsWithCovariates(dt, ev, 70, 170, age, "male", minutes, FALSE,
                              adjustToFFM = FALSE, creatinine = creatinine)
rows <- function(time, dose, units)
  data.frame(Drug = "remdesivir", Time = time, Dose = dose, Units = units,
             stringsAsFactors = FALSE)
auc <- function(w, from, to) {
  s <- w$Time >= from & w$Time <= to
  sum(diff(w$Time[s]) * (head(w$Plasma[s], -1) + tail(w$Plasma[s], -1)) / 2) / 60
}

test_that("switch off: Table 2, remdesivir forming GS-441524 mole for mole", {
  for (p in list(c(70, 170, 70), c(120, 185, 40), c(45, 150, 90))) {
    pk <- getDrugPK("remdesivir", p[1], p[2], p[3], "male", adjustToFFM = FALSE)$PK$default
    expect_equal(pk$cl1 * 60, 105)
    expect_equal(pk$v1, 121)
    expect_identical(pk$metabolite$name, "remdesivirGS441524")
    set <- remdesivir(p[1], p[2], p[3], "male", adjustToFFM = FALSE)
    expect_equal(set$metabolite$kFormation, 0.9 * 105 / 121 / 60)
    expect_equal(set$metabolite$mwRatio, mwRatio)
  }
})

test_that("GS-441524: eGFR on CL/fm, age on V/fm, the age floored at 25", {
  # creatinine 1.0 mg/dL, man, 68.5 years: CKD-EPI 2021 = 142 x (1/0.9)^-1.200 x 0.9938^68.5
  egfr <- 142 * (1 / 0.9)^-1.200 * 0.9938^68.5
  m <- remdesivirGS441524(70, 170, 68.5, "male", adjustToFFM = FALSE, creatinine = 1)$PK$default
  expect_equal(m$cl1 * 60, 15.9 * (egfr / 80)^1.12, tolerance = 1e-10)
  expect_equal(m$v1, 429)
  young <- remdesivirGS441524(70, 170, 10, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(young$v1, 429 * (25 / 68.5)^-1.15)
  old <- remdesivirGS441524(70, 170, 90, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(old$v1, 429 * (90 / 68.5)^-1.15)
  expect_equal_rounded(313.4170, old$v1)
})

test_that("switch on: fat-free mass anchored at the model-building cohort", {
  ffm <- function(w, h, a, male) {
    bmi <- w / (h / 100)^2
    if (male) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
    else (1.11 - 0.11 / (1 + (a / 7.1)^(-1.1))) * 9270 * w / (8780 + 244 * bmi)
  }
  h <- 100 * sqrt(92 / 30)       # height from the median BMI
  anchor <- exp((15 * log(ffm(92, h, 69, TRUE)) + 10 * log(ffm(92, h, 69, FALSE))) / 25)
  f <- ffm(80, 180, 50, TRUE) / anchor
  pk <- remdesivir(80, 180, 50, "male")$PK$default
  expect_equal(pk$v1, 121 * f, tolerance = 1e-10)
  expect_equal(pk$cl1 * 60, 105 * f^0.75, tolerance = 1e-10)
  m <- remdesivirGS441524(80, 180, 50, "male", creatinine = 1)$PK$default
  m0 <- remdesivirGS441524(80, 180, 50, "male", adjustToFFM = FALSE, creatinine = 1)$PK$default
  expect_equal(m$v1, m0$v1 * f, tolerance = 1e-10)
  expect_equal(m$cl1, m0$cl1 * f^0.75, tolerance = 1e-10)
})

test_that("100 mg daily at steady state against the Veklury label, Table 13", {
  # GS-441524 AUCtau = 100 mg x 0.9 x mwRatio / CL/fm at the patient's eGFR
  w <- rdvRun(rows(0, 100, "mg qd"), 12 * day, creatinine = 1)
  m <- w$remdesivirGS441524$wide
  egfr <- 142 * (1 / 0.9)^-1.200 * 0.9938^70
  clm <- 15.9 * (egfr / 80)^1.12
  a <- auc(m, 10 * day, 11 * day)
  expect_equal(a, 100 * 0.9 * mwRatio / clm * 1000, tolerance = 2e-3)   # ng.h/mL
  # the label's geometric means: AUCtau 2410, Cmax 143, Ctrough 61.5 ng/mL
  expect_lt(abs(a / 2410 - 1), 0.25)
  s <- m$Time >= 10 * day & m$Time <= 11 * day
  expect_lt(abs(max(m$Plasma[s]) / 143 - 1), 0.25)
  # the trough runs about 16% above the label's at this patient's eGFR (81)
  expect_lt(abs(min(m$Plasma[s]) / 61.5 - 1), 0.25)
})

test_that("the source's own simulation: day-5 trough near 0.26 uM at eGFR 80 and 70 years", {
  # licensed regimen, 60-min infusions; a creatinine giving CKD-EPI 2021 eGFR 80 at 70
  scr <- uniroot(function(s) 142 * (s / 0.9)^-1.200 * 0.9938^70 - 80, c(0.9, 3))$root
  t <- c(0, 60, (1:4) * day, (1:4) * day + 60)
  d <- rows(t, c(200, 0, rep(100, 4), rep(0, 4)), "mg/hr")
  d <- d[order(d$Time), ]
  m <- rdvRun(d, 6 * day, creatinine = scr)$remdesivirGS441524$wide
  trough <- approx(m$Time, m$Plasma, 5 * day)$y / 291.26       # ng/mL to uM
  expect_lt(abs(trough / 0.26 - 1), 0.15)
})

test_that("remdesivir's own peak is about a quarter of the label's", {
  # 100 mg over 30 min: 200/105 x (1 - exp(-105/121 x 0.5)) mg/L
  expected <- 200 / 105 * (1 - exp(-105 / 121 * 0.5)) * 1000
  expect_equal_rounded(670.5005, expected)
  w <- rdvRun(rows(c(0, 30), c(200, 0), c("mg/hr", "mg/hr")), 120)
  expect_equal(max(w$remdesivir$wide$Plasma), expected, tolerance = 1e-3)
  expect_lt(expected / 2700, 0.3)   # label Table 13: Cmax 2700 ng/mL
})

test_that("the library rows", {
  lab <- getDrugDefaultsGlobal()
  r <- lab[lab$Drug == "remdesivir", ]
  expect_setequal(unlist(r$Units), c("mg", "mg qd", "mg/kg", "mg/kg qd", "mg/hr", "mg/kg/hr"))
  expect_identical(r$Concentration.Units, "ng")
  expect_identical(r$Category, "Other")
  m <- lab[lab$Drug == "remdesivirGS441524", ]
  expect_identical(m$Concentration.Units, "ng")
  expect_true(is.na(m$Category) || m$Category == "")
})
