# Losartan and EXP3174 (R/drugs_losartan.R).  Drafted by Claude Code,
# 2026-12-12.  The dispositions are re-derived here from the numbers Lo 1995
# and the FDA review of Cozaar print, by an independent closure (eigenvalues
# and a closed-form infusion, not the derivation script's matrix exponential),
# and the engine is held to an independent Runge-Kutta solution of the six
# states.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
losRun <- function(dose, units, minutes, adjustToFFM = FALSE)
  simulateDrugsWithCovariates(
    data.frame(Drug = "losartan", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", minutes, FALSE, adjustToFFM = adjustToFFM)

# The concentration at the end of a T-hour infusion of 1 mg, ng/mL, for a
# two-compartment model: the bolus exponentials integrated over the infusion.
c20 <- function(v1, v2, cl, q, T = 1 / 3) {
  k10 <- cl / v1; k12 <- q / v1; k21 <- q / v2
  a <- k10 + k12 + k21; b <- k10 * k21
  lam <- c(a + sqrt(a^2 - 4 * b), a - sqrt(a^2 - 4 * b)) / 2
  coef <- c((k21 - lam[1]) / (lam[2] - lam[1]), (k21 - lam[2]) / (lam[1] - lam[2])) / v1
  sum(coef / lam * (1 - exp(-lam * T))) / T * 1000
}
closure <- function(cl, vss, lz, target) {
  qOf <- function(v1) uniroot(function(q) {
    k10 <- cl / v1; k12 <- q / v1; k21 <- q / (vss - v1); a <- k10 + k12 + k21
    (a - sqrt(a^2 - 4 * k10 * k21)) / 2 - lz }, c(1e-8, 1e5), tol = 1e-14)$root
  v1 <- uniroot(function(v1) c20(v1, vss - v1, cl, qOf(v1)) - target,
                c(0.3, 0.99 * vss), tol = 1e-14)$root
  c(V1 = v1, V2 = vss - v1, CL = cl, Q = qOf(v1))
}

test_that("the dispositions are the closures of the printed arms", {
  h <- 60 / 1000
  # losartan: study 013 (10, 40 mg) and study 060 (26.4 mg actual), review
  # Tables 13.1 and 60.1
  los <- closure(mean(c(563, 585, 558.71)) * h, mean(c(33, 26, 46.59)),
                 mean(c(log(2) / 2.1, log(2) / 2.2, 0.2181)),
                 mean(c(594 / 10, 2501 / 40, 1452.8 / 26.4)))
  fa <- 436.905 / (436.905 + 36.461)
  exp3174 <- closure(mean(c(53.0, 48.8, 51.4, 46.93)) * h, mean(c(16.4, 10.3, 9.8, 10.33)),
                     mean(c(log(2) / 6.9, log(2) / 6.5, log(2) / 6.6, 0.1105)),
                     mean(c(1818 / (10 * fa), 7814 / (40 * fa), 14305 / (80 * fa), 3720.7 / 16.6)))
  p <- losartan(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(p$v1, p$v2, p$cl1 * 60, p$cl2 * 60), unname(los), tolerance = 2e-5)
  m <- EXP3174(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(m$v1, m$v2, m$cl1 * 60, m$cl2 * 60), unname(exp3174), tolerance = 2e-5)
  # each arm closes on its own, and its V1 is near the model's
  arm <- closure(558.71 * h, 46.59, 0.2181, 1452.8 / 26.4)
  expect_equal(unname(arm["V1"]), 8.852, tolerance = 1e-3)
  arm <- closure(46.93 * h, 10.33, 0.1105, 3720.7 / 16.6)
  expect_equal(unname(arm["V1"]), 3.787, tolerance = 1e-3)
})

test_that("switch off: the constants as derived, and the metabolite link", {
  set <- losartan(90, 180, 50, "female", adjustToFFM = FALSE)
  pk <- set$PK$default
  expect_equal(pk$ka_PO * 60, 0.6404)
  expect_equal(pk$tlag_PO, 12.99)
  expect_equal(pk$bioavailability_PO, 0.326)
  expect_identical(set$metabolite$name, "EXP3174")
  expect_equal(set$metabolite$kFormation, 0.143 * pk$cl1 / pk$v1)
  expect_equal(set$metabolite$firstPassFraction, 0.080)
  expect_equal(set$metabolite$kTransit * 60, 0.2560)
  expect_equal(set$metabolite$mwRatio, 436.905 / 461.015)
})

test_that("switch on: anchored at the sources' young men", {
  anchor <- pkSizeFactors(76.6, 177.3, 24, "male", TRUE)
  p <- pkSizeFactors(70, 170, 35, "male", TRUE)
  pk <- losartan(70, 170, 35, "male")$PK$default
  off <- losartan(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(pk$v1, off$v1 * p$volume / anchor$volume, tolerance = 1e-10)
  expect_equal(pk$cl1, off$cl1 * p$clearance / anchor$clearance, tolerance = 1e-10)
  expect_equal(pk$ka_PO, off$ka_PO)
  m <- EXP3174(70, 170, 35, "male")$PK$default
  moff <- EXP3174(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(m$v2, moff$v2 * p$volume / anchor$volume, tolerance = 1e-10)
  expect_equal(m$cl1, moff$cl1 * p$clearance / anchor$clearance, tolerance = 1e-10)
  # the cohort's own man receives the derived values
  me <- losartan(76.6, 177.3, 24, "male")$PK$default
  expect_equal(me$cl1 * 60, 34.1342, tolerance = 1e-10)
})

# An independent RK4 of depot -> losartan (2 cpt) -> transit -> EXP3174
# (2 cpt), in mg and hours, after the lag
rk4 <- function(dose, tEnd, dt = 1 / 1200) {
  V1 <- 7.2187; V2 <- 27.9780; CL <- 34.1342; Q <- 10.7503
  W1 <- 4.1095; W2 <- 7.5980; CLm <- 3.0020; Qm <- 1.1679
  ka <- 0.6404; ktr <- 0.2560; F <- 0.326; kf <- 0.143 * CL / V1; fp <- 0.080
  mw <- 436.905 / 461.015; lag <- 12.99 / 60
  f <- function(y) c(
    -ka * y[1],
    ka * F * y[1] - (CL + Q) / V1 * y[2] + Q / V2 * y[3],
    Q / V1 * y[2] - Q / V2 * y[3],
    ka * fp * y[1] + kf * y[2] - ktr * y[4],
    ktr * y[4] - (CLm + Qm) / W1 * y[5] + Qm / W2 * y[6],
    Qm / W1 * y[5] - Qm / W2 * y[6])
  n <- round((tEnd - lag) / dt)
  out <- matrix(0, n + 1, 3)
  y <- c(dose, 0, 0, 0, 0, 0)
  for (i in 0:n) {
    out[i + 1, ] <- c(lag + i * dt, y[2] / V1 * 1000, y[5] / W1 * 1000 * mw)
    k1 <- f(y); k2 <- f(y + dt / 2 * k1); k3 <- f(y + dt / 2 * k2); k4 <- f(y + dt * k3)
    y <- y + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  out
}

test_that("the engine matches an independent solution, first pass through the transit", {
  r <- losRun(50, "mg PO", 36 * 60)
  expect_setequal(names(r), c("losartan", "EXP3174"))
  ref <- rk4(50, 36)
  for (nm in c("losartan", "EXP3174")) {
    w <- r[[nm]]$wide
    col <- if (nm == "losartan") 2 else 3
    s <- w$Time >= 15 & w$Time <= 35 * 60
    at <- approx(ref[, 1] * 60, ref[, col], xout = w$Time[s])$y
    expect_lt(max(abs(w$Plasma[s] - at)), 1e-4 * max(ref[, col]), label = nm)
  }
  # nothing before the lag
  w <- r$losartan$wide
  expect_true(all(w$Plasma[w$Time < 12.99] == 0))
})

test_that("against Lo's tablet and the label's steady state", {
  r <- losRun(50, "mg PO", 72 * 60)
  auc <- function(w) sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60
  L <- r$losartan$wide; E <- r$EXP3174$wide
  # losartan's AUC, which the absorption fit was not given: Lo Table I, 476
  expect_lt(abs(auc(L) / 476 - 1), 0.02)
  # EXP3174's AUC (Lo Table I, 1915), within 5%; most of it in 72 h
  expect_lt(abs(auc(E) / 1915 - 1), 0.05)
  # the peaks: the mean curve's (Lo Figure 1, about 175 and 215 ng/mL) and
  # times (0.5-1.5 h, 4 h); the means of individual peaks (296, 249) are higher
  expect_equal(max(L$Plasma), 182, tolerance = 0.01)
  expect_equal(L$Time[which.max(L$Plasma)] / 60, 0.65, tolerance = 0.05)
  expect_equal(max(E$Plasma), 183, tolerance = 0.01)
  expect_gt(E$Time[which.max(E$Plasma)] / 60, 3.5)
  expect_lt(E$Time[which.max(E$Plasma)] / 60, 5)
  # 50 mg daily, day 7, against the label's Table 2 (224 and 442; 212 and 1685)
  s <- losRun(50, "mg PO qd", 7 * 1440)
  day <- function(w) w[w$Time >= 6 * 1440, ]
  Ls <- day(s$losartan$wide); Es <- day(s$EXP3174$wide)
  expect_lt(abs(max(Ls$Plasma) / 224 - 1), 0.25)
  expect_lt(abs(auc(Ls) / 442 - 1), 0.15)
  expect_lt(abs(max(Es$Plasma) / 212 - 1), 0.15)
  expect_lt(abs(auc(Es) / 1685 - 1), 0.2)
})

test_that("the library rows", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "losartan", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO qd", "mg PO bid"))
  expect_identical(row$Concentration.Units, "ng")
  expect_identical(row$Category, "Antihypertensives")
  m <- lab[lab$Drug == "EXP3174", ]
  expect_identical(m$Concentration.Units, "ng")
  expect_true(is.na(m$Category) || m$Category == "")
})
