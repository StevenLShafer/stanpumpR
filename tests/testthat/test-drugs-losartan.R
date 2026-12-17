# Losartan and EXP3174 (R/drugs_losartan.R).  Drafted by Claude Code,
# 2026-12-12.  The dispositions are re-derived here from the numbers Lo 1995
# and the FDA review of Cozaar print, by an independent closure and pooled fit
# (closed forms, searched in other parameters than the derivation script's),
# and the engine is held to an independent Runge-Kutta solution of the six
# states.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
losRun <- function(dose, units, minutes, adjustToFFM = FALSE)
  simulateDrugsWithCovariates(
    data.frame(Drug = "losartan", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", minutes, FALSE, adjustToFFM = adjustToFFM)

# Concentrations (ng/mL per mg) at times t after the start of a T-hour
# infusion into a two-compartment model, from its micro constants: the bolus
# exponentials integrated over the infusion.
twoCompartment <- function(v1, v2, cl, q) {
  k10 <- cl / v1; k12 <- q / v1; k21 <- q / v2
  a <- k10 + k12 + k21; b <- k10 * k21
  lam <- c(a + sqrt(a^2 - 4 * b), a - sqrt(a^2 - 4 * b)) / 2
  list(coef = c((k21 - lam[1]) / (lam[2] - lam[1]), (k21 - lam[2]) / (lam[1] - lam[2])) / v1,
       lam = lam)
}
infused <- function(v1, v2, cl, q, t, T = 1 / 3) {
  m <- twoCompartment(v1, v2, cl, q)
  vapply(t, function(s) {
    rise <- 1 - exp(-m$lam * min(s, T))
    sum(m$coef / m$lam / T * rise * exp(-m$lam * max(s - T, 0)))
  }, numeric(1)) * 1000
}
closure <- function(cl, vss, lz, target) {
  qOf <- function(v1) uniroot(function(q) {
    k10 <- cl / v1; k12 <- q / v1; k21 <- q / (vss - v1); a <- k10 + k12 + k21
    (a - sqrt(a^2 - 4 * k10 * k21)) / 2 - lz }, c(1e-8, 1e5), tol = 1e-14)$root
  v1 <- uniroot(function(v1) infused(v1, vss - v1, cl, qOf(v1), 1 / 3) - target,
                c(0.3, 0.99 * vss), tol = 1e-14)$root
  c(V1 = v1, V2 = vss - v1, CL = cl, Q = qOf(v1))
}
# Shafer's pooling (2026-12-13): each arm's closed model simulated as its
# study ran it, at its own sampling times, and one two-compartment model fitted
# to the cloud on the log scale, each arm weighted by its subjects.  Searched
# here in the volumes and clearances themselves, where the derivation script
# searches in the exponentials.
pooled <- function(arms, times, subjects) {
  cloud <- do.call(rbind, lapply(seq_along(arms), function(i) {
    a <- arms[[i]]
    data.frame(t = times[[i]], C = infused(a[["V1"]], a[["V2"]], a[["CL"]], a[["Q"]], times[[i]]),
               w = subjects[i])
  }))
  sse <- function(p) { p <- exp(p)
    sum(cloud$w * (log(infused(p[1], p[2], p[3], p[4], cloud$t)) - log(cloud$C))^2) }
  start <- log(colMeans(do.call(rbind, arms)))
  fit <- nlminb(start, sse, control = list(rel.tol = 1e-14, eval.max = 5000, iter.max = 5000))
  exp(nlminb(fit$par, sse, control = list(rel.tol = 1e-14, eval.max = 5000, iter.max = 5000))$par)
}

test_that("the dispositions are the arms' closures, pooled by subjects", {
  h <- 60 / 1000
  # losartan: study 013 (10 and 40 mg, the same six men) and study 060
  # (26.4 mg actual), review Tables 13.1 and 60.1
  los <- list(closure(563 * h, 33, log(2) / 2.1, 594 / 10),
              closure(585 * h, 26, log(2) / 2.2, 2501 / 40),
              closure(558.71 * h, 46.59, 0.2181, 1452.8 / 26.4))
  t013 <- c(c(5, 10, 15, 20, 25, 30, 45, 60, 80, 100, 120) / 60, 3, 4, 5, 6, 8, 10, 12, 16, 24, 30, 36)
  t060 <- c(c(10, 20, 30) / 60, 1, 1.5, 2, 3, 4, 6, 8, 12, 18, 24, 30, 36, 48)
  fit <- pooled(los, list(t013, t013, t060), c(3, 3, 6))
  p <- losartan(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(p$v1, p$v2, p$cl1 * 60, p$cl2 * 60), unname(fit), tolerance = 2e-4)
  # EXP3174: study 017 (10 and 40 mg one panel, 80 mg the other; doses as the
  # hydrochloride, clearance on the free acid) and study 060 (16.6 mg free acid)
  fa <- 436.905 / (436.905 + 36.461)
  e <- list(closure(53.0 * h, 16.4, log(2) / 6.9, 1818 / (10 * fa)),
            closure(48.8 * h, 10.3, log(2) / 6.5, 7814 / (40 * fa)),
            closure(51.4 * h, 9.8, log(2) / 6.6, 14305 / (80 * fa)),
            closure(46.93 * h, 10.33, 0.1105, 3720.7 / 16.6))
  t017 <- c(c(5, 10, 15, 20, 30, 45, 60, 80, 100) / 60, 2, 3, 6, 9, 12, 16, 24, 30, 36)
  t060e <- c(c(10, 20) / 60, 1, 2, 4, 6, 9, 12, 18, 24, 30, 36)
  fit <- pooled(e, list(t017, t017, t017, t060e), c(3, 3, 6, 6))
  m <- EXP3174(70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(c(m$v1, m$v2, m$cl1 * 60, m$cl2 * 60), unname(fit), tolerance = 2e-4)
  # each arm closes on its own
  expect_equal(unname(los[[3]]["V1"]), 8.852, tolerance = 1e-3)
  expect_equal(unname(e[[4]]["V1"]), 3.787, tolerance = 1e-3)
})

test_that("switch off: the constants as derived, and the metabolite link", {
  set <- losartan(90, 180, 50, "female", adjustToFFM = FALSE)
  pk <- set$PK$default
  expect_equal(pk$ka_PO * 60, 0.6103)
  expect_equal(pk$tlag_PO, 12.72)
  expect_equal(pk$bioavailability_PO, 0.326)
  expect_identical(set$metabolite$name, "EXP3174")
  expect_equal(set$metabolite$kFormation, 0.143 * pk$cl1 / pk$v1)
  expect_equal(set$metabolite$firstPassFraction, 0.080)
  expect_equal(set$metabolite$kTransit * 60, 0.2653)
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
  expect_equal(me$cl1 * 60, 34.6468, tolerance = 1e-10)
})

# An independent RK4 of depot -> losartan (2 cpt) -> transit -> EXP3174
# (2 cpt), in mg and hours, after the lag
rk4 <- function(dose, tEnd, dt = 1 / 1200) {
  V1 <- 7.7817; V2 <- 28.1842; CL <- 34.6468; Q <- 8.9944
  W1 <- 4.2435; W2 <- 7.0027; CLm <- 3.0411; Qm <- 1.0557
  ka <- 0.6103; ktr <- 0.2653; F <- 0.326; kf <- 0.143 * CL / V1; fp <- 0.080
  mw <- 436.905 / 461.015; lag <- 12.72 / 60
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
  expect_true(all(w$Plasma[w$Time < 12.72] == 0))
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
  expect_equal(max(L$Plasma), 176, tolerance = 0.01)
  expect_equal(L$Time[which.max(L$Plasma)] / 60, 0.67, tolerance = 0.05)
  expect_equal(max(E$Plasma), 186, tolerance = 0.01)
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
