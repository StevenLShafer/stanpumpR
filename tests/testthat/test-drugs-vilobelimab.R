# vilobelimab: see R/drugs_vilobelimab.R (the FDA EUA review, Table 37), run
# by the numerical engine, R/advanceMichaelisMenten.R: two compartments,
# linear plus Michaelis-Menten elimination, intravenous only.
noEvents <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 37 with the switch off, whatever the patient", {
  for (p in list(list(70, 170, 35, "male"), list(60, 160, 30, "female"),
                 list(130, 190, 80, "male"))) {
    X <- do.call(vilobelimab, c(p, adjustToFFM = FALSE))
    pk <- X$PK$default
    mm <- X$michaelisMenten
    expect_equal(pk$v1, 3.72)
    expect_equal(mm$clLinear * 60, 0.0138)
    expect_equal(mm$vmax * 60, 1.80)
    expect_equal(mm$km, 13.6)
    # Q = k12 V1, V2 = Q / k21
    expect_equal(pk$cl2 * 60, 0.0109 * 3.72)
    expect_equal(pk$v2, 0.0109 * 3.72 / 0.0120)
    expect_equal(pk$cl1, mm$clLinear + mm$vmax / mm$km)
    expect_equal(c(X$tPeak, X$MEAC, X$typical, X$lowerTypical, X$upperTypical), rep(0, 5))
  }
})

test_that("switch on: every volume and clearance by fat-free mass from the reference man", {
  for (p in list(list(110, 180, 50, "male"), list(60, 160, 30, "female"))) {
    size <- do.call(pkSizeFactors, c(p, adjustToFFM = TRUE))
    X <- do.call(vilobelimab, c(p, adjustToFFM = TRUE))
    expect_equal(X$PK$default$v1, 3.72 * size$volume)
    expect_equal(X$PK$default$v2, 0.0109 * 3.72 / 0.0120 * size$volume)
    expect_equal(X$PK$default$cl2 * 60, 0.0109 * 3.72 * size$clearance)
    expect_equal(X$michaelisMenten$clLinear * 60, 0.0138 * size$clearance)
    expect_equal(X$michaelisMenten$vmax * 60, 1.80 * size$clearance)
    expect_equal(X$michaelisMenten$km, 13.6)   # a concentration: not scaled
  }
  # the reference man takes the published values
  X <- vilobelimab(70, 170, 35, "male", TRUE)
  expect_equal(X$PK$default$v1, 3.72, tolerance = 1e-6)
  expect_equal(X$michaelisMenten$vmax * 60, 1.80, tolerance = 1e-6)
})

test_that("finite and positive across the legal patients", {
  for (sex in c("male", "female")) for (wt in c(0.5, 3, 40, 95, 250))
    for (age in c(0, 40, 90)) for (adj in c(TRUE, FALSE)) {
      X <- vilobelimab(wt, 170, age, sex, adj)
      v <- c(X$PK$default$v1, X$PK$default$v2, X$PK$default$cl2,
             X$michaelisMenten$vmax, X$michaelisMenten$clLinear, X$michaelisMenten$km)
      expect_true(all(is.finite(v) & v > 0))
    }
})

# An independent solution of Table 37's equations by classical Runge-Kutta in
# hours: dA1/dt = input - CL C - Vmax C/(Km + C) - k12 A1 + k21 A2,
# dA2/dt = k12 A1 - k21 A2, C = A1/V1 (mg/L), each dose infused over an hour.
rk4Vilobelimab <- function(starts, dose, until, h = 1 / 120) {
  v1 <- 3.72; cl <- 0.0138; vmax <- 1.80; km <- 13.6; k12 <- 0.0109; k21 <- 0.0120
  f <- function(a, rate) {
    c <- a[1] / v1
    c(rate - cl * c - vmax * c / (km + c) - k12 * a[1] + k21 * a[2],
      k12 * a[1] - k21 * a[2])
  }
  t <- seq(0, until, by = h)
  out <- numeric(length(t)); a <- c(0, 0)
  for (i in seq_along(t)) {
    out[i] <- a[1] / v1
    rate <- if (any(t[i] >= starts - h / 2 & t[i] < starts + 1 - h / 2)) dose else 0
    k1 <- f(a, rate); k2 <- f(a + h / 2 * k1, rate)
    k3 <- f(a + h / 2 * k2, rate); k4 <- f(a + h * k3, rate)
    a <- a + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  list(t = t, C = out)
}

test_that("the engine reproduces Table 37's equations: 800 mg on days 1, 2 and 4", {
  PK <- getDrugPK("vilobelimab", 70, 170, 35, "male", adjustToFFM = FALSE)
  starts <- c(0, 24, 72)                          # hours
  d <- data.frame(Drug = "vilobelimab",
                  Time = sort(c(starts, starts + 1)) * 60,
                  Dose = rep(c(800, 0), 3), Units = "mg/hr")
  w <- simCpCe(d, noEvents, PK, 10 * MINS_PER_DAY, FALSE)$wide
  ref <- rk4Vilobelimab(starts, 800, 240)
  th <- w$Time / 60
  err <- w$Plasma - approx(ref$t, ref$C, th)$y
  expect_lt(max(abs(err)) / max(ref$C), 1e-4)
  expect_true(all(is.na(w$`Effect Site`)))
  # The day-8 trough (168 h, before the fourth dose): the typical patient
  # gives 201 mcg/mL, against the sponsor's simulated median of 231.3 and
  # PANAMO's observed median of 154.2 (the review's Table 39)
  trough <- approx(w$Time, w$Plasma, 168 * 60)$y
  expect_equal(round(trough), 201)
  expect_gt(trough, 154.2)
  expect_lt(trough, 231.3)
})

test_that("elimination saturates: the terminal half-life lengthens with concentration", {
  halfLife <- function(c) {
    k10 <- (1.80 / (13.6 + c) + 0.0138) / 3.72
    s <- k10 + 0.0109 + 0.0120
    log(2) / ((s - sqrt(s^2 - 4 * k10 * 0.0120)) / 2)
  }
  expect_equal(round(halfLife(0)), 78)
  expect_gt(halfLife(200), 240)
  expect_lt(halfLife(200), 260)
})

test_that("the library row: Other, mcg/mL, mg units, on the saturable engine", {
  dd <- getDrugDefaultsGlobal()
  r <- dd[dd$Drug == "vilobelimab", ]
  expect_equal(r$Category, "Other")
  expect_equal(r$Concentration.Units, "mcg")
  expect_setequal(unlist(r$Units), c("mg", "mg/kg", "mg/hr", "mg/kg/hr"))
  expect_true(drugOnSaturableEngine("vilobelimab"))
  expect_true("vilobelimab" %in% LONG_TERM_DRUGS)
})
