# Clopidogrel and its H4 thiol metabolite (R/drugs_clopidogrel.R): Danielak
# 2017, Table 2.  Drafted by Claude Code, 2026-12-02.  Expectations are
# computed here from the paper, an independent Runge-Kutta solution and the
# Plavix label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
clopRun <- function(dose, units, minutes, cyp2c19 = "normal")
  simulateDrugsWithCovariates(
    data.frame(Drug = "clopidogrel", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, 70, 170, 35, "male", minutes, FALSE, adjustToFFM = FALSE, cyp2c19 = cyp2c19)

# Table 2, per hour
ka <- 0.592; V <- 7660; CL <- 14500; FM <- 0.045; Vm <- 4.89; CLm <- 252

# an independent RK4 of depot -> clopidogrel -> H4, in ug and hours
rk4 <- function(doseMg, every, n, fm, tEnd, dt = 1 / 600) {
  f <- function(y) c(-ka * y[1], ka * y[1] - CL / V * y[2],
                     fm * CL / V * y[2] - CLm / Vm * y[3])
  y <- c(0, 0, 0); out <- matrix(NA, round(tEnd / dt) + 1, 3)
  doseAt <- round((0:(n - 1)) * every / dt)
  for (i in 0:round(tEnd / dt)) {
    if (i %in% doseAt) y[1] <- y[1] + doseMg * 1000
    out[i + 1, ] <- c(i * dt, y[2] / V, y[3] / Vm)
    k1 <- f(y); k2 <- f(y + dt / 2 * k1); k3 <- f(y + dt / 2 * k2); k4 <- f(y + dt * k3)
    y <- y + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  out
}

test_that("switch off: Table 2 as printed", {
  set <- clopidogrel(90, 180, 50, "female", adjustToFFM = FALSE)
  pk <- set$PK$default
  expect_equal(pk$cl1 * 60, CL)
  expect_equal(pk$v1, V)
  expect_equal(pk$ka_PO * 60, ka)
  expect_equal(pk$bioavailability_PO, 1)
  expect_equal(set$metabolite$name, "clopidogrelH4")
  expect_equal(set$metabolite$kFormation * 60, FM * CL / V)
  expect_equal(set$metabolite$mwRatio, 1)
  m <- clopidogrelH4(90, 180, 50, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(m$cl1 * 60, CLm)
  expect_equal(m$v1, Vm)
})

test_that("CYP2C19: a *2 carrier's FM for intermediate, a third for poor, none otherwise", {
  k <- function(ph) clopidogrel(70, 170, 35, "male", cyp2c19 = ph)$metabolite$kFormation
  for (ph in c("normal", "rapid", "ultrarapid")) expect_equal(k(ph), k("normal"), info = ph)
  expect_equal(k("intermediate"), k("normal") * 0.55)
  # poor: a third of normal, the Plavix label's Table 3 (Shafer, 2026-12-02)
  expect_equal(k("poor"), k("normal") / 3)
  # the parent's own disposition does not change
  expect_identical(clopidogrel(70, 170, 35, "male", cyp2c19 = "poor")$PK,
                   clopidogrel(70, 170, 35, "male")$PK)
  expect_error(clopidogrel(70, 170, 35, "male", cyp2c19 = "extensive"), "Invalid cyp2c19")
})

test_that("switch on: anchored at Danielak's cohort", {
  # a patient like the cohort's men receives (nearly) the printed values;
  # the factor is the geometric mean of the men and women, by number
  h <- function(w, bmi) 100 * sqrt(w / bmi)
  f <- function(w, bmi, sex) pkSizeFactors(w, h(w, bmi), 65.4, sex, TRUE)
  men <- f(82.3, 26.90, "male"); women <- f(73.5, 29.88, "female")
  anchorV  <- exp((42 * log(men$volume) + 21 * log(women$volume)) / 63)
  anchorCL <- exp((42 * log(men$clearance) + 21 * log(women$clearance)) / 63)
  p <- pkSizeFactors(70, 170, 35, "male", TRUE)
  pk <- clopidogrel(70, 170, 35, "male")$PK$default
  expect_equal(pk$v1, V * p$volume / anchorV, tolerance = 1e-10)
  expect_equal(pk$cl1 * 60, CL * p$clearance / anchorCL, tolerance = 1e-10)
  expect_equal(pk$ka_PO * 60, ka)
  m <- clopidogrelH4(70, 170, 35, "male")$PK$default
  expect_equal(m$v1, Vm * p$volume / anchorV, tolerance = 1e-10)
  expect_equal(m$cl1 * 60, CLm * p$clearance / anchorCL, tolerance = 1e-10)
  # pinned, so a change in the fat-free-mass factors shows here
  # (the reference man is close to the cohort, so within 0.5% of Table 2)
  expect_equal_rounded(c(v1 = 7693.313, cl1 = 14547.27, vm = 4.911266, clm = 252.8215),
                       c(v1 = pk$v1, cl1 = pk$cl1 * 60, vm = m$v1, clm = m$cl1 * 60))
  expect_equal(clopidogrel(70, 170, 35, "male")$metabolite$kFormation * 60,
               FM * pk$cl1 * 60 / pk$v1, tolerance = 1e-12)
})

test_that("the engine matches an independent solution, and the paper's AUC", {
  r <- clopRun(75, "mg PO qd", 5 * 1440)
  expect_setequal(names(r), c("clopidogrel", "clopidogrelH4"))
  ref <- rk4(75, 24, 5, FM, 120)
  for (nm in c("clopidogrel", "clopidogrelH4")) {
    w <- r[[nm]]$wide
    col <- if (nm == "clopidogrel") 2 else 3
    at <- approx(ref[, 1] * 60, ref[, col], xout = w$Time)$y
    s <- w$Time > 0 & w$Time <= 120 * 60
    expect_lt(max(abs(w$Plasma[s] - at[s])), 1e-3 * max(ref[, col]), label = nm)
  }
  # day 5: the H4 AUC over a dose interval is FM x D / CL_H4 (Danielak's own
  # equation), 13.4 ng.h/mL, against the 13.58 measured in its patients
  # without CYP2C19*2
  m <- r$clopidogrelH4$wide
  s <- m$Time >= 4 * 1440 & m$Time <= 5 * 1440
  auc <- sum(diff(m$Time[s]) * (head(m$Plasma[s], -1) + tail(m$Plasma[s], -1)) / 2) / 60
  expect_equal(auc, FM * 75 / CLm * 1000, tolerance = 2e-3)
  expect_lt(abs(auc / 13.58 - 1), 0.02)
  # the label's Table 3 (healthy normal metabolisers, day 5): Cmax 13 ng/mL.
  # The model's is 4.7, a known disagreement (the drug's header and help page)
  expect_equal(max(m$Plasma[s]), 4.67, tolerance = 0.01)
  expect_lt(max(m$Plasma[s]), 13)
  # carriers of CYP2C19*2: 8.59 ng.h/mL measured; FM x 0.55 gives 7.4
  c2 <- clopRun(75, "mg PO qd", 5 * 1440, cyp2c19 = "intermediate")$clopidogrelH4$wide
  s2 <- c2$Time >= 4 * 1440 & c2$Time <= 5 * 1440
  auc2 <- sum(diff(c2$Time[s2]) * (head(c2$Plasma[s2], -1) + tail(c2$Plasma[s2], -1)) / 2) / 60
  expect_equal(auc2, auc * 0.55, tolerance = 2e-3)
})

test_that("the library rows", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "clopidogrel", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO qd"))
  expect_identical(row$Concentration.Units, "ng")
  expect_identical(row$Category, "Anticoagulants")
  m <- lab[lab$Drug == "clopidogrelH4", ]
  expect_identical(m$Concentration.Units, "ng")
  expect_true(is.na(m$Category) || m$Category == "")
})

test_that("a poor metaboliser's H4 is a third of a normal metaboliser's (the label)", {
  h4 <- function(ph) clopRun(75, "mg PO qd", 5 * 1440, cyp2c19 = ph)$clopidogrelH4$wide
  n <- h4("normal"); p <- h4("poor")
  expect_equal(max(p[, 2]), max(n[, 2]) / 3, tolerance = 1e-6)
})
