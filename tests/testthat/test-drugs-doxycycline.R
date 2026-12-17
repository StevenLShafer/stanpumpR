# Doxycycline (R/drugs_doxycycline.R), Hopkins 2017.
events <- data.frame(Time = numeric(0), Event = character(0))

test_that("Table 3 at 70 kg of fat-free mass", {
  # a patient whose ffmAlSallami() is 70 kg takes the printed values
  w <- uniroot(function(w) ffmAlSallami(w, 190, 35, "male") - 70, c(70, 200))$root
  p <- getDrugPK("doxycycline", w, 190, 35, "male")$PK$default
  expect_equal(c(p$v1, p$v2, p$cl1 * 60, p$cl2 * 60), c(55.2, 49.8, 4.63, 11.3),
               tolerance = 1e-6)
  expect_equal(p$ka_PO * 60, 2)
  expect_equal(p$bioavailability_PO, 0.978)
  expect_equal(p$tlag_PO, 0.115 * 60)
  # women: clearance x 1.144, nothing else
  wf <- uniroot(function(w) ffmAlSallami(w, 190, 35, "female") - 70, c(70, 300))$root
  f <- getDrugPK("doxycycline", wf, 190, 35, "female")$PK$default
  expect_equal(f$cl1 * 60, 4.63 * 1.144, tolerance = 1e-6)
  expect_equal(f$v1, 55.2, tolerance = 1e-6)
})

test_that("fat-free mass: Al-Sallami with the switch on, Janmahasatian off", {
  for (sex in c("male", "female")) {
    for (adj in c(TRUE, FALSE)) {
      ffm <- if (adj) ffmAlSallami(90, 180, 50, sex) else lbwJanmahasatian(90, 180, sex)
      p <- getDrugPK("doxycycline", 90, 180, 50, sex, adjustToFFM = adj)$PK$default
      expect_equal(p$v2, 49.8 * ffm / 70, tolerance = 1e-9)
      expect_equal(p$cl2 * 60, 11.3 * (ffm / 70)^0.75, tolerance = 1e-9)
    }
  }
  # women differ between the two; men do not
  expect_false(isTRUE(all.equal(ffmAlSallami(90, 180, 50, "female"),
                                lbwJanmahasatian(90, 180, "female"))))
})

test_that("three compartments at KTR (Figure 1), on the transit-chain engine", {
  PK <- doxycycline(70, 170, 35, "male")
  expect_equal(PK$transitChain$n, 3L)
  expect_equal(PK$transitChain$ktr * 60, 2)
  expect_equal(PK$transitChain$kMetabolic, 0)
})

# Figure 1 written out independently: depot -> T1 -> T2 -> V <-> VP1, every
# step of the chain at KTR, after the lag, by classical RK4
odeRef <- function(p, dose, times, h = 0.002) {
  ktr <- 2; lag <- 0.115
  cl <- p$cl1 * 60; q <- p$cl2 * 60; v <- p$v1; vp <- p$v2
  f <- function(A) c(-ktr * A[1], ktr * (A[1] - A[2]), ktr * (A[2] - A[3]),
                     ktr * A[3] - (cl + q) / v * A[4] + q / vp * A[5],
                     q / v * A[4] - q / vp * A[5])
  A <- c(dose * 0.978, 0, 0, 0, 0); t <- lag
  out <- numeric(length(times))
  for (j in seq_along(times)) {
    if (times[j] <= lag) next
    span <- times[j] - t; n <- max(1, ceiling(span / h))
    for (i in seq_len(n)) {
      dt <- span / n
      k1 <- f(A); k2 <- f(A + dt / 2 * k1); k3 <- f(A + dt / 2 * k2); k4 <- f(A + dt * k3)
      A <- A + dt / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
    }
    t <- times[j]
    out[j] <- A[4] / v
  }
  out
}

test_that("100 mg: the curve matches an independent integration of Figure 1", {
  p <- getDrugPK("doxycycline", 70, 170, 35, "male")$PK$default
  r <- simulateDrugsWithCovariates(
    data.frame(Drug = "doxycycline", Time = 0, Dose = 100, Units = "mg PO"),
    events, 70, 170, 35, "male", 48 * 60, FALSE)$doxycycline$wide
  ref <- odeRef(p, 100, r$Time / 60)
  expect_lt(max(abs(r$Plasma - ref)) / max(ref), 1e-5)
  expect_true(all(r$Plasma[r$Time < 0.115 * 60] == 0))
  # the help page's figures for the reference man
  expect_equal(p$cl1 * 60, 3.836, tolerance = 1e-3)
  expect_equal(max(r$Plasma), 1.446, tolerance = 0.002)
  tt <- seq(2, 3.5, by = 0.01); fine <- odeRef(p, 100, tt)
  expect_equal(tt[which.max(fine)], 2.69)
})

test_that("the Doryx MPC label: 120 mg fasted, AUC 26.7, Tmax 2.8 h, Cmax 1.6", {
  # at the volunteers' mean fat-free mass, 56.3 kg, a man of 170 cm
  w <- uniroot(function(w) ffmAlSallami(w, 170, 28, "male") - 56.3, c(50, 120))$root
  p <- getDrugPK("doxycycline", w, 170, 28, "male")$PK$default
  # AUC = F x dose / CL, with MPC's relative F 0.863
  auc <- 120 * 0.863 / (p$cl1 * 60)
  expect_equal(auc, 26.3, tolerance = 0.002)       # the help page's figure
  expect_equal(auc, 26.7, tolerance = 0.02)        # the label's
  # the same input as the capsule, scaled to MPC's F (both carry the 0.115-h
  # lag), read on a fine grid of the independent integration
  tt <- seq(2, 3.5, by = 0.01); fine <- odeRef(p, 120 * 0.863 / 0.978, tt)
  expect_equal(tt[which.max(fine)], 2.69)
  expect_equal(tt[which.max(fine)], 2.8, tolerance = 0.05)
  expect_equal(max(fine), 1.485, tolerance = 0.002)
  expect_equal(max(fine), 1.6, tolerance = 0.08)
})

test_that("units, category, the MIC line and no band", {
  d <- getDrugDefaults("doxycycline")
  expect_equal(d$Units[[1]], c("mg PO", "mg PO qd", "mg PO bid"))
  expect_equal(d$Category, "Antibiotics")
  tab <- antibioticMicTable()
  expect_equal(tab$MIC[tab$Drug == "doxycycline"], 1)
  expect_equal(tab$FreeFraction[tab$Drug == "doxycycline"], 0.10)
  expect_true("doxycycline" %in% antibioticNoBands()$Drug)
  PK <- doxycycline(70, 170, 35, "male")
  expect_equal(c(PK$typical, PK$lowerTypical, PK$upperTypical, PK$MEAC, PK$tPeak), rep(0, 5))
})
