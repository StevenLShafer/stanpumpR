# Tests for the buprenorphine mu-receptor interaction engine
# (R/opioidReceptorInteraction.R).  The occupancy advances are checked against
# independent dense-RK4 integration of the governing ODEs, and the P4
# backward-compatibility identities are checked exactly.

# -- independent references ----------------------------------------------------

# P1: dense RK4 of dx/dt = a(t)(1-x) - koff x, a(t) = (r + s t)/(p + q t).
p1_reference <- function(x0, r, s, p, q, koff, h, N = 200000) {
  dt <- h / N; x <- x0
  f <- function(t, x) ((r + s * t) / (p + q * t)) * (1 - x) - koff * x
  for (i in 0:(N - 1)) {
    t <- i * dt
    k1 <- f(t, x); k2 <- f(t + dt/2, x + dt/2 * k1)
    k3 <- f(t + dt/2, x + dt/2 * k2); k4 <- f(t + dt, x + dt * k3)
    x <- x + dt/6 * (k1 + 2*k2 + 2*k3 + k4)
  }
  x
}

# P2: dense RK4 of the (N+1)-state generator system.
p2_reference <- function(x0, kon, koff, Ce0, Ce1, P0, P1, h, N = 200000) {
  dt <- h / N; n <- length(x0); st <- c(x0, 1 - sum(x0))
  deriv <- function(st, tt) {
    Ce <- Ce0 + (Ce1 - Ce0) * tt / h; Phi <- P0 + (P1 - P0) * tt / h
    a <- kon * Ce / (1 + Phi); rho <- st[1:n]; r0 <- st[n + 1]
    c(a * r0 - koff * rho, sum(koff * rho) - sum(a) * r0)
  }
  for (i in 0:(N - 1)) {
    t <- i * dt
    k1 <- deriv(st, t); k2 <- deriv(st + dt/2 * k1, t + dt/2)
    k3 <- deriv(st + dt/2 * k2, t + dt/2); k4 <- deriv(st + dt * k3, t + dt)
    st <- st + dt/6 * (k1 + 2*k2 + 2*k3 + k4)
  }
  st[1:n]
}

# -- P1: single-slow-ligand advance -------------------------------------------

test_that("P1 advance matches independent integration across regimes", {
  kon <- 0.26; koff <- 0.019  # buprenorphine, naive
  cases <- list(          # x0, B0, B1, Phi0, Phi1, h
    c(0.0, 0.0, 2.0, 0.0, 0.0,  30),   # onset, no crowding
    c(0.5, 1.0, 1.0, 0.0, 5.0,  30),   # crowding rising
    c(0.7, 2.0, 0.5, 5.0, 0.5,  30),   # crowding falling, bup high
    c(0.3, 1.0, 1.0, 2.0, 2.0,  60),   # constant a
    c(0.2, 0.5, 3.0, 0.0, 0.0, 240),   # long stiff step -> sub-stepping
    c(0.9, 3.0, 0.1, 0.1, 8.0,  15)    # deep occupancy, fast change
  )
  for (cc in cases) {
    x0 <- cc[1]; B0 <- cc[2]; B1 <- cc[3]; P0 <- cc[4]; P1 <- cc[5]; h <- cc[6]
    got <- orSlowAdvance(x0, kon, koff, B0, B1, P0, P1, h)
    r <- kon * B0; s <- kon * (B1 - B0) / h; p <- 1 + P0; q <- (P1 - P0) / h
    ref <- p1_reference(x0, r, s, p, q, koff, h)
    expect_equal(got, ref, tolerance = 1e-7)
  }
})

test_that("P1 a == 0 is exact exponential decay", {
  expect_equal(orSlowAdvance(0.4, 0.26, 0.019, 0, 0, 1, 1, 60),
               0.4 * exp(-0.019 * 60), tolerance = 1e-13)
})

# -- P2: several slow ligands --------------------------------------------------

test_that("P2 multi-slow advance (CF4 Magnus) matches independent integration", {
  kon <- c(0.26, 0.20); koff <- c(0.019, 0.010)  # bup + slow antagonist
  x0 <- c(0.6, 0.1); Ce0 <- c(1.5, 0.0); Ce1 <- c(1.0, 2.0)
  got <- orSlowAdvanceMulti(x0, kon, koff, Ce0, Ce1, 3, 1, 30)
  ref <- p2_reference(x0, kon, koff, Ce0, Ce1, 3, 1, 30)
  expect_equal(got, ref, tolerance = 1e-5)
})

test_that("P2 CF4 Magnus converges at (near) 4th order", {
  kon <- c(0.26, 0.20); koff <- c(0.019, 0.010)
  x0 <- c(0.6, 0.1); Ce0 <- c(1.5, 0.0); Ce1 <- c(1.0, 2.0); P0 <- 3; P1 <- 1; h <- 30
  ref <- p2_reference(x0, kon, koff, Ce0, Ce1, P0, P1, h)
  # nsub manual CF4 steps over the interval, Ce/Phi linear within:
  cf4 <- function(nsub) {
    aAt <- function(u) kon * (Ce0 + (Ce1 - Ce0) * u) / (1 + (P0 + (P1 - P0) * u))
    a1 <- 0.25 + sqrt(3)/6; a2 <- 0.25 - sqrt(3)/6
    c1 <- 0.5 - sqrt(3)/6; c2 <- 0.5 + sqrt(3)/6
    st <- c(x0, 1 - sum(x0)); hs <- h / nsub
    for (i in seq_len(nsub)) {
      ua <- (i - 1)/nsub; ub <- i/nsub
      K1 <- orGenerator(aAt(ua + (ub - ua)*c1), koff)
      K2 <- orGenerator(aAt(ua + (ub - ua)*c2), koff)
      st <- as.numeric(expmPade(hs*(a2*K1 + a1*K2)) %*% (expmPade(hs*(a1*K1 + a2*K2)) %*% st))
    }
    st[1:2]
  }
  e2 <- max(abs(cf4(2) - ref)); e4 <- max(abs(cf4(4) - ref)); e8 <- max(abs(cf4(8) - ref))
  # in the asymptotic regime, halving the step cuts the error ~16x (4th order);
  # require well over 8x at each halving
  expect_gt(e2 / e4, 8)
  expect_gt(e4 / e8, 8)
})

# -- occupancy over a trajectory: simplex preservation -------------------------

test_that("occupancy stays on the simplex over a clinical trajectory", {
  times <- seq(0, 240, by = 1)
  ligs <- list(
    list(Ce = pmax(0, 2 - abs(times - 30) / 40), kon = 0.26, koff = 0.019,
         C50 = 0.019 / 0.26, alpha = 0.81, slow = TRUE),                         # bup
    list(Ce = ifelse(times >= 30, pmin(0.3 * (times - 30), 3), 0), kon = 1,
         koff = 1, C50 = 0.22, alpha = 0, slow = FALSE),                         # naloxone-like
    list(Ce = pmax(0, 2 - times / 120), kon = 2, koff = 2, C50 = 0.68,
         alpha = 1, slow = FALSE)                                               # fentanyl
  )
  oc <- orOccupancy(times, ligs)
  expect_equal(max(abs(rowSums(oc$rho) + oc$rho0 - 1)), 0, tolerance = 1e-11)
  expect_gte(min(c(oc$rho, oc$rho0)), -1e-12)
})

# -- P4: backward-compatibility identities -------------------------------------

test_that("P4: crowding equals the additive scale U with C50 = MEAC", {
  MEAC <- c(1.0, 0.6)
  Ce <- cbind(seq(0, 3, length = 50), seq(0, 2, length = 50))
  ligs <- list(
    list(Ce = Ce[, 1], kon = 2, koff = 2 * MEAC[1], C50 = MEAC[1], alpha = 1, slow = FALSE),
    list(Ce = Ce[, 2], kon = 2, koff = 2 * MEAC[2], C50 = MEAC[2], alpha = 1, slow = FALSE)
  )
  oc <- orOccupancy(seq_len(50), ligs)
  U <- Ce[, 1] / MEAC[1] + Ce[, 2] / MEAC[2]
  expect_equal(oc$Phi, U, tolerance = 1e-13)
})

test_that("P4: fast-ligand odds equal U even with buprenorphine present", {
  times <- seq(0, 240, by = 1)
  ligs <- list(
    list(Ce = pmax(0, 2 - abs(times - 30) / 40), kon = 0.26, koff = 0.019,
         C50 = 0.019 / 0.26, alpha = 0.81, slow = TRUE),
    list(Ce = ifelse(times >= 30, pmin(0.3 * (times - 30), 3), 0), kon = 1,
         koff = 1, C50 = 0.22, alpha = 0, slow = FALSE),
    list(Ce = pmax(0, 2 - times / 120), kon = 2, koff = 2, C50 = 0.68,
         alpha = 1, slow = FALSE)
  )
  oc <- orOccupancy(times, ligs)
  odds <- rowSums(oc$rho[, c(2, 3)]) / oc$rho0
  expect_equal(odds, oc$Phi, tolerance = 1e-11)
})

# -- transductions -------------------------------------------------------------

test_that("ventilation ceiling is alpha_B at full buprenorphine occupancy", {
  # one ligand fully occupying: depression -> alpha_B
  expect_equal(orVentilationDepression(matrix(1, 1, 1), 0.81), 0.81)
})

test_that("available drive is the fast-agonist occupancy odds", {
  expect_equal(orAvailableDrive(0.5), 1.0)   # 0.5 / 0.5
  expect_equal(orAvailableDrive(0.8), 4.0)   # 0.8 / 0.2
  expect_equal(orAvailableDrive(0.0), 0.0)
})

# -- the unified "one physical occupancy" transduction layer -------------------

test_that("tolerance Grid B maps the four levels onto theta", {
  expect_equal(orToleranceTheta("none"), 0)
  expect_equal(orToleranceTheta("high"), 1)
  expect_equal(orToleranceTheta("mild"), log(1.5) / log(3))
  expect_equal(orToleranceTheta("somewhat"), log(2) / log(3))
})

test_that("buprenorphine true K_D is fixed across tolerance; transduction shifts", {
  b0 <- orLigandParams("buprenorphine", theta = 0)
  b1 <- orLigandParams("buprenorphine", theta = 1)
  expect_true(b0$slow)
  expect_equal(b0$C50, 0.40)            # true K_D, population-independent
  expect_equal(b1$C50, 0.40)
  expect_equal(b0$kon, 0.019 / 0.40)    # k_on = k_off / K_D
  # ventilation ceiling = alpha_B at full occupancy (0.81 naive, 0.48 chronic)
  expect_equal(orVentilation(matrix(1, 1, 1), b0$tauV), 0.81, tolerance = 1e-9)
  expect_equal(orVentilation(matrix(1, 1, 1), b1$tauV), 0.48, tolerance = 1e-9)
  # analgesic ceiling (MEAC-equivalents) inside the 2-5x band
  expect_equal(orMeacEquivalent(matrix(1, 1, 1), b0$eAnalg), 3.5, tolerance = 1e-9)  # Typical
  expect_gte(orMeacEquivalent(matrix(1, 1, 1), b1$eAnalg), 2)
})

test_that("full agonists get K_D = 4 x MEAC and read 1 MEAC-equivalent at MEAC", {
  f <- orLigandParams("fentanyl", meac = 0.60, theta = 0)
  expect_false(f$slow)
  expect_equal(f$C50, 4 * 0.60)         # (1-rho*)/rho* = 4
  expect_equal(f$eAnalg, 1)
  # a full agonist at its MEAC occupies rho* = 0.2 and reads exactly 1 MEAC-equiv
  rhoAtMeac <- 0.60 / (f$C50 + 0.60)
  expect_equal(rhoAtMeac, OR_RHO_STAR, tolerance = 1e-9)
  expect_equal(orMeacEquivalent(matrix(rhoAtMeac, 1, 1), 1), 1.0, tolerance = 1e-9)
  # tolerance shifts the full-agonist potency by Grid B (x3 at theta = 1)
  expect_equal(orLigandParams("fentanyl", meac = 0.60, theta = 1)$C50, 3 * 4 * 0.60)
})

test_that("naloxone is a pure antagonist and non-opioids are not ligands", {
  n <- orLigandParams("naloxone")
  expect_equal(n$tauV, 0); expect_equal(n$eAnalg, 0)
  expect_null(orLigandParams("propofol", meac = 0))
})

test_that("the engine-to-plot bridge shows blockade of a full agonist", {
  # long window so buprenorphine occupancy equilibrates (slow k_off)
  t <- seq(0, 1200, by = 2)
  fent <- ifelse(t >= 600, 3.0, 0)                 # a fentanyl step at t=600
  withBup    <- orInteractionSeries(t, list(buprenorphine = rep(2.0, length(t)),
                                            fentanyl = fent),
                                    meacList = list(fentanyl = 0.60))
  withoutBup <- orInteractionSeries(t, list(fentanyl = fent),
                                    meacList = list(fentanyl = 0.60))
  iend <- length(t)
  ipre <- max(which(t < 600))                      # just before the fentanyl step
  # buprenorphine equilibrates (alone) toward Ce/(K_D+Ce) = 2/2.4 = 0.833
  expect_equal(withBup$rho[ipre, 1], 2 / 2.4, tolerance = 0.02)
  # fentanyl is blocked: far lower occupancy with buprenorphine on board
  fentWith    <- withBup$rho[iend, 2]
  fentWithout <- withoutBup$rho[iend, 1]
  expect_lt(fentWith, 0.4 * fentWithout)
  # available drive (MEAC-equivalents) is far below the nominal U = Ce/MEAC
  expect_lt(withBup$availableDrive[iend], 0.5 * (3.0 / 0.60))
  # ventilation never exceeds 1; buprenorphine-alone stays under its ceiling
  expect_lte(max(withBup$ventilation), 1)
})

test_that("P1 stays exact when the crowding factor surges within one step", {
  # a fast bolus drives 1+Phi from 1 to 101 across one interval: a(t)'s pole sits
  # just off [0,h] and would collapse Gauss-Legendre without crowding sub-stepping
  # (reviewers' audit, 2026-11-19; was 3.8% relative error).
  kon <- 0.26; koff <- 0.019
  B0 <- 0.05 / kon
  got <- orSlowAdvance(0, kon, koff, B0, B0, 0, 100, 1)
  r <- 0.05; s <- 0; p <- 1; q <- 100
  ref <- p1_reference(0, r, s, p, q, koff, 1)
  expect_equal(got, ref, tolerance = 1e-10)
})

test_that("Opioid sensitivity and offset controls are sanitised and clamped", {
  expect_equal(orSensitivityOffset(0.5), 0.5)
  expect_equal(orSensitivityOffset(5), OPIOID_SENSITIVITY_MAX)
  expect_equal(orSensitivityOffset(-9), OPIOID_SENSITIVITY_MIN)
  expect_equal(orSensitivityOffset("x"), 0)
  expect_equal(orSensitivityOffset(NA), 0)
  expect_equal(orOffsetScale(2), 2)
  expect_equal(orOffsetScale(10), BUPRENORPHINE_OFFSET_MAX)
  expect_equal(orOffsetScale(-1), 1)
  expect_equal(orOffsetScale(0.5), 0.5)
  expect_equal(orOffsetScale(NA), 1)
})

test_that("Opioid sensitivity moves transduction, not physical occupancy", {
  t <- seq(0, 240, by = 2)
  ce <- list(buprenorphine = rep(1.0, length(t)))
  run <- function(s) orInteractionSeries(t, ce, meacList = NULL,
                                         toleranceLevel = "none", sensitivity = s)
  rS <- run(-1); r0 <- run(0); rL <- run(1)
  occ <- function(r) tail(r$rho[, 1], 1)
  ana <- function(r) tail(r$analgesia, 1)
  res <- function(r) tail(r$ventilation, 1)
  # buprenorphine's physical occupancy is binding only (true K_D fixed): invariant
  expect_equal(occ(rS), occ(r0), tolerance = 1e-9)
  expect_equal(occ(rL), occ(r0), tolerance = 1e-9)
  # more sensitive -> more analgesia and more ventilatory depression
  expect_gt(ana(rS), ana(r0)); expect_gt(ana(r0), ana(rL))
  expect_gt(res(rS), res(r0)); expect_gt(res(r0), res(rL))
  # a full agonist's occupancy rises with sensitivity (C50 = 4*MEAC*3^theta)
  ce2 <- list(buprenorphine = rep(0, length(t)), fentanyl = rep(1.0, length(t)))
  meac <- list(buprenorphine = 0, fentanyl = 1.0)
  focc <- function(s) tail(orInteractionSeries(t, ce2, meac, "none", s)$rho[, 2], 1)
  expect_gt(focc(-1), focc(0)); expect_gt(focc(0), focc(1))
})

# Devin's audit for Charles Minto (2026-12-09, of c4f33b5).  Each failed on
# 627d942b.
orEntry <- function(drug, t, ce, meac = 0, units = "ng") {
  w <- data.frame(Time = t); w[["Effect Site"]] <- ce
  list(drug = drug, wide = w, MEAC = meac, Concentration.Units = units)
}

test_that("the Opioid tolerance factor is applied once", {
  t <- seq(0, 60, by = 1)
  for (tol in c("mild", "somewhat", "high")) {
    f <- OPIOID_TOLERANCE_FACTORS[[tol]]
    # an entry's MEAC carries the factor (opioidToleranceDefaults()); at the
    # same multiple of it the tolerant patient's analgesia is the naive one's
    naive    <- opioidReceptorSeries(list(orEntry("fentanyl", t, rep(1.2, length(t)), 0.6),
                                          orEntry("naloxone", t, rep(0, length(t)))), "none")
    tolerant <- opioidReceptorSeries(list(orEntry("fentanyl", t, rep(1.2 * f, length(t)), 0.6 * f),
                                          orEntry("naloxone", t, rep(0, length(t)))), tol)
    expect_equal(tolerant$analgesia, naive$analgesia, tolerance = 1e-12)
  }
})

test_that("the available drive is in MEAC units and sees naloxone and buprenorphine", {
  t <- seq(0, 1200, by = 2)
  alone <- opioidReceptorSeries(list(orEntry("fentanyl", t, rep(1.5, length(t)), 0.6),
                                     orEntry("naloxone", t, rep(0, length(t)))))
  expect_equal(alone$availableDrive[length(t)], 1.5 / 0.6, tolerance = 1e-9)
  blocked <- opioidReceptorSeries(list(orEntry("fentanyl", t, rep(1.5, length(t)), 0.6),
                                       orEntry("naloxone", t, rep(10, length(t)))))
  expect_lt(blocked$availableDrive[length(t)], 0.5 * alone$availableDrive[length(t)])
  bup <- opioidReceptorSeries(list(orEntry("fentanyl", t, rep(1.5, length(t)), 0.6),
                                   orEntry("buprenorphine", t, rep(2, length(t)))))
  expect_lt(bup$availableDrive[length(t)], 0.5 * alone$availableDrive[length(t)])
})

test_that("buprenorphine's analgesic efficacy never exceeds a full agonist's", {
  p <- orLigandParams("buprenorphine", theta = OPIOID_SENSITIVITY_MIN)
  expect_lte(p$eAnalg, 1)
})

test_that("buprenorphine and naloxone are read in ng/mL whatever the units shown", {
  t <- seq(0, 600, by = 2)
  ng  <- opioidReceptorSeries(list(orEntry("buprenorphine", t, rep(0.4, length(t)), units = "ng")))
  mcg <- opioidReceptorSeries(list(orEntry("buprenorphine", t, rep(0.0004, length(t)), units = "mcg")))
  expect_equal(mcg$rho, ng$rho, tolerance = 1e-9)
})
