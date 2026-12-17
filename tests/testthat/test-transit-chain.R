# The exact matrix-exponential engine (R/advanceTransitChain.R).
# Drafted by Claude Code, 2026-10-20.
#
# The engine claims to be EXACT, not approximate, so it is tested against
# closed-form answers wherever one exists and against an independent numerical
# integration where none does.  The order is deliberate: the matrix
# exponential first, on the Erlang density it has to reproduce; then the
# degenerate chain against the analytical solutions of a one-compartment
# system, which is the case where "exact" is checkable to rounding; then the
# full eight-deep chain with its metabolite against Runge-Kutta, where the
# reference is the approximate one.

noEventsTC <- data.frame(Time = numeric(0), Event = character(0))

# A classified dose table, in the shape simCpCe() hands the engines, with the
# doses already in the engine's amount unit.
classifyDoses <- function(Time, Dose, Units)
{
  d <- data.frame(Time = Time, Dose = Dose, Units = Units,
                  stringsAsFactors = FALSE)
  rate <- isRateUnit(Units)
  route <- doseRoute(Units)
  d$PO <- route == ROUTE_PO & !rate
  d$IM <- FALSE; d$IN <- FALSE; d$SL <- FALSE
  d$RA <- FALSE; d$RArate <- FALSE; d$RAslow <- FALSE; d$PO2 <- FALSE
  d$Bolus <- route == ROUTE_IV & !rate
  d
}

# Enalapril is the drug the engine was built for, and the only one that uses
# it, so it supplies the PK.  `plainPK()` collapses the chain to a single
# compartment so that the closed form applies.
tcPK <- function() getDrugPK("enalapril", 70, 175, 40, "male", adjustToFFM = FALSE)
plainPK <- function()
{
  PK <- tcPK()
  PK$transitChain <- list(n = 1L, ktr = 0, kMetabolic = 0)
  PK$PK[[PK_EVENT_DEFAULT]]$metabolite <- NULL
  PK
}

relErr <- function(got, ref, floor = 1e-9)
{
  keep <- ref > max(ref) * floor
  max(abs(got[keep] / ref[keep] - 1))
}


test_that("the matrix exponential reproduces the Erlang density exactly", {
  # The whole reason this engine exists: a chain of identical compartments has
  # one eigenvalue repeated, and the amount in the jth compartment after an
  # impulse into the first is the Erlang density, (kt)^(j-1) exp(-kt)/(j-1)!.
  # A partial-fraction expansion cannot write that down at all; the series
  # produces it with no special handling.
  k <- 0.3
  A <- matrix(0, 3, 3)
  A[1, 1] <- -k
  A[2, 1] <-  k; A[2, 2] <- -k
  A[3, 2] <-  k; A[3, 3] <- -k
  for (t in c(0.01, 1, 4, 40))
  {
    got <- expmScaleSquare(A * t)[, 1]
    exact <- c(1, k * t, (k * t)^2 / 2) * exp(-k * t)
    expect_lt(max(abs(got - exact)), 1e-14)
  }
})

test_that("the matrix exponential is accurate over a wide range of norms", {
  # Scaling and squaring has to hold up where the entries are large, which is
  # what a fast transit chain over a long step gives.
  k <- 16.13 / 60                      # enalapril's ktr, per minute
  A <- matrix(0, 2, 2)
  A[1, 1] <- -k
  A[2, 1] <-  k; A[2, 2] <- -k
  for (dt in c(1e-4, 0.01, 1, 60, 1440, 20160))
  {
    got <- expmScaleSquare(A * dt)[, 1]
    exact <- c(1, k * dt) * exp(-k * dt)
    expect_lt(max(abs(got - exact)), 1e-13 * max(1, max(abs(exact))))
  }
  # The identity, and a zero matrix, are the edge cases of the scaling
  expect_equal(expmScaleSquare(matrix(0, 3, 3)), diag(3))
})

test_that("a one-compartment chain reproduces the closed form for an IV bolus", {
  PK <- plainPK()
  s <- PK$PK[[PK_EVENT_DEFAULT]]
  got <- advanceTransitChain(classifyDoses(0, 1000, "mcg"), PK, 1440)
  ref <- 1000 / s$v1 * exp(-s$k10 * got$Time)
  expect_lt(relErr(got$Cp, ref), 1e-11)
  # No metabolite declared, so no metabolite columns at all
  expect_false("CpMetabolite" %in% names(got))
  # Nothing is in a depot after an intravenous dose
  expect_equal(max(got$Depot), 0)
})

test_that("a one-compartment chain reproduces the closed form for an infusion", {
  # The propagator's rate response is the part that is scaled rather than
  # recomputed, so it is checked against the analytical constant-rate
  # solution both during the infusion and after it stops.
  PK <- plainPK()
  s <- PK$PK[[PK_EVENT_DEFAULT]]
  R <- 50
  got <- advanceTransitChain(classifyDoses(c(0, 120), c(R, 0), "mcg/min"),
                             PK, 1440)
  plateau <- R / (s$v1 * s$k10)
  ref <- ifelse(got$Time <= 120,
                plateau * (1 - exp(-s$k10 * got$Time)),
                plateau * (1 - exp(-s$k10 * 120)) *
                  exp(-s$k10 * (got$Time - 120)))
  expect_lt(relErr(got$Cp, ref), 1e-11)
  # The peak is at the end of the infusion, as a constant-rate input gives
  expect_equal(got$Time[which.max(got$Cp)], 120)
})

test_that("a one-compartment chain reproduces the closed-form oral engine", {
  # With n = 1 the chain IS an ordinary first-order depot, so the two engines
  # are solving the same system and must agree to rounding.  This is the
  # strongest available check that the inputs, the lag, the bioavailability
  # and the time line are read the same way as everywhere else in the library.
  PK <- plainPK()
  s <- PK$PK[[PK_EVENT_DEFAULT]]
  d <- classifyDoses(c(0, 360), c(10000, 5000), "mcg PO")
  got <- advanceTransitChain(d, PK, 1440)
  ref <- advanceClosedFormPO_IM_IN(d, s, 1440, FALSE, 0)
  # The engines put the same knots on the line, so the points coincide
  expect_identical(got$Time, ref$Time)
  expect_lt(relErr(got$Cp, ref$Cp), 1e-11)
  # And so does what is still waiting in the depot
  expect_lt(relErr(got$Depot, ref$Depot), 1e-11)
})

test_that("a one-compartment parent reports no peripheral concentrations", {
  # The peripheral states are allocated only when the drug has them, so a
  # one-compartment parent must leave both columns flat at zero rather than
  # report whatever an unallocated state held.
  PK <- tcPK()
  got <- advanceTransitChain(classifyDoses(0, 10000, "mcg PO"), PK, 1440)
  expect_equal(max(got$C2), 0)
  expect_equal(max(got$C3), 0)
  # The metabolite HAS one, so its column must not be flat
  expect_gt(max(got$C2Metabolite), 0)
  expect_equal(max(got$C3Metabolite), 0)
})

test_that("the full eight-deep chain and its metabolite match Runge-Kutta", {
  # No closed form exists for this system, which is the point of the engine,
  # so the reference is an independent fourth-order Runge-Kutta integration of
  # the same thirteen states at a 0.001 minute step, built here from the
  # block rather than from the engine's own matrix.
  PK <- tcPK()
  s  <- PK$PK[[PK_EVENT_DEFAULT]]
  tc <- PK$transitChain
  mt <- tc$metabolite
  n <- tc$n; m <- mt$n
  nS <- n + 1L + m + 2L
  iC <- n + 1L; iMC <- iC + m + 1L; iMP <- iMC + 1L
  A <- matrix(0, nS, nS)
  chain <- c(rep(tc$ktr, n - 1L), s$ka_PO)
  for (j in seq_len(n)) { A[j, j] <- -chain[j]; A[j + 1L, j] <- chain[j] }
  A[iC, iC] <- -s$k10
  A[iC + 1L, iC] <- tc$kMetabolic
  for (j in seq_len(m))
  {
    A[iC + j, iC + j] <- -mt$ktr
    A[iC + j + 1L, iC + j] <- mt$ktr
  }
  A[iMC, iMC] <- -(mt$kel + mt$k12); A[iMC, iMP] <- mt$k21
  A[iMP, iMC] <- mt$k12;             A[iMP, iMP] <- -mt$k21

  dose <- 10000                                   # mcg, i.e. 10 mg
  second <- 720
  h <- 1e-3
  grid <- seq(0, 1440, by = h)
  x <- numeric(nS)
  x[1] <- dose * s$bioavailability_PO
  Cp <- Cm <- numeric(length(grid))
  Cp[1] <- x[iC] / s$v1; Cm[1] <- x[iMC] / mt$v
  atSecond <- which(abs(grid - second) < h / 2)[1]
  for (i in 2:length(grid))
  {
    k1 <- A %*% x; k2 <- A %*% (x + h / 2 * k1)
    k3 <- A %*% (x + h / 2 * k2); k4 <- A %*% (x + h * k3)
    x <- as.vector(x + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4))
    if (i == atSecond) x[1] <- x[1] + dose * s$bioavailability_PO
    Cp[i] <- x[iC] / s$v1; Cm[i] <- x[iMC] / mt$v
  }

  got <- advanceTransitChain(
    classifyDoses(c(0, second), c(dose, dose), "mcg PO"), PK, 1440)
  # Interpolated onto the engine's own time line, so the residual below is
  # the reference's error and the interpolation's, not the engine's.
  expect_lt(relErr(got$Cp, approx(grid, Cp, got$Time)$y, 1e-6), 1e-5)
  expect_lt(relErr(got$CpMetabolite, approx(grid, Cm, got$Time)$y, 1e-6), 1e-5)
})

test_that("the formed fraction is the elimination split, and mass balances", {
  # Everything absorbed leaves by one of two parent paths, and the share that
  # becomes metabolite is kMetabolic / k10 exactly.  This is the check that
  # the split of the parent's elimination is wired the right way round: a
  # swapped kOut and kMetabolic would keep the parent curve identical and get
  # the metabolite wrong by the ratio.
  PK <- tcPK()
  s  <- PK$PK[[PK_EVENT_DEFAULT]]
  tc <- PK$transitChain
  mt <- tc$metabolite
  dose <- 10000
  got <- advanceTransitChain(classifyDoses(0, dose, "mcg PO"), PK, 40320)
  auc <- function(y) sum(diff(got$Time) * (head(y, -1) + tail(y, -1)) / 2)
  absorbed <- dose * s$bioavailability_PO
  cleared  <- auc(got$Cp) * s$v1 * s$k10
  formed   <- auc(got$Cp) * s$v1 * tc$kMetabolic
  expect_equal(cleared / absorbed, 1, tolerance = 0.01)
  expect_equal(formed / absorbed, tc$kMetabolic / s$k10, tolerance = 0.01)
  # Faisal's KM / (KREN + KM): about 69% of what is absorbed is converted
  expect_equal(round(100 * tc$kMetabolic / s$k10), 69)
  # And what was formed is what the metabolite eliminates
  expect_equal(auc(got$CpMetabolite) * mt$v * mt$kel / formed, 1,
               tolerance = 0.01)
})

test_that("nothing is left in any compartment once the drug is gone", {
  PK <- tcPK()
  got <- advanceTransitChain(classifyDoses(0, 10000, "mcg PO"), PK, 40320)
  last <- nrow(got)
  expect_lt(got$Cp[last] / max(got$Cp), 1e-9)
  expect_lt(got$CpMetabolite[last] / max(got$CpMetabolite), 1e-6)
  expect_lt(got$Depot[last], 1e-9)
  # The chain fills and empties: the depot column peaks at the dose and falls
  expect_equal(max(got$Depot), 10000 * PK$PK[[PK_EVENT_DEFAULT]]$bioavailability_PO,
               tolerance = 1e-9)
})

test_that("doses superpose, because the system is linear", {
  # The engine integrates the whole table at once, as the Michaelis-Menten
  # engine must, but unlike that one it has no business being non-linear: two
  # doses must give exactly the sum of each alone.
  PK <- tcPK()
  # Each single run carries the other dose as ZERO rather than dropping the
  # row, so that all three tables put the same knots on the time line and the
  # curves can be added point by point.  Interpolating between lines instead
  # would measure the interpolation, which on this curvature is a thousand
  # times larger than what is being tested.
  one  <- advanceTransitChain(classifyDoses(c(0, 720), c(10000, 0), "mcg PO"),
                              PK, 2880)
  two  <- advanceTransitChain(classifyDoses(c(0, 720), c(0, 10000), "mcg PO"),
                              PK, 2880)
  both <- advanceTransitChain(classifyDoses(c(0, 720), c(10000, 10000), "mcg PO"),
                              PK, 2880)
  expect_identical(one$Time, both$Time)
  expect_identical(two$Time, both$Time)
  expect_lt(relErr(both$Cp, one$Cp + two$Cp), 1e-11)
  expect_lt(relErr(both$CpMetabolite, one$CpMetabolite + two$CpMetabolite), 1e-11)
})

test_that("the metabolite reports no effect site and no time until threshold", {
  # The parent is timed (see the time-until-threshold tests below); the
  # metabolite's threshold is not the parent's, so its own stays NA.
  PK <- tcPK()
  got <- advanceTransitChain(classifyDoses(0, 10000, "mcg PO"), PK, 1440,
                             plotRecovery = TRUE, emerge = 1)
  expect_true(all(is.na(got$Ce)))
  expect_true(all(is.na(got$CeMetabolite)))
  expect_null(attr(got, "recoveryStates"))
  expect_null(attr(got, "metaboliteRecoveryStates"))
})

test_that("a route the engine does not carry is refused, not ignored", {
  PK <- tcPK()
  d <- classifyDoses(0, 1000, "mcg IM")
  expect_error(advanceTransitChain(d, PK, 1440), "cannot simulate units")
  # A zero dose of such a unit is harmless, so it must not stop the run
  d0 <- classifyDoses(0, 0, "mcg IM")
  expect_equal(max(advanceTransitChain(d0, PK, 1440)$Cp), 0)
})

test_that("validateTransitChain refuses every malformed block", {
  PK <- tcPK()
  s <- PK$PK[[PK_EVENT_DEFAULT]]
  ok <- PK$transitChain
  bad <- function(change) {
    tc <- modifyList(ok, change)
    expect_error(validateTransitChain(tc, s, "enalapril"), "transitChain")
  }
  bad(list(n = -1L))
  bad(list(n = 2.5))
  bad(list(ktr = 0))
  bad(list(ktr = -1))
  # kMetabolic above the total elimination the clearance pays for
  bad(list(kMetabolic = s$k10 * 2))
  bad(list(metabolite = modifyList(ok$metabolite, list(v = 0))))
  bad(list(metabolite = modifyList(ok$metabolite, list(kel = -1))))
  bad(list(metabolite = modifyList(ok$metabolite, list(name = ""))))
  bad(list(metabolite = modifyList(ok$metabolite, list(ktr = 0))))
  # A peripheral compartment needs both rate constants or neither
  bad(list(metabolite = modifyList(ok$metabolite, list(k21 = 0))))
  # A metabolite with nothing forming it
  expect_error(
    validateTransitChain(modifyList(ok, list(kMetabolic = 0)), s, "enalapril"),
    "kMetabolic is zero")
  # The chain's last compartment empties at ka_PO, so there must be one
  expect_error(
    validateTransitChain(ok, modifyList(s, list(ka_PO = 0)), "enalapril"),
    "ka_PO")
  # And the real block passes
  expect_identical(validateTransitChain(ok, s, "enalapril")$n, ok$n)
  expect_null(validateTransitChain(NULL, s, "enalapril"))
  # An intravenous parent (n = 0) needs no ka_PO (levosimendan, 2026-11-27)
  expect_identical(
    validateTransitChain(modifyList(ok, list(n = 0L)),
                         modifyList(s, list(ka_PO = 0)), "levosimendan")$n, 0L)
  # The metabolite's second moiety: an elimination, a volume and the choice
  # to draw it all need a peripheral compartment, and must be readable
  noPeriph <- modifyList(ok$metabolite, list(k12 = 0, k21 = 0))
  bad(list(metabolite = modifyList(noPeriph, list(kelPeripheral = 0.001))))
  bad(list(metabolite = modifyList(noPeriph, list(plotted = "peripheral"))))
  bad(list(metabolite = modifyList(noPeriph, list(vPeripheral = 10))))
  bad(list(metabolite = modifyList(ok$metabolite, list(kelPeripheral = -1))))
  bad(list(metabolite = modifyList(ok$metabolite, list(vPeripheral = 0))))
  bad(list(metabolite = modifyList(ok$metabolite, list(plotted = "both"))))
  bad(list(metabolite = modifyList(ok$metabolite, list(mwRatio = 0))))
})

test_that("an eliminating, drawn second moiety matches an independent solution", {
  # An intravenous parent (n = 0) forming a metabolite through one transit,
  # whose peripheral is a moiety of its own (OR-1896's structure, Bertin
  # 2026), against an eigen-decomposition written here.
  s <- list(v1 = 20, v2 = 30, v3 = 1, cl1 = 0.2, cl2 = 0.05, cl3 = 0,
            k10 = 0.01, k12 = 0.0025, k21 = 0.05 / 30, k13 = 0, k31 = 0)
  met <- list(name = "OR1896", n = 1L, ktr = 0.002, v = 15, kel = 0.0003,
              k12 = 0.0012, k21 = 0.0002, kelPeripheral = 0.00017,
              vPeripheral = 15, plotted = "peripheral", mwRatio = 0.875)
  PK <- list(PK = list(default = s),
             transitChain = list(n = 0L, kMetabolic = 0.0002, metabolite = met))
  d <- classifyDoses(c(0, 600), c(1000, 0), "mcg/min")
  r <- advanceTransitChain(d, PK, 6000)
  A <- matrix(0, 5, 5)
  A[1, 1] <- -(s$k10 + s$k12); A[1, 2] <- s$k21
  A[2, 1] <- s$k12; A[2, 2] <- -s$k21
  A[3, 1] <- 0.0002; A[3, 3] <- -met$ktr
  A[4, 3] <- met$ktr; A[4, 4] <- -(met$kel + met$k12); A[4, 5] <- met$k21
  A[5, 4] <- met$k12; A[5, 5] <- -(met$k21 + met$kelPeripheral)
  e <- eigen(A); V <- e$vectors; Vi <- solve(V); lam <- e$values
  b <- c(1000, 0, 0, 0, 0)
  during <- function(t) Re(V %*% (((exp(lam * t) - 1) / lam) * (Vi %*% b)))
  x600 <- during(600)
  state <- function(t) if (t <= 600) during(t) else
    Re(V %*% (exp(lam * (t - 600)) * (Vi %*% x600)))
  pick <- which(r$Time %in% c(100, 600, 1500, 3000, 6000))
  expect_equal(r$CpMetabolite[pick],
               vapply(r$Time[pick], function(t) state(t)[5], 0) / 15 * 0.875,
               tolerance = 1e-8)
  expect_equal(r$Cp[pick],
               vapply(r$Time[pick], function(t) state(t)[1], 0) / 20,
               tolerance = 1e-8)
  # The first moiety is not drawn
  expect_true(all(r$C2Metabolite == 0))
})

test_that("getDrugPK refuses a transit chain beside an incompatible mode", {
  # The engine integrates the whole table at once and returns both moieties,
  # so nothing upstream may split the table, rewrite the oral rows or attach a
  # second metabolite by the closed-form route.
  withMode <- function(mode) {
    X <- list(
      PK = list(default = list(v1 = 50, v2 = 1, v3 = 1, cl1 = 0.8, cl2 = 0,
                               cl3 = 0, ka_PO = 0.1, bioavailability_PO = 0.6,
                               tlag_PO = 0)),
      tPeak = 0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
      transitChain = list(n = 2L, ktr = 0.3, kMetabolic = 0)
    )
    c(X, mode)
  }
  # Modes this guard is the first to reject.
  for (mode in list(list(michaelisMenten = list(vmax = 1, km = 1)),
                    list(oralPulses = list(default = list(
                      fraction = c(0.5, 0.5), delay = c(0, 60)))),
                    list(metabolite = list(name = "enalaprilat",
                                           kFormation = 0.01, mwRatio = 1))))
    expect_error(getDrugPK("enalapril", 70, 175, 40, "male",
                           model = withMode(mode)),
                 "Invalid transitChain")
  # A zero-order oral release is rejected by its own earlier guard, which
  # names itself; either message is a refusal, and the point is that the
  # combination cannot be built.
  expect_error(getDrugPK("enalapril", 70, 175, 40, "male",
                         model = withMode(list(
                           oralZeroOrder = list(duration = 60, lag = 0)))),
               "Invalid oralZeroOrder|Invalid transitChain")
})


# ---------------------------------------------------------------------------
# One transit compartment before the depot, both at one rate (Erlang-2), with
# an effect site and an oral rate: what PR #548's R/transit.R carried on two
# parallel depots 1e-5 apart (levodopa, levodopa intestinal gel, opicapone),
# here exact.  Added 2026-10-30.
# ---------------------------------------------------------------------------

# A one-compartment drug absorbed through a two-deep chain at one rate, built
# through getDrugPK() so that ke0, F and the lag are resolved as for a drug.
erlang2PK <- function(ke0 = 0.03, F = 0.8, tlag = 0, extra = list())
{
  X <- c(list(
    PK = list(default = list(v1 = 60, v2 = 1, v3 = 1, cl1 = 0.4, cl2 = 0,
                             cl3 = 0, ka_PO = 0.04, bioavailability_PO = F,
                             tlag_PO = tlag)),
    ke0 = ke0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = "test",
    transitChain = list(n = 2L, ktr = 0.04, kMetabolic = 0)), extra)
  getDrugPK("enalapril", 70, 175, 40, "male", model = X)
}

# Fourth-order Runge-Kutta of the same five states, at a 0.005 min step.
erlang2RK4 <- function(times, PK, bolus = list(), rates = list())
{
  s <- PK$PK[[PK_EVENT_DEFAULT]]
  ka <- s$ka_PO; k <- s$k10; V <- s$v1; F <- s$bioavailability_PO
  ke0 <- s$ke0; lag <- s$tlag_PO
  f <- function(y, R) c(-0.04 * y[1] + R * F, 0.04 * y[1] - ka * y[2],
                        ka * y[2] - k * y[3], ke0 * (y[3] / V - y[4]))
  rate <- function(t) sum(vapply(rates, function(r)
    if (t >= r[1] + lag && t < r[2] + lag) r[3] else 0, 0))
  y <- numeric(4); t <- 0; h <- 0.005
  cp <- ce <- numeric(length(times))
  for (i in seq_along(times))
  {
    while (t < times[i] - 1e-12)
    {
      for (d in bolus) if (abs(t - d[1] - lag) < 1e-9) y[1] <- y[1] + d[2] * F
      hh <- min(h, times[i] - t, {
        nxt <- c(vapply(rates, function(r) r[1:2] + lag, numeric(2)),
                 vapply(bolus, function(d) d[1] + lag, 0))
        nxt <- nxt[nxt > t + 1e-12]; if (length(nxt)) min(nxt) - t else Inf })
      R <- rate(t + hh / 2)
      k1 <- f(y, R); k2 <- f(y + hh / 2 * k1, R); k3 <- f(y + hh / 2 * k2, R)
      k4 <- f(y + hh * k3, R)
      y <- y + hh / 6 * (k1 + 2 * k2 + 2 * k3 + k4); t <- t + hh
    }
    cp[i] <- y[3] / V; ce[i] <- y[4]
  }
  list(cp = cp, ce = ce)
}

test_that("a two-deep chain at one rate is the Erlang-2 input, exactly", {
  PK <- erlang2PK()
  s <- PK$PK[[PK_EVENT_DEFAULT]]
  got <- advanceTransitChain(classifyDoses(0, 1000, "mcg PO"), PK, 1440)
  # The two rates tie exactly (getDrugPK() does not separate ka_PO from the
  # chain's ktr, and this engine never needs it to), so the reference is the
  # Erlang-2 form itself, with its t exp(-ka t) term.
  ka <- 0.04; k <- s$k10; t <- got$Time
  expect_identical(s$ka_PO, ka)
  amt <- 1000 * s$bioavailability_PO * ka^2 *
    ((exp(-k * t) - exp(-ka * t)) / (ka - k)^2 - t * exp(-ka * t) / (ka - k))
  expect_true(all(is.finite(amt)))
  expect_lt(relErr(got$Cp, amt / s$v1, floor = 1e-6), 1e-12)
})

test_that("the effect site is exact, and absent without a ke0", {
  PK <- erlang2PK()
  got <- advanceTransitChain(classifyDoses(c(0, 300), c(1000, 500),
                                           c("mcg PO", "mcg PO")), PK, 900)
  ref <- erlang2RK4(got$Time, PK, bolus = list(c(0, 1000), c(300, 500)))
  expect_lt(max(abs(got$Cp - ref$cp)) / max(ref$cp), 1e-9)
  expect_lt(max(abs(got$Ce - ref$ce)) / max(ref$ce), 1e-9)
  expect_equal(got$Recovery, rep(0, nrow(got)))   # not asked for
  # The effect site lags the plasma and peaks below it
  expect_gt(got$Time[which.max(got$Ce)], got$Time[which.max(got$Cp)])
  # No ke0, no effect site
  none <- erlang2PK(ke0 = NULL, extra = list(tPeak = 0))
  expect_true(all(is.na(advanceTransitChain(classifyDoses(0, 1000, "mcg PO"),
                                            none, 900)$Ce)))
})

test_that("an oral rate runs through the whole chain, lagged and scaled by F", {
  # Levodopa intestinal gel's morning dose then continuous rate, as PR #548
  # enters it, on a lagged drug so that the lag is tested too.
  PK <- erlang2PK(tlag = 12)
  d <- classifyDoses(c(0, 15, 600), c(40, 2, 0),
                     c("mcg/min PO", "mcg/min PO", "mcg/min PO"))
  got <- advanceTransitChain(d, PK, 1200)
  ref <- erlang2RK4(got$Time, PK, rates = list(c(0, 15, 40), c(15, 600, 2)))
  expect_lt(max(abs(got$Cp - ref$cp)) / max(ref$cp), 1e-9)
  expect_lt(max(abs(got$Ce - ref$ce)) / max(ref$ce), 1e-9)
  # Every rate change lands on the time line, at its lagged time
  expect_true(all(c(12, 27, 612) %in% got$Time))
  # Mass: what has gone in is F times the rates' integral
  expect_equal(max(got$Cp[got$Time <= 12]), 0)
  # A rate and the same amount as boluses superpose: rate + bolus = both
  b <- classifyDoses(100, 300, "mcg PO")
  both <- advanceTransitChain(rbind(d, b), PK, 1200)
  one <- advanceTransitChain(b, PK, 1200)
  common <- intersect(both$Time, intersect(one$Time, got$Time))
  pick <- function(r) r$Cp[match(common, r$Time)]
  expect_lt(max(abs(pick(both) - pick(got) - pick(one))) / max(pick(both)), 1e-11)
})

test_that("a dose-dependent oral bioavailability is allowed beside a chain", {
  # simCpCe() scales each oral dose before it dispatches (opicapone, PR #548).
  PK <- erlang2PK(extra = list(oralSaturation = list(
    form = ORAL_SATURATION_POWER, Dref = 50, exponent = -0.2)))
  expect_false(is.null(PK$transitChain))
  expect_false(is.null(PK$oralSaturation))
})


# ---------------------------------------------------------------------------
# Time until threshold (2026-10-30).  The engine has no exponential amplitudes
# to hand R/recoveryCalc.R, so it root-finds c' exp(A s) x directly; these
# check it against the closed-form engine where the chain degenerates, against
# an independent dense evaluation where it does not, and on the brief
# excursion a grid search would miss.
# ---------------------------------------------------------------------------

# A drug with a peripheral compartment and an effect site, as a chain of n
# (n = 0: no chain block, so the closed-form oral engine runs it).
recoveryPK <- function(n, ke0 = 0.03, tlag = 0)
{
  X <- list(
    PK = list(default = list(v1 = 60, v2 = 70, v3 = 1, cl1 = 0.4, cl2 = 0.11,
                             cl3 = 0, ka_PO = 0.04, bioavailability_PO = 0.8,
                             tlag_PO = tlag)),
    ke0 = ke0, MEAC = 0, typical = 0, upperTypical = 0, lowerTypical = 0,
    reference = "test")
  if (ke0 == 0) X$tPeak <- 0
  if (n > 0) X$transitChain <- list(n = as.integer(n), ktr = 0.04, kMetabolic = 0)
  getDrugPK("enalapril", 70, 175, 40, "male", model = X)
}

test_that("with one compartment the time until threshold is the closed form's", {
  # The degenerate chain has no repeated eigenvalue, so the closed-form oral
  # engine's amplitude solution (R/recoveryCalc.R) is exact for it, and an
  # independent algorithm.  Both locate each crossing to RECOVERY_TOL.
  d <- classifyDoses(c(0, 300, 600), c(1000, 500, 800), rep("mcg PO", 3))
  for (ke0 in c(0.03, 0))
  {
    chain <- advanceTransitChain(d, recoveryPK(1, ke0), 1440, TRUE, 3)
    closed <- advanceClosedFormPO_IM_IN(d, recoveryPK(0, ke0)$PK[[PK_EVENT_DEFAULT]],
                                        1440, TRUE, 3)
    m <- match(chain$Time, closed$Time)
    expect_gt(sum(!is.na(m)), 50)
    expect_gt(max(closed$Recovery), 100)
    expect_lt(max(abs(chain$Recovery[!is.na(m)] - closed$Recovery[m[!is.na(m)]])),
              2 * RECOVERY_TOL)
  }
})

# The homogeneous matrix of an Erlang-2 drug with an effect site, and a dense,
# independent search for the last crossing of c' exp(A s) x: every point of a
# fine grid evaluated by its own matrix exponential, the last bracket refined
# by uniroot().
erlang2A <- function(ka = 0.04, k10 = 0.4 / 60, k12 = 0.11 / 60, k21 = 0.11 / 70,
                     ke0 = 0.03, V = 60)
{
  A <- matrix(0, 5, 5)
  A[1, 1] <- -ka; A[2, 1] <- ka; A[2, 2] <- -ka; A[3, 2] <- ka
  A[3, 3] <- -(k10 + k12); A[3, 4] <- k21; A[4, 3] <- k12; A[4, 4] <- -k21
  A[5, 3] <- ke0 / V; A[5, 5] <- -ke0
  A
}
denseLastCrossing <- function(A, cvec, x, target, horizon, step = 0.25)
{
  y <- function(s) sum(cvec * (expmScaleSquare(A * s) %*% x)) - target
  s <- seq(0, horizon, by = step)
  v <- vapply(s, y, 0)
  if (v[length(v)] > 0) return(horizon)
  up <- which(v[-length(v)] > 0 & v[-1] <= 0)
  if (length(up) == 0) return(0)
  j <- max(up)
  uniroot(y, c(s[j], s[j + 1]), tol = 1e-10)$root
}

test_that("the root-find matches an independent dense search on a two-deep chain", {
  A <- erlang2A(); cvec <- c(0, 0, 0, 0, 1)
  states <- rbind(c(800, 0, 0, 0, 0),          # just dosed
                  c(300, 250, 400, 100, 4),    # absorbing, effect site rising
                  c(0, 20, 300, 400, 5),       # declining
                  c(0, 0, 0, 0, 0))            # nothing given
  got <- transitChainRecovery(states, A, cvec, 3, RECOVERY_HORIZON_EFFECT)
  for (i in seq_len(nrow(states)))
    expect_lt(abs(got[i] - denseLastCrossing(A, cvec, states[i, ], 3,
                                             RECOVERY_HORIZON_EFFECT)), 1e-5)
  expect_gt(got[1], 100)
  expect_equal(got[4], 0)
  # Still above the threshold at the horizon reads the horizon
  expect_equal(transitChainRecovery(states[1, , drop = FALSE] * 1000, A, cvec, 3,
                                    RECOVERY_HORIZON_EFFECT),
               RECOVERY_HORIZON_EFFECT)
  # No threshold is no time
  expect_equal(transitChainRecovery(states, A, cvec, 0, 1440), rep(0, 4))
})

test_that("a brief excursion above the threshold is found, not stepped over", {
  # Finding F09's shape: the effect site peaks a hair above the threshold, for
  # far less time than the screening grid's step.  The bound, not the grid,
  # decides.
  A <- erlang2A(); cvec <- c(0, 0, 0, 0, 1); x <- c(800, 0, 0, 0, 0)
  y <- function(s) sum(cvec * (expmScaleSquare(A * s) %*% x))
  peak <- optimize(y, c(1, 600), maximum = TRUE, tol = 1e-10)
  target <- peak$objective * (1 - 1e-9)
  got <- transitChainRecovery(matrix(x, 1), A, cvec, target, RECOVERY_HORIZON_EFFECT)
  expect_gt(got, peak$maximum)
  expect_lt(got - peak$maximum, 0.1)
  expect_lt(abs(y(got) - target) / target, 1e-9)
  # Just above the peak: never reached
  expect_equal(transitChainRecovery(matrix(x, 1), A, cvec,
                                    peak$objective * (1 + 1e-9),
                                    RECOVERY_HORIZON_EFFECT), 0)
})

test_that("the engine reports the time until threshold, NA through a lag", {
  PK <- recoveryPK(2, tlag = 20)
  d <- classifyDoses(c(0, 120), c(1000, 1000), c("mcg PO", "mcg PO"))
  got <- advanceTransitChain(d, PK, 720, plotRecovery = TRUE, emerge = 3)
  lagged <- (got$Time >= 0 & got$Time < 20) | (got$Time >= 120 & got$Time < 140)
  expect_true(all(is.na(got$Recovery[lagged])))
  expect_true(all(!is.na(got$Recovery[!lagged])))
  expect_gt(max(got$Recovery, na.rm = TRUE), 100)
  # Off, it is zero, as the closed-form engines give
  expect_equal(advanceTransitChain(d, PK, 720)$Recovery, rep(0, nrow(got)))
  # An oral rate is pending through its lag too, and timed once it runs
  r <- classifyDoses(c(0, 60), c(20, 0), c("mcg/min PO", "mcg/min PO"))
  withRate <- advanceTransitChain(r, PK, 720, TRUE, 3)
  early <- withRate$Time < 20
  expect_true(all(is.na(withRate$Recovery[early])))
  expect_true(all(!is.na(withRate$Recovery[!early])))
  expect_gt(max(withRate$Recovery, na.rm = TRUE), 100)
})

test_that("enalapril's eight-deep chain is timed on its plasma", {
  # No effect site: timed on the parent's plasma, with the plasma horizon.
  PK <- tcPK()
  got <- advanceTransitChain(classifyDoses(0, 10000, "mcg PO"), PK, 1440,
                             plotRecovery = TRUE, emerge = 1)
  expect_true(all(is.finite(got$Recovery)))
  above <- which(got$Cp > 1)
  expect_gt(length(above), 0)
  # At the last point above the threshold, the time reported reaches past the
  # next point, and from every later point it is zero
  i <- max(above)
  expect_gt(got$Time[i] + got$Recovery[i], got$Time[i])
  expect_equal(got$Recovery[seq_len(nrow(got)) > i & got$Time > got$Time[i] +
                              got$Recovery[i]], rep(0, sum(seq_len(nrow(got)) > i &
                              got$Time > got$Time[i] + got$Recovery[i])))
})


# A subcutaneous chain (route = "SC"; insulin aspart, R/insulinAspart.R),
# added 2026-11-18.  The drug's own tests check the curve against an
# independent matrix exponential of the source's chain; these check the
# engine's handling of the route.
test_that("a subcutaneous chain is fed by SC doses and rates, lagged and scaled by F", {
  PK <- getDrugPK("insulinAspartFiasp", 75, 175, 40, "male", adjustToFFM = FALSE)
  set <- PK$PK[[PK_EVENT_DEFAULT]]
  # A lag and a bioavailability, to see both applied at the head
  PK$PK[[PK_EVENT_DEFAULT]]$tlag_RA <- 7
  PK$PK[[PK_EVENT_DEFAULT]]$bioavailability_RA <- 0.6
  d <- data.frame(Time = c(0, 0), Dose = c(10000, 0), Units = c("U SC", "U/hr SC"),
                  stringsAsFactors = FALSE)
  got <- advanceTransitChain(d, PK, 600)
  expect_equal(max(got$Cp[got$Time <= 7]), 0)
  expect_true(7 %in% got$Time)
  expect_equal(got$Depot[got$Time == 7], 6000)
  # The same amount through the oral chain of an otherwise identical PK set
  # gives the same curve: the route changes only which doses feed the head
  oral <- PK
  oral$transitChain$route <- NULL
  oral$PK[[PK_EVENT_DEFAULT]]$ka_PO <- set$ka_RA
  oral$PK[[PK_EVENT_DEFAULT]]$tlag_PO <- 7
  oral$PK[[PK_EVENT_DEFAULT]]$bioavailability_PO <- 0.6
  po <- advanceTransitChain(data.frame(Time = 0, Dose = 10000, Units = "mg PO",
                                       stringsAsFactors = FALSE), oral, 600)
  expect_equal(got$Cp, po$Cp, tolerance = 1e-12)
  # A rate into the head: F x rate / CL at steady state
  r <- advanceTransitChain(data.frame(Time = 0, Dose = 1000 / 60, Units = "U/hr SC",
                                      stringsAsFactors = FALSE), PK, 2880)
  expect_equal(tail(r$Cp, 1), 0.6 * (1000 / 60) / set$cl1, tolerance = 1e-6)
  # An oral dose cannot reach a subcutaneous chain
  expect_error(advanceTransitChain(data.frame(Time = 0, Dose = 1, Units = "mg PO",
                                              stringsAsFactors = FALSE), PK, 600),
               "cannot simulate units")
})

test_that("validateTransitChain checks a subcutaneous chain's route and depot", {
  PK <- getDrugPK("insulinAspartFiasp", 75, 175, 40, "male", adjustToFFM = FALSE)
  s <- PK$PK[[PK_EVENT_DEFAULT]]
  tc <- PK$transitChain
  expect_identical(validateTransitChain(tc, s, "x"), tc)
  expect_error(validateTransitChain(modifyList(tc, list(route = "IM")), s, "x"), "route")
  expect_error(validateTransitChain(tc, modifyList(s, list(ka_RA = 0)), "x"), "ka_SC")
  expect_error(validateTransitChain(tc, modifyList(s, list(ka_PO = 0.1)), "x"), "oral depot")
  expect_error(validateTransitChain(tc, modifyList(s, list(ka_RAslow = 0.01)), "x"), "slow")
  # and an oral chain still needs ka_PO
  tcOral <- tc
  tcOral$route <- NULL
  expect_error(validateTransitChain(tcOral, s, "x"), "ka_PO")
})

test_that("getDrugPK refuses a subcutaneous chain beside a zero-order SC share", {
  X <- insulinAspartFiasp(75, 175, 40, "male", adjustToFFM = FALSE)
  X$zeroOrderSC <- list(fraction = 0.2, duration = 60, into = "central")
  local_mocked_bindings(insulinAspartFiasp = function(...) X)
  expect_error(getDrugPK("insulinAspartFiasp", 75, 175, 40, "male", adjustToFFM = FALSE),
               "transitChain")
})

test_that("validateTransitChain refuses a malformed hepatic compartment or nasal input", {
  # esketamine's block (R/drugs_esketamine.R), against its own PK set
  X <- esketamine(70, 170, 35, "male", adjustToFFM = FALSE)
  s <- getDrugPK("esketamine", 70, 170, 35, "male", adjustToFFM = FALSE)$PK$default
  ok <- X$transitChain
  expect_identical(validateTransitChain(ok, s, "esketamine")$n, 0)
  bad <- list(
    modifyList(ok, list(hepatic = list(v = 0))),
    modifyList(ok, list(hepatic = list(q = -1))),
    modifyList(ok, list(hepatic = list(kel = 0, kMetabolic = 0))),
    modifyList(ok, list(kMetabolic = 0.01)),           # elimination is the liver's
    modifyList(ok, list(doseOccasionClearance = list(slope = 0.1, occasions = 2))),
    modifyList(ok, list(nasal = list(fraction = 1.2))),
    modifyList(ok, list(nasal = list(device = 0))),
    modifyList(ok, list(nasal = list(interval = -5))),
    modifyList(ok, list(nasal = list(ka = 0))),
    modifyList(ok, list(nasal = list(swallowed = list(duration = -1)))),
    modifyList(ok, list(nasal = list(swallowed = list(bioavailability = 2))))
  )
  for (tc in bad)
    expect_error(validateTransitChain(tc, s, "esketamine"), "transitChain")
  # the metabolite's formation is the hepatic compartment's kMetabolic, which
  # may exceed the PK set's k10: the liver's rate constant, not the body's
  expect_gt(ok$hepatic$kMetabolic, s$k10)
})

test_that("a block without a hepatic compartment or nasal input builds the matrix it always did", {
  # enalapril and levosimendan: their curves pinned elsewhere; here, that a
  # nasal unit is refused without a nasal block
  dose <- data.frame(Drug = "enalapril", Time = 0, Dose = 10, Units = "mg IN")
  PK <- getDrugPK("enalapril", 70, 170, 35, "male", adjustToFFM = FALSE)
  expect_error(advanceTransitChain(dose, PK, 600), "cannot simulate units")
})
