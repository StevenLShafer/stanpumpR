# Fit the oral pulses that stand for Van Wart 2014's Weibull absorption of
# furosemide (R/drugs_furosemide.R).  Run from the package root:
#   Rscript --vanilla data-raw/furosemidePulses.R [n ...]
# Drafted by Claude Code, 2026-12-01, on Steven L. Shafer's decision of that
# day to port furosemide intravenous and oral, the oral Weibull approximated by
# pulses of the default oral form, as hydrochlorothiazide's (Van Wart 2013, the
# same authors and the same printed equation) and isavuconazole's are.
#
# Van Wart 2014 (Biopharm Drug Dispos 35:119-133, p. 123 and Table 2, read on
# the page images): dApo/dt = -(1 - exp(-(ka TSLD)^gamma)) Apo, TSLD the time
# since the dose in hours, ka 1.28 /h, gamma 1.56, F 0.591 on the depot.  The
# bracket tends to 1, so the depot's rate constant tends to exactly 1 /h: the
# pulses are absorbed at 1 /h, the Weibull's own asymptotic rate, and only
# their fractions and delays are fitted.  Three compartments: Vc 5.97 L,
# CLd1 1.10 L/h, Vp1 18.1 L, CLd2 2.55 L/h, Vp2 3.01 L, CLNR 2.02 L/h, and
# CLR = 3.97 x CLCR/102 L/h.
#
# The fit is MINIMAX against the plasma curve POOLED over the four creatinine
# clearances the paper tabulates (120, 80, 50, 30 mL/min), each normalised by
# its own peak, with hydrochlorothiazide's two limits each scaled to 1: 0.53%
# over the curve and 0.01% at the peak.  One pulse set serves every patient,
# so it is fitted to all four.  F multiplies the exact system and the pulses
# alike, so it cancels from the normalised error.
#
# THE METHOD, which differs from hydrochlorothiazide's and isavuconazole's
# searches.  Pulses absorbed at the asymptotic rate of 1 /h give an input
# rate whose product with e^t is a STEP FUNCTION, rising by f_i e^(d_i) at
# each delay d_i; the exact Weibull input g(t) times e^t, G(t) = e^t g(t), is
# smooth and nondecreasing (its derivative is e^t S (h' + h(1 - h)) >= 0, h
# the hazard, below 1).  So the pulses are a staircase under G, and the
# natural delays are where G crosses (i - s)/n of its limit: no search, and no
# negative fraction.  A searched start (Nelder-Mead on the delays with
# Lawson's reweighted least squares for the fractions, as for isavuconazole)
# went wrong here, because furosemide's central volume is 6 L, against
# hydrochlorothiazide's 97, so the plasma curve follows the input closely and
# every kink shows: least squares turned ill-conditioned and gave negative
# fractions, and 8 pulses could not get below 3.5%.  With the delays on the
# staircase, the fractions are the exact minimax solution of a linear
# programme (lpSolve, which this script needs and the package does not) over
# every case's grid, refined around each delay where the approximation kinks,
# with each case's peak as one more row.  The offset s is searched.
KA_W <- 1.28; GAM <- 1.56; KA <- 1      # /h, /h
VC <- 5.97; Q1 <- 1.10; VP1 <- 18.1; Q2 <- 2.55; VP2 <- 3.01; CLNR <- 2.02
CLCRS <- c(120, 80, 50, 30)
TMAX <- 24
LIM_CURVE <- 0.0053; LIM_PEAK <- 0.0001

clOf <- function(clcr) 3.97 * clcr / 102 + CLNR

# The exact Weibull system, classical Runge-Kutta at h = 1/4000 h
exactCurve <- function(cl, h = 1 / 4000) {
  wb <- function(t) 1 - exp(-(KA_W * t)^GAM)
  f <- function(t, s) {
    r <- wb(t) * s[1]
    c(-r,
      r - (cl + Q1 + Q2) / VC * s[2] + Q1 / VP1 * s[3] + Q2 / VP2 * s[4],
      Q1 / VC * s[2] - Q1 / VP1 * s[3],
      Q2 / VC * s[2] - Q2 / VP2 * s[4])
  }
  t <- seq(0, TMAX, by = h); s <- c(1, 0, 0, 0); out <- numeric(length(t))
  for (i in seq_along(t)) {
    out[i] <- s[2] / VC
    k1 <- f(t[i], s); k2 <- f(t[i] + h / 2, s + h / 2 * k1)
    k3 <- f(t[i] + h / 2, s + h / 2 * k2); k4 <- f(t[i] + h, s + h * k3)
    s <- s + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  list(t = t, C = out)
}

# One unit dose absorbed at KA, three compartments, by eigendecomposition
oralUnitFactory <- function(cl) {
  A <- matrix(c(-KA, 0, 0, 0,
                KA, -(cl + Q1 + Q2) / VC, Q1 / VP1, Q2 / VP2,
                0, Q1 / VC, -Q1 / VP1, 0,
                0, Q2 / VC, 0, -Q2 / VP2), 4, byrow = TRUE)
  e <- eigen(A); V <- e$vectors; W <- solve(V)
  w <- Re(V[2, ] * W[, 1]) / VC; lam <- Re(e$values)
  function(t) {
    out <- numeric(length(t)); pos <- t > 0
    out[pos] <- as.vector(exp(outer(t[pos], lam)) %*% w)
    out
  }
}

cases <- lapply(CLCRS, function(clcr) {
  cl <- clOf(clcr)
  ex <- exactCurve(cl)
  list(clcr = clcr, unit = oralUnitFactory(cl), ex = ex, peak = max(ex$C),
       tPeak = ex$t[which.max(ex$C)])
})
exactAt <- function(case, t) approx(case$ex$t, case$ex$C, t)$y

pulseCurve <- function(case, t, fraction, delay)
  Reduce(`+`, Map(function(f, d) f * case$unit(t - d), fraction, delay))

gridFor <- function(delay)
  sort(unique(c(seq(0, TMAX, by = 0.02),
                unlist(lapply(delay, function(d) d + c(-1e-6, 0, 1e-6, 0.005, 0.01, 0.02))))))

errors <- function(x) {
  per <- sapply(cases, function(cs) {
    grid <- gridFor(x$delay); grid <- sort(unique(c(grid[grid >= 0 & grid <= TMAX], cs$tPeak)))
    p <- pulseCurve(cs, grid, x$fraction, x$delay)
    c(curve = max(abs(p - exactAt(cs, grid))) / cs$peak,
      peak = abs(max(p) / cs$peak - 1))
  })
  c(curve = max(per["curve", ]), peak = max(per["peak", ]))
}

# G(t) = e^t g(t), g the exact Weibull input density
tt <- seq(0, 8, by = 1e-4)
hz <- 1 - exp(-(KA_W * tt)^GAM)
SS <- exp(-c(0, cumsum((head(hz, -1) + tail(hz, -1)) / 2 * diff(tt))))
GG <- exp(tt) * hz * SS
GLIM <- tail(GG, 1)
stairDelays <- function(n, s) approx(GG, tt, (seq_len(n) - s) / n * GLIM, ties = "ordered")$y

# The minimax fractions for fixed delays: minimise t subject to
# |A f - y| <= t (each row already divided by its limit), f >= 0, sum f = 1
lpFractions <- function(d) {
  n <- length(d); rows <- list(); rhs <- c()
  for (cs in cases) {
    grid <- sort(unique(c(seq(0, 6, by = 0.005), seq(6, TMAX, by = 0.1),
                          unlist(lapply(d, function(x) x + c(0, 0.001, 0.0025, 0.005, 0.01, 0.02, 0.04))))))
    grid <- grid[grid <= TMAX]
    M <- sapply(d, function(x) cs$unit(grid - x)) / cs$peak / LIM_CURVE
    y <- exactAt(cs, grid) / cs$peak / LIM_CURVE
    P <- sapply(d, function(x) cs$unit(cs$tPeak - x)) / cs$peak / LIM_PEAK
    rows[[length(rows) + 1]] <- rbind(M, P); rhs <- c(rhs, y, 1 / LIM_PEAK)
  }
  A <- do.call(rbind, rows)
  con <- rbind(cbind(A, -1), cbind(-A, -1), c(rep(1, n), 0))
  r <- lpSolve::lp("min", c(rep(0, n), 1), con,
                   c(rep("<=", 2 * nrow(A)), "="), c(rhs, -rhs, 1))
  if (r$status != 0) stop("the linear programme failed")
  list(fraction = pmax(r$solution[1:n], 0), delay = d)
}

fitPulses <- function(n, offsets = seq(0.1, 0.9, by = 0.1)) {
  best <- NULL
  for (s in offsets) {
    x <- lpFractions(stairDelays(n, s)); e <- errors(x)
    sc <- max(e[["curve"]] / LIM_CURVE, e[["peak"]] / LIM_PEAK)
    if (is.null(best) || sc < best$score)
      best <- list(n = n, s = s, fraction = x$fraction, delay = x$delay, errors = e, score = sc)
  }
  # pulses with no weight are dropped; the rest are what is shipped
  keep <- best$fraction > 1e-9
  best$fraction <- best$fraction[keep] / sum(best$fraction[keep]); best$delay <- best$delay[keep]
  best$errors <- errors(best)
  best$score <- max(best$errors[["curve"]] / LIM_CURVE, best$errors[["peak"]] / LIM_PEAK)
  best
}

args <- commandArgs(TRUE)
ns <- if (length(args)) as.integer(args) else c(32, 40, 44, 48)
for (n in ns) {
  r <- fitPulses(n)
  cat(sprintf("n = %d (offset %.1f, %d kept)  score %.3f  curve %.4f%%  peak %.5f%%\n",
              n, r$s, length(r$fraction), r$score,
              100 * r$errors[["curve"]], 100 * r$errors[["peak"]]))
  cat("  fraction:", sprintf("%.6f", r$fraction), "\n")
  cat("  delay (min):", sprintf("%.4f", 60 * r$delay), "\n")
}
