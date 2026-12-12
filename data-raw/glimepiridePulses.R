# Fit the oral pulses that stand for Yoo 2011's Weibull absorption of
# glimepiride (R/drugs_glimepiride.R).  Run from the package root:
#   Rscript --vanilla data-raw/glimepiridePulses.R [n[:offset] ...]
# Drafted by Claude Code, 2026-12-12, on Steven L. Shafer's decision of that
# day ("Yes to ... glimepiride's absorption": the equations as printed,
# discretised as hydrochlorothiazide's and furosemide's are).
#
# Yoo 2011 (Eur J Clin Pharmacol 67:889-898, p. 893 and Table 2, read on the
# page images): dA(1)/dt = -WB A(1), WB = 1 - exp(-(Ka t)^gamma), Ka 0.434 /h,
# gamma 1.47, the same printed form as Van Wart's.  The bracket tends to 1,
# so the depot's rate constant tends to exactly 1 /h, and the pulses are
# absorbed at 1 /h, the Weibull's own asymptotic rate; only their fractions
# and delays are fitted.  Two compartments: Vc/F 2.34 L, Q/F 0.434 L/h,
# Vp/F 4.15 L, CL/F = (1.84 - 0.694 G(*1/*3)) (CrCL/105.3)^0.371 L/h.
#
# The fit is MINIMAX against the plasma curve POOLED over both genotypes the
# paper fitted, creatinine clearances across its studied range and three body
# sizes (CASES, below), each normalised by its own peak, held to hydrochlorothiazide's two limits:
# 0.53% over the curve and 0.01% at the peak.  The method is furosemide's
# (data-raw/furosemidePulses.R): the delays on the staircase of
# G(t) = e^t g(t), the fractions the exact minimax solution of a linear
# programme (lpSolve, which this script needs and the package does not).
KA_W <- 0.434; GAM <- 1.47; KA <- 1     # /h
VC <- 2.34; Q <- 0.434; VP <- 4.15
# The model holds CrCL to Yoo's studied 70.08-196.8 mL/min, so CL/F spans
# 0.98 to 2.31 L/h over the two genotypes; with the size switch on the
# volumes and Q move with fat-free mass about Yoo's cohort, so the cases also
# scale Vc, Vp and Q together by 0.75 and 1.33
CLCRS <- c(70.08, 90, 110, 130, 150, 170, 196.8)
CLS <- c(sapply(c(1.84, 1.84 - 0.694), function(cl0) cl0 * (CLCRS / 105.3)^0.371))
SCALES <- c(1, 0.75, 1.33)
CASES <- expand.grid(cl = CLS, scale = SCALES)
TMAX <- 24
LIM_CURVE <- 0.0053; LIM_PEAK <- 0.0001
PEAK_MARGIN <- 0.7

# The exact Weibull system for every case at once, classical Runge-Kutta at
# h = 1/4000 h (states are rows: depot, central, peripheral; cases columns)
exactCurves <- function(cl, scale, h = 1 / 4000) {
  vc <- VC * scale; vp <- VP * scale; q <- Q * scale
  wb <- function(t) 1 - exp(-(KA_W * t)^GAM)
  f <- function(t, s) {
    r <- wb(t) * s[1, ]
    rbind(-r,
          r - (cl + q) / vc * s[2, ] + q / vp * s[3, ],
          q / vc * s[2, ] - q / vp * s[3, ])
  }
  t <- seq(0, TMAX, by = h); n <- length(cl)
  s <- rbind(rep(1, n), 0, 0); out <- matrix(0, length(t), n)
  for (i in seq_along(t)) {
    out[i, ] <- s[2, ] / vc
    k1 <- f(t[i], s); k2 <- f(t[i] + h / 2, s + h / 2 * k1)
    k3 <- f(t[i] + h / 2, s + h / 2 * k2); k4 <- f(t[i] + h, s + h * k3)
    s <- s + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
  }
  list(t = t, C = out)
}

# One unit dose absorbed at KA, two compartments, by eigendecomposition
oralUnitFactory <- function(cl, scale) {
  vc <- VC * scale; vp <- VP * scale; q <- Q * scale
  A <- matrix(c(-KA, 0, 0,
                KA, -(cl + q) / vc, q / vp,
                0, q / vc, -q / vp), 3, byrow = TRUE)
  e <- eigen(A); V <- e$vectors; W <- solve(V)
  w <- Re(V[2, ] * W[, 1]) / vc; lam <- Re(e$values)
  function(t) {
    out <- numeric(length(t)); pos <- t > 0
    out[pos] <- as.vector(exp(outer(t[pos], lam)) %*% w)
    out
  }
}

EX <- exactCurves(CASES$cl, CASES$scale)
cases <- lapply(seq_len(nrow(CASES)), function(k) {
  ex <- list(t = EX$t, C = EX$C[, k])
  list(cl = CASES$cl[k], scale = CASES$scale[k],
       unit = oralUnitFactory(CASES$cl[k], CASES$scale[k]), ex = ex,
       peak = max(ex$C), tPeak = ex$t[which.max(ex$C)])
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
tt <- seq(0, 16, by = 1e-4)
hz <- 1 - exp(-(KA_W * tt)^GAM)
SS <- exp(-c(0, cumsum((head(hz, -1) + tail(hz, -1)) / 2 * diff(tt))))
GG <- exp(tt) * hz * SS
GLIM <- tail(GG, 1)
stairDelays <- function(n, s) approx(GG, tt, (seq_len(n) - s) / n * GLIM, ties = "ordered")$y

lpFractions <- function(d) {
  n <- length(d); rows <- list(); rhs <- c(); up <- list(); uprhs <- c()
  for (cs in cases) {
    grid <- sort(unique(c(seq(0, 8, by = 0.005), seq(8, TMAX, by = 0.1),
                          unlist(lapply(d, function(x) x + c(0, 0.001, 0.0025, 0.005, 0.01, 0.02, 0.04))))))
    grid <- grid[grid <= TMAX]
    M <- sapply(d, function(x) cs$unit(grid - x)) / cs$peak / LIM_CURVE
    y <- exactAt(cs, grid) / cs$peak / LIM_CURVE
    P <- sapply(d, function(x) cs$unit(cs$tPeak - x)) / cs$peak / (LIM_PEAK * PEAK_MARGIN)
    rows[[length(rows) + 1]] <- rbind(M, P); rhs <- c(rhs, y, 1 / (LIM_PEAK * PEAK_MARGIN))
    win <- seq(max(0, cs$tPeak - 0.5), cs$tPeak + 0.5, by = 0.0025)
    U <- sapply(d, function(x) cs$unit(win - x)) / cs$peak / (LIM_PEAK * PEAK_MARGIN)
    up[[length(up) + 1]] <- U; uprhs <- c(uprhs, rep(1 / (LIM_PEAK * PEAK_MARGIN), length(win)))
  }
  A <- do.call(rbind, rows); U <- do.call(rbind, up)
  con <- rbind(cbind(A, -1), cbind(-A, -1), cbind(U, -1), c(rep(1, n), 0))
  r <- lpSolve::lp("min", c(rep(0, n), 1), con,
                   c(rep("<=", 2 * nrow(A) + nrow(U)), "="), c(rhs, -rhs, uprhs, 1))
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
  keep <- best$fraction > 1e-9
  best$fraction <- best$fraction[keep] / sum(best$fraction[keep]); best$delay <- best$delay[keep]
  best$errors <- errors(best)
  best$score <- max(best$errors[["curve"]] / LIM_CURVE, best$errors[["peak"]] / LIM_PEAK)
  best
}

args <- commandArgs(TRUE)
# The shipped set is 256:0.5 (43 pulses kept; 192:0.5 kept 37 and only just
# met the curve limit, 0.530%)
if (!length(args)) args <- "256:0.5"
for (a in args) {
  parts <- strsplit(a, ":", fixed = TRUE)[[1]]
  n <- as.integer(parts[1])
  r <- if (length(parts) > 1) fitPulses(n, offsets = as.numeric(parts[2])) else fitPulses(n)
  cat(sprintf("n = %d (offset %.1f, %d kept)  score %.3f  curve %.4f%%  peak %.5f%%\n",
              n, r$s, length(r$fraction), r$score,
              100 * r$errors[["curve"]], 100 * r$errors[["peak"]]))
  cat("  fraction:", sprintf("%.6f", r$fraction), "\n")
  cat("  delay (min):", sprintf("%.4f", 60 * r$delay), "\n")
}
