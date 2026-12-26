# Where the osmolar gap's numbers come from (R/osmolarGap.R): the points of
# Garcia-Morales 2004's Figure 1a, digitized, and the simulation of what a fit
# to trough gaps can recover.  Run from the repository's root:
#
#   Rscript --vanilla data-raw/osmolarGap.R
#
# It writes nothing: it prints the numbers the header of R/osmolarGap.R and
# the help page inst/app-help/models/osmolar-gap.md quote.  Base R only, and
# its pharmacokinetics are solved here, not by the package's engines.
# Drafted by Claude Code, 2026-12-26, at the request of Steven L. Shafer
# ("Build gap monitoring").

# ---------------------------------------------------------------------------
# 1. Figure 1a of Garcia-Morales EJ et al., Crit Care Med 2004;32:986-991
#    (PMID 15071390): serum mannitol (mmol/L, GC/MS) against the osmole gap by
#    their formula 4, 1.86 (Na + K) + BUN/2.8 + glucose/18 + 10, in ten
#    neuro-intensive-care patients, 57 samples (trough, 10 minutes after the
#    infusion, and an hour after it, for two doses each).
#
#    Digitized from the figure's own image in the PDF (300 dpi): the markers
#    found by eroding the image until the fitted line and the grid were gone,
#    their centres read against the axes' ticks; eight pairs of overlapping
#    markers split in two.  41 single markers and 8 pairs are the paper's 57.
# ---------------------------------------------------------------------------
gap <- c(2.88, 6.74, 7.71, 9.32, 11.46, 11.84, 12.97, 13.54, 14.06, 14.36, 15.91, 15.96,
         16.49, 16.7, 17.26, 17.54, 17.78, 18.44, 18.62, 19.35, 19.61, 20, 20.49, 20.5,
         20.83, 24.22, 24.79, 25.72, 25.92, 26.25, 26.83, 27.62, 28.98, 29.23, 30.61, 31.31,
         34.06, 34.12, 34.79, 35.02, 35.23, 35.48, 35.88, 36.1, 36.11, 36.11, 37.06, 40.01,
         40.18, 40.7, 41.03, 44.35, 44.79, 48.31, 48.89, 49.01, 54.81)
mannitol <- c(2.56, 2.56, 11.06, 0.89, 1.57, 6.1, 3.85, 7.06, 4.09, 4.55, 4.08, 5.88,
              6.23, 1.98, 2.27, 8.39, 20.05, 4.25, 5.84, 16.06, 8.58, 1.31, 8.82, 13.3,
              17.63, 20.56, 13.32, 16.15, 11.58, 18.55, 23.06, 13.04, 19.06, 18.37, 21.31, 21.3,
              22.51, 26.22, 15.29, 7.94, 8.45, 37.86, 38.43, 20.87, 21.75, 13.57, 31.01, 17.31,
              37.77, 39.28, 6.57, 35.7, 21.4, 50.25, 32.56, 47.53, 33.76)
stopifnot(length(gap) == 57, length(mannitol) == 57)

fit <- stats::lm(mannitol ~ gap)
cat(sprintf(paste0("Figure 1a, digitized (n = %d): mannitol = %.3f x gap %+.2f, R = %.3f",
                   "   [printed: y = 0.8148 x - 5.33, R = .80]\n"),
            length(gap), stats::coef(fit)[2], stats::coef(fit)[1], stats::cor(gap, mannitol)))
cat(sprintf("  spread: gap SD %.1f mOsm/kg, mannitol SD %.1f mmol/L; symmetric (reduced major axis) slope %.2f\n",
            stats::sd(gap), stats::sd(mannitol), stats::sd(mannitol) / stats::sd(gap)))
cat(sprintf("  gap less mannitol: mean %.1f, SD %.1f mOsm/kg   [their baseline gap, formula 4: 11 +/- 5, Table 3]\n",
            mean(gap - mannitol), stats::sd(gap - mannitol)))
cat(sprintf("  within a patient, with 5 between patients: sqrt(%.1f^2 - 5^2) = %.1f mOsm/kg\n",
            stats::sd(gap - mannitol), sqrt(stats::sd(gap - mannitol)^2 - 5^2)))
lowest <- sort(mannitol)[1:19]
cat(sprintf("  the 19 lowest concentrations (the troughs are among them): mean %.1f mmol/L (%.1f to %.1f)\n\n",
            mean(lowest), min(lowest), max(lowest)))

# ---------------------------------------------------------------------------
# 2. What a fit to trough gaps recovers.  The model is stanpumpR's mannitol
#    for the reference man (70 kg, 170 cm, 35 years; getDrugPK()), solved here
#    by its eigenvalues; the likelihood is osmolarGapResiduals()'s, written
#    out; the estimate is the maximum a posteriori one on a grid.
# ---------------------------------------------------------------------------
set.seed(20261226)
# CL1 0.0860 L/min since 2026-12-26 (0.07 until then: data-raw/mannitolClearance.R).
model <- c(v1 = 2.918, v2 = 9.160, v3 = 12.506, cl1 = 0.0860, cl2 = 2.135, cl3 = 0.165)
priorMean <- 10; priorSD <- 5          # OSMOLAR_GAP_BASELINE_MEAN, _SD
sdLog <- function(cv) sqrt(log(1 + cv^2))
unitResponse <- function(p, duration, s) {
  k10 <- p[["cl1"]] / p[["v1"]]; k12 <- p[["cl2"]] / p[["v1"]]; k13 <- p[["cl3"]] / p[["v1"]]
  k21 <- p[["cl2"]] / p[["v2"]]; k31 <- p[["cl3"]] / p[["v3"]]
  A <- matrix(c(-(k10 + k12 + k13), k21, k31, k12, -k21, 0, k13, 0, -k31), 3, byrow = TRUE)
  e <- eigen(A); V <- e$vectors; L <- e$values; u <- solve(V) %*% c(1, 0, 0)
  vapply(s, function(t) {
    if (t <= 0) return(0)
    on <- min(t, duration)
    Re((V %*% (u * (exp(L * on) - 1) / L * exp(L * (t - on))))[1]) / p[["v1"]]
  }, 0)
}
plasmaMannitol <- function(clearance, volume, times, starts, gkg, duration = 20) {
  p <- model
  p[c("v1", "v2", "v3", "cl2", "cl3")] <- p[c("v1", "v2", "v3", "cl2", "cl3")] * volume
  p["cl1"] <- p["cl1"] * clearance
  rate <- gkg * 70 * 1000 / 182.17 / duration          # mOsm/min
  rowSums(matrix(vapply(starts, function(s0) rate * unitResponse(p, duration, times - s0),
                        numeric(length(times))), nrow = length(times)))
}
gridCL <- exp(seq(log(0.1), log(10), length.out = 161))
gridV <- exp(seq(log(0.3), log(3.3), length.out = 49))
study <- function(label, times, starts, gkg, truth, sigma, n = 400) {
  # the gap before the first dose is a level like any other, at time 0
  times <- c(0, times)
  predicted <- array(0, c(length(gridCL), length(gridV), length(times)))
  for (i in seq_along(gridCL)) for (j in seq_along(gridV))
    predicted[i, j, ] <- plasmaMannitol(gridCL[i], gridV[j], times, starts, gkg)
  prior <- outer((log(gridCL) / sdLog(0.35))^2, (log(gridV) / sdLog(0.35))^2, "+")
  true <- plasmaMannitol(truth, 1, times, starts, gkg)
  k <- length(times)
  estimate <- replicate(n, {
    y <- stats::rnorm(1, priorMean, priorSD) + true + stats::rnorm(k, 0, sigma)
    r <- sweep(-predicted, 3, y - priorMean, "+")
    total <- apply(r, c(1, 2), sum); squares <- apply(r^2, c(1, 2), sum)
    # r' (sigma^2 I + s^2 11')^-1 r, as osmolarGapResiduals() has it
    objective <- prior + (squares - total^2 / k) / sigma^2 + (total^2 / k) / (sigma^2 + k * priorSD^2)
    gridCL[which(objective == min(objective), arr.ind = TRUE)[1, 1]]
  })
  q <- stats::quantile(estimate, c(0.05, 0.5, 0.95))
  cat(sprintf("  %-34s residual %g: clearance x%.2f (5%% to 95%%: %.2f to %.2f)\n",
              label, sigma, q[2], q[1], q[3]))
}
every6 <- function(days) seq(0, days * 1440 - 1, by = 360)
for (truth in c(0.4, 1)) {
  cat(sprintf("True clearance x%.1f, one gap before mannitol, 1 g/kg over 20 min every 6 h:\n", truth))
  for (sigma in c(4, 6, 8)) for (days in 1:3)
    study(sprintf("%d troughs (%d day%s)", 4 * days, days, if (days > 1) "s" else ""),
          every6(days) + 355, every6(days), 1, truth, sigma)
}
cat("True clearance x0.4, 0.5 g/kg:\n")
study("8 troughs (2 days)", every6(2) + 355, every6(2), 0.5, 0.4, 6)

# ---------------------------------------------------------------------------
# 3. The model against the same paper's measured concentrations: steady-state
#    troughs for its mean dose, 0.99 g/kg, at the intervals it reports (2 to
#    8 hours), and the clearance that would put the trough at the 4.2 mmol/L
#    of the 19 lowest measured values.
# ---------------------------------------------------------------------------
cat("\nSteady-state trough for 0.99 g/kg in the reference man, and the clearance that gives 4.2 mmol/L:\n")
trough <- function(clearance, every) {
  starts <- seq(0, 5 * 1440, by = every)
  plasmaMannitol(clearance, 1, max(starts) + every - 1, starts, 0.99)
}
for (every in c(240, 360, 480)) {
  factor <- stats::uniroot(function(f) trough(f, every) - 4.2, c(0.5, 20))$root
  cat(sprintf("  every %d h: %.1f mmol/L; clearance x%.2f = %.0f mL/min\n",
              every / 60, trough(1, every), factor, factor * 1000 * model[["cl1"]]))
}
