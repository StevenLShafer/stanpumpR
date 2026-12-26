# Mannitol's clearance and its renal share: the numbers R/drugs_mannitol.R
# (CL1'S ANCHOR), mannitol's row of inst/extdata/physiologyParameters.csv,
# docs/mannitol.md and the help pages quote.  Run from the repository's root:
#
#   Rscript --vanilla data-raw/mannitolClearance.R
#
# It writes nothing.  Base R only: the fat-free mass, the creatinine clearance
# and the pharmacokinetics are written out here, not taken from the package,
# so that it is a second computation of what the model does.
# Drafted by Claude Code, 2026-12-26, for the two changes Steven L. Shafer
# asked for that day ("Build both").

# ---------------------------------------------------------------------------
# 1. The anchor.  Kaneda 2010 (J Clin Pharmacol 50:536-543), Table I, the
#    1.0 g/kg group: M:F 3:9, 56 y, 168 cm, 93 kg, creatinine 0.8 mg/dL,
#    Cockcroft-Gault 120 +/- 48 mL/min.  Table IV: theta 4 (CL1) 0.0683 L/min.
# ---------------------------------------------------------------------------
ffm <- function(w, h, a, male) {                       # Al-Sallami 2015
  bmi <- w / (h / 100)^2
  if (male) (0.88 + 0.12 / (1 + (a / 13.4)^(-12.7))) * 9270 * w / (6680 + 216 * bmi)
  else (1.11 - 0.11 / (1 + (a / 7.1)^(-1.1))) * 9270 * w / (8780 + 244 * bmi)
}
cg <- function(w, a, male, scr) (140 - a) * w / (72 * scr) * if (male) 1 else 0.85
pkWeight <- function(w, h, a, male) 70 * ffm(w, h, a, male) / ffm(70, 170, 35, TRUE)
geometric <- function(man, woman, men = 3, women = 9)
  exp((men * log(man) + women * log(woman)) / (men + women))

reference <- cg(70, 35, TRUE, 0.9)
onFFM <- geometric(cg(pkWeight(93, 168, 56, TRUE), 56, TRUE, 0.8),
                   cg(pkWeight(93, 168, 56, FALSE), 56, FALSE, 0.8))
onTotal <- geometric(cg(93, 56, TRUE, 0.8), cg(93, 56, FALSE, 0.8))
cat(sprintf("The reference man's Cockcroft-Gault: %.2f mL/min\n", reference))
cat(sprintf("Kaneda's 1 g/kg patients, on the fat-free-mass weight: %.2f mL/min (man %.1f kg, woman %.1f kg)\n",
            onFFM, pkWeight(93, 168, 56, TRUE), pkWeight(93, 168, 56, FALSE)))
cat(sprintf("  until 2026-12-26 the model gave them 0.07 x %.2f / %.2f = %.4f L/min, %.0f%% of the 0.0683 measured\n",
            onFFM, reference, 0.07 * onFFM / reference, 100 * 0.07 * onFFM / reference / 0.0683))
cl1 <- 0.0683 * reference / onFFM
cat(sprintf("  anchored there, the reference man's CL1 is 0.0683 x %.2f / %.2f = %.4f L/min\n",
            reference, onFFM, cl1))
cat(sprintf("Kaneda's 1 g/kg patients, on total weight: %.1f mL/min   [Table I: 120 +/- 48]\n", onTotal))
cat(sprintf("  with the fat-free-mass switch off they get 0.07 x %.1f / %.2f = %.4f L/min\n\n",
            onTotal, reference, 0.07 * onTotal / reference))

# ---------------------------------------------------------------------------
# 2. The reference man's model, solved by its eigenvalues.
# ---------------------------------------------------------------------------
model <- c(v1 = 2.918, v2 = 9.160, v3 = 12.506, cl1 = cl1, cl2 = 2.135, cl3 = 0.165)
system <- function(p) {
  k10 <- p[["cl1"]] / p[["v1"]]; k12 <- p[["cl2"]] / p[["v1"]]; k13 <- p[["cl3"]] / p[["v1"]]
  k21 <- p[["cl2"]] / p[["v2"]]; k31 <- p[["cl3"]] / p[["v3"]]
  matrix(c(-(k10 + k12 + k13), k21, k31, k12, -k21, 0, k13, 0, -k31), 3, byrow = TRUE)
}
halfLife <- function(p) log(2) / min(abs(eigen(system(p))$values)) / 60        # hours
afterInfusion <- function(p, grams, duration, t) {      # mg/mL at t minutes from the start
  e <- eigen(system(p)); V <- e$vectors; L <- e$values; u <- solve(V) %*% c(1, 0, 0)
  Re((V %*% (u * (exp(L * duration) - 1) / L * exp(L * (t - duration))))[1]) *
    grams / duration / p[["v1"]]
}
withClearance <- function(cl) { p <- model; p[["cl1"]] <- cl; p }

cat("Rudehill 1993, 1 g/kg over 30 minutes (observed: 5.91 mg/mL at the end, 0.58 at 8 hours,\n",
    " clearance 87 mL/min, terminal half-life 2.4 h), in the reference man:\n", sep = "")
for (cl in c(0.07, cl1))
  cat(sprintf("  CL1 %.4f L/min: %.2f mg/mL at the end, %.2f at 8 hours, terminal half-life %.1f h\n",
              cl, afterInfusion(withClearance(cl), 70, 30, 30),
              afterInfusion(withClearance(cl), 70, 30, 480), halfLife(withClearance(cl))))

# ---------------------------------------------------------------------------
# 3. The renal share.  The label: about 36 hours in renal impairment
#    including acute and end-stage renal failure.
# ---------------------------------------------------------------------------
cat("\nTerminal half-life by the renal share of the clearance:\n")
for (share in c(0.8, 0.9, 1)) {
  tenth <- halfLife(withClearance(cl1 * (1 - share + share * 0.1)))
  none <- if (share < 1) sprintf("%.0f h", halfLife(withClearance(cl1 * (1 - share)))) else "not cleared"
  cat(sprintf("  share %.1f: %.0f h at a tenth of normal renal function; with none, %s\n",
              share, tenth, none))
}
for36 <- stats::uniroot(function(cl) halfLife(withClearance(cl)) - 36, c(0.001, 0.05))$root
cat(sprintf("  a half-life of 36 h is a total clearance of %.1f mL/min, %.0f%% of the reference man's\n",
            1000 * for36, 100 * for36 / cl1))
cat(sprintf("  Rudehill's nonrenal 14.1 mL/min alone: %.0f h\n", halfLife(withClearance(0.0141))))
cat(sprintf("  a creatinine of 10 mg/dL in a 70 kg, 50-year-old man: CL1 %.4f L/min, %.0f h\n",
            0.0683 * cg(pkWeight(70, 170, 50, TRUE), 50, TRUE, 10) / onFFM,
            halfLife(withClearance(0.0683 * cg(pkWeight(70, 170, 50, TRUE), 50, TRUE, 10) / onFFM))))
