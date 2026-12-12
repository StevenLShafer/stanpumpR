# The losartan and EXP3174 model (R/drugs_losartan.R): every constant it
# carries, derived from the numbers its sources print, with the checks.
# Run with  Rscript --no-init-file data-raw/losartanDerivation.R
# (Claude Code, 2026-12-12, at the request of Steven L. Shafer.)
#
# SOURCES
#   Lo MW et al., Clin Pharmacol Ther 1995;58:641-9 (PMID 8529329), read in
#     full: Tables I-IV, the Methods' sampling times and dose bases, and
#     Figure 1 (study 1: the mean curves after a 50 mg tablet).
#   The FDA's 1995 approval review of Cozaar, NDA 020386
#     (https://www.accessdata.fda.gov/drugsatfda_docs/nda/96/020386Orig1s000rev.pdf),
#     read on the page images:
#       PDF p220, Table 13.1 (study 013): intravenous losartan 10 and 40 mg
#         over 20 minutes, n = 6 each;
#       PDF p224, Table 17.1 (study 017): intravenous EXP3174 10, 40 and
#         80 mg over 20 minutes (as the hydrochloride, its injection being
#         the HCl salt, PDF p619), n = 6 each;
#       PDF p226, Table 22.3 (study 022): 100 mg tablet and 30 mg
#         intravenous, n = 8 (a check);
#       PDF p242, Table 60.1 (study 060, Lo's study 2): the concentration
#         at the end of each 20-minute infusion, which Lo does not print.
#
# THE IDEA
#   Lo's analysis is non-compartmental: each intravenous arm gives CL, Vss
#   and a terminal exponent, three numbers where two compartments need four
#   (docs/antihypertensives.md section 15).  The FDA review prints the
#   fourth: the concentration at the end of the infusion, C20.  With CL,
#   Vss and the terminal exponent fixed, the two-compartment models form a
#   one-parameter family in V1, and C20 picks the member.  The review prints
#   C20 for three losartan arms and four EXP3174 arms, each with its own
#   CL, Vss and half-life, so each arm closes on its own and the arms check
#   each other.  The model is the solution at the arms' mean inputs.

suppressMessages(library(Matrix))

# --- the arms -----------------------------------------------------------------
H <- 60 / 1000   # mL/min to L/h

# Losartan, doses as losartan potassium.  Study 060's mean ACTUAL dose was
# 26.4 mg (Lo Table II footnote), and its CL, 558.71 mL/min, was computed on
# it: 26.4 mg / 851.18 ng.h/mL is 517 mL/min, the mean of individual ratios
# about 8% above that.  Study 013's CL is on its nominal doses.
losartanArms <- data.frame(
  study = c("013, 10 mg", "013, 40 mg", "060, 26.4 mg"),
  dose  = c(10, 40, 26.4),                     # mg
  c20   = c(594, 2501, 1452.8),                # ng/mL
  cl    = c(563, 585, 558.71) * H,             # L/h
  vss   = c(33, 26, 46.59),                    # L
  lz    = c(log(2) / 2.1, log(2) / 2.2, 0.2181) # /h; harmonic t1/2 is ln 2 / mean lambda
)

# EXP3174, doses as the free acid.  Study 017 dosed the hydrochloride (the
# injection is the HCl salt, PDF p619) and computed CL on the free acid: its
# CL is 0.90-0.91 of nominal dose / mean AUC at every dose, where the
# mean-of-ratios bias alone (CV^2, 1-4%) would put it above 1, and
# 436.905 / 473.366 = 0.923.  Study 060's mean actual dose was 16.6 mg of the
# free acid (Lo Table III footnote).
EXP_FREE_ACID <- 436.905 / (436.905 + 36.461)   # free acid / hydrochloride
expArms <- data.frame(
  study = c("017, 10 mg", "017, 40 mg", "017, 80 mg", "060, 16.6 mg"),
  dose  = c(10, 40, 80, NA) * EXP_FREE_ACID,
  c20   = c(1818, 7814, 14305, 3720.7),
  cl    = c(53.0, 48.8, 51.4, 46.93) * H,
  vss   = c(16.4, 10.3, 9.8, 10.33),
  lz    = c(log(2) / 6.9, log(2) / 6.5, log(2) / 6.6, 0.1105)
)
expArms$dose[4] <- 16.6

# --- the closure ----------------------------------------------------------------
endOfInfusion <- function(v1, v2, cl, q, T = 1 / 3)
{
  # mg/L after 1 mg over T hours into V1 (exact: constant input, matrix
  # exponential), times 1000 for ng/mL per mg
  A <- rbind(c(-(cl + q) / v1, q / v2), c(q / v1, -q / v2))
  x <- solve(A, (as.matrix(expm(A * T)) - diag(2)) %*% c(1 / T, 0))
  x[1] / v1 * 1000
}
closeTwoCompartments <- function(cl, vss, lz, c20PerMg)
{
  qFor <- function(v1) {
    v2 <- vss - v1
    uniroot(function(q) {
      k10 <- cl / v1; k12 <- q / v1; k21 <- q / v2; a <- k10 + k12 + k21
      (a - sqrt(a^2 - 4 * k10 * k21)) / 2 - lz
    }, c(1e-8, 1e5), tol = 1e-13)$root
  }
  v1 <- uniroot(function(v1) endOfInfusion(v1, vss - v1, cl, qFor(v1)) - c20PerMg,
                c(0.3, 0.99 * vss), tol = 1e-13)$root
  q <- qFor(v1)
  k10 <- cl / v1; k12 <- q / v1; k21 <- q / (vss - v1); a <- k10 + k12 + k21
  alpha <- (a + sqrt(a^2 - 4 * k10 * k21)) / 2
  c(V1 = v1, V2 = vss - v1, CL = cl, Q = q, distributionHalfLife = log(2) / alpha)
}
closeArms <- function(arms) {
  each <- t(sapply(seq_len(nrow(arms)), function(i)
    closeTwoCompartments(arms$cl[i], arms$vss[i], arms$lz[i], arms$c20[i] / arms$dose[i])))
  rownames(each) <- arms$study
  pooled <- closeTwoCompartments(mean(arms$cl), mean(arms$vss), mean(arms$lz),
                                 mean(arms$c20 / arms$dose))
  list(each = each, pooled = pooled)
}

L <- closeArms(losartanArms)
E <- closeArms(expArms)
cat("LOSARTAN, each arm and the model (L, L/h, h):\n")
print(round(rbind(L$each, model = L$pooled), 4))
cat("\nEXP3174:\n")
print(round(rbind(E$each, model = E$pooled), 4))

# --- the oral route ---------------------------------------------------------------
# Bioavailability READ: Lo's tablet, geometric mean 32.6% (Table I), the
# label's "approximately 33%".  Conversion READ: 14.3% of systemic losartan
# forms EXP3174 (Table IV, intravenous), and 8.0% of an oral dose is
# converted before it reaches the circulation (Table IV), both molar.
F_TABLET <- 0.326
F_SYSTEMIC <- 0.143
F_PRESYSTEMIC <- 0.080
MW_RATIO <- 436.905 / 461.015   # EXP3174 free acid / losartan potassium (Lo, Methods)

# Lo Figure 1 (PDF p4), read from a 400-dpi rendering: 63.2 pixels per hour,
# 483.4 per decade; the times are the Methods' sampling times.
tabletLosartan <- data.frame(
  t = c(0.25, 0.5, 0.75, 1, 1.25, 1.5, 1.75, 2, 3, 4, 5, 6, 7, 8, 10),
  C = c(43.1, 166.6, 166.6, 128.8, 175.6, 134.6, 104.9, 95.9, 50.9, 44.0,
        26.3, 16.4, 11.9, 7.94, 3.79))
tabletEXP3174 <- data.frame(
  t = c(0.75, 1, 1.25, 1.5, 1.75, 2, 3, 4, 5, 6, 7, 8, 10, 12, 18),
  C = c(10.0, 29.2, 50.9, 78.3, 104.9, 130.5, 188.6, 214.7, 191.9, 171.4,
        152.3, 122.5, 82.0, 54.6, 18.9))

# States: depot, losartan central and peripheral, the formation transit,
# EXP3174 central and peripheral (EXP3174 counted in losartan-potassium
# molar-equivalent mg until it is read out).
system6 <- function(ka, ktr) {
  kf <- F_SYSTEMIC * L$pooled[["CL"]] / L$pooled[["V1"]]
  A <- matrix(0, 6, 6)
  A[1, 1] <- -ka
  A[2, 1] <- ka * F_TABLET
  A[2, 2] <- -(L$pooled[["CL"]] + L$pooled[["Q"]]) / L$pooled[["V1"]]
  A[2, 3] <- L$pooled[["Q"]] / L$pooled[["V2"]]
  A[3, 2] <- L$pooled[["Q"]] / L$pooled[["V1"]]; A[3, 3] <- -L$pooled[["Q"]] / L$pooled[["V2"]]
  A[4, 1] <- ka * F_PRESYSTEMIC; A[4, 2] <- kf; A[4, 4] <- -ktr
  A[5, 4] <- ktr
  A[5, 5] <- -(E$pooled[["CL"]] + E$pooled[["Q"]]) / E$pooled[["V1"]]
  A[5, 6] <- E$pooled[["Q"]] / E$pooled[["V2"]]
  A[6, 5] <- E$pooled[["Q"]] / E$pooled[["V1"]]; A[6, 6] <- -E$pooled[["Q"]] / E$pooled[["V2"]]
  A
}
oral <- function(dose, ka, tlag, ktr, tt) {
  A <- system6(ka, ktr)
  X <- sapply(pmax(tt - tlag, 0), function(t) as.vector(expm(A * t) %*% c(dose, 0, 0, 0, 0, 0)))
  cbind(losartan = X[2, ] / L$pooled[["V1"]] * 1000,
        EXP3174  = X[5, ] / E$pooled[["V1"]] * 1000 * MW_RATIO)
}
lsq <- function(pred, obs) sum((log(pmax(pred, 1e-6)) - log(obs))^2)

# ka and the lag from the losartan curve (ktr does not touch it)
fitA <- NULL
for (a in log(c(0.3, 1, 3))) for (b in log(c(0.05, 0.15, 0.3))) {
  o <- optim(c(a, b), function(p)
    lsq(oral(50, exp(p[1]), exp(p[2]), 1, tabletLosartan$t)[, "losartan"], tabletLosartan$C))
  if (is.null(fitA) || o$value < fitA$value) fitA <- o
}
KA <- exp(fitA$par[1]); TLAG <- exp(fitA$par[2])
# the transit from the EXP3174 curve
fitT <- optimize(function(lk)
  lsq(oral(50, KA, TLAG, exp(lk), tabletEXP3174$t)[, "EXP3174"], tabletEXP3174$C),
  c(log(0.02), log(20)))
KTR <- exp(fitT$minimum)
cat(sprintf("\nka %.4f /h, lag %.2f min, formation transit %.4f /h (mean %.0f min)\n",
            KA, TLAG * 60, KTR, 60 / KTR))

# --- the checks -------------------------------------------------------------------
tt <- seq(0, 72, by = 0.005)
area <- function(y) sum(diff(tt) * (head(y, -1) + tail(y, -1)) / 2)
summarise <- function(label, dose, observed) {
  s <- oral(dose, KA, TLAG, KTR, tt)
  cat(sprintf("%-34s losartan Cmax %4.0f at %.2f h, AUC %5.0f | EXP3174 Cmax %4.0f at %.2f h, AUC %5.0f   [%s]\n",
              label, max(s[, 1]), tt[which.max(s[, 1])], area(s[, 1]),
              max(s[, 2]), tt[which.max(s[, 2])], area(s[, 2]), observed))
}
summarise("Lo study 1, 50 mg tablet", 50,
          "Lo: 296 at 1.0 (mean of peaks), 476 | 249 at 4.1, 1915")
summarise("study 022, 100 mg tablet", 100,
          "022 (F 0.23): 486 at 1.4, 722 | 584 at 3.x, 3561")
# steady state, 50 mg once daily for 7 days: the last day, by superposition
t7 <- seq(0, 168, by = 0.02)
s7 <- oral(50, KA, TLAG, KTR, t7)
ss <- function(col) {
  day <- t7 >= 144
  y <- Reduce(`+`, lapply(0:6, function(k) approx(t7, s7[, col], t7[day] - k * 24, rule = 2)$y))
  x <- t7[day]
  c(Cmax = max(y), tmax = x[which.max(y)] - 144,
    AUC = sum(diff(x) * (head(y, -1) + tail(y, -1)) / 2))
}
cat("50 mg daily, day 7: losartan", round(ss("losartan"), 2), "| EXP3174",
    round(ss("EXP3174"), 2),
    "  [label Table 2: 224 at 0.9, 442 | 212 at 3.5, 1685]\n")
