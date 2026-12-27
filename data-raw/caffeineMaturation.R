# -----------------------------------------------------------------------------
# Caffeine's clearance maturation: the re-estimation behind
# CAFFEINE_MATURATION_PMA50 and CAFFEINE_MATURATION_HILL
# -----------------------------------------------------------------------------
# Written 2026-12-27.  Run it with
#
#     Rscript --vanilla data-raw/caffeineMaturation.R
#
# to reproduce the two constants in R/drugs_caffeine.R, the per-study ratios
# its header quotes and the ones tests/testthat/test-drugs-caffeine.R pins.
#
# No published model spans neonates to adults (PubMed, searched 2026-12-06), so
# the factor is re-estimated across six sources under AGENTS.md's rule for
# combining sources: each study simulated as it was run, inside its own studied
# range, one model fitted to the whole cloud on the log scale, weighted by
# subjects.  Never averaged.  The reasoning, the two sources deliberately left
# out and what is weak in it are in the header of R/drugs_caffeine.R; this file
# is only the arithmetic.
#
# THE ONE TRAP: caffeine() now CARRIES the factor, so a fit that reads its
# clearance straight back is circular and returns whatever is already there.
# Every model clearance below is divided by caffeineMaturation(), which
# recovers the unmatured allometric value the factor multiplies.
# -----------------------------------------------------------------------------

devtools::load_all(".", quiet = TRUE)

# preterm length from weight, for the fat-free-mass scaling
caffeineLength <- function(w) 30 + 12.5 * w^0.6

# the UNMATURED allometric clearance (L/h) and volume (L)
bare <- function(w, pnaDays)
{
  set <- caffeine(w, caffeineLength(w), pnaDays / 365.25, "male",
                  adjustToFFM = TRUE)$PK$default
  m <- caffeineMaturation(pnaDays / 365.25, NULL)
  c(cl = set$cl1 * 60 / m, v = set$v1)
}

one <- function(study, n, ga, pna, wt, obs)
{
  m <- t(mapply(bare, wt, pna))
  data.frame(study = study, n = n, ga = ga, pna = pna, wt = wt, obs = obs,
             mod = m[, "cl"], pma = ga + 52 * pna / 365.25)
}

# --- the six sources, each inside its own studied range -----------------------
charlesPNA <- c(2, 5, 9, 12, 18, 25, 35, 45)
thomsonPNA <- c(5, 12, 23, 34, 46)
engbersPNA <- c(5, 10, 16, 23, 32, 45, 61)
leePNA     <- c(7, 11, 14, 17, 21)
ponsPNA    <- c(30, 45, 60, 90, 120, 180, 250, 365)

leeWT     <- stats::approx(c(0, 21), c(1.0, 1.6), leePNA)$y
thomsonWT <- stats::approx(c(0, 46), c(1.0, 2.0), thomsonPNA)$y
ponsWT    <- stats::approx(c(0, 30, 60, 90, 180, 270, 365),
                           c(3.3, 4.5, 5.6, 6.4, 7.9, 8.9, 9.6), ponsPNA)$y

cloud <- rbind(
  # Charles 2008 Table 2: 110 infants born < 30 wk, current weight 992 g,
  # postnatal age 1-45 d
  one("charles", 110, 27.6, charlesPNA, 0.992,
      0.167 * (0.992 / 70)^0.75 * (charlesPNA / 12)^0.358),
  # Thomson 1996 abstract and Table 4: 80 infants, postconceptional age 25-41
  # wk, 0.6-2.9 kg, 80% of samples at postnatal age < 46 d
  one("thomson", 80, 30, thomsonPNA, thomsonWT,
      (0.14 * thomsonWT + 0.0024 * thomsonPNA) / 24),
  # Engbers 2021 Table 2: 39 infants, gestational age 24.0-28.0 wk, birth
  # weight 800 g; its clearance is zero at postnatal age 0, so from 5 d
  one("engbers", 39, 25.6, engbersPNA, 0.95, 9.99e-3 * (engbersPNA / 23)^0.505),
  # Lee 2002, this library's caffeineNeonatal: 18 preterm neonates, treated
  # until at least 1.8 kg, so they grew across the window
  one("lee", 18, 28.9, leePNA, leeWT,
      mapply(function(a, b) caffeineNeonatal(a, caffeineLength(a), b / 365.25,
                                             "male", TRUE)$PK$default$cl1 * 60,
             leeWT, leePNA)),
  # Pons 1988 Fig. 1B: 21 infants of mean gestational age 36.75 wk.  Its own
  # curve is zero at postnatal age 17.6 d and negative before, so it is used
  # from 28 d.  It reports NO weights; these are a reference infant's growth.
  one("pons", 21, 36.75, ponsPNA, ponsWT,
      (0.127 - 0.173 * exp(-0.0176 * ponsPNA)) * ponsWT),
  # Aranda 1979: 7 infants sampled 30 min to 72 h, gestational age not
  # reported so read as a term birth.  Its 5-6 month band is excluded: one of
  # its two infants was on phenytoin and phenobarbitone, both CYP1A2 inducers.
  one("aranda", 7, 40, c(53, 114), c(5.0, 6.6), c(0.0315 * 5.0, 0.1046 * 6.6)))

# --- the fit -----------------------------------------------------------------
objective <- function(p, d)
{
  m <- d$pma^exp(p[2]) / (exp(p[1])^exp(p[2]) + d$pma^exp(p[2]))
  sum(d$n * (log(d$mod * m) - log(d$obs))^2) / sum(d$n)
}
fitTo <- function(d)
{
  r <- stats::optim(c(log(60), log(5)), objective, d = d,
                    control = list(reltol = 1e-12, maxit = 5000))
  c(pma50 = exp(r$par[1]), hill = exp(r$par[2]), rms = sqrt(r$value))
}

p <- fitTo(cloud)
cat(sprintf("\n%d infants in six sources\n", sum(sapply(split(cloud$n, cloud$study), `[`, 1))))
cat(sprintf("  fitted   PMA50 %.3f wk   Hill %.4f   weighted RMS %.2f%%\n",
            p[["pma50"]], p[["hill"]], 100 * (exp(p[["rms"]]) - 1)))
cat(sprintf("  ADOPTED  PMA50 %.1f wk   Hill %.2f   weighted RMS %.2f%%\n",
            CAFFEINE_MATURATION_PMA50, CAFFEINE_MATURATION_HILL,
            100 * (exp(sqrt(objective(log(c(CAFFEINE_MATURATION_PMA50,
                                            CAFFEINE_MATURATION_HILL)), cloud))) - 1)))

mat <- function(pma) pma^CAFFEINE_MATURATION_HILL /
  (CAFFEINE_MATURATION_PMA50^CAFFEINE_MATURATION_HILL + pma^CAFFEINE_MATURATION_HILL)
cloud$ratio <- cloud$mod * mat(cloud$pma) / cloud$obs
cat("\nper study, predicted over observed (the header's and the tests' figures)\n")
for (nm in unique(cloud$study))
{
  d <- cloud[cloud$study == nm, ]
  cat(sprintf("  %-9s n=%3d  PMA %4.0f-%4.0f wk   geometric mean %.3f   %.3f to %.3f\n",
              nm, d$n[1], min(d$pma), max(d$pma), exp(mean(log(d$ratio))),
              min(d$ratio), max(d$ratio)))
}

cat("\nleave one source out (Pons is what anchors the transition)\n")
for (nm in unique(cloud$study))
{
  q <- fitTo(cloud[cloud$study != nm, ])
  cat(sprintf("  without %-9s PMA50 %6.2f wk   Hill %.3f\n", nm, q[["pma50"]], q[["hill"]]))
}

# --- Le Guennec 1985, a check and not a fitted source ------------------------
# It prints half-lives and no volume, weight or clearance, so it constrains
# clearance divided by volume and never clearance.
lgPCA   <- c(32, 36.5, 40.5, 44.5, 48.5, 52.5, 56.5, 61)
lgHalf  <- c(97.9, 89.1, 61.7, 40, 30, 12, 11.8, 6.7)
lgWT    <- c(1.5, 2.0, 2.7, 3.4, 4.2, 5.0, 5.8, 6.6)
lgRatio <- mapply(function(pca, thalf, w) {
  pna <- (pca - 30) * 365.25 / 52
  b <- bare(w, pna)
  b[["cl"]] * mat(pca) / (0.693 / thalf * b[["v"]]) }, lgPCA, lgHalf, lgWT)
cat(sprintf("\nLe Guennec 1985 (check, n = 23): geometric mean %.3f, %.3f to %.3f\n",
            exp(mean(log(lgRatio))), min(lgRatio), max(lgRatio)))
cat(sprintf("  fitted to it instead, PMA50 would be %.1f wk\n",
            fitTo(rbind(cloud[!cloud$study %in% c("pons", "aranda"),
                              setdiff(names(cloud), "ratio")],
                        data.frame(study = "leguennec", n = 23, ga = 30,
                                   pna = (lgPCA - 30) * 365.25 / 52, wt = lgWT,
                                   obs = 0.693 / lgHalf *
                                     mapply(function(a, b) bare(a, b)[["v"]], lgWT,
                                            (lgPCA - 30) * 365.25 / 52),
                                   mod = mapply(function(a, b) bare(a, b)[["cl"]], lgWT,
                                                (lgPCA - 30) * 365.25 / 52),
                                   pma = lgPCA)))[["pma50"]]))

cat("\nthe adopted factor\n")
for (q in list(c(22, 0, "22-wk preterm, birth"), c(28, 14, "28-wk preterm, 2 wk"),
               c(40, 0, "term newborn"), c(40, 183, "term, 6 months"),
               c(40, 365, "term, 1 year"), c(40, 730, "term, 2 years"),
               c(40, 12784, "35 years")))
  cat(sprintf("  %-22s M %.9f\n", q[3],
              caffeineMaturation(as.numeric(q[2]) / 365.25, as.numeric(q[1]))))
