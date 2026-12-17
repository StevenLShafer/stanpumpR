# Oseltamivir and oseltamivir carboxylate (R/drugs_oseltamivir.R): Kamal 2013,
# Table 2 and the Methods' creatinine clearance.  Drafted by Claude Code,
# 2026-12-01.  Expectations are computed here from the paper and the Tamiflu
# label, not from the drug file.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
oseRun <- function(dose, units, minutes, w = 70, h = 170, age = 21, creatinine = 0.9)
  simulateDrugsWithCovariates(
    data.frame(Drug = "oseltamivir", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, w, h, age, "male", minutes, FALSE, adjustToFFM = FALSE, creatinine = creatinine)

# Kamal's CLCR: Cockcroft-Gault on Devine ideal weight (when weight exceeds
# it) per 1.73 m2 of Mosteller BSA, creatinine floored at 0.7, from 18 years;
# bedside Schwartz on the child's creatinine, floored at 0.2, below
crcl <- function(w, h, age, male, scr) {
  if (age < 18) return(0.413 * h / max(scr, 0.2))
  ibw <- (if (male) 50 else 45.5) + 2.3 * (h / 2.54 - 60)
  wt <- min(w, ibw)
  (140 - age) * wt / (72 * max(scr, 0.7)) * (if (male) 1 else 0.85) * 1.73 / sqrt(w * h / 3600)
}

test_that("switch off: the prodrug, Table 2", {
  for (w in c(15, 70, 110)) {
    set <- oseltamivir(w, 170, 40, "male", adjustToFFM = FALSE)
    pk <- set$PK$default
    expect_equal(pk$cl1 * 60, 519 * (w / 70)^0.838)
    expect_equal(pk$v1, 421)
    expect_equal(pk$cl2 * 60, 120)
    expect_equal(pk$v2, 2800)
    expect_equal(pk$ka_PO * 60, 0.775)
    expect_equal(set$metabolite$kFormation, pk$cl1 / pk$v1)
    expect_equal(set$metabolite$mwRatio, 1)
  }
})

test_that("switch off: the carboxylate, its CLCR and its volume", {
  for (p in list(c(70, 170, 21, 0.9), c(100, 180, 60, 1.6), c(55, 160, 78, 0.6),
                 c(20, 115, 6, 0.4))) {
    m <- oseltamivirCarboxylate(p[1], p[2], p[3], "male", adjustToFFM = FALSE,
                                creatinine = p[4])$PK$default
    expect_equal(m$cl1 * 60, 20.7 * (p[1] / 70)^0.560 *
                   (crcl(p[1], p[2], p[3], TRUE, p[4]) / 95)^0.487, tolerance = 1e-10)
    expect_equal(m$v1, 238 * (p[1] / 70)^0.830 - 2.25 * (p[3] - 21), tolerance = 1e-10)
  }
  ref <- oseltamivirCarboxylate(70, 170, 21, "male", adjustToFFM = FALSE, creatinine = 0.9)$PK$default
  expect_equal_rounded(c(v1 = 238, cl1 = 22.73954), c(v1 = ref$v1, cl1 = ref$cl1 * 60))
})

test_that("age is held within the 1-78 years studied, and the volume stays positive", {
  old <- oseltamivirCarboxylate(70, 170, 95, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(old$v1, 238 - 2.25 * (78 - 21))
  baby <- oseltamivirCarboxylate(5, 60, 0.2, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(baby$v1, 238 * (5 / 70)^0.830 + 2.25 * 20)
  # a small elderly woman: the additive term would leave nothing, so the
  # volume is held at a quarter of its weight term
  small <- oseltamivirCarboxylate(30, 150, 90, "female", adjustToFFM = FALSE)$PK$default
  expect_equal(small$v1, 0.25 * 238 * (30 / 70)^0.830)
  expect_gt(small$v1, 0)
})

test_that("switch on: the size covariates at pkWeight, the others by fat-free mass", {
  size <- pkSizeFactors(110, 175, 50, "female", TRUE, legacyVolume = 1, legacyClearance = 1)
  pk <- oseltamivir(110, 175, 50, "female")$PK$default
  expect_equal(pk$cl1 * 60, 519 * (size$pkWeight / 70)^0.838, tolerance = 1e-10)
  expect_equal(pk$v1, 421 * size$volume, tolerance = 1e-10)
  expect_equal(pk$v2, 2800 * size$volume, tolerance = 1e-10)
  expect_equal(pk$cl2 * 60, 120 * size$clearance, tolerance = 1e-10)
  # the parent pinned, so a change in the fat-free-mass factors shows here
  expect_equal_rounded(c(cl1 = 553.2414, v1 = 454.3531, v2 = 3021.826, cl2 = 127.0617),
                       c(cl1 = pk$cl1 * 60, v1 = pk$v1, v2 = pk$v2, cl2 = pk$cl2 * 60))
  # the carboxylate: weight terms and CLCR read at pkWeight, the age term as is
  m <- oseltamivirCarboxylate(110, 175, 50, "female", creatinine = 1.1)$PK$default
  w <- size$pkWeight
  expect_equal(m$cl1 * 60, 20.7 * (w / 70)^0.560 *
                 (crcl(w, 175, 50, FALSE, 1.1) / 95)^0.487, tolerance = 1e-10)
  expect_equal(m$v1, 238 * (w / 70)^0.830 - 2.25 * (50 - 21), tolerance = 1e-10)
  # pinned, so a change in the fat-free-mass weight shows here as well
  expect_equal_rounded(c(cl = 16.91975, v1 = 188.2975), c(cl = m$cl1 * 60, v1 = m$v1))
})

test_that("75 mg twice daily against the Tamiflu label", {
  r <- oseRun(75, "mg PO bid", 6 * 1440)
  expect_setequal(names(r), c("oseltamivir", "oseltamivirCarboxylate"))
  m <- r$oseltamivirCarboxylate$wide
  s <- m$Time >= 9 * 720 & m$Time <= 10 * 720
  auc <- sum(diff(m$Time[s]) * (head(m$Plasma[s], -1) + tail(m$Plasma[s], -1)) / 2) / 60
  # at steady state the AUC over a dose interval is the dose over CLm/F; the
  # prodrug's slow peripheral compartment (2800 L at 120 L/h, a half-time of
  # 16 h) is still filling on day 5, so the area is 0.5% short of it
  clm <- 20.7 * (crcl(70, 170, 21, TRUE, 0.9) / 95)^0.487
  expect_equal(auc, 75 / clm * 1000, tolerance = 1e-2)
  # label Table 6 (20 healthy): OC Cmax 348 ng/mL, AUC0-12 2719 ng.h/mL;
  # Table 7 (simulated, CLCR 90-140): AUC48 11224, so 2806 over 12 h
  expect_lt(abs(max(m$Plasma[s]) / 348 - 1), 0.10)
  expect_lt(abs(auc / 2806 - 1), 0.20)
  # the prodrug: label Table 6, Cmax 65 ng/mL and AUC0-12 112 ng.h/mL
  p <- r$oseltamivir$wide
  s <- p$Time >= 9 * 720 & p$Time <= 10 * 720
  aucP <- sum(diff(p$Time[s]) * (head(p$Plasma[s], -1) + tail(p$Plasma[s], -1)) / 2) / 60
  expect_equal(aucP, 75 / (519) * 1000, tolerance = 5e-3)
  expect_lt(abs(aucP / 112 - 1), 0.35)
})

test_that("the library rows", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "oseltamivir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg PO bid", "mg PO qd", "mg/kg PO",
                                       "mg/kg PO bid", "mg/kg PO qd"))
  expect_identical(row$Concentration.Units, "ng")
  expect_identical(row$Category, "Other")
  m <- lab[lab$Drug == "oseltamivirCarboxylate", ]
  expect_identical(m$Concentration.Units, "ng")
  expect_true(is.na(m$Category) || m$Category == "")
})
