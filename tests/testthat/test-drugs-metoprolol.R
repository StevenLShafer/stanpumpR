# Metoprolol (R/drugs_metoprolol.R): Lammers 2017's two compartments with
# first-order oral absorption in healthy men, by CYP2D6 phenotype.
# Drafted by Claude Code, 2026-10-19.

# Lammers LA et al., Clin Pharmacokinet 2017;56:1231-1244, Table 3 (control)
CL <- 65.8; V1 <- 187; Q <- 74.5; V2 <- 97.6; KA <- 1.19; F <- 0.45

events <- data.frame(Time = double(), Event = character())

test_that("the parameters are Table 3's, in minutes", {
  PK <- getDrugPK("metoprolol", 80, 186, 23, "male", adjustToFFM = FALSE)
  set <- PK$PK$default
  expect_equal_rounded(V1, set$v1)
  expect_equal_rounded(V2, set$v2)
  expect_equal_rounded(CL / 60, set$cl1)
  expect_equal_rounded(Q / 60, set$cl2)
  expect_equal(set$cl3, 0)
  expect_equal_rounded(KA / 60, set$ka_PO)
  expect_equal_rounded(F, set$bioavailability_PO)
  expect_equal(PK$tPeak, 5)
  # Vss 285 L; terminal half-life 3.4 h
  expect_equal(round(log(2) / set$lambda_2 / 60, 1), 3.4)
})

test_that("intermediate and normal metabolisers are the typical subject", {
  normal <- metoprolol(80, 186, 23, "male", FALSE, cyp2d6 = "normal")$PK$default
  inter  <- metoprolol(80, 186, 23, "male", FALSE, cyp2d6 = "intermediate")$PK$default
  expect_identical(normal, inter)
})

test_that("the poor and ultrarapid metaboliser factors are the fixed ones", {
  poor <- metoprolol(80, 186, 23, "male", FALSE, cyp2d6 = "poor")$PK$default
  ultra <- metoprolol(80, 186, 23, "male", FALSE, cyp2d6 = "ultrarapid")$PK$default
  expect_equal_rounded(CL * 0.44 / 60, poor$cl1)
  expect_equal(poor$bioavailability_PO, 1)        # 0.45 x 2.28 = 1.03, held at 1
  expect_equal_rounded(CL * 2.01 / 60, ultra$cl1)
  expect_equal_rounded(F * 0.43, ultra$bioavailability_PO)
  # getDrugPK passes the Patient Profile's phenotype through
  PK <- getDrugPK("metoprolol", 80, 186, 23, "male", adjustToFFM = FALSE,
                  cyp2d6 = "poor")$PK$default
  expect_equal(PK$cl1, poor$cl1)
  expect_error(metoprolol(80, 186, 23, "male", cyp2d6 = "fast"), "Invalid cyp2d6")
})

test_that("an oral dose is 45% bioavailable: AUC ratio to IV", {
  run <- function(units) simulateDrugsWithCovariates(
    data.frame(Drug = "metoprolol", Time = 0, Dose = 100, Units = units),
    events, 80, 186, 23, "male", 3000, FALSE, adjustToFFM = FALSE)$metoprolol$wide
  auc <- function(w) sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2)
  ratio <- auc(run("mg PO")) / auc(run("mg"))
  expect_lt(abs(ratio - F), 0.02)
})

test_that("size scaling: fat-free mass with the switch on, published values off", {
  # Lammers 2017 Table 1: 12 men, 80 kg, 186 cm, 23 years (read on the PDF).
  k <- cohortFactorsIndependent(list(weight = 80, height = 186, age = 23, men = 12, women = 0))
  r <- ffmRatioMaleIndependent(110, 180, 50)
  on <- metoprolol(110, 180, 50, "male", adjustToFFM = TRUE)$PK$default
  off <- metoprolol(110, 180, 50, "male", adjustToFFM = FALSE)$PK$default
  expect_equal_rounded(V1 * r / k$volume, on$v1)
  expect_equal_rounded(CL / 60 * r^0.75 / k$clearance, on$cl1)
  expect_equal(metoprolol(80, 186, 23, "male")$PK$default$v1, V1, tolerance = 1e-12)
  expect_equal_rounded(V1, off$v1)
})

test_that("metoprolol is a vasoactive drug with no MEAC or band", {
  dd <- getDrugDefaultsGlobal()
  row <- dd[dd$Drug == "metoprolol", ]
  expect_identical(row$Category, VASOACTIVE_DRUG_CATEGORY)
  expect_equal(c(row$MEAC, row$Lower, row$Upper), c(0, 0, 0))
  expect_true(all(c("mg", "mg PO", "mg PO bid") %in% unlist(row$Units)))
})

test_that("pregnancy: clearance, volumes and Q x 1.5 and oral bioavailability x 0.5, not in a poor metaboliser", {
  # Ryu 2015's CL/F x 2.96 split by a well-stirred liver at extraction 0.5.
  # A woman of 30 years, 70 kg, 165 cm, fat-free-mass scaling on.
  on  <- getDrugPK("metoprolol", 70, 165, 30, SEX_FEMALE, pregnant = TRUE)
  off <- getDrugPK("metoprolol", 70, 165, 30, SEX_FEMALE, pregnant = FALSE)
  expect_identical(off, getDrugPK("metoprolol", 70, 165, 30, SEX_FEMALE))
  a <- on$PK$default; b <- off$PK$default
  expect_equal(a$cl1 / b$cl1, METOPROLOL_PREGNANCY_CL_FACTOR, tolerance = 1e-6)
  expect_equal(a$bioavailability_PO / b$bioavailability_PO,
               METOPROLOL_PREGNANCY_F_FACTOR, tolerance = 1e-6)
  expect_equal(c(METOPROLOL_PREGNANCY_CL_FACTOR, METOPROLOL_PREGNANCY_F_FACTOR),
               c(1.5, 0.5))
  # x 1/1.122, Lammers's cohort of 80 kg, 186 cm men (the anchor)
  expect_equal_rounded(1.399444225 / cohortFactorsIndependent(
    list(weight = 80, height = 186, age = 23, men = 12, women = 0))$clearance, a$cl1)
  expect_equal_rounded(0.225, a$bioavailability_PO)
  for (p in c("v1", "v2", "cl2"))
    expect_equal(a[[p]] / b[[p]], METOPROLOL_PREGNANCY_V_FACTOR, tolerance = 1e-12, info = p)
  expect_identical(a[c("v3", "cl3", "ka_PO", "tlag_PO")], b[c("v3", "cl3", "ka_PO", "tlag_PO")])
  # Every rate constant is unchanged, so the half-lives are (Hogstedt 1985:
  # 5.38 vs 5.36 h intravenously, 3.42 vs 3.42 h orally)
  expect_equal(c(a$cl1 / a$v1, a$cl2 / a$v1, a$cl2 / a$v2),
               c(b$cl1 / b$v1, b$cl2 / b$v1, b$cl2 / b$v2), tolerance = 1e-12)
  expect_match(on$reference, "Ryu", fixed = TRUE)
  expect_no_match(off$reference, "Ryu", fixed = TRUE)
  # The other phenotypes take the factors on top of their own
  for (phenotype in c("intermediate", "ultrarapid")) {
    p1 <- getDrugPK("metoprolol", 70, 165, 30, SEX_FEMALE, cyp2d6 = phenotype,
                    pregnant = TRUE)$PK$default
    p0 <- getDrugPK("metoprolol", 70, 165, 30, SEX_FEMALE,
                    cyp2d6 = phenotype)$PK$default
    expect_equal(p1$cl1 / p0$cl1, METOPROLOL_PREGNANCY_CL_FACTOR, tolerance = 1e-6)
    expect_equal(p1$bioavailability_PO / p0$bioavailability_PO,
                 METOPROLOL_PREGNANCY_F_FACTOR, tolerance = 1e-6)
  }
  # Pregnancy cannot induce an absent enzyme: a poor metaboliser is unchanged
  poor1 <- getDrugPK("metoprolol", 70, 165, 30, SEX_FEMALE, cyp2d6 = "poor",
                     pregnant = TRUE)
  poor0 <- getDrugPK("metoprolol", 70, 165, 30, SEX_FEMALE, cyp2d6 = "poor")
  expect_identical(poor1, poor0)
  expect_no_match(poor1$reference, "Ryu", fixed = TRUE)
})

test_that("the effect site peaks 5 min after a bolus (heart rate, Ritchie 1998)", {
  PK <- getDrugPK("metoprolol", 70, 170, 60, "male")
  expect_equal(PK$tPeak, 5)
  pk <- PK$PK$default
  coef <- c(pk$p_coef_bolus_l1, pk$p_coef_bolus_l2, pk$p_coef_bolus_l3)
  lambda <- c(pk$lambda_1, pk$lambda_2, pk$lambda_3)
  expect_equal(effectSitePeakTime(coef, lambda, pk$ke0), 5, tolerance = 1e-4)
})
