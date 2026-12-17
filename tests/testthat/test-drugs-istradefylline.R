# istradefylline: see R/drugs_istradefylline.R (Knebel 2011, Table 1 of the
# 2007-8 FDA pharmacometrics review in the NDA 022075 file).

test_that("Table 1 at the reference subject (James lean body mass)", {
  p <- istradefylline(70, 170, 62, "male", FALSE)$PK$default
  lbm <- lbmJames(70, 170, "male")
  expect_equal(p$cl1 * 60, 5.76 * (lbm / 55.6)^0.106)
  expect_equal(p$v1, 198)
  expect_equal(p$cl2 * 60, 21.6 * (lbm / 55.6)^1.23)
  expect_equal(p$v2, 307)
  expect_equal(p$ka_PO * 60, 0.464)
  # the James lean body mass of the reference man is close to 55.6 kg
  expect_equal(lbm, 55.6, tolerance = 0.01)
})

test_that("age and weight terms", {
  p <- istradefylline(100, 180, 80, "female", FALSE)$PK$default
  lbm <- lbmJames(100, 180, "female")
  expect_equal(p$cl1 * 60, 5.76 * (lbm / 55.6)^0.106 * (80 / 62)^-0.111)
  expect_equal(p$v1, 198 * (100 / 70)^-0.0521)
  expect_equal(p$v2, 307 * (100 / 70)^1.69)
  young <- istradefylline(70, 170, 5, "male", FALSE)$PK$default
  floor <- istradefylline(70, 170, ADULT_AGE_TERM_FLOOR, "male", FALSE)$PK$default
  expect_equal(young$cl1, floor$cl1)
})

test_that("the smoker and CYP3A4 factors are recorded but not applied", {
  expect_equal(round(1 - 1 / ISTRADEFYLLINE_SMOKER, 2), 0.39)          # AUC -38% (review)
  expect_equal(round(1 / ISTRADEFYLLINE_CYP3A4_INHIBITOR - 1, 2), 0.36) # AUC +35% (review)
  expect_false(any(c("smoker", "cyp3a4") %in% names(formals(istradefylline))))
})

test_that("half-life about 67 h (label 83) and a peak about 4 h after a tablet", {
  expect_equal(pdTerminalHalfLife("istradefylline", 70, 170, 62, "male", adjustToFFM = FALSE),
               67.0, tolerance = 0.01)
  pk <- pdPeak(pdSimulate(pdRegimen("istradefylline", "mg PO", 40, 1440, 1), maximum = 1440, age = 62))
  expect_gt(pk[["t"]], 3); expect_lt(pk[["t"]], 5)
})

test_that("race and ethnicity on CL/F: the lumped level, Asian, and 'Hispanic wins'", {
  # Knebel 2011 Table 1: CL/F x 0.903 for {Hispanic/Latino, African American,
  # other}, x 1.05 for Asian, Caucasian the reference.  Shafer's rule of
  # 2026-11-29 for the two separate fields: Hispanic wins (any-match).
  expect_equal(ISTRADEFYLLINE_CL_LUMPED, 0.903)
  expect_equal(ISTRADEFYLLINE_CL_ASIAN, 1.05)
  cl <- function(race = RACE_DEFAULT, ethnicity = ETHNICITY_DEFAULT)
    istradefylline(70, 170, 55, "male", race = race, ethnicity = ethnicity)$PK$default$cl1
  base <- cl()  # notEntered / notEntered = Caucasian reference
  # Reference: White or Not entered, not Hispanic
  expect_equal(cl("white", "notHispanic"), base)
  expect_equal(cl("notEntered", "notHispanic"), base)
  # Asian (not Hispanic) x1.05
  for (r in c("asianChinese", "asianJapanese", "asianSouth", "asianOther"))
    expect_equal(cl(r, "notHispanic"), base * ISTRADEFYLLINE_CL_ASIAN, info = r)
  # Black or other (not Hispanic) x0.903
  for (r in c("black", "other"))
    expect_equal(cl(r, "notHispanic"), base * ISTRADEFYLLINE_CL_LUMPED, info = r)
  # Hispanic wins over race: White Hispanic and Asian Hispanic both x0.903
  expect_equal(cl("white", "hispanic"), base * ISTRADEFYLLINE_CL_LUMPED)
  expect_equal(cl("asianChinese", "hispanic"), base * ISTRADEFYLLINE_CL_LUMPED)
  expect_equal(cl("notEntered", "hispanic"), base * ISTRADEFYLLINE_CL_LUMPED)
  # only CL/F moves
  ref <- istradefylline(70, 170, 55, "male")$PK$default
  asian <- istradefylline(70, 170, 55, "male", race = "asianChinese")$PK$default
  expect_equal(asian[c("v1", "v2", "cl2")], ref[c("v1", "v2", "cl2")])
  # getDrugPK() passes both fields through
  g <- function(race, ethnicity = ETHNICITY_DEFAULT)
    getDrugPK("istradefylline", 70, 170, 55, "male", race = race,
              ethnicity = ethnicity)$PK$default$cl1
  expect_equal(g("asianOther"), g("notEntered") * ISTRADEFYLLINE_CL_ASIAN)
  expect_equal(g("white", "hispanic"), g("notEntered") * ISTRADEFYLLINE_CL_LUMPED)
  expect_match(istradefylline(70, 170, 55, "male", race = "black")$reference,
               "CL/F 9.7% lower", fixed = TRUE)
  expect_match(istradefylline(70, 170, 55, "male", race = "asianChinese")$reference,
               "CL/F 5% higher", fixed = TRUE)
})
