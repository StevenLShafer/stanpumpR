# Baloxavir (R/drugs_baloxavirKoshimichi.R, Koshimichi 2020;
# R/drugs_baloxavirRetout.R, Retout 2026; the group in R/modelSelection.R).
# Drafted by Claude Code, 2026-12-01.  The expectations are the sources'
# printed equations, computed here, not read from the drug files.

ev <- data.frame(Time = numeric(0), Event = character(0), Fill = character(0))
balRun <- function(dose, units, w, h, age, sex = "male", race = RACE_DEFAULT) {
  w <- simulateDrugsWithCovariates(
    data.frame(Drug = "baloxavir", Time = 0, Dose = dose, Units = units,
               stringsAsFactors = FALSE),
    ev, w, h, age, sex, 40 * 1440, FALSE, adjustToFFM = FALSE, race = race)$baloxavir$wide
  sum(diff(w$Time) * (head(w$Plasma, -1) + tail(w$Plasma, -1)) / 2) / 60
}

test_that("Koshimichi 2020, Table 2: switch off gives the published model", {
  for (p in list(c(67.7, 170, 40), c(110, 180, 60), c(40, 150, 15))) {
    w <- p[1]
    for (sex in c("male", "female")) for (race in c(RACE_DEFAULT, RACE_ASIAN_CHINESE)) {
      set <- baloxavirKoshimichi(w, p[2], p[3], sex, adjustToFFM = FALSE, race = race)$PK$default
      asian <- race != RACE_DEFAULT
      expect_equal(set$cl1 * 60, 10.8 * (w / 67.7)^0.362 * (if (asian) 0.519 else 1))
      expect_equal(set$v1, 565 * (w / 67.7)^0.833 * (if (asian) 0.564 else 1))
      expect_equal(set$cl2 * 60, 12.4 * (w / 67.7)^0.362)
      expect_equal(set$cl3 * 60, 1.43 * (w / 67.7)^0.362)
      expect_equal(set$v2, 141 * (w / 67.7)^0.833)
      expect_equal(set$v3, 139 * (w / 67.7)^0.833)
      expect_equal(set$ka_PO * 60, 1.03 * (if (sex == "female") 0.682 else 1))
      expect_equal(set$tlag_PO, 0.345 * 60)
    }
  }
})

test_that("Retout 2026, Table 1: switch off gives the published model", {
  for (p in list(c(70, 170, 37), c(15, 98, 4), c(100, 185, 70))) {
    w <- p[1]
    for (sex in c("male", "female")) for (race in c(RACE_DEFAULT, RACE_ASIAN_SOUTH)) {
      set <- baloxavirRetout(w, p[2], p[3], sex, adjustToFFM = FALSE, race = race)$PK$default
      a <- if (race != RACE_DEFAULT) 1 else 0
      expect_equal(set$cl1 * 60, 11.02 * (w / 70)^0.467 * (1 - 0.504 * a))
      expect_equal(set$v1, 735 * (w / 70)^0.887 * (1 - 0.335 * a))
      expect_equal(set$cl2 * 60, 2.12 * (w / 70)^0.467 * (1 - 0.391 * a))
      expect_equal(set$v2, 260 * (w / 70)^0.887)
      expect_equal(set$ka_PO * 60,
                   1.39 * (1 - 0.205 * (sex == "female")) * (p[3] / 37)^0.242)
      expect_equal(set$tlag_PO, 0.223 * 60)
    }
  }
  # the age term on ka is held at the youngest patient studied, 1 year
  infant <- baloxavirRetout(8, 70, 0.4, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(infant$ka_PO * 60, 1.39 * (1 / 37)^0.242)
})

test_that("switch on: every volume and clearance read at the fat-free-mass weight", {
  w <- pkSizeFactors(110, 175, 40, "female", TRUE, legacyVolume = 1, legacyClearance = 1)$pkWeight
  k <- baloxavirKoshimichi(110, 175, 40, "female")$PK$default
  kc <- (w / 67.7)^0.362; kv <- (w / 67.7)^0.833
  expect_equal(c(k$cl1, k$cl2, k$cl3) * 60, c(10.8, 12.4, 1.43) * kc, tolerance = 1e-10)
  expect_equal(c(k$v1, k$v2, k$v3), c(565, 141, 139) * kv, tolerance = 1e-10)
  r <- baloxavirRetout(110, 175, 40, "female")$PK$default
  expect_equal(c(r$cl1, r$cl2) * 60, c(11.02, 2.12) * (w / 70)^0.467, tolerance = 1e-10)
  expect_equal(c(r$v1, r$v2), c(735, 260) * (w / 70)^0.887, tolerance = 1e-10)
  expect_equal(r$cl3, 0)
  # pinned for this patient, so a change in the fat-free-mass weight shows
  expect_equal_rounded(c(k = 11.2485, kv = 620.456, r = 11.4341, rv = 788.345),
                       c(k = k$cl1 * 60, kv = k$v1, r = r$cl1 * 60, rv = r$v1))
})

test_that("the group chooses Koshimichi from 12 years and Retout below", {
  pick <- function(w, h, a) baloxavir(w, h, a, "male")$modelChosen
  expect_identical(pick(70, 170, 35), "baloxavirKoshimichi")
  expect_identical(pick(45, 155, 12), "baloxavirKoshimichi")
  expect_identical(pick(30, 135, 9), "baloxavirRetout")
  expect_identical(pick(10, 75, 0.5), "baloxavirRetout")
  expect_identical(pick(250, 180, 50), "baloxavirRetout")   # past Koshimichi's 217.3 kg
  expect_identical(names(formals(baloxavir)),
                   c("weight", "height", "age", "sex", "adjustToFFM", "race"))
})

test_that("single doses: the AUC is the dose over CL/F, and the two sources agree for adults", {
  # a 70 kg non-Asian man, 40 mg: Koshimichi 10.8 x (70/67.7)^0.362 L/h
  cl <- 10.8 * (70 / 67.7)^0.362
  auc <- balRun(40, "mg PO", 70, 170, 35)
  expect_equal(auc, 40 / cl * 1000, tolerance = 0.02)    # 40 days of a 79-h half-life
  expect_equal_rounded(3658.659, auc, tolerance = 1e-3)
  # Retout's adult model gives 40/11.02 x 1000 = 3630 for the same man
  expect_lt(abs(auc / (40 / 11.02 * 1000) - 1), 0.02)
  # Asian adolescents and adults under 80 kg, 40 mg (Retout Table 3, CAPSTONE-1:
  # mean individual AUC 6350 ng.h/mL); a 60 kg Japanese man here
  expect_lt(abs(balRun(40, "mg PO", 60, 165, 35, race = RACE_ASIAN_JAPANESE) / 6350 - 1), 0.25)
})

test_that("children against the Xofluza label, Table 7 (5 to under 12 years)", {
  # 2 mg/kg under 20 kg: mean AUC 5830 ng.h/mL; 40 mg from 20 kg: 4360
  expect_lt(abs(balRun(2, "mg/kg PO", 17, 105, 5) / 5830 - 1), 0.25)
  expect_lt(abs(balRun(40, "mg PO", 35, 140, 10) / 4360 - 1), 0.25)
})

test_that("the library rows", {
  lab <- getDrugDefaultsGlobal()
  row <- lab[lab$Drug == "baloxavir", ]
  expect_setequal(unlist(row$Units), c("mg PO", "mg/kg PO"))
  expect_identical(row$Concentration.Units, "ng")
  expect_identical(row$Category, "Other")
  for (d in c("baloxavirKoshimichi", "baloxavirRetout")) {
    m <- lab[lab$Drug == d, ]
    expect_true(is.na(m$Category) || m$Category == "", info = d)
  }
})
