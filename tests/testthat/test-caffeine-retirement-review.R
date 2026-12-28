# Devin's review of PR #1470, which posted two minutes AFTER that pull request
# was merged and so reached master unread.  Four findings, every one
# reproduced on 38181b32 before it was fixed; each test here fails with its
# fix undone.
#
# The three roots:
#   - a model-supplied band was neither converted to the units the library row
#     shows nor yielded to a row the user had edited (getDrugPK(), F1 and F4);
#   - the fat-free-mass switch, turned off, gave a preterm neonate the adult
#     study's volume (F2);
#   - a measured level saved under the retired drug was stranded while its
#     doses migrated (F3).

test_that("a model's band is expressed in the units the library row is showing", {
  dd <- getDrugDefaults("caffeine")
  band <- function(d) {
    p <- getDrugPK("caffeine", weight = 1.1, height = 38, age = 14 / 365.25,
                   sex = "male", gestationalAge = 28, drugDefaults = d)
    c(p$lowerTypical, p$typical, p$upperTypical)
  }
  # as shipped, mcg/mL, which is the mg/L the band is stated in
  expect_equal(band(dd), c(5, 12.5, 20))
  # switched to ng/mL the curve is scaled by 1,000 (simCpCe()), so the band is
  # too.  Unconverted it sat a thousandfold below the curve, which is the error
  # the `band` field was written to avoid.
  ng <- dd
  ng$Concentration.Units <- "ng"
  expect_equal(band(ng), c(5000, 12500, 20000))
  pg <- dd
  pg$Concentration.Units <- "pg"
  expect_equal(band(pg), c(5e6, 12.5e6, 20e6))
})

test_that("a band typed into the Drug Library governs the model's own", {
  dd <- getDrugDefaults("caffeine")
  # the shipped row carries no band: that is what band_status
  # library_band_in_population means, and it is why any value in the row is an
  # edit (or a link's)
  expect_false(rowCarriesBand(dd))
  edited <- dd
  edited$Lower <- 8
  edited$Typical <- 11
  edited$Upper <- 15
  expect_true(rowCarriesBand(edited))
  p <- getDrugPK("caffeine", weight = 1.1, height = 38, age = 14 / 365.25,
                 sex = "male", gestationalAge = 28, drugDefaults = edited)
  expect_equal(c(p$lowerTypical, p$typical, p$upperTypical), c(8, 11, 15))
})

test_that("a band that does not declare its units is refused, not drawn", {
  # a model that omits them is a programming error: drawing the band on an
  # unknown basis is how the thousandfold error happened
  expect_error(modelBandForRow(list(lower = 5, typical = 12.5, upper = 20),
                               getDrugDefaults("caffeine")),
               "must declare")
  expect_null(modelBandForRow(NULL, getDrugDefaults("caffeine")))
})

test_that("above term there is no band at all", {
  dd <- getDrugDefaults("caffeine")
  for (who in list(list(70, 170, 35), list(8, 70, 0.5), list(14, 95, 3))) {
    p <- getDrugPK("caffeine", weight = who[[1]], height = who[[2]],
                   age = who[[3]], sex = "male", drugDefaults = dd)
    expect_equal(c(p$lowerTypical, p$typical, p$upperTypical), c(0, 0, 0))
  }
})

test_that("below term the fat-free-mass path is used whatever the switch says", {
  v <- function(ffm) caffeine(1.1, 38, 14 / 365.25, "male", adjustToFFM = ffm,
                              gestationalAge = 28)$PK$default$v1
  # the switch off gave this neonate the adult study's 50.5 L, 53 times the
  # retired caffeineNeonatal's 0.952 L
  expect_equal(v(TRUE), v(FALSE))
  expect_lt(v(FALSE), 2)
  retired <- caffeineNeonatal(1.1, 38, 14 / 365.25, "male",
                              adjustToFFM = FALSE)$PK$default$v1
  expect_equal(v(FALSE) / retired, 0.9, tolerance = 0.05)
  # and the clearance with it: the maturation was estimated against caffeine()
  # run with the switch ON (data-raw/caffeineMaturation.R), so the factor
  # belongs only on that path
  cl <- function(ffm) caffeine(1.1, 38, 14 / 365.25, "male", adjustToFFM = ffm,
                               gestationalAge = 28)$PK$default$cl1
  expect_equal(cl(TRUE), cl(FALSE))
})

test_that("an adult keeps the published values with the switch off, at any weight", {
  # this is what the Blanchard and Sawers check rests on: that study printed no
  # height, so the comparison runs at its own 79.5 kg with the switch off.
  # Scaling legacy mode by weight was tried and rejected because it took the
  # model from 0.85 to 0.75 of their measured area.
  for (p in list(c(70, 170, 35), c(50, 160, 60), c(110, 185, 25), c(79.5, 180, 21.8))) {
    set <- caffeine(p[1], p[2], p[3], "male", adjustToFFM = FALSE)$PK$default
    m <- caffeineMaturation(p[3], NULL)
    expect_equal(c(set$cl1 * 60 / m, set$v1), c(6.67, 50.5))
  }
})

test_that("a level saved under the retired drug is restored with its doses", {
  dd <- getDrugDefaultsGlobal()
  saved <- data.frame(
    Drug = c("caffeineNeonatal", "propofol"), Time = c(60, 60),
    Concentration = c(12, 3), stringsAsFactors = FALSE)
  out <- restoredBayesObservations(saved, dd$Drug, dd)
  expect_equal(out$table$Drug, c("caffeine", "propofol"))
  # the value is unchanged: both rows show mcg/mL
  expect_equal(out$table$Concentration[out$table$Drug == "caffeine"], 12)
  # the dose path agrees, which is the point: before this the doses became
  # caffeine and the level stayed under a name nothing simulates
  expect_equal(renamedDoseRow("caffeineNeonatal", "mg", "1")$drug, "caffeine")
  expect_equal(renamedObservationDrug("caffeineNeonatal"), "caffeine")
})

test_that("a product rename leaves its levels alone, a retirement moves them", {
  # piperacillin's DOSE rows become Zosyn, but expandCombinationProducts()
  # turns those back into piperacillin rows before bayesUpdate() reads them, so
  # the simulated drug is still piperacillin and a level saved under it already
  # matches.  Moving it to Zosyn would break what works.
  expect_equal(renamedDoseRow("piperacillin", "mg", "4000")$drug, "Zosyn")
  expect_null(renamedObservationDrug("piperacillin"))
  dd <- getDrugDefaultsGlobal()
  saved <- data.frame(Drug = "piperacillin", Time = 60, Concentration = 30,
                      stringsAsFactors = FALSE)
  out <- restoredBayesObservations(saved, dd$Drug, dd)
  expect_equal(out$table$Drug, "piperacillin")
  expect_equal(out$table$Concentration, 30)
})

test_that("a renamed level is converted where the two rows differ in units", {
  dd <- getDrugDefaultsGlobal()
  # today's pair shares mcg/mL, so the conversion is a no-op
  expect_equal(renameConcentrationScale("caffeineNeonatal", "caffeine", dd), 1)
  # it exists because the next rename may not: a level stored in ng/mL read
  # into an mcg/mL row is a thousandfold error
  made <- data.frame(Drug = c("old", "new"), Concentration.Units = c("ng", "mcg"),
                     stringsAsFactors = FALSE)
  expect_equal(renameConcentrationScale("old", "new", made), 0.001)
  expect_equal(renameConcentrationScale("new", "old", made), 1000)
  # an unknown drug changes nothing rather than erroring
  expect_equal(renameConcentrationScale("absent", "new", made), 1)
})
