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

test_that("the fat-free-mass switch does nothing, at any age", {
  set <- function(w, h, a, ffm, ga = NULL)
    caffeine(w, h, a, "male", adjustToFFM = ffm, gestationalAge = ga)$PK$default
  for (who in list(list(1.1, 38, 14 / 365.25, 28), list(3, 48, 0, 40),
                   list(14, 95, 3, NULL), list(70, 170, 35, NULL),
                   list(110, 185, 25, NULL))) {
    on <- set(who[[1]], who[[2]], who[[3]], TRUE, who[[4]])
    off <- set(who[[1]], who[[2]], who[[3]], FALSE, who[[4]])
    expect_equal(c(off$cl1, off$v1), c(on$cl1, on$v1))
  }
  # the preterm neonate the switch used to break: 50.5 L, 53 times the retired
  # caffeineNeonatal's 0.952 L, where the right figure is under one liter
  v <- set(1.1, 38, 14 / 365.25, FALSE, 28)$v1
  expect_lt(v, 2)
  retired <- caffeineNeonatal(1.1, 38, 14 / 365.25, "male",
                              adjustToFFM = FALSE)$PK$default$v1
  expect_equal(v / retired, 0.9, tolerance = 0.05)
})

test_that("nothing jumps at term, whatever the switch", {
  # the version shipped for an hour between PR #1470 and this one forced the
  # fat-free-mass path below term only, so with the switch off a 3 kg newborn
  # took 2.05 L at 39.5 weeks and 50.5 L at 40.0 -- a 24.6-fold jump from half
  # a week of gestational age, and the boundary was the cutoff for DISPLAYING
  # the band (Devin's review of PR #1477).  A size rule and a display rule must
  # not share a cutoff.
  v <- function(ga, ffm) caffeine(3, 48, 0, "male", adjustToFFM = ffm,
                                  gestationalAge = ga)$PK$default$v1
  for (ffm in c(TRUE, FALSE)) {
    expect_equal(v(39.5, ffm), v(40, ffm))
    expect_equal(v(40, ffm), v(40.5, ffm))
    expect_lt(v(40, ffm), 3)
  }
  # the band's cutoff is still at term: the DISPLAY rule is unchanged, only
  # the size rule stopped borrowing its boundary
  band <- function(ga) {
    p <- getDrugPK("caffeine", weight = 3, height = 48, age = 0, sex = "male",
                   gestationalAge = ga, drugDefaults = getDrugDefaults("caffeine"))
    p$typical
  }
  expect_equal(band(39.5), 12.5)
  expect_equal(band(40), 0)
})

test_that("the published values are Lammers' own cohort man's", {
  # they came from that man (80 kg, 186 cm, 23 years), and the Blanchard and
  # Sawers check survives the drug always scaling by fat-free mass because
  # those ten men ARE that cohort, 79.5 kg against 80: they take 6.51 L/h
  # against the published 6.67, where anchoring the size at the reference man
  # -- by weight or by fat-free mass -- gave 7.5 and took both measured areas
  # from about 0.86 to 0.75.
  for (ffm in c(TRUE, FALSE)) {
    set <- caffeine(80, 186, 23, "male", adjustToFFM = ffm)$PK$default
    expect_equal(c(set$cl1 * 60 / caffeineMaturation(23, NULL), set$v1), c(6.67, 50.5))
  }
  blanchard <- caffeine(79.5, 180, 21.8, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(round(blanchard$cl1 * 60, 2), 6.51)
  expect_gt(blanchard$cl1 * 60 / 6.67, 0.97)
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

test_that("a link's factor is keyed by the name the level was saved under", {
  # CodeRabbit on PR #1477, reproduced: restoredLinkFactors() converts a link's
  # levels for a drug whose saved library row could not be applied, keyed under
  # the name in the link.  The rename above happens first, so looking that
  # factor up under the NEW name found nothing and a caffeineNeonatal level
  # saved in ng stayed 12000 where it should read 12 -- the third thousandfold
  # error of this class in one piece of work.  Keyed under the new name instead
  # it would be wrong the other way, a rejected caffeine row in ng scaling a
  # renamed level that is already mcg/mL.
  dd <- getDrugDefaultsGlobal()
  out <- restoredBayesObservations(
    data.frame(Drug = "caffeineNeonatal", Time = 60, Concentration = 12000,
               stringsAsFactors = FALSE), dd$Drug, dd)
  expect_equal(out$table$Drug, "caffeine")
  expect_equal(out$savedDrug, "caffeineNeonatal")
  # what app_server() then does with it
  linkFactors <- c(caffeineNeonatal = 0.001)
  moved <- out$savedDrug %in% names(linkFactors)
  expect_true(all(moved))
  conc <- out$table$Concentration
  conc[moved] <- conc[moved] * linkFactors[out$savedDrug[moved]]
  expect_equal(conc, 12)
  # the table the Bayesian panel receives keeps its own three columns
  expect_equal(names(out$table), c("Drug", "Time", "Concentration"))
  # and a drug that is not renamed is its own saved name, so an ordinary
  # link's factor still matches
  plain <- restoredBayesObservations(
    data.frame(Drug = "propofol", Time = 60, Concentration = 3,
               stringsAsFactors = FALSE), dd$Drug, dd)
  expect_equal(plain$savedDrug, "propofol")
})

test_that("the reference says the scaling happened, with the box either way", {
  # CodeRabbit on PR #1477: the text was conditioned on `adjustToFFM`, so with
  # the box unticked the reference printed the published 50.5 L and said
  # nothing of the 43.3 L the reference man actually receives.  The switch is
  # inert, so the sentence must be too.
  for (ffm in c(TRUE, FALSE)) {
    r <- caffeine(70, 170, 35, "male", adjustToFFM = ffm)$reference
    expect_match(r, "scaled by fat-free mass about the cohort's 80 kg man", fixed = TRUE)
  }
})

test_that("the Blanchard figures the help page quotes are the ones the model gives", {
  # the page's validation table stated 3576/3468 and a 6.8 peak, computed under
  # the published-values path, and after 8d15849f its own prose a few lines
  # below said 0.87 -- the page contradicted itself (CodeRabbit on PR #1477).
  # These pin what it now states, so it cannot drift from the model again.
  w <- 79.5
  set <- caffeine(w, 180, 21.8, "male", adjustToFFM = FALSE)$PK$default
  k <- set$cl1 / set$v1
  sim <- function(dt) simulateDrugsWithCovariates(
    dt, eventTableInit, w, 180, 21.8, "male", 6000, FALSE,
    adjustToFFM = FALSE)$caffeine$wide
  auc <- function(r) sum(diff(r$Time) * (head(r$Plasma, -1) + tail(r$Plasma, -1)) / 2) +
    r$Plasma[nrow(r)] / k
  iv <- auc(sim(data.frame(Drug = "caffeine", Time = c(0, 30), Dose = c(5 * w * 2, 0),
                           Units = "mg/hr")))
  po <- sim(data.frame(Drug = "caffeine", Time = 0, Dose = 5 * w, Units = "mg PO"))
  expect_equal(round(iv), 3663)
  expect_equal(round(auc(po)), 3553)
  expect_equal(round(max(po$Plasma), 1), 7.0)
  expect_equal(round(po$Time[which.max(po$Plasma)]), 59)
  # and the companion paper's comparison is untouched by the change, that one
  # having always scaled to its subjects' own printed heights
  young <- caffeine(74.36, 178.0, 20.45, "male", adjustToFFM = FALSE)$PK$default
  expect_equal(round(young$v1 / 74.36 * 1000), 627)
})

test_that("a rejected library row's factor reaches a renamed level, end to end", {
  # CodeRabbit asked the author to confirm this before merging, and was right
  # that the block above does not reach it: that one builds `linkFactors` by
  # hand, where this drives the real chain -- a link whose caffeineNeonatal row
  # is saved in ng AND is refused by drugLibraryProblems(), so
  # restoredDrugLibrary() keys its units under the name the link carried.
  dd <- getDrugDefaultsGlobal()
  saved <- data.frame(Drug = "caffeineNeonatal", Concentration.Units = "ng",
                      Color = "notacolour", stringsAsFactors = FALSE)
  lib <- restoredDrugLibrary(saved, dd)
  expect_true(length(lib$problems) > 0)                 # the row was refused
  expect_equal(unname(lib$linkUnits[["caffeineNeonatal"]]), "ng")
  factors <- restoredLinkFactors(lib$linkUnits, lib$table)
  expect_equal(unname(factors[["caffeineNeonatal"]]), 0.001)
  # and the level the link carried in ng/mL, through the restore and then the
  # lookup exactly as app_server() does it
  out <- restoredBayesObservations(
    data.frame(Drug = "caffeineNeonatal", Time = 60, Concentration = 12000,
               stringsAsFactors = FALSE), lib$table$Drug, lib$table)
  expect_equal(out$table$Drug, "caffeine")
  moved <- out$savedDrug %in% names(factors)
  expect_true(all(moved))
  conc <- out$table$Concentration
  conc[moved] <- conc[moved] * factors[out$savedDrug[moved]]
  expect_equal(unname(conc), 12)
})


# ---------------------------------------------------------------------------
# THE STATED FIGURES ARE HELD TO THE MODEL
#
# Twice a figure stated in prose has gone stale while the test beside it
# pinned only the absolute numbers it was computed from.  #1477 made the
# fat-free-mass path unconditional, moved the oral peak from 6.8 to 7.0
# mcg/mL, updated the area ratio and the help page's table, and left line 83's
# peak ratio at 0.68.  #1488 corrected that ratio and left the peak TIME at
# "59 min", which was never the model's peak at all: it is the highest point
# of the output grid, and because the curve is flat there the grid's own
# answer flips between 49.5 and 59.1 min across patients, both straddling the
# analytic 54.  Pinning 6.98 and 3553 did not catch either, because nothing
# connected those numbers to the sentences about them.
#
# So these assertions RECOMPUTE each stated figure and require the prose to
# state it.  A change to the model that moves a figure reddens the prose that
# describes it, in the header and in the help page, which is the drift the two
# commits above each introduced.  Shafer asked for this on 2026-12-30.
#
# The help page ships in the package, so it is checked wherever the tests run;
# R/ does not, so the header's half is a source-checkout test and skips under
# R CMD check, as test-carbon-repository-audit.R's ASCII sweep does.
# ---------------------------------------------------------------------------

test_that("the help page's validation table states the figures the model gives", {
  f <- caffeineStatedFigures()
  page <- paste(readLines(system.file("app-help", "drugs", "caffeine.md",
                                      package = "stanpumpR"),
                          warn = FALSE, encoding = "UTF-8"), collapse = "\n")

  # "| Peak by mouth | 10.0 mcg/mL at 30 minutes | 7.0 mcg/mL at 54 minutes |"
  expect_match(page, sprintf("%.1f mcg/mL at %.0f minutes", f$cmax, f$tmax),
               fixed = TRUE,
               info = "the help table's peak by mouth no longer matches the model")

  # "| Area under the curve by vein | 4214 mcg\u00b7min/mL | 3663 (13% lower) |"
  expect_match(page, sprintf("%.0f (%.0f%% lower)", f$areaIV, 100 * f$shortfallIV),
               fixed = TRUE,
               info = "the help table's area by vein no longer matches the model")
  expect_match(page, sprintf("%.0f (%.0f%% lower)", f$areaPO, 100 * f$shortfallPO),
               fixed = TRUE,
               info = "the help table's area by mouth no longer matches the model")
})

test_that("the header states the figures the model gives", {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."),
                        mustWork = FALSE)
  if (!dir.exists(file.path(root, "R"))) skip("not a source checkout")
  f <- caffeineStatedFigures()
  header <- paste(readLines(file.path(root, "R", "drugs_caffeine.R"),
                            warn = FALSE, encoding = "UTF-8"), collapse = "\n")

  # "its oral area is 0.85 of theirs where Csajka's fit gave 1.14"
  expect_match(header, sprintf("oral area is %.2f of theirs", f$areaRatioPO),
               fixed = TRUE, info = "the header's oral area ratio is stale")
  expect_match(header, sprintf("fit gave %.2f", f$csajkaAreaRatio),
               fixed = TRUE, info = "the header's Csajka area ratio is stale")

  # "Its oral peak is 0.70 of theirs (Csajka's 0.92)."
  expect_match(header, sprintf("oral peak is %.2f of theirs", f$peakRatio),
               fixed = TRUE, info = "the header's oral peak ratio is stale")
  expect_match(header, sprintf("(Csajka's %.2f)", f$csajkaPeakRatio),
               fixed = TRUE, info = "the header's Csajka peak ratio is stale")

  # the validation block: "AUC 3663, 0.87 of Blanchard's", "AUC 3553, 0.85 of
  # Blanchard's; Cmax 6.98", "at 54 min against 29.8"
  expect_match(header, sprintf("AUC %.0f, %.2f of Blanchard's", f$areaIV, f$areaRatioIV),
               fixed = TRUE, info = "the header's intravenous area is stale")
  expect_match(header, sprintf("AUC %.0f, %.2f of Blanchard's", f$areaPO, f$areaRatioPO),
               fixed = TRUE, info = "the header's oral area is stale")
  expect_match(header, sprintf("Cmax %.2f", f$cmax),
               fixed = TRUE, info = "the header's oral Cmax is stale")
  expect_match(header, sprintf("at %.0f min against", f$tmax),
               fixed = TRUE,
               info = "the header's oral peak TIME is stale (it is the analytic peak, not a grid sample)")
})
