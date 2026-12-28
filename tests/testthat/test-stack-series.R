# stackSeries() (R/simCpCe.R) makes a drug's series long, one row per time and
# site.  It replaced tidyr::gather(results, "Site", "Y", -Time) in
# finishDrugSeries() on 2026-12-28: that call is on every simulation's path
# and, where simulations are repeated by the hundred, cost more than the
# simulation (R/targetAttainment.R, WHAT IT COSTS).  Nothing a simulation
# returns may change with it, so these tests hold the two to identical(), on
# the frames the simulations really pass and on the objects they return.
#
# tidyr is a Suggests for this file alone; the package no longer calls it.

gathered <- function(wide) tidyr::gather(wide, "Site", "Y", -Time)

# finishDrugSeries()'s last lines as they stood with gather()
finishedWithGather <- function(wide, drug) {
  results <- gathered(wide)
  results$Drug <- drug
  results[, c(4, 1, 2, 3)]
}

stackNoEvents <- data.frame(Time = double(), Event = character())
stackSimulate <- function(dose, plotRecovery, maximum = 480)
  simulateDrugsWithCovariates(dose, stackNoEvents, 70, 170, 40, "male",
                              maximum, plotRecovery)

# A run with every frame finishDrugSeries() stacked in it, each beside what
# gather() makes of the same frame
stackRecorded <- function(dose, plotRecovery) {
  seen <- list()
  real <- stackSeries
  local_mocked_bindings(stackSeries = function(wide) {
    new <- real(wide)
    seen[[length(seen) + 1]] <<- list(wide = wide, new = new, old = gathered(wide))
    new
  })
  list(out = stackSimulate(dose, plotRecovery), seen = seen)
}

# The same run with gather() put back in stackSeries()'s place
stackWithGather <- function(dose, plotRecovery) {
  local_mocked_bindings(stackSeries = gathered)
  stackSimulate(dose, plotRecovery)
}

# What of a simulated drug is data.  The whole entries are compared as well;
# these are named so that a failure says which part moved.
stackParts <- c("results", "equiSpace", "max", "wide", "compartments")

expectSameAsGather <- function(dose, plotRecovery, frames) {
  run <- stackRecorded(dose, plotRecovery)
  # the comparison happened, and on every frame of the run
  expect_length(run$seen, frames)
  for (s in run$seen) {
    expect_identical(s$new, s$old)
    expect_true(identical(s$new, s$old))
  }
  reference <- stackWithGather(dose, plotRecovery)
  expect_identical(names(run$out), names(reference))
  for (drug in names(reference))
    for (part in stackParts)
      expect_true(identical(run$out[[drug]][[part]], reference[[drug]][[part]]),
                  label = paste(drug, part, "identical to the run with gather()"))
  expect_true(identical(run$out, reference))
  run
}

test_that("a drug with plasma and an effect site is stacked as gather() stacked it", {
  skip_if_not_installed("tidyr")
  dose <- data.frame(Drug = "propofol", Time = c(0, 0, 60), Dose = c(2, 100, 0),
                     Units = c("mg/kg", "mcg/kg/min", "mcg/kg/min"))
  for (plotRecovery in c(TRUE, FALSE)) {
    run <- expectSameAsGather(dose, plotRecovery, frames = 1)
    wide <- run$seen[[1]]$wide
    sites <- c("Plasma", "Effect Site", if (plotRecovery) "Recovery",
               "CpNormCp", "CeNormCp", "CpNormCe", "CeNormCe")
    expect_identical(names(wide), c("Time", sites))
    expect_false(anyNA(wide[["Effect Site"]]))
    expect_gt(max(wide[["Effect Site"]]), 0)
    # what the simulation returns is what the three lines with gather() made
    results <- run$out$propofol$results
    expect_true(identical(results, finishedWithGather(wide, "propofol")))
    expect_identical(names(results), c("Drug", "Time", "Site", "Y"))
    expect_identical(unique(results$Site), sites)
    expect_identical(results$Time, rep(wide$Time, times = length(sites)))
    expect_identical(results$Y[results$Site == "Effect Site"], wide[["Effect Site"]])
  }
})

test_that("a parent and the metabolite it forms are stacked as gather() stacked them", {
  skip_if_not_installed("tidyr")
  # codeine has no effect site of its own, so its effect-site columns are NA
  # throughout; morphine is given AND formed, so it is finished twice, the
  # second time from the merged series in foldMetabolites()
  dose <- data.frame(Drug = c("codeine", "morphine"), Time = c(0, 60),
                     Dose = c(60, 5), Units = c("mg PO", "mg"))
  for (plotRecovery in c(TRUE, FALSE)) {
    run <- expectSameAsGather(dose, plotRecovery, frames = 3)
    expect_identical(run$out$morphine$formedFrom, "codeine")
    wides <- lapply(run$seen, `[[`, "wide")
    # the prodrug's frame: an effect site that is missing at every point
    expect_true(any(vapply(wides, function(w) all(is.na(w[["Effect Site"]])), logical(1))))
    # the merged frame is on a longer time line than either drug's own
    merged <- wides[[3]]
    expect_gt(nrow(merged), nrow(wides[[2]]))
    expect_true(identical(run$out$morphine$results,
                          finishedWithGather(merged, "morphine")))
    expect_true(identical(run$out$codeine$results,
                          finishedWithGather(wides[[1]], "codeine")))
  }
})

test_that("a drug with peripheral compartments and a depot is stacked as gather() stacked it", {
  skip_if_not_installed("tidyr")
  dose <- data.frame(Drug = "morphine", Time = c(0, 240), Dose = c(30, 30), Units = "mg PO")
  for (plotRecovery in c(TRUE, FALSE)) {
    run <- expectSameAsGather(dose, plotRecovery, frames = 1)
    # the compartments are lifted off before the series is stacked, and come
    # back beside it unchanged
    expect_true(all(c("V2", "V3", "Depot") %in% names(run$out$morphine$compartments)))
    expect_false(any(c("V2", "V3", "Depot") %in% run$out$morphine$results$Site))
  }
})

test_that("an osmolality, an INR and a single time point are stacked as gather() stacked them", {
  skip_if_not_installed("tidyr")
  # a baseline under the plasma column (mannitol) and an output that is not a
  # concentration (warfarin's INR)
  expectSameAsGather(data.frame(Drug = "mannitol", Time = 0, Dose = 1,
                                Units = "g/kg over 30 min"), FALSE, frames = 1)
  expectSameAsGather(data.frame(Drug = "warfarin", Time = 0, Dose = 5,
                                Units = "mg PO"), FALSE, frames = 1)
  # a plot of length 0 has one row
  one <- stackRecorded(data.frame(Drug = "propofol", Time = 0, Dose = 2, Units = "mg/kg"),
                       FALSE)
  expect_length(one$seen, 1)
  # frames no simulation makes, which gather() and stackSeries() must still
  # agree on: one row, no rows, a missing column that is logical, an integer
  # column beside doubles, Time not first, rows kept from a subset
  wide <- one$seen[[1]]$wide
  single <- wide[1, ]
  none <- wide[0, ]
  logicalNA <- wide; logicalNA[["Effect Site"]] <- NA
  integers <- wide; integers$CeNormCp <- 0L
  timeLast <- wide[, c(setdiff(names(wide), "Time"), "Time")]
  subset <- wide[seq(2, nrow(wide), by = 2), ]
  for (frame in list(single, none, logicalNA, integers, timeLast, subset)) {
    expect_identical(stackSeries(frame), gathered(frame))
    expect_true(identical(stackSeries(frame), gathered(frame)))
  }
  expect_identical(typeof(stackSeries(logicalNA)$Y), "double")
})

test_that("the stacked series is what its definition says, without tidyr", {
  # times as an engine returns them: in order, with a step's time twice
  wide <- data.frame(
    Time          = c(0, 1, 1, 2.5),
    Plasma        = c(0, 4, 3, 1),
    `Effect Site` = c(NA, 0.5, 0.5, 2),
    CpNormCp      = c(0, 100, 75, 25),
    check.names   = FALSE
  )
  expected <- data.frame(
    Time = c(0, 1, 1, 2.5, 0, 1, 1, 2.5, 0, 1, 1, 2.5),
    Site = c(rep("Plasma", 4), rep("Effect Site", 4), rep("CpNormCp", 4)),
    Y    = c(0, 4, 3, 1, NA, 0.5, 0.5, 2, 0, 100, 75, 25),
    stringsAsFactors = FALSE
  )
  expect_true(identical(stackSeries(wide), expected))
  stacked <- stackSeries(wide)
  expect_identical(class(stacked), "data.frame")
  expect_type(stacked$Site, "character")
  expect_identical(attributes(stacked)$names, c("Time", "Site", "Y"))
  expect_identical(.row_names_info(stacked), -12L)
  # an attribute a caller left on the frame does not travel
  attr(wide, "recoveryStates") <- list(time = 0)
  expect_true(identical(stackSeries(wide), expected))

  # and finishDrugSeries() returns it under the drug's name, Drug first
  full <- data.frame(Time = c(0, 10, 20), Plasma = c(0, 2, 1),
                     `Effect Site` = c(0, 1, 1.5), Recovery = c(0, 3, 6),
                     check.names = FALSE)
  out <- finishDrugSeries(full, list(drug = "x", MEAC = 0), 20, TRUE)
  expect_identical(names(out$results), c("Drug", "Time", "Site", "Y"))
  expect_identical(out$results$Drug, rep("x", 21))
  expect_identical(unique(out$results$Site),
                   c("Plasma", "Effect Site", "Recovery", "CpNormCp", "CeNormCp",
                     "CpNormCe", "CeNormCe"))
  expect_identical(out$results$Time, rep(c(0, 10, 20), 7))
  expect_identical(out$results$Y[out$results$Site == "Recovery"], c(0, 3, 6))
  expect_identical(out$results$Y[out$results$Site == "CeNormCe"], c(0, 1, 1.5) / 1.5 * 100)
  expect_identical(.row_names_info(out$results), -21L)
  expect_false("Recovery" %in% finishDrugSeries(full, list(drug = "x", MEAC = 0), 20, FALSE)$results$Site)
})

test_that("a frame that cannot be stacked is refused", {
  expect_error(stackSeries(data.frame(Plasma = 1:3)), "Time column")
  expect_error(stackSeries(data.frame(Time = 1:3)), "at least one site")
})

test_that("the package no longer calls tidyr", {
  # so it is a Suggests, for the comparisons above.  Read from the installed or
  # loaded package's own code, which is what R CMD check has too.
  code <- unlist(lapply(ls(asNamespace("stanpumpR"), all.names = TRUE), function(name) {
    object <- get(name, envir = asNamespace("stanpumpR"))
    if (is.function(object)) deparse(object) else character()
  }))
  expect_false(any(grepl("tidyr::", code, fixed = TRUE)))
})
