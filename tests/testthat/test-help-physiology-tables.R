# The Physiology page's four simulated tables, built in slices where no
# deploy workflow shipped them (helpPhysiologyTablesSlice()).  On Posit
# Connect Cloud, which publishes from git and runs neither workflow, the
# first visitor to that page waited about a minute for them, and so did
# every other session on the worker.

withCleanPhysiologyCache <- function(code) {
  cases <- .physiologyCache$cases
  tables <- lapply(PHYSIOLOGY_TABLE_KEYS, function(k) .physiologyCache[[k]])
  deadline <- .physiologyCache$deadline
  building <- .sprglobals$physiologyTablesBuilding
  on.exit({
    .physiologyCache$cases <- cases
    for (i in seq_along(PHYSIOLOGY_TABLE_KEYS)) {
      k <- PHYSIOLOGY_TABLE_KEYS[[i]]
      if (is.null(tables[[i]])) {
        if (!is.null(.physiologyCache[[k]])) rm(list = k, envir = .physiologyCache)
      } else assign(k, tables[[i]], envir = .physiologyCache)
    }
    .physiologyCache$deadline <- deadline
    .sprglobals$physiologyTablesBuilding <- building
  }, add = TRUE)
  .physiologyCache$cases <- NULL
  .physiologyCache$deadline <- NULL
  .sprglobals$physiologyTablesBuilding <- NULL
  for (k in PHYSIOLOGY_TABLE_KEYS)
    if (!is.null(.physiologyCache[[k]])) rm(list = k, envir = .physiologyCache)
  force(code)
}

test_that("a case is computed once and kept", {
  withCleanPhysiologyCache({
    runs <- 0L
    make <- function() physiologyCase("k", function() { runs <<- runs + 1L; "row" })
    expect_equal(make(), "row")
    expect_equal(make(), "row")
    expect_equal(runs, 1L)
  })
})

test_that("a spent slice refuses a case it has not already done", {
  withCleanPhysiologyCache({
    runs <- 0L
    run <- function() { runs <<- runs + 1L; "row" }
    # One case done inside the slice...
    .physiologyCache$deadline <- proc.time()[["elapsed"]] + 1000
    expect_equal(physiologyCase("one", run), "row")
    # ...then the time is spent: the next is refused, and NOT cached.
    .physiologyCache$deadline <- proc.time()[["elapsed"]] - 1
    expect_null(physiologyCase("two", run))
    expect_equal(runs, 1L)
    # The next slice resumes: what was done is not done again, and what was
    # refused is taken up.
    .physiologyCache$deadline <- proc.time()[["elapsed"]] + 1000
    expect_equal(physiologyCase("one", run), "row")
    expect_equal(physiologyCase("two", run), "row")
    expect_equal(runs, 2L)
  })
})

test_that("with no deadline a case is simply computed, which is every ordinary call", {
  withCleanPhysiologyCache({
    .physiologyCache$deadline <- NULL
    expect_equal(physiologyCase("k", function() "row"), "row")
    # A deadline of the wrong shape is no deadline (nothing sets one but the
    # slicer, and a page being rendered must never be refused)
    for (bad in list(NA_real_, character(0), "now", c(1, 2))) {
      .physiologyCache$cases <- NULL
      .physiologyCache$deadline <- bad
      expect_equal(physiologyCase("k", function() "row"), "row")
    }
  })
})

test_that("a table whose slice ran out returns nothing and caches no table", {
  withCleanPhysiologyCache({
    .physiologyCache$deadline <- proc.time()[["elapsed"]] - 1
    expect_null(helpPhysiologyPropofolTable())
    expect_null(.physiologyCache$propofolTable)
    expect_false(helpPhysiologyTablesBuilt())
  })
})

test_that("the slicer builds every table over several slices and says when it is done", {
  withCleanPhysiologyCache({
    # One table a slice, so the build takes four of them.  The real builders
    # are a minute of simulation; what is tested here is the scheduling.
    left <- PHYSIOLOGY_TABLE_KEYS
    testthat::local_mocked_bindings(
      helpPhysiologyTablesBuild = function() {
        if (length(left)) {
          assign(left[[1]], "a table", envir = .physiologyCache)
          left <<- left[-1]
        }
        invisible(NULL)
      })
    done <- NULL
    expect_false(helpPhysiologyTablesSlice(onDone = function(ok) done <<- ok, gap = 0.001))
    for (i in 1:60) {
      later::run_now(0.05)
      if (!is.null(done)) break
    }
    expect_true(isTRUE(done))
    expect_true(helpPhysiologyTablesBuilt())
    expect_length(left, 0)
    # The deadline never outlives the slice that set it: a page rendered
    # afterwards must not read a spent budget and build nothing.
    expect_null(.physiologyCache$deadline)
    expect_false(isTRUE(.sprglobals$physiologyTablesBuilding))
  })
})

test_that("the slicer does nothing when the tables are already there, and stops on an error", {
  withCleanPhysiologyCache({
    for (k in PHYSIOLOGY_TABLE_KEYS) assign(k, "a table", envir = .physiologyCache)
    done <- NULL
    expect_true(helpPhysiologyTablesSlice(onDone = function(ok) done <<- ok))
    expect_true(done)
  })
  withCleanPhysiologyCache({
    testthat::local_mocked_bindings(
      helpPhysiologyTablesBuild = function() stop("the engine refused"))
    done <- NULL
    expect_message(
      {
        helpPhysiologyTablesSlice(onDone = function(ok) done <<- ok, gap = 0.001)
        for (i in 1:40) { later::run_now(0.05); if (!is.null(done)) break }
      },
      "the engine refused")
    # It gives up rather than looping for ever on a build that cannot finish
    expect_true(isTRUE(done))
    expect_false(isTRUE(.sprglobals$physiologyTablesBuilding))
    expect_null(.physiologyCache$deadline)
  })
})

test_that("a table built across slices is the table built in one go", {
  # The propofol table, the cheapest of the four (three patients), built
  # whole and then built again one case at a time.  Resuming must not
  # reorder, drop or repeat a row.
  whole <- withCleanPhysiologyCache(helpPhysiologyPropofolTable())
  skip_if(is.null(whole) || !nzchar(whole))
  sliced <- withCleanPhysiologyCache({
    out <- NULL
    for (i in 1:10) {
      # A slice that admits exactly one case.  The budget is read before a
      # case runs and a case is a whole simulation, so a deadline a few
      # milliseconds ahead takes the first and refuses the next; a deadline
      # of exactly now would refuse even the first.
      .physiologyCache$deadline <- proc.time()[["elapsed"]] + 0.05
      out <- helpPhysiologyPropofolTable()
      if (!is.null(out)) break
    }
    expect_false(is.null(out))
    .physiologyCache$deadline <- NULL
    out
  })
  expect_equal(sliced, whole)
})
