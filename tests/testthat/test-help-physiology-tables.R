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

test_that("every session that asked while the build ran is told when it lands", {
  withCleanPhysiologyCache({
    .sprglobals$physiologyTablesWaiting <- NULL
    on.exit(.sprglobals$physiologyTablesWaiting <- NULL, add = TRUE)
    left <- PHYSIOLOGY_TABLE_KEYS
    testthat::local_mocked_bindings(
      helpPhysiologyTablesBuild = function() {
        if (length(left)) {
          assign(left[[1]], "a table", envir = .physiologyCache)
          left <<- left[-1]
        }
        invisible(NULL)
      })
    first <- NULL; second <- NULL; third <- NULL
    helpPhysiologyTablesSlice(onDone = function(ok) first <<- ok, gap = 0.001)
    # A second session opens the page while the build is running: its
    # callback was dropped, so it kept the note until something else made
    # it render.  A third asks with none at all, which must not throw.
    helpPhysiologyTablesSlice(onDone = function(ok) second <<- ok, gap = 0.001)
    helpPhysiologyTablesSlice(gap = 0.001)
    # One session's callback failing must not stop another's
    helpPhysiologyTablesSlice(onDone = function(ok) stop("that session is gone"), gap = 0.001)
    helpPhysiologyTablesSlice(onDone = function(ok) third <<- ok, gap = 0.001)
    for (i in 1:60) {
      later::run_now(0.05)
      if (!is.null(first) && !is.null(second) && !is.null(third)) break
    }
    expect_true(isTRUE(first))
    expect_true(isTRUE(second))
    expect_true(isTRUE(third))
    expect_null(.sprglobals$physiologyTablesWaiting)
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
  # The propofol table, the cheapest of the four: three patients, so three
  # cases.  Built whole, then built again one case at a time.
  whole <- withCleanPhysiologyCache(helpPhysiologyPropofolTable())
  skip_if(is.null(whole) || !nzchar(whole))

  sliced <- withCleanPhysiologyCache({
    # A slice that admits exactly one new case: the budget is read before a
    # case runs and a case is a whole simulation, so a deadline a few
    # milliseconds ahead takes the first uncached case and refuses the
    # next.  A cached case is free and never consults the budget.
    # Exactly one new case a call, however fast a case runs: the clock is
    # held so that the first uncached case is inside the budget and every
    # one after it is past it.  A cached case never reads the clock.
    oneCase <- function() {
      reads <- 0L
      testthat::local_mocked_bindings(
        physiologyNow = function() { reads <<- reads + 1L; if (reads == 1L) 0 else 2 })
      .physiologyCache$deadline <- 1
      on.exit(.physiologyCache$deadline <- NULL, add = TRUE)
      helpPhysiologyPropofolTable()
    }
    # The first two calls MUST come back empty-handed, or nothing was
    # suspended and this test would pass on a build that never resumed
    # (CodeRabbit's review of PR 1299).
    expect_null(oneCase())
    expect_length(.physiologyCache$cases, 1L)
    expect_null(oneCase())
    expect_length(.physiologyCache$cases, 2L)
    out <- oneCase()
    expect_false(is.null(out))
    expect_length(.physiologyCache$cases, 3L)
    out
  })
  # Resuming must not reorder, drop or repeat a row
  expect_equal(sliced, whole)
})

# --- Devin's review of the fix: a render still built them -----------------

test_that("a render defers a table it has not got, and uses one it has", {
  withCleanPhysiologyCache({
    # Deferred and not built: the note, and nothing simulated.
    note <- withPhysiologyTablesDeferred(helpPhysiologyGasTable())
    expect_equal(note, PHYSIOLOGY_TABLES_PREPARING)
    expect_null(.physiologyCache$gasTable)
    expect_null(.physiologyCache$cases)

    # Built already: the table, deferred or not.
    .physiologyCache$gasTable <- "| the table |"
    expect_equal(withPhysiologyTablesDeferred(helpPhysiologyGasTable()), "| the table |")
  })
})

test_that("every one of the four defers, not just the gas table", {
  withCleanPhysiologyCache({
    withPhysiologyTablesDeferred({
      for (f in list(helpPhysiologyGasTable, helpPhysiologyTemperatureTable,
                     helpPhysiologyAltitudeTable, helpPhysiologyPropofolTable))
        expect_equal(f(), PHYSIOLOGY_TABLES_PREPARING)
    })
    expect_false(helpPhysiologyTablesBuilt())
  })
})

test_that("the deferral is put back, so a build outside it still builds", {
  withCleanPhysiologyCache({
    expect_false(helpPhysiologyTablesDeferred())
    withPhysiologyTablesDeferred({
      expect_true(helpPhysiologyTablesDeferred())
      # Nested, as a render inside an index build would be
      withPhysiologyTablesDeferred(expect_true(helpPhysiologyTablesDeferred()))
      expect_true(helpPhysiologyTablesDeferred())
    })
    expect_false(helpPhysiologyTablesDeferred())
    # And an error inside must not leave it set, or the deploy build that
    # follows would ship the note instead of the tables
    try(withPhysiologyTablesDeferred(stop("x")), silent = TRUE)
    expect_false(helpPhysiologyTablesDeferred())
  })
})

test_that("the page renders with the note rather than the tables", {
  withCleanPhysiologyCache({
    html <- withPhysiologyTablesDeferred(
      as.character(helpPageUI(HELP_PHYSIOLOGY_PAGE)))
    expect_true(grepl("being prepared", html, fixed = TRUE))
    # The rest of the page is there: this is not an error page
    expect_true(grepl("Physiology", html, fixed = TRUE))
    expect_false(helpPhysiologyTablesBuilt())
  })
})
