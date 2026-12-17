# The Help search's two indexes (R/help-content.R): the quick index of titles,
# drug names and headings, answered at once; the full index, built by the
# deploy workflows and shipped beside config.yml, or else built in slices in
# the background (Steven L. Shafer, 2026-11-29).

# The search's process-wide state, put back as it was after a test that
# changes it
localSearchState <- function(env = parent.frame()) {
  keys <- c("helpSearchIndex", "helpQuickIndex", "helpSearchIndexBuilding",
            "helpSearchIndexWaiting", "helpSearchIndexFile")
  saved <- mget(keys, envir = .sprglobals, ifnotfound = list(NULL))
  withr::defer({
    for (k in keys) {
      if (is.null(saved[[k]])) {
        if (exists(k, envir = .sprglobals, inherits = FALSE)) rm(list = k, envir = .sprglobals)
      } else {
        assign(k, saved[[k]], envir = .sprglobals)
      }
    }
  }, envir = env)
  for (k in setdiff(keys, "helpQuickIndex")) {
    if (exists(k, envir = .sprglobals, inherits = FALSE)) rm(list = k, envir = .sprglobals)
  }
}

# A full index whose text is cheap to make: each page's text is its id
fakeFullIndex <- function() {
  index <- helpQuickIndexCached()
  helpIndexWithText(index, paste("text of", index$id))
}

# Run later::later()'s callbacks until the index is built, or give up
runUntilBuilt <- function(seconds = 30) {
  until <- Sys.time() + seconds
  runs <- 0
  while (!helpSearchIndexBuilt() && Sys.time() < until) {
    later::run_now(0.05)
    runs <- runs + 1
  }
  runs
}

test_that("the quick index finds a drug by its name without reading any page's text", {
  local_mocked_bindings(
    helpPageSearchText = function(...) stop("the quick index read a page's text"),
    helpDrugModelOutput = function(...) stop("the quick index ran a model"))
  quick <- helpQuickIndex()
  expect_null(quick$text)
  expect_equal(helpSearch("propofol", quick)$id[1], "drugs/propofol")
  # the name as the code spells it, and as its title does
  expect_equal(helpSearch("nitrousOxide", quick)$id[1], "drugs/nitrousOxide")
  expect_equal(helpSearch("Nitrous Oxide", quick)$id[1], "drugs/nitrousOxide")
  # part of a name
  expect_true("drugs/dexmedetomidine" %in% helpSearch("dexmed", quick)$id)
  # nothing found is nothing found
  expect_equal(nrow(helpSearch("xyzzyqwv", quick)), 0)
})

test_that("the quick index holds the written headings and opens a page at the one found", {
  quick <- helpQuickIndexCached()
  hits <- helpSearch("altitude and the inhaled", quick)
  expect_equal(hits$id[1], "models/physiology")
  expect_equal(hits$anchor[1], "altitude-and-the-inhaled-anesthetics")
  expect_match(hits$snippet[1], "Altitude", fixed = TRUE)
  # a page found by its title opens at its top
  expect_true(is.na(helpSearch("propofol", quick)$anchor[1]))
  # the headings of a page are read from its Markdown, links and code as
  # their words, numbered as the rendered page numbers a repeated one
  h <- helpPageHeadings("x", paste(
    "## The [effect site](help:models/effect-site)", "text", "### `ke0` and *tPeak*",
    "```", "## not a heading", "```", "## The effect site", sep = "\n"))
  expect_equal(h$text, c("The effect site", "ke0 and tPeak", "The effect site"))
  expect_equal(h$anchor, c("the-effect-site", "ke0-and-tpeak", "the-effect-site-2"))
  expect_equal(nrow(helpPageHeadings("drugs/index")), 0)
})

test_that("a scenario's written headings are searched and open its page there (Devin on #1075)", {
  quick <- helpQuickIndexCached()
  expect_true("Making a video" %in% helpPageHeadings("scenarios/visualizer-propofol-bolus")$text)
  hits <- helpSearch("making a video", quick)
  row <- hits[hits$id == "scenarios/visualizer-propofol-bolus", ]
  expect_equal(nrow(row), 1)
  expect_equal(row$anchor, "making-a-video")
})

test_that("a heading ranks a page below one whose title holds the term", {
  index <- fakeFullIndex()
  hits <- helpSearch("pregnancy", index)
  expect_equal(hits$id[1], "models/pregnancy")
  byHeading <- hits[!is.na(hits$anchor), ]
  expect_gt(nrow(byHeading), 0)
  expect_true(all(byHeading$tier == 2))
})

test_that("no count carries a page past a better kind of match (Devin and CodeRabbit on #1075)", {
  index <- fakeFullIndex()
  # The kind of match each page has for "pregnancy", from the index as it is
  base <- helpSearch("pregnancy", index, maxHits = 10000L)
  headingPage <- base$id[base$tier == 2][1]
  titlePages <- base$id[base$tier >= 3]
  textOnly <- setdiff(index$id, base$id)[1]
  # A heading page and a text-only page mentioning it far more often than
  # any page whose title holds it: one score of count + 50 for a heading +
  # 100 for a title put them first
  index$text[index$id == headingPage] <- strrep("pregnancy ", 500)
  index$text[index$id == textOnly] <- strrep("pregnancy ", 1000)
  index <- helpIndexWithText(index, index$text)
  hits <- helpSearch("pregnancy", index, maxHits = 10000L)
  expect_false(is.unsorted(rev(hits$tier)))
  expect_gt(match(headingPage, hits$id), max(match(titlePages, hits$id)))
  expect_gt(match(textOnly, hits$id), max(which(hits$tier >= 2)))
  # and within a kind, the count decides
  expect_equal(hits$id[hits$tier == 2][1], headingPage)
  expect_equal(hits$hits[hits$id == textOnly], 1000)
  # nor can text-only pages push a heading out of the first 25
  expect_true(headingPage %in% helpSearch("pregnancy", index)$id)
})

test_that("search matches a fixed string, whatever its case", {
  index <- fakeFullIndex()
  expect_equal(nrow(helpSearch("TEXT OF DRUGS/PROPOFOL", index)), nrow(helpSearch("text of drugs/propofol", index)))
  expect_error(helpSearch(".*[", index), NA)
  expect_equal(helpHighlight("Propofol and PROPOFOL", "propofol"),
               "<mark>Propofol</mark> and <mark>PROPOFOL</mark>")
})

test_that("results from the quick index say the text is still being searched", {
  quick <- helpQuickIndexCached()
  ui <- as.character(helpSearchResultsUI("altitude and the inhaled",
                                         helpSearch("altitude and the inhaled", quick), searching = TRUE))
  expect_match(ui, "searching the text of the help", fixed = TRUE)
  expect_match(ui, 'data-help-anchor="altitude-and-the-inhaled-anesthetics"', fixed = TRUE)
  none <- as.character(helpSearchResultsUI("qqqq", helpSearch("qqqq", quick), searching = TRUE))
  expect_false(grepl("Nothing found", none, fixed = TRUE))
  expect_match(none, "searching the text of the help", fixed = TRUE)
  done <- as.character(helpSearchResultsUI("qqqq", helpSearch("qqqq", quick)))
  expect_match(done, "Nothing found", fixed = TRUE)
})

test_that("the full index is built in slices, each a turn of the event loop", {
  localSearchState()
  local_mocked_bindings(helpPageSearchText = function(id, ...) {
    if (id == "faq") stop("a page that cannot be read")
    paste("text of", id)
  })
  done <- list()
  expect_false(helpSearchIndexBuild(onDone = function(built) done[[length(done) + 1]] <<- c("first", built),
                                    slice = 0, gap = 0.001))
  # a second call joins the build rather than starting another
  expect_false(helpSearchIndexBuild(onDone = function(built) done[[length(done) + 1]] <<- c("second", built),
                                    slice = 0, gap = 0.001))
  expect_false(helpSearchIndexBuilt())
  expect_message(runs <- runUntilBuilt(), "faq was indexed without its text")
  expect_true(helpSearchIndexBuilt())
  # one page a slice, and a slice a run: the gap keeps run_now() from running
  # the whole build at once
  expect_gt(runs, 10)
  expect_equal(done, list(c("first", "TRUE"), c("second", "TRUE")))
  index <- .sprglobals$helpSearchIndex
  expect_equal(index$text[index$id == "drugs/propofol"], "text of drugs/propofol")
  # the page that could not be read is in the index, without text
  expect_equal(index$text[index$id == "faq"], "")
  expect_equal(helpSearch("text of drugs/propofol", index)$id[1], "drugs/propofol")
  # once built, a call answers at once
  now <- NULL
  expect_true(helpSearchIndexBuild(onDone = function(built) now <<- built))
  expect_true(now)
  expect_false(isTRUE(.sprglobals$helpSearchIndexBuilding))
})

test_that("the index the deploy ships is read only for the commit it was built from", {
  localSearchState()
  local_mocked_bindings(helpSearchIndex = function(...) {
    index <- fakeFullIndex()
    index
  },
  # The Physiology page's simulated tables ship in the same file
  helpPhysiologyTablesBuild = function() list(gasTable = "| shipped gas table |",
                                              altitudeTable = 7))
  keys <- c("propofolTable", "gasTable", "temperatureTable", "altitudeTable")
  saved <- mget(keys, envir = .physiologyCache, ifnotfound = list(NULL))
  withr::defer({
    suppressWarnings(rm(list = keys, envir = .physiologyCache))
    for (k in keys) if (!is.null(saved[[k]])) assign(k, saved[[k]], envir = .physiologyCache)
  })
  suppressWarnings(rm(list = keys, envir = .physiologyCache))
  dir <- withr::local_tempdir()
  path <- file.path(dir, HELP_SEARCH_INDEX_FILE)
  expect_error(helpSearchIndexWrite(path, commit = ""), "needs the commit")
  helpSearchIndexWrite(path, commit = "0000000")
  # written beside the file and renamed into place, over one already there,
  # with nothing left beside it (CodeRabbit on #1075)
  helpSearchIndexWrite(path, commit = "abc1234def")
  expect_equal(list.files(dir, all.files = TRUE, no.. = TRUE), HELP_SEARCH_INDEX_FILE)
  shipped <- readRDS(path)
  expect_equal(shipped$commit, "abc1234def")
  expect_null(shipped$index$low)

  expect_false(helpSearchIndexShipped(NULL, "abc1234def"))
  expect_false(helpSearchIndexShipped(file.path(tempdir(), "no-such-index.rds"), "abc1234def"))
  expect_message(expect_false(helpSearchIndexShipped(path, "0000000")), "built from commit abc1234")
  expect_message(expect_false(helpSearchIndexShipped(path, NA_character_)), "not used")
  expect_false(helpSearchIndexBuilt())

  expect_null(.physiologyCache$gasTable)
  expect_true(helpSearchIndexShipped(path, "abc1234def"))
  expect_true(helpSearchIndexBuilt())
  # the shipped table is put back, and one that is not a string is not
  expect_equal(.physiologyCache$gasTable, "| shipped gas table |")
  expect_null(.physiologyCache$altitudeTable)
  expect_equal(helpSearch("text of drugs/propofol")$id[1], "drugs/propofol")

  # another layout, or other pages, are set aside
  rm(list = "helpSearchIndex", envir = .sprglobals)
  saveRDS(utils::modifyList(shipped, list(format = HELP_SEARCH_INDEX_FORMAT + 1L)), path)
  expect_message(expect_false(helpSearchIndexShipped(path, "abc1234def")), "another version")
  short <- shipped
  short$index <- short$index[-1, ]
  saveRDS(short, path)
  expect_message(expect_false(helpSearchIndexShipped(path, "abc1234def")), "not this build's")
  writeLines("not an rds file", path)
  expect_message(expect_false(helpSearchIndexShipped(path, "abc1234def")), "could not be read")
  expect_false(helpSearchIndexBuilt())
})

test_that("run_app() reads the index shipped beside its config file", {
  localSearchState()
  local_mocked_bindings(helpSearchIndex = function(...) fakeFullIndex(),
                        helpPhysiologyTablesBuild = function() list(),
                        app_ui = function(...) shiny::tags$div())
  dir <- withr::local_tempdir()
  config <- file.path(dir, "config.yml")
  writeLines(c("default:", "  commit: abc1234def"), config)
  helpSearchIndexWrite(file.path(dir, HELP_SEARCH_INDEX_FILE), commit = "abc1234def")
  # what run_app() sets for the whole process, put back
  oldConfig <- .sprglobals$config
  withr::defer(.sprglobals$config <- oldConfig)
  oldTheme <- ggplot2::theme_get()
  withr::defer(ggplot2::theme_set(oldTheme))
  withr::local_options(list(warn = getOption("warn"),
                            shiny.maxRequestSize = getOption("shiny.maxRequestSize")))
  run_app(config)
  expect_true(helpSearchIndexBuilt())
  expect_equal(normalizePath(.sprglobals$helpSearchIndexFile),
               normalizePath(file.path(dir, HELP_SEARCH_INDEX_FILE)))
})

test_that("the Help tab answers from the quick index, then from the full text", {
  localSearchState()
  started <- 0
  finish <- NULL
  local_mocked_bindings(helpSearchIndexBuild = function(onDone = NULL, ...) {
    started <<- started + 1
    finish <<- onDone
    invisible(FALSE)
  })
  module <- function(id, ...) shiny::moduleServer(id, function(input, output, session) {
    helpServer(input, output, session, ...)
  })
  shiny::testServer(module, args = list(
    id = "help", doseTable = shiny::reactiveVal(NULL), eventTable = shiny::reactiveVal(NULL),
    drugDefaults = shiny::reactiveVal(getDrugDefaultsGlobal())), {
    # opening the Help tab starts the build
    session$setInputs(mainNav = "Simulator")
    expect_equal(started, 0)
    session$setInputs(mainNav = "Help")
    expect_equal(started, 1)
    session$setInputs(help_search = "propofol")
    session$elapse(400)
    html <- paste(as.character(output$help_search_results$html), collapse = "")
    expect_match(html, 'data-help-page="drugs/propofol"', fixed = TRUE)
    expect_match(html, "searching the text of the help", fixed = TRUE)
    # asked once per session, however many searches
    expect_equal(started, 1)
    # the build ends; the results are read again from the full text
    .sprglobals$helpSearchIndex <- fakeFullIndex()
    finish(TRUE)
    session$flushReact()
    html <- paste(as.character(output$help_search_results$html), collapse = "")
    expect_match(html, 'data-help-page="drugs/propofol"', fixed = TRUE)
    expect_false(grepl("searching the text", html, fixed = TRUE))
  })
})

# Devin's round-6 audit, F-05: a search holding <, > or & came back as
# "&lt;img"; escaped once by the tag, not twice
test_that("a search that finds nothing is said back as typed, escaped once", {
  hits <- data.frame(id = character(0), title = character(0), snippet = character(0))
  ui <- as.character(helpSearchResultsUI("<b> & sevo", hits))
  expect_match(ui, "&lt;b&gt; &amp; sevo", fixed = TRUE)
  expect_no_match(ui, "&amp;lt;", fixed = TRUE)
  expect_no_match(ui, "<b>", fixed = TRUE)
})
