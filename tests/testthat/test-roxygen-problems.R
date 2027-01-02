# A problem roxygen2 reports fails a pull request's check
# (data-raw/roxygenProblems.R, the step "man/ and NAMESPACE match the roxygen
# comments" of .github/workflows/check-standard.yaml; Steven L. Shafer,
# 2026-12-31, "Make the roxygen step fail on a warning in pull requests").
#
# data-raw/ and .github/ are not in the built package, so these run only from a
# source checkout, and the file is in check-standard.yaml's list of such tests.
#
# Since 2027-01-02 the check also reads the pages roxygen2 wrote, for a line
# cut short at a bare percent sign, which roxygen2 does not report (the blocks
# from "a bare percent sign in a help page" on).
#
# The guard reads roxygen2's messages, whose form belongs to the roxygen2
# version DESCRIPTION pins.  A guard that matches nothing passes, so the tests
# below write a small package with three known mistakes and require exactly
# three problems from the pinned roxygen2 itself.  Where another roxygen2 is
# installed those tests skip, except in CI, where they must run: there the
# pinned version is installed for the step this guards.

roxygenRoot <- function() {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
  if (!file.exists(file.path(root, "data-raw", "roxygenProblems.R")) ||
      !dir.exists(file.path(root, ".github", "workflows")))
    testthat::skip("not a source checkout")
  root
}

roxygenScript <- function(root = roxygenRoot()) {
  env <- new.env(parent = globalenv())
  sys.source(file.path(root, "data-raw", "roxygenProblems.R"), envir = env)
  env
}

roxygenPinned <- function(root = roxygenRoot()) {
  sub("^Config/roxygen2/version: *", "",
      grep("^Config/roxygen2/version:", readLines(file.path(root, "DESCRIPTION"), warn = FALSE),
           value = TRUE))
}

# The tests that run roxygen2 itself need the pinned version.  In CI its
# absence is an error, never a skip: a skipped guard is a guard that passed.
needsPinnedRoxygen <- function(root = roxygenRoot()) {
  pinned <- roxygenPinned(root)
  got <- tryCatch(as.character(utils::packageVersion("roxygen2")), error = function(e) "none")
  if (identical(got, pinned)) return(invisible(pinned))
  if (identical(Sys.getenv("GITHUB_ACTIONS"), "true"))
    stop("CI has roxygen2 ", got, " where DESCRIPTION pins ", pinned,
         ", so the test of the roxygen guard cannot run")
  testthat::skip(paste0("roxygen2 ", got, " is installed; this test needs the pinned ", pinned))
}

# A package of one file.  With `mistakes`, three: a word in square brackets
# (read as a link to a help topic), arguments inherited from a topic that does
# not exist, and a block with no title.  The three the repository itself had.
roxygenFixture <- function(mistakes = TRUE, name = if (mistakes) "roxygenFixtureBad" else "roxygenFixtureGood") {
  dir <- file.path(tempfile("roxygen"), name)
  dir.create(file.path(dir, "R"), recursive = TRUE)
  writeLines(c(paste("Package:", name), "Title: A Fixture", "Version: 0.0.1",
               "Description: A fixture for the roxygen guard.", "License: GPL-3",
               "Encoding: UTF-8", "Roxygen: list(markdown = TRUE)",
               paste("RoxygenNote:", roxygenPinned())),
             file.path(dir, "DESCRIPTION"))
  writeLines(if (mistakes) c(
    "#' A title",
    "#'",
    "#' A [decision] here.",
    "#' @inheritParams nothere",
    "#' @param y why",
    "#' @export",
    "f <- function(x, y) x",
    "",
    "#'",
    "#' @param z zed",
    "#' @keywords internal",
    "g <- function(z) z"
  ) else c(
    "#' A title",
    "#'",
    "#' A \\code{[decision]} here.",
    "#' @param x ex",
    "#' @param y why",
    "#' @export",
    "f <- function(x, y) x"
  ), file.path(dir, "R", "f.R"))
  dir
}

# roxygen2 loads the package it documents; take it out again afterwards.  Base
# R's unloadNamespace() and not pkgload's own unload: a package the tests call
# by `::` has to be declared in DESCRIPTION, and the first version of this
# file added pkgload to the package check's list of those that are not.
unloadFixture <- function(dir) {
  name <- basename(dir)
  if (name %in% loadedNamespaces()) try(unloadNamespace(name), silent = TRUE)
  invisible()
}

test_that("a problem is a message that opens with roxygen2's cross, in either locale, colored or not", {
  env <- roxygenScript()
  said <- c(
    "i Loading stanpumpR\n",
    # a C locale: the cross is an x; a long bullet is wrapped and indented
    paste0("x f.R:3: @description Could not resolve link to topic \"decision\" in the\n",
           "  dependencies or base packages..\n",
           "i If you haven't documented \"decision\" yet, or just changed its name, this is\n",
           "  normal. Once \"decision\" is documented, this warning goes away.\n",
           "i Make sure that the name of the topic is spelled correctly.\n"),
    # UTF-8, as CI prints it
    "\u2716 In topic 'f': @inheritParams failed to find topic \"nothere\" in current\n  package.\n",
    # in color, with a hyperlink round the file's name
    # (R does not let one string mix a Unicode escape with an octal one)
    paste0("\033[31m", "\u2716", "\033[39m \033]8;;file:///r/R/g.R\ag.R:9\033]8;;\a: ",
           "\033[1m@keywords\033[22m is odd.\n"),
    "Writing 'f.Rd'\n",
    "Writing 'x.Rd'\n",
    "\u2139 Loading stanpumpR\n",
    "\u2714 Updated NAMESPACE\n")
  problems <- env$roxygenProblems(said)
  expect_identical(problems, c(
    "f.R:3: @description Could not resolve link to topic \"decision\" in the dependencies or base packages..",
    "In topic 'f': @inheritParams failed to find topic \"nothere\" in current package.",
    "g.R:9: @keywords is odd."))

  # nothing said, or nothing wrong, is no problem
  expect_length(env$roxygenProblems(character()), 0)
  expect_length(env$roxygenProblems(c("i Loading stanpumpR\n", "Writing 'f.Rd'\n")), 0)
  # an x that does not open a line's bullet is not a cross
  expect_length(env$roxygenProblems(c("Writing 'x.Rd'\n", "exact match\n", "max x is 3\n",
                                      "i an info line\n  x continues it\n")), 0)
  # two problems in one message are two
  expect_length(env$roxygenProblems("x one.\nx two.\n"), 2)
  # and one message per problem is one each, whatever else is said between
  expect_length(env$roxygenProblems(c("x one.\n", "i note\n", "x two.\n", "x three.\n")), 3)
})

test_that("an annotation names the line where roxygen2 names one, and escapes what GitHub reads", {
  env <- roxygenScript()
  dir <- roxygenFixture()
  expect_identical(env$roxygenAnnotation("f.R:3: @description Could not resolve link.", dir),
                   "::error file=R/f.R,line=3,title=roxygen2 problem::f.R:3: @description Could not resolve link.")
  # a file roxygen2 names that is not in the package's R/ folder is not placed
  expect_identical(env$roxygenAnnotation("other.R:3: @description odd.", dir),
                   "::error title=roxygen2 problem::other.R:3: @description odd.")
  # a problem about a topic has no line
  expect_identical(env$roxygenAnnotation("In topic 'f': @inheritParams failed.", dir),
                   "::error title=roxygen2 problem::In topic 'f': @inheritParams failed.")
  # a per cent sign and a line break would end or corrupt the command
  expect_identical(env$roxygenAnnotation("In topic 'f': 50% of\nthis.", dir),
                   "::error title=roxygen2 problem::In topic 'f': 50%25 of%0Athis.")
  # a title's colon and comma are escaped; a warning is never placed on a line
  expect_identical(env$roxygenAnnotation("f.R:3: odd.", dir, level = "warning", title = "a: b, c"),
                   "::warning title=a%3A b%2C c::f.R:3: odd.")
})

test_that("the pinned roxygen2 reports each of the three mistakes, and nothing for a clean package", {
  env <- roxygenScript()
  needsPinnedRoxygen()

  bad <- roxygenFixture(mistakes = TRUE)
  withr::defer(unloadFixture(bad))
  result <- suppressMessages(env$roxygenRun(bad))
  problems <- env$roxygenProblems(result$said)
  expect_length(problems, 3)
  expect_true(any(grepl("^f[.]R:[0-9]+: .*Could not resolve link to topic \"decision\"", problems)))
  expect_true(any(grepl("In topic 'f': @inheritParams failed to find topic \"nothere\"", problems)))
  expect_true(any(grepl("In topic 'g.Rd': Skipping; no name and/or title", problems)))
  # roxygen2 raises no R warning for any of them: a warning handler alone sees nothing
  expect_length(result$warned, 0)

  good <- roxygenFixture(mistakes = FALSE)
  withr::defer(unloadFixture(good))
  result <- suppressMessages(env$roxygenRun(good))
  expect_gt(length(result$said), 0)           # it did speak (it wrote a page)
  expect_length(env$roxygenProblems(result$said), 0)
})

test_that("the check is FALSE with a problem and TRUE without, and says each problem once", {
  env <- roxygenScript()
  needsPinnedRoxygen()
  pinned <- roxygenPinned()

  said <- character()
  out <- function(...) said <<- c(said, paste0(...))
  bad <- roxygenFixture(mistakes = TRUE)
  withr::defer(unloadFixture(bad))
  expect_false(suppressMessages(env$checkRoxygen(bad, pinned = pinned, out = out)))
  errors <- grep("^::error ", said, value = TRUE)
  expect_length(errors, 3)
  expect_true(any(grepl("^::error file=R/f[.]R,line=[0-9]+,title=roxygen2 problem::f[.]R:", errors)))
  expect_true(any(grepl("roxygen2 reported 3 problems", said)))

  said <- character()
  good <- roxygenFixture(mistakes = FALSE)
  withr::defer(unloadFixture(good))
  expect_true(suppressMessages(env$checkRoxygen(good, pinned = pinned, out = out)))
  expect_length(grep("^::", said), 0)
  expect_true(any(grepl("roxygen2 reported no problem", said)))
})

test_that("another roxygen2 than the pinned one is refused, and an R warning is said without counting", {
  env <- roxygenScript()
  skip_if_not_installed("roxygen2")
  ran <- FALSE
  expect_error(env$checkRoxygen(".", pinned = "0.0.0", run = function(path) { ran <<- TRUE; list() },
                                out = function(...) NULL),
               "DESCRIPTION pins 0.0.0")
  expect_false(ran)                            # refused before anything is written

  # what a run said is all the check reads, so one can be handed to it
  said <- character()
  out <- function(...) said <<- c(said, paste0(...))
  run <- function(path) list(said = "i Loading\n", warned = c("a deprecation notice", "a deprecation notice"))
  expect_true(env$checkRoxygen(".", pinned = "", run = run, out = out))
  expect_length(grep("^::warning .*::a deprecation notice$", said), 1)
  expect_length(grep("^::error ", said), 0)

  run <- function(path) list(said = c("x In topic 'f': odd.\n", "x In topic 'g': odd too.\n"),
                             warned = character())
  said <- character()
  expect_false(env$checkRoxygen(".", pinned = "", run = run, out = out))
  expect_length(grep("^::error ", said), 2)
  expect_true(any(grepl("roxygen2 reported 2 problems", said)))
  run <- function(path) list(said = "x In topic 'f': odd.\n", warned = character())
  said <- character()
  expect_false(env$checkRoxygen(".", pinned = "", run = run, out = out))
  expect_true(any(grepl("roxygen2 reported 1 problem while", said)))
})

# A percent sign written with a backslash in a roxygen comment (Steven L.
# Shafer, 2027-01-02, "Fix percent signs that cut twelve help pages short").
# The package's roxygen is markdown and escapes a percent sign itself, so the
# backslash is escaped as well and the page is left with a bare percent sign,
# which in Rd starts a comment: the rest of the line is gone from the rendered
# page.  roxygen2 reports nothing, so the check reads the pages it wrote.

# A package folder with one hand-written help page
rdFixture <- function(body) {
  dir <- tempfile("rdcut")
  dir.create(file.path(dir, "man"), recursive = TRUE)
  writeLines(c("% Generated by roxygen2: do not edit by hand",
               "% Please edit documentation in R/f.R",
               "\\name{f}", "\\alias{f}", "\\title{A title}", "\\description{", body, "}"),
             file.path(dir, "man", "f.Rd"))
  dir
}

test_that("a bare percent sign in a help page is found, and an escaped one is not", {
  env <- roxygenScript()
  expect_equal(nrow(env$rdCutLines(rdFixture("Takes 50\\% of the dose and 3\\% more."))), 0)
  # an escaped backslash and then an escaped percent sign is whole too
  expect_equal(nrow(env$rdCutLines(rdFixture("A backslash \\\\\\% and a percent."))), 0)
  # no man folder at all: nothing to find
  expect_equal(nrow(env$rdCutLines(tempfile("nothing"))), 0)

  dir <- rdFixture(c("Whole at 50\\% here.", "Cut at 50\\\\% of the dose, and the rest is gone.",
                     "A plain 5% cuts too."))
  cut <- env$rdCutLines(dir)
  expect_equal(cut$file, rep(file.path("man", "f.Rd"), 2))
  expect_equal(cut$line, c(8L, 9L))            # the second and third lines of the description
  expect_match(cut$text[1], "Cut at 50", fixed = TRUE)

  # and that is what the page loses: the words after the sign are not rendered
  shown <- paste(utils::capture.output(tools::Rd2txt(file.path(dir, "man", "f.Rd"))), collapse = " ")
  expect_match(shown, "Whole at 50% here.", fixed = TRUE)
  expect_no_match(shown, "the rest is gone", fixed = TRUE)
  expect_no_match(shown, "cuts too", fixed = TRUE)

  note <- env$rdCutAnnotation(cut$file[1], cut$line[1], cut$text[1])
  expect_match(note, "^::error file=man/f[.]Rd,line=8,title=help page cut short at a percent sign::")
  expect_match(note, "%25", fixed = TRUE)      # GitHub reads a bare percent sign as an escape
})

test_that("a page cut short fails the check, though roxygen2 reported nothing", {
  env <- roxygenScript()
  skip_if_not_installed("roxygen2")
  quiet <- function(path) list(said = "i Loading\n", warned = character())
  said <- character()
  out <- function(...) said <<- c(said, paste0(...))
  expect_false(env$checkRoxygen(rdFixture("Cut at 50\\\\% of the dose."), pinned = "", run = quiet, out = out))
  expect_length(grep("^::error .*title=help page cut short", said), 1)
  expect_true(any(grepl("roxygen2 reported no problem", said)))
  expect_true(any(grepl("1 line of the help pages is cut short at a percent sign", said)))

  said <- character()
  expect_true(env$checkRoxygen(rdFixture("Whole at 50\\% of the dose."), pinned = "", run = quiet, out = out))
  expect_length(grep("^::error ", said), 0)
})

test_that("the pinned roxygen2 writes a backslashed percent sign as a bare one, and a plain one whole", {
  env <- roxygenScript()
  needsPinnedRoxygen()
  percentFixture <- function(sign, name) {
    dir <- file.path(tempfile("roxygen"), name)
    dir.create(file.path(dir, "R"), recursive = TRUE)
    writeLines(c(paste("Package:", name), "Title: A Fixture", "Version: 0.0.1",
                 "Description: A fixture for the roxygen guard.", "License: GPL-3",
                 "Encoding: UTF-8", "Roxygen: list(markdown = TRUE)",
                 paste("RoxygenNote:", roxygenPinned())),
               file.path(dir, "DESCRIPTION"))
    writeLines(c("#' A title", "#'",
                 paste0("#' Takes 50", sign, " of the dose, and the rest of the line."),
                 "#' @param x ex", "#' @export", "f <- function(x) x"),
               file.path(dir, "R", "f.R"))
    dir
  }
  said <- character()
  out <- function(...) said <<- c(said, paste0(...))

  bad <- percentFixture("\\%", "roxygenPercentBad")
  withr::defer(unloadFixture(bad))
  expect_false(suppressMessages(env$checkRoxygen(bad, pinned = roxygenPinned(), out = out)))
  # roxygen2 itself had no complaint: the page is what says it
  expect_true(any(grepl("roxygen2 reported no problem", said)))
  expect_length(grep("^::error .*title=help page cut short", said), 1)
  expect_equal(nrow(env$rdCutLines(bad)), 1)

  said <- character()
  good <- percentFixture("%", "roxygenPercentGood")
  withr::defer(unloadFixture(good))
  expect_true(suppressMessages(env$checkRoxygen(good, pinned = roxygenPinned(), out = out)))
  expect_length(grep("^::error ", said), 0)
  shown <- paste(utils::capture.output(tools::Rd2txt(file.path(good, "man", "f.Rd"))), collapse = " ")
  expect_match(shown, "Takes 50% of the dose, and the rest of the line.", fixed = TRUE)
})

test_that("no help page of the package is cut short at a percent sign", {
  root <- roxygenRoot()
  env <- roxygenScript(root)
  cut <- env$rdCutLines(root)
  expect_equal(sprintf("%s:%d", cut$file, cut$line), character(0))
  # and no roxygen comment writes one with a backslash outside \code{}, where
  # roxygen2 leaves it alone (R/paper-review-model.R's \code{\%or\%})
  written <- unlist(lapply(list.files(file.path(root, "R"), pattern = "[.][Rr]$", full.names = TRUE),
                           function(file) {
    lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
    hit <- grepl("^\\s*#'", lines) & grepl("\\%", lines, fixed = TRUE) &
      !grepl("\\code{\\%", lines, fixed = TRUE)
    if (any(hit)) paste0(basename(file), ":", which(hit))
  }))
  expect_equal(as.character(written), character(0))
})

# The step of the workflow, as the workflow has it
roxygenStep <- function(root = roxygenRoot()) {
  doc <- yaml::read_yaml(file.path(root, ".github", "workflows", "check-standard.yaml"))
  steps <- doc$jobs[[1]]$steps
  step <- Filter(function(s) identical(s$name, "man/ and NAMESPACE match the roxygen comments"), steps)
  testthat::expect_length(step, 1L)
  step[[1]]
}

test_that("the step runs the check, for the pinned roxygen2, and fails only a pull request", {
  step <- roxygenStep()
  run <- strsplit(step$run, "\n", fixed = TRUE)[[1]]
  # the check is the script's, called as the script's header says
  expect_true(any(grepl('source("data-raw/roxygenProblems.R"); if (!checkRoxygen()) quit(status = 1)',
                        run, fixed = TRUE)))
  expect_identical(step$env$ROXYGEN2_VERSION, "${{ steps.roxygen2.outputs.version }}")
  # off a pull request the step reports and does not fail the job
  expect_identical(step$`continue-on-error`, "${{ github.event_name != 'pull_request' }}")
  # no pipe: a pipe's status is its last command's, which is how a failure passes
  expect_length(grep("[^|][|][^|]", gsub("'[^']*'|\"[^\"]*\"", "", run)), 0)
  # the drift check is still there, and the step ends on what both found
  expect_true(any(grepl("git status --porcelain -- NAMESPACE man DESCRIPTION", run, fixed = TRUE)))
  expect_identical(trimws(run[length(run)]), 'exit "$status"')
})

# The step's shell, run with a stand-in Rscript (the check's answer) and a
# stand-in git (the drift): what the step exits with, and what it still ran.
runRoxygenStep <- function(problems, drift) {
  if (!nzchar(Sys.which("bash"))) testthat::skip("no bash")
  if (.Platform$OS.type == "windows") testthat::skip("the step's shell is run on Linux")
  step <- roxygenStep()
  dir <- tempfile("step"); dir.create(dir)
  writeLines(c("#!/usr/bin/env bash", "echo 'Rscript ran'",
               if (problems) "echo '::error title=roxygen2 problem::In topic f: odd.'",
               paste("exit", if (problems) 1 else 0)),
             file.path(dir, "Rscript"))
  writeLines(c("#!/usr/bin/env bash",
               "if [ \"$1\" = status ]; then",
               if (drift) "  echo ' M man/f.Rd'" else "  :",
               "else echo 'git diff ran'; fi"),
             file.path(dir, "git"))
  Sys.chmod(file.path(dir, c("Rscript", "git")), "0755")
  # run in the scratch folder, so that nothing the step writes lands in the checkout
  writeLines(c(paste0("cd ", shQuote(normalizePath(dir), type = "sh")),
               paste0("PATH=", shQuote(normalizePath(dir), type = "sh"), ":$PATH"), "export PATH",
               "export ROXYGEN2_VERSION=9.9.9",
               step$run),
             file.path(dir, "step.sh"))
  # GitHub runs a step's script with bash -e
  status <- system2("bash", c("-e", file.path(dir, "step.sh")),
                    stdout = file.path(dir, "log.txt"), stderr = file.path(dir, "log.txt"))
  list(status = status, log = readLines(file.path(dir, "log.txt"), warn = FALSE))
}

test_that("the step fails on a problem, on drift, and on both, and reports both", {
  clean <- runRoxygenStep(problems = FALSE, drift = FALSE)
  expect_identical(clean$status, 0L)
  expect_true(any(grepl("man/ and NAMESPACE match the roxygen comments (roxygen2 9.9.9).",
                        clean$log, fixed = TRUE)))

  # the case this was built for: the pages match and roxygen2 complained
  problems <- runRoxygenStep(problems = TRUE, drift = FALSE)
  expect_identical(problems$status, 1L)
  expect_true(any(grepl("^::error title=roxygen2 problem::", problems$log)))
  # the drift check still ran after the check failed, and said the pages match
  expect_true(any(grepl("man/ and NAMESPACE match the roxygen comments", problems$log, fixed = TRUE)))

  drift <- runRoxygenStep(problems = FALSE, drift = TRUE)
  expect_identical(drift$status, 1L)
  expect_true(any(grepl("^::error title=roxygen drift::", drift$log)))
  expect_true(any(grepl("git diff ran", drift$log, fixed = TRUE)))

  both <- runRoxygenStep(problems = TRUE, drift = TRUE)
  expect_identical(both$status, 1L)
  expect_true(any(grepl("^::error title=roxygen2 problem::", both$log)))
  expect_true(any(grepl("^::error title=roxygen drift::", both$log)))
})

test_that("the command the step runs exits 1 for a package with a problem and 0 for a clean one", {
  root <- roxygenRoot()
  needsPinnedRoxygen(root)
  if (.Platform$OS.type == "windows") skip("run on Linux, where the step runs")
  runCheck <- function(dir) {
    # the step's own command, with the script and the package named in full
    code <- sprintf('source("%s"); if (!checkRoxygen("%s")) quit(status = 1)',
                    file.path(root, "data-raw", "roxygenProblems.R"), dir)
    log <- tempfile("check")
    status <- withr::with_envvar(
      c(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep),
        ROXYGEN2_VERSION = roxygenPinned(root)),
      system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", "-e", shQuote(code)),
              stdout = log, stderr = log))
    list(status = status, log = readLines(log, warn = FALSE))
  }
  bad <- runCheck(roxygenFixture(mistakes = TRUE))
  expect_identical(bad$status, 1L)
  expect_length(grep("^::error ", bad$log), 3)
  good <- runCheck(roxygenFixture(mistakes = FALSE))
  expect_identical(good$status, 0L)
  expect_length(grep("^::error ", good$log), 0)
})
