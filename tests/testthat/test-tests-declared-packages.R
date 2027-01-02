# The packages the tests use are the packages DESCRIPTION declares
#
# R CMD check reads every file of tests/ and warns when one calls a package
# DESCRIPTION does not declare ("checking for unstated dependencies in
# 'tests'").  The required check fails only on an error, so that warning was
# read by nobody: it named Matrix, mapbayr and mrgsolve, and when pull request
# 1505 added a fourth package the check's count of WARNINGs was 1 before and
# after.
#
# An undeclared package costs more than a warning.  The check installs what
# DESCRIPTION declares, and it hides a recommended package DESCRIPTION does not
# declare (an empty folder of that name goes ahead of R's own library), so a
# block behind skip_if_not_installed("Matrix") was skipped on every run
# although Matrix ships with R.  Six blocks of the insulin aspart tests had
# never run in CI, nor had the live comparison with mapbayr.  All three were
# declared on 2027-01-02 (Steven L. Shafer: "Clear the package check's last
# warning about tests").
#
# So a package that a test calls by `::`, attaches, loads or skips on is one
# DESCRIPTION declares, a base package, or stanpumpR itself.  The exception is
# named below with its reason, and it is for a skip only: a call is warned of
# whatever the reason.
#
# This file reads the test files where they run and the package's own
# DESCRIPTION.  The built package has both, so it runs under R CMD check as
# well as from a checkout, and needs no place in the workflow's list of
# source-checkout tests.

# The forms R CMD check's own scan reads (tools:::.check_packages_used_helper):
# pkg::name and pkg:::name, and library(), require(), loadNamespace() and
# requireNamespace() of a package the call names.  And one it does not read,
# skip_if_not_installed().
PACKAGE_LOADERS <- c("library", "require", "loadNamespace", "requireNamespace")
PACKAGE_SKIP <- "skip_if_not_installed"

# A package a test may skip on although DESCRIPTION does not declare it.
SKIPPED_ON_UNDECLARED <- c(
  roxygen2 = paste(
    "the required check installs the pinned version itself (extra-packages in",
    "check-standard.yaml) and runs test-roxygen-problems.R from the checkout;",
    "under R CMD check its blocks skip as not a source checkout before they ask"
  )
)

# The package a call to one of those functions names, or NULL: a string, or for
# library() and require() a bare name, unless character.only says the name is a
# variable.  A package worked out as the code runs (requireNamespace(pkg)) is
# not read; the check's own scan cannot read it either.
packageOfCall <- function(call, fn) {
  skip <- identical(fn, PACKAGE_SKIP)
  def <- if (skip) testthat::skip_if_not_installed else get(fn, envir = baseenv())
  matched <- tryCatch(match.call(def, call), error = function(e) NULL)
  pkg <- if (is.null(matched)) NULL else matched[[if (skip) "pkg" else "package"]]
  if (is.null(pkg)) return(NULL)
  if (is.character(pkg) && length(pkg) == 1) return(pkg)
  bare <- fn %in% c("library", "require") && is.symbol(pkg) &&
    !isTRUE(matched[["character.only"]])
  if (bare) as.character(pkg) else NULL
}

# The name of the function a call calls: f() and pkg::f() are both "f".
calledFunction <- function(call) {
  head <- call[[1]]
  if (is.symbol(head)) return(as.character(head))
  qualified <- is.call(head) && length(head) == 3 && is.symbol(head[[1]]) &&
    as.character(head[[1]]) %in% c("::", ":::") && is.symbol(head[[3]])
  if (qualified) as.character(head[[3]]) else ""
}

# Every package the code names, one row a use: how (the form) and the package.
# The code is parsed, never matched as text, so a name in a comment or in a
# string is not a use, and a use is found however the line is broken.
packagesNamed <- function(exprs) {
  how <- character()
  package <- character()
  add <- function(form, pkg) {
    how[length(how) + 1] <<- form
    package[length(package) + 1] <<- pkg
  }
  walk <- function(e) {
    if (is.call(e)) {
      fn <- calledFunction(e)
      if (fn %in% c("::", ":::") && length(e) == 3) {
        add(fn, as.character(e[[2]]))
      } else if (fn %in% c(PACKAGE_LOADERS, PACKAGE_SKIP)) {
        pkg <- packageOfCall(e, fn)
        if (!is.null(pkg)) add(fn, pkg)
      }
    }
    # a function's arguments are a pairlist, and one without a default is the
    # empty name, as is an argument left out (x[, 1]): neither can be walked
    if (is.call(e) || is.expression(e) || is.pairlist(e)) {
      for (i in seq_along(e)) {
        if (is.symbol(e[[i]]) && !nzchar(as.character(e[[i]]))) next
        walk(e[[i]])
      }
    }
  }
  walk(exprs)
  data.frame(how = how, package = package, stringsAsFactors = FALSE)
}

# tests/ as the check reads it, and the fixtures' scripts below it as well.
testFilesRead <- function() {
  list.files(testthat::test_path(".."), pattern = "\\.[rR]$", recursive = TRUE,
             full.names = TRUE)
}

packagesNamedInTests <- function(files = testFilesRead()) {
  uses <- lapply(files, function(path) {
    found <- packagesNamed(parse(path, keep.source = FALSE))
    if (nrow(found)) found$file <- basename(path) else found$file <- character()
    found
  })
  do.call(rbind, uses)
}

# What the check's scan takes as declared: Depends, Imports, Suggests and
# Enhances, the package itself and the base packages.
packagesDeclared <- function() {
  path <- system.file("DESCRIPTION", package = "stanpumpR")
  fields <- c("Depends", "Imports", "Suggests", "Enhances")
  d <- read.dcf(path, fields = c("Package", fields))
  listed <- unlist(strsplit(d[1, fields][!is.na(d[1, fields])], ","))
  listed <- sub("[ (].*$", "", trimws(listed))
  base <- rownames(utils::installed.packages(lib.loc = .Library, priority = "base"))
  list(declared = setdiff(c(listed[nzchar(listed)], d[1, "Package"]), "R"), base = base)
}

# The uses that break the rule, as lines to print: none is the rule kept.
undeclaredUses <- function(uses, known, allowedSkips = names(SKIPPED_ON_UNDECLARED)) {
  bad <- !uses$package %in% c(known$declared, known$base)
  allowed <- uses$how == PACKAGE_SKIP & uses$package %in% allowedSkips
  broken <- unique(uses[bad & !allowed, , drop = FALSE])
  sprintf("%s: %s (%s)", broken$file, broken$package, broken$how)
}

test_that("the scan reads each way a test names a package", {
  named <- function(code) packagesNamed(parse(text = code, keep.source = FALSE))
  one <- function(code) { found <- named(code); paste(found$how, found$package) }
  expect_equal(one("x <- Matrix::expm(A)"), ":: Matrix")
  expect_equal(one("f <- shiny:::anyUnnamed"), "::: shiny")
  expect_equal(one("library(ggplot2)"), "library ggplot2")
  expect_equal(one("library(\"ggplot2\")"), "library ggplot2")
  expect_equal(one("suppressMessages(require(xml2, quietly = TRUE))"), "require xml2")
  expect_equal(one("requireNamespace(\"plumber\", quietly = TRUE)"), "requireNamespace plumber")
  expect_equal(one("loadNamespace(lib.loc = NULL, package = \"later\")"), "loadNamespace later")
  expect_equal(one("skip_if_not_installed(\"mapbayr\")"), "skip_if_not_installed mapbayr")
  expect_equal(one("skip_if_not_installed(minimum_version = \"1.0\", pkg = \"yaml\")"),
               "skip_if_not_installed yaml")

  # a qualified call is both: the package it is qualified by, and what it names
  expect_setequal(one("testthat::skip_if_not_installed(\"mrgsolve\")"),
                  c("skip_if_not_installed mrgsolve", ":: testthat"))
  expect_setequal(one("base::library(tidyr)"), c("library tidyr", ":: base"))

  # however deep, and however the line is broken
  deep <- paste("test_that(\"x\", {", "  f <- function(a, b = withr::local_tempdir(), ...) {",
                "    if (a) jsonlite::fromJSON(\n      b) else x[, 1]", "  }", "  expect_true(TRUE)",
                "})", sep = "\n")
  expect_setequal(named(deep)$package, c("withr", "jsonlite"))

  # not a use: a name in a comment or a string, a package worked out as the
  # code runs, and library() of a variable
  expect_equal(nrow(named("# Matrix::expm\nx <- \"mapbayr::mapbayest\"")), 0)
  expect_equal(nrow(named("requireNamespace(pkg, quietly = TRUE)")), 0)
  expect_equal(nrow(named("loadNamespace(parts[1])")), 0)
  expect_equal(nrow(named("library(pkg, character.only = TRUE)")), 0)
  expect_equal(nrow(named("library()")), 0)
})

test_that("a use is judged by DESCRIPTION, and only a skip can be excused", {
  known <- list(declared = c("stanpumpR", "testthat", "Matrix"), base = c("stats", "utils"))
  uses <- data.frame(
    how = c("::", "::", ":::", "library", "::", "skip_if_not_installed", "skip_if_not_installed",
            "::", "requireNamespace"),
    package = c("Matrix", "stats", "stanpumpR", "testthat", "pkgload", "roxygen2", "expm",
                "roxygen2", "expm"),
    file = c("test-a.R", "test-a.R", "test-a.R", "testthat.R", "test-b.R", "test-c.R", "test-c.R",
             "test-d.R", "test-e.R"),
    stringsAsFactors = FALSE
  )
  expect_setequal(undeclaredUses(uses, known, allowedSkips = "roxygen2"),
                  c("test-b.R: pkgload (::)", "test-c.R: expm (skip_if_not_installed)",
                    "test-d.R: roxygen2 (::)", "test-e.R: expm (requireNamespace)"))
  expect_length(undeclaredUses(uses[1:4, ], known, allowedSkips = character()), 0)
  # the same use twice in a file is said once
  expect_length(undeclaredUses(uses[c(5, 5), ], known), 1)
})

test_that("DESCRIPTION is read: the fields the check reads, and the base packages", {
  known <- packagesDeclared()
  expect_true(all(c("stanpumpR", "testthat", "shiny", "jsonlite", "withr") %in% known$declared))
  expect_false("R" %in% known$declared)
  expect_false(any(grepl("[ (>=]", known$declared)))
  expect_true(all(c("base", "stats", "utils", "tools", "grDevices") %in% known$base))
  expect_false("Matrix" %in% known$base)   # recommended is not base: it has to be declared
})

test_that("every package a test calls, loads or skips on is declared", {
  files <- testFilesRead()
  uses <- packagesNamedInTests(files)

  # A scan that finds nothing passes, so it has to have found what is there:
  # this file itself, the runner, and the three packages declared for tests.
  expect_true(all(c("testthat.R", "test-tests-declared-packages.R", "helpers.R") %in% basename(files)))
  expect_gt(length(files), 600)
  expect_true("library stanpumpR" %in% paste(uses$how, uses$package)[uses$file == "testthat.R"])
  for (pkg in c("Matrix", "mapbayr", "mrgsolve")) {
    expect_true(any(uses$package == pkg & uses$how == "::"), info = pkg)
    expect_true(any(uses$package == pkg & uses$how == PACKAGE_SKIP), info = pkg)
  }

  broken <- undeclaredUses(uses, packagesDeclared())
  expect_identical(
    broken, character(),
    info = paste0(
      "A test uses a package DESCRIPTION does not declare. Declare it in Suggests (AGENTS.md, ",
      "Adding an R package), or do without it:\n  ", paste(broken, collapse = "\n  ")
    )
  )
})

test_that("an excused skip is still needed", {
  uses <- packagesNamedInTests()
  known <- packagesDeclared()
  for (pkg in names(SKIPPED_ON_UNDECLARED)) {
    expect_true(any(uses$package == pkg & uses$how == PACKAGE_SKIP),
                info = paste(pkg, "is excused and no test skips on it any more"))
    expect_false(pkg %in% c(known$declared, known$base),
                 info = paste(pkg, "is excused and DESCRIPTION declares it now"))
    expect_gt(nchar(SKIPPED_ON_UNDECLARED[[pkg]]), 40)
  }
})
