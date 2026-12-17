# The grids' files are cached by a version that changes when they do
# (gridDependencyVersion()).  It was the package version, which is the same
# at every merge, so a browser could hold an old grids.css and apply it to
# new HTML -- measured here on 2026-12-13, which is how the Drug Thresholds
# fix came to look as though it had not arrived.

test_that("the version changes when a file's content does, and not otherwise", {
  v <- "0.0.1.9002"
  a <- c("aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
         "cccccccccccccccccccccccccccccccc", "dddddddddddddddddddddddddddddddd")
  first <- gridVersionFrom(v, a)
  expect_equal(first, gridVersionFrom(v, a))
  expect_true(startsWith(first, paste0(v, ".")))
  # It must be a version htmltools can resolve: it runs every dependency
  # through numeric_version(), so a letter here stops every page with a
  # grid on it.
  expect_silent(numeric_version(first))

  # Each file is in the version: a change to ANY of them moves it, which a
  # suffix taken from one file alone would not do.
  for (i in seq_along(a)) {
    b <- a
    substr(b[[i]], 1, 1) <- "9"
    expect_false(identical(gridVersionFrom(v, b), first))
  }

  # A change past the characters taken is not seen; the files differ in
  # their first bytes in practice, and this is cache busting, not a seal.
  late <- a
  substr(late[[1]], 32, 32) <- "9"
  expect_equal(gridVersionFrom(v, late), first)
})

test_that("an unreadable file leaves the package version alone", {
  # Never an error and never a version of "NA": where the files cannot be
  # read, the dependency must still be built.
  expect_equal(gridVersionFrom("1.2.3", NA_character_), "1.2.3")
  expect_equal(gridVersionFrom("1.2.3", c("aaaaaaaa", NA_character_)), "1.2.3")
  expect_equal(gridVersionFrom("1.2.3", character(0)), "1.2.3")
})

test_that("a page with a grid on it still renders", {
  # What a hex version broke: htmltools resolves dependencies through
  # numeric_version() when the tags are rendered.
  html <- as.character(tableGridInput("g", thresholdGridColumns(),
                                      data.frame(Drug = "propofol", Threshold = "1")))
  expect_true(nzchar(html))
  expect_silent(numeric_version(gridDependencyVersion()))
})

test_that("the dependency carries that version, and the files it is taken from", {
  dep <- gridDependency()
  deps <- if (inherits(dep, "html_dependency")) list(dep) else htmltools::findDependencies(dep)
  d <- Filter(function(x) identical(x$name, "stanpumpr-grids"), deps)[[1]]
  expect_true(startsWith(d$version, as.character(utils::packageVersion("stanpumpR"))))
  # The version is not the package version alone, which never changed
  expect_true(nchar(d$version) > nchar(as.character(utils::packageVersion("stanpumpR"))))
  expect_equal(d$script, GRID_DEPENDENCY_SCRIPTS)
  expect_equal(d$stylesheet, GRID_DEPENDENCY_STYLESHEET)
  # Every file the version is taken from is a file the dependency serves,
  # or a change to it would not reach the browser at all
  www <- system.file("www", package = "stanpumpR")
  for (f in c(GRID_DEPENDENCY_SCRIPTS, GRID_DEPENDENCY_STYLESHEET))
    expect_true(file.exists(file.path(www, f)))
})

test_that("the version is read once for the process", {
  .sprglobals$gridDependencyVersion <- "pinned-for-this-test"
  on.exit(.sprglobals$gridDependencyVersion <- NULL, add = TRUE)
  expect_equal(gridDependencyVersion(), "pinned-for-this-test")
})
