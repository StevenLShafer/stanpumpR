# What roxygen2 complained of while it wrote the help pages
#
# Run by R-CMD-check's step "man/ and NAMESPACE match the roxygen comments"
# (.github/workflows/check-standard.yaml):
#
#   Rscript -e 'source("data-raw/roxygenProblems.R"); if (!checkRoxygen()) quit(status = 1)'
#
# Steven L. Shafer, 2026-12-31: "Make the roxygen step fail on a warning in
# pull requests".  Until then the step failed only when the regenerated pages
# differed from the committed ones.  roxygen2 can write a page and complain of
# it in the same run, so five complaints were printed on every run on master
# and nobody saw them: two drug pages inheriting their arguments from a topic
# that does not exist, a block with no title that got no page, and "[decision]"
# read as a link, twice (pull request 1501).  On a pull request a complaint now
# fails the step; on master the step reports and does not fail the job, as for
# drift, so that a page left behind never holds back a deploy.
#
# WHAT A PROBLEM IS.  roxygen2 does not raise an R warning for these.  Every
# one of its warn_roxy*() functions ends in cli::cli_inform() with the bullet
# "x", so each arrives as a MESSAGE whose first line starts with a cross: "x "
# in a C locale, the Unicode cross (U+2716) in UTF-8, in color where the
# terminal has color.  options(warn = 2) and a warning handler see nothing.
# Read on the pinned roxygen2 8.1.1 (DESCRIPTION, Config/roxygen2/version),
# 2026-12-31: no function of the package calls cli_warn(), and the two that
# raise an R warning are load_options(), for a Roxygen field it cannot read,
# and roxy_tag_warning(), kept for other people's roclets.
#
# THE FORMAT BELONGS TO THAT VERSION.  A later roxygen2 may say these another
# way, and a guard that matches nothing passes.  So the test
# (tests/testthat/test-roxygen-problems.R) writes a small package with three
# known mistakes and requires exactly three problems from whichever roxygen2
# DESCRIPTION pins; in CI it does not skip.  When the pin is raised and that
# test fails, read how the new version reports a problem and change
# roxygenProblems() to match.
#
# AN R WARNING IS REPORTED AND DOES NOT FAIL THE STEP.  A warning raised while
# roxygen2 runs is most often from loading the package (a dependency's
# deprecation notice, say), which a pull request did not cause and cannot fix.
# It is printed as a GitHub warning so that it is seen.  [decision] Claude's
# choice; Steven L. Shafer may want these to fail too.
#
# A PAGE CUT SHORT IS A PROBLEM TOO, AND ROXYGEN2 DOES NOT REPORT IT (Steven L.
# Shafer, 2027-01-02: "Fix percent signs that cut twelve help pages short").
# The package's roxygen is markdown, which escapes a percent sign itself: a
# plain "%" in a comment is written "\%" in the page, as Rd needs.  Written
# "\%" in the comment, as one writes it in Rd, it comes out "\\%": an escaped
# backslash and then a BARE percent sign, which in Rd starts a comment, so the
# rest of that line is gone from the rendered page ("inspired Oxygen \ end-tidal,
# just inspired)" where the comment said "inspired Oxygen % (remove end-tidal,
# just inspired)").  roxygen2 says nothing, R CMD check says nothing, and the
# page still reads as a sentence, so twelve pages had 22 such lines until
# CodeRabbit read three new ones on pull request 1508.  rdCutLines() finds them in the pages as written, and checkRoxygen()
# counts each as a problem.
#
# Base R, roxygen2 and cli (which roxygen2 needs) only.

# The cross that opens a problem, after any color is removed
ROXYGEN_PROBLEM_BULLET <- "^(x|\u2716) "

# What roxygen said, as plain lines: each message's text without color or
# hyperlink codes, split at its line breaks.
roxygenPlainLines <- function(messages) {
  if (length(messages) == 0) return(character())
  text <- cli::ansi_strip(enc2utf8(as.character(messages)))
  unlist(strsplit(text, "\n", fixed = TRUE), use.names = FALSE)
}

# The problems in what roxygen said, one string each: the line the cross opens
# and the indented lines that continue it (cli wraps a long bullet and indents
# what follows; every other bullet starts in the first column), joined,
# without the cross.
roxygenProblems <- function(messages) {
  problems <- character()
  for (said in as.character(messages)) {
    lines <- roxygenPlainLines(said)
    starts <- grep(ROXYGEN_PROBLEM_BULLET, lines)
    for (start in starts) {
      end <- start
      while (end < length(lines) && grepl("^\\s+\\S", lines[end + 1])) end <- end + 1
      text <- paste(trimws(lines[start:end]), collapse = " ")
      problems <- c(problems, sub(ROXYGEN_PROBLEM_BULLET, "", text))
    }
  }
  problems
}

# roxygen2 puts "file.R:line: " before a problem it can place.  The file is a
# base name, so it is looked for in the package's R/ folder.
roxygenProblemPlace <- function(problem, path = ".") {
  m <- regmatches(problem, regexec("^([A-Za-z0-9_.-]+[.][Rr]):([0-9]+): ", problem))[[1]]
  if (length(m) != 3) return(NULL)
  file <- file.path("R", m[2])
  if (!file.exists(file.path(path, file))) return(NULL)
  list(file = file, line = as.integer(m[3]))
}

# GitHub's workflow commands: what must be escaped in a message, and what more
# in a property (https://docs.github.com/actions, "Workflow commands").
roxygenEscapeData <- function(x) {
  x <- gsub("%", "%25", x, fixed = TRUE)
  x <- gsub("\r", "%0D", x, fixed = TRUE)
  gsub("\n", "%0A", x, fixed = TRUE)
}

roxygenEscapeProperty <- function(x) {
  x <- roxygenEscapeData(x)
  x <- gsub(":", "%3A", x, fixed = TRUE)
  gsub(",", "%2C", x, fixed = TRUE)
}

# One GitHub annotation for a problem, on its line of the file where roxygen2
# said which.
roxygenAnnotation <- function(problem, path = ".", level = "error", title = "roxygen2 problem") {
  place <- if (identical(level, "error")) roxygenProblemPlace(problem, path)
  properties <- c(
    if (!is.null(place)) c(paste0("file=", roxygenEscapeProperty(place$file)),
                           paste0("line=", place$line)),
    paste0("title=", roxygenEscapeProperty(title)))
  paste0("::", level, " ", paste(properties, collapse = ","), "::", roxygenEscapeData(problem))
}

# A percent sign that is not escaped: one with no backslash before it, or with
# an even number of them (each pair being one escaped backslash).
RD_BARE_PERCENT <- "(?<![\\\\])(?:\\\\\\\\)*%"

# The lines of a package's help pages that a bare percent sign cuts short: a
# data frame of file (from the package's root), line and text, with no rows
# where every page is whole.  The comment lines roxygen2 heads a page with
# ("% Generated by roxygen2: do not edit by hand") are not such lines.
rdCutLines <- function(path = ".") {
  found <- data.frame(file = character(), line = integer(), text = character(),
                      stringsAsFactors = FALSE)
  for (name in sort(list.files(file.path(path, "man"), pattern = "[.]Rd$"))) {
    lines <- readLines(file.path(path, "man", name), warn = FALSE, encoding = "UTF-8")
    header <- cumprod(startsWith(lines, "%")) == 1
    hit <- which(grepl(RD_BARE_PERCENT, lines, perl = TRUE, useBytes = TRUE) & !header)
    if (length(hit) > 0)
      found <- rbind(found, data.frame(file = file.path("man", name), line = hit,
                                       text = lines[hit], stringsAsFactors = FALSE))
  }
  found
}

# One GitHub annotation for a line of a help page that is cut short
rdCutAnnotation <- function(file, line, text) {
  paste0("::error file=", roxygenEscapeProperty(file), ",line=", line,
         ",title=", roxygenEscapeProperty("help page cut short at a percent sign"), "::",
         roxygenEscapeData(paste0(
           file, ":", line, ": the rendered page loses this line from its bare percent sign on: ",
           trimws(text))))
}

# Run roxygen2 over a package and keep what it said.  Nothing is muffled, so
# the log shows everything as roxygen2 printed it.
roxygenRun <- function(path = ".") {
  said <- character()
  warned <- character()
  withCallingHandlers(
    roxygen2::roxygenise(path),
    message = function(m) said <<- c(said, conditionMessage(m)),
    warning = function(w) warned <<- c(warned, conditionMessage(w)))
  list(said = said, warned = warned)
}

# TRUE when roxygen2 wrote the pages without a complaint and no page it wrote
# is cut short at a percent sign.  `pinned` is the version the pages were
# written with (the step passes DESCRIPTION's); another version is refused,
# since it writes the pages in its own form.
checkRoxygen <- function(path = ".", pinned = Sys.getenv("ROXYGEN2_VERSION"),
                         run = roxygenRun, out = function(...) cat(..., "\n", sep = "")) {
  if (nzchar(pinned)) {
    got <- as.character(utils::packageVersion("roxygen2"))
    if (!identical(got, pinned))
      stop("roxygen2 ", got, " is installed; DESCRIPTION pins ", pinned, call. = FALSE)
  }
  result <- run(path)
  problems <- roxygenProblems(result$said)
  for (problem in problems) out(roxygenAnnotation(problem, path))
  for (warning in unique(result$warned))
    out(roxygenAnnotation(warning, path, level = "warning",
                          title = "R warning while roxygen2 ran (not counted)"))
  if (length(problems) > 0) {
    out(sprintf(paste("roxygen2 reported %d problem%s while it wrote the help pages, listed above.",
                      "Fix the roxygen comment, regenerate man/ and commit;",
                      "AGENTS.md, after Quick Commands, has the usual causes."),
                length(problems), if (length(problems) == 1) "" else "s"))
  } else {
    out("roxygen2 reported no problem while it wrote the help pages.")
  }
  cut <- rdCutLines(path)
  for (i in seq_len(nrow(cut))) out(rdCutAnnotation(cut$file[i], cut$line[i], cut$text[i]))
  if (nrow(cut) > 0)
    out(sprintf(paste("%d line%s of the help pages %s cut short at a percent sign, listed above.",
                      "In the roxygen comment write the percent sign plainly, with no backslash",
                      "(roxygen2 escapes it itself), regenerate man/ and commit."),
                nrow(cut), if (nrow(cut) == 1) "" else "s", if (nrow(cut) == 1) "is" else "are"))
  length(problems) == 0 && nrow(cut) == 0
}
