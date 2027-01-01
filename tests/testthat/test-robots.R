# www/robots.txt, the crawl policy of stanpumpr.io, gasenginer.io and
# tdmenginer.io (2026-12-27), and of amiodaroner.io since 2026-12-30.  Posit
# Connect Cloud serves a robots.txt of its own that turns nearly every crawler
# away, unless the app answers /robots.txt with a 200 when it is published;
# all four apps run from the root app.R, and Shiny serves the www folder
# beside it at the root of the site.
#
# www/ is beside app.R and so is not in the built package: these run only from
# a source checkout (the "Source-checkout tests" step of check-standard.yaml),
# never under R CMD check.

# The root app.R, not the file itself, says whether this is a source checkout:
# with the file as its own marker, deleting it skipped every test here and the
# source-checkout step stayed green (CodeRabbit on PR 1468).
robotsFile <- function() {
  root <- testthat::test_path("..", "..")
  if (!file.exists(file.path(root, "app.R"))) testthat::skip("no app.R (not a source checkout)")
  path <- file.path(root, "www", "robots.txt")
  if (!file.exists(path)) stop("www/robots.txt is missing from the source checkout")
  path
}

# The groups of a robots.txt: for each, the user agents it names and its rules.
robotsGroups <- function(lines) {
  lines <- trimws(sub("#.*$", "", lines))
  lines <- lines[nzchar(lines)]
  groups <- list(); agents <- character(0); rules <- NULL; inRules <- FALSE
  flush <- function() {
    if (length(agents))
      groups[[length(groups) + 1]] <<- list(agents = tolower(agents), rules = rules)
  }
  for (line in lines) {
    key <- tolower(trimws(sub(":.*$", "", line)))
    value <- trimws(sub("^[^:]*:", "", line))
    if (key == "user-agent") {
      if (inRules) { flush(); agents <- character(0); rules <- NULL; inRules <- FALSE }
      agents <- c(agents, value)
    } else if (key %in% c("allow", "disallow")) {
      inRules <- TRUE
      rules <- rbind(rules, data.frame(allow = key == "allow", path = value))
    } else stop("a line this test does not read: ", line)
  }
  flush()
  groups
}

# May this crawler fetch this address?  RFC 9309 as Google applies it: the
# group that names the crawler, else the * group; within it the rule with the
# longest path wins and, of two as long, the Allow; * matches any run of
# characters and a closing $ the end of the address.
robotsAllowed <- function(groups, agent, url) {
  named <- Filter(function(g) tolower(agent) %in% g$agents, groups)
  group <- if (length(named)) named[[1]] else Filter(function(g) "*" %in% g$agents, groups)[[1]]
  rules <- group$rules[nzchar(group$rules$path), ]
  matches <- vapply(rules$path, function(p) {
    anchored <- grepl("\\$$", p)
    parts <- strsplit(sub("\\$$", "", p), "*", fixed = TRUE)[[1]]
    quoted <- vapply(parts, function(s) if (nzchar(s)) paste0("\\Q", s, "\\E") else "", "")
    pattern <- paste0("^", paste(quoted, collapse = ".*"),
                      if (grepl("\\*$", sub("\\$$", "", p))) ".*" else "",
                      if (anchored) "$" else "")
    grepl(pattern, url, perl = TRUE)
  }, logical(1))
  if (!any(matches)) return(TRUE)
  hit <- rules[matches, ]
  hit <- hit[order(-nchar(hit$path), -hit$allow), ]
  hit$allow[1]
}

test_that("robots.txt sits beside app.R, where Shiny serves it at /robots.txt", {
  path <- robotsFile()
  expect_true(file.exists(file.path(dirname(dirname(path)), "app.R")))
  text <- readChar(path, file.size(path), useBytes = TRUE)
  expect_false(grepl("[^\\x01-\\x7f]", text, perl = TRUE, useBytes = TRUE))
  expect_true(grepl("\n$", text))
})

test_that("www is kept out of the built package", {
  ignore <- testthat::test_path("..", "..", ".Rbuildignore")
  skip_if_not(file.exists(ignore), "no .Rbuildignore (not a source checkout)")
  expect_true("^www$" %in% readLines(ignore, warn = FALSE))
})

test_that("search engines may crawl the pages and the API guide", {
  groups <- robotsGroups(readLines(robotsFile(), warn = FALSE))
  for (agent in c("Googlebot", "bingbot", "DuckDuckBot"))
    for (url in c("/", "/api/", "/api/index.html", "/robots.txt"))
      expect_true(robotsAllowed(groups, agent, url), info = paste(agent, url))
})

test_that("search engines are asked not to crawl an address with a query string", {
  groups <- robotsGroups(readLines(robotsFile(), warn = FALSE))
  for (url in c("/?_inputs_&weight=70&_values_&DT=%5B%5D", "/?scenario=codeine-cyp2d6",
                "/?help=apis", "/?case=low-flow-anesthesia", "/api/?x=1", "/?"))
    expect_false(robotsAllowed(groups, "Googlebot", url), info = url)
})

test_that("what a page needs to be rendered is crawlable, query string or not", {
  groups <- robotsGroups(readLines(robotsFile(), warn = FALSE))
  # The one request with a query string the three pages make as they load
  # (measured in a browser, 2026-12-27) is GasEngineR's frame of the
  # Visualizer; the rest are the program's and Shiny's own files.
  for (url in c("/stanpumpr-assets/stanpumpR-viewer.html?t=abc&view=machine&tile=1",
                "/stanpumpr-assets/app.js", "/stanpumpr-assets/app.css?v=1",
                "/stanpumpr-assets/gas-engine.js",
                "/shared/shiny.min.js", "/lib/bootstrap/bootstrap.min.css"))
    expect_true(robotsAllowed(groups, "Googlebot", url), info = url)
})

test_that("the link-preview crawlers may fetch a shared case", {
  groups <- robotsGroups(readLines(robotsFile(), warn = FALSE))
  for (agent in c("LinkedInBot", "Twitterbot"))
    for (url in c("/", "/?_inputs_&weight=70", "/?scenario=codeine-cyp2d6"))
      expect_true(robotsAllowed(groups, agent, url), info = paste(agent, url))
})

test_that("the matcher itself refuses what a rule refuses", {
  groups <- robotsGroups(c("User-agent: a", "User-agent: b", "Disallow: /x", "Allow: /x/y$",
                           "User-agent: *", "Disallow: /"))
  expect_false(robotsAllowed(groups, "a", "/x/z"))
  expect_true(robotsAllowed(groups, "B", "/x/y"))
  expect_false(robotsAllowed(groups, "b", "/x/yz"))
  expect_true(robotsAllowed(groups, "a", "/other"))
  expect_false(robotsAllowed(groups, "c", "/other"))
})
