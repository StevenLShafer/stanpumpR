# The weekly check of the pinned dependencies against OSV
# (data-raw/dependencyAdvisories.R, .github/workflows/dependency-advisories.yaml;
# Steven L. Shafer, 2026-12-28, "Add weekly check").
#
# data-raw/ and .github/ are not in the built package, so these run only from a
# source checkout, and the file is in check-standard.yaml's list of such tests.
# No test here touches the network: the two calls to OSV are arguments of the
# check, and every test passes its own.

dependencyRoot <- function() {
  root <- normalizePath(file.path(testthat::test_path(), "..", ".."), mustWork = FALSE)
  if (!file.exists(file.path(root, "data-raw", "dependencyAdvisories.R")) ||
      !dir.exists(file.path(root, ".github", "workflows")))
    testthat::skip("not a source checkout")
  root
}

dependencyScript <- function(root = dependencyRoot()) {
  env <- new.env(parent = globalenv())
  sys.source(file.path(root, "data-raw", "dependencyAdvisories.R"), envir = env)
  env
}

# A small repository: an renv.lock and one npm lockfile, with an accepted list
dependencyFixture <- function(accepted = character(0), github = FALSE) {
  root <- tempfile("deps")
  dir.create(file.path(root, "web"), recursive = TRUE)
  packages <- list(
    alpha = list(Package = "alpha", Version = "1.0.0", Source = "Repository", Repository = "CRAN"),
    beta = list(Package = "beta", Version = "2.1", Source = "Repository", Repository = "RSPM"),
    gamma = list(Package = "gamma", Version = "3.14.0", Source = "Bioconductor"))
  if (github)
    packages$delta <- list(Package = "delta", Version = "0.1", Source = "GitHub", RemoteRepo = "delta")
  writeLines(jsonlite::toJSON(list(R = list(Version = "4.6.1"), Packages = packages),
                              auto_unbox = TRUE), file.path(root, "renv.lock"))
  # written out, since the root entry's key is the empty string, which R
  # cannot name a list element in a call
  writeLines(c(
    '{"lockfileVersion": 3, "packages": {',
    '  "": {"name": "this-project", "version": "0.0.0"},',
    '  "node_modules/widget": {"version": "6.2.2"},',
    '  "node_modules/@scope/tool": {"version": "0.25.0"},',
    '  "node_modules/widget/node_modules/helper": {"version": "1.2.3"},',
    '  "node_modules/other/node_modules/helper": {"version": "1.2.3"},',
    '  "node_modules/aliased": {"name": "real-name", "version": "9.0.0"},',
    '  "node_modules/linked": {"link": true, "resolved": "../linked"}',
    '}}'), file.path(root, "web", "package-lock.json"))
  writeLines(c("# a comment line", "id,package,reason,decided_by,date", accepted),
             file.path(root, "accepted.csv"))
  root
}
FIXTURE_LOCKFILES <- c(r = "renv.lock", npm = "web/package-lock.json")

# OSV, as far as the check can tell: `advisories` names the ids standing against
# "<ecosystem>/<name>@<version>", `records` what GET returns for an id
fakeOsv <- function(advisories = list(), records = list()) {
  seen <- new.env()
  seen$batches <- list()
  list(
    seen = seen,
    post = function(queries) {
      seen$batches[[length(seen$batches) + 1L]] <- queries
      list(results = lapply(queries, function(q) {
        key <- sprintf("%s/%s@%s", q$package$ecosystem, q$package$name, q$version)
        ids <- advisories[[key]]
        if (is.null(ids)) list() else list(vulns = lapply(ids, function(id) list(id = id, modified = "2026-01-01T00:00:00Z")))
      }))
    },
    get = function(id) {
      record <- records[[id]]
      if (is.null(record)) list(id = id, summary = paste("summary of", id)) else c(list(id = id), record)
    })
}

runCheck <- function(env, root, osv, summary = "") {
  out <- NULL
  text <- utils::capture.output(
    out <- env$checkDependencyAdvisories(root, lockfiles = FIXTURE_LOCKFILES, accepted = "accepted.csv",
                                         post = osv$post, get = osv$get, summary = summary))
  list(ok = out, text = paste(text, collapse = "\n"))
}

test_that("the repository's own lockfiles are read whole", {
  root <- dependencyRoot()
  env <- dependencyScript(root)
  deps <- env$lockedDependencies(root)
  expect_identical(names(deps), env$DEPENDENCY_ADVISORY_COLUMNS)
  for (lockfile in env$DEPENDENCY_LOCKFILES)
    expect_true(file.exists(file.path(root, lockfile)), info = lockfile)
  # every package renv.lock pins, each with a version and an ecosystem OSV has
  pinned <- jsonlite::fromJSON(file.path(root, "renv.lock"), simplifyVector = FALSE)$Packages
  fromR <- deps[deps$lockfile == "renv.lock", ]
  expect_setequal(fromR$name, names(pinned))
  expect_true(all(nzchar(deps$version)))
  expect_false(anyNA(deps$ecosystem))
  expect_true(all(fromR$ecosystem %in% c("CRAN", "Bioconductor")))
  # the library the Visualizer bundles, at the version its manifest asks for
  manifest <- jsonlite::fromJSON(file.path(root, "tools", "viewer", "build", "package.json"))
  three <- deps[deps$ecosystem == "npm" & deps$name == "three", ]
  expect_identical(nrow(three), 1L)
  expect_identical(three$version, manifest$dependencies$three)
})

test_that("renv.lock: the ecosystem follows where a package comes from", {
  env <- dependencyScript()
  root <- dependencyFixture(github = TRUE)
  deps <- env$dependenciesOfRenvLock(file.path(root, "renv.lock"), "renv.lock")
  expect_identical(deps$name, c("alpha", "beta", "gamma", "delta"))
  expect_identical(deps$version, c("1.0.0", "2.1", "3.14.0", "0.1"))
  # a mirror's name is still CRAN; a GitHub remote has no ecosystem to ask about
  expect_identical(deps$ecosystem, c("CRAN", "CRAN", "Bioconductor", NA))
  # a package with no version cannot be looked up, and is said
  bad <- tempfile(fileext = ".lock")
  writeLines('{"Packages": {"x": {"Package": "x", "Source": "Repository", "Repository": "CRAN"}}}', bad)
  expect_error(env$dependenciesOfRenvLock(bad), "pins no version")
  writeLines('{"Packages": {}}', bad)
  expect_error(env$dependenciesOfRenvLock(bad), "names no packages")
})

test_that("an npm lockfile: nested copies, scopes, aliases and links", {
  env <- dependencyScript()
  root <- dependencyFixture()
  deps <- env$dependenciesOfNpmLock(file.path(root, "web", "package-lock.json"), "web/package-lock.json")
  expect_true(all(deps$ecosystem == "npm"))
  # the root entry and the link are not releases; the two nested copies of one
  # version are one package; the alias is looked up under its real name
  expect_setequal(paste(deps$name, deps$version),
                  c("widget 6.2.2", "@scope/tool 0.25.0", "helper 1.2.3", "real-name 9.0.0"))
  old <- tempfile(fileext = ".json")
  writeLines('{"lockfileVersion": 1, "dependencies": {"a": {"version": "1.0.0"}}}', old)
  expect_error(env$dependenciesOfNpmLock(old), "no `packages` map")
})

test_that("the answers are matched to the packages asked about, across batches", {
  env <- dependencyScript()
  deps <- data.frame(ecosystem = c("CRAN", NA, "npm", "npm", "CRAN"),
                     name = c("a", "skipped", "b", "c", "d"),
                     version = c("1", "1", "2", "3", "4"), lockfile = "x", stringsAsFactors = FALSE)
  osv <- fakeOsv(list("npm/b@2" = c("GHSA-1", "GHSA-2"), "CRAN/d@4" = "RSEC-2026-1"))
  ids <- env$dependencyAdvisoryIds(deps, post = osv$post, batch = 3L)
  expect_identical(ids, list(character(0), character(0), c("GHSA-1", "GHSA-2"), character(0), "RSEC-2026-1"))
  # four packages asked about in batches of three; the one with no ecosystem never sent
  expect_identical(lengths(osv$seen$batches), c(3L, 1L))
  sent <- unlist(lapply(osv$seen$batches, function(b) vapply(b, function(q) q$package$name, "")))
  expect_identical(sent, c("a", "b", "c", "d"))
  expect_identical(osv$seen$batches[[1]][[2]],
                   list(package = list(ecosystem = "npm", name = "b"), version = "2"))
  # nothing to ask about is not an error
  expect_identical(env$dependencyAdvisoryIds(deps[2, ], post = function(q) stop("asked")), list(character(0)))
})

test_that("a second page is asked for only where OSV said there was more", {
  env <- dependencyScript()
  deps <- data.frame(ecosystem = "npm", name = c("a", "b"), version = "1", lockfile = "x",
                     stringsAsFactors = FALSE)
  calls <- list()
  post <- function(queries) {
    calls[[length(calls) + 1L]] <<- queries
    if (length(calls) == 1L)
      list(results = list(list(vulns = list(list(id = "A-1"))),
                          list(vulns = list(list(id = "B-1")), next_page_token = "tok")))
    else
      list(results = list(list(vulns = list(list(id = "B-2")))))
  }
  ids <- env$dependencyAdvisoryIds(deps, post = post)
  expect_identical(ids, list("A-1", c("B-1", "B-2")))
  expect_length(calls, 2L)
  expect_length(calls[[2]], 1L)
  expect_identical(calls[[2]][[1]]$package$name, "b")
  expect_identical(calls[[2]][[1]]$page_token, "tok")
})

test_that("an answer that cannot be matched, or no answer, stops the check", {
  env <- dependencyScript()
  root <- dependencyFixture()
  short <- list(post = function(queries) list(results = list(list())), get = function(id) list(id = id))
  expect_error(runCheck(env, root, short), "cannot be matched")
  down <- list(post = function(queries) stop("the OSV request failed (curl exit 6)"),
               get = function(id) list(id = id))
  expect_error(runCheck(env, root, down), "OSV request failed")
  noId <- list(post = function(queries) list(results = lapply(queries, function(q) list(vulns = list(list(modified = "x"))))),
               get = function(id) list(id = id))
  expect_error(runCheck(env, root, noId), "without an id")
  # and a missing lockfile is not read as "no dependencies"
  expect_error(env$checkDependencyAdvisories(root, lockfiles = c(r = "nowhere.lock"), accepted = "accepted.csv",
                                             post = short$post, get = short$get, summary = ""),
               "lockfile not found")
})

test_that("a clean answer passes and says how much it looked at", {
  env <- dependencyScript()
  root <- dependencyFixture()
  result <- runCheck(env, root, fakeOsv())
  expect_true(result$ok)
  expect_match(result$text, "No advisory stands against a pinned version", fixed = TRUE)
  expect_match(result$text, "Checked 7 pinned packages", fixed = TRUE)
  expect_match(result$text, "2 from CRAN, 1 from Bioconductor, 4 from npm", fixed = TRUE)
  # and never without saying what a clean answer is not
  expect_match(result$text, "does not mean a package is free of malware", fixed = TRUE)
  expect_match(result$text, "bundled inside an R package", fixed = TRUE)
})

test_that("an advisory against a pinned version fails the check and is named", {
  env <- dependencyScript()
  root <- dependencyFixture()
  osv <- fakeOsv(list("npm/widget@6.2.2" = "GHSA-hf66-r44g-p7j9"),
                 list("GHSA-hf66-r44g-p7j9" = list(summary = "ReDoS in\nwidget | numeric helper",
                                                   aliases = list("CVE-2021-23446"),
                                                   database_specific = list(severity = "HIGH"))))
  summary <- tempfile(fileext = ".md")
  result <- runCheck(env, root, osv, summary = summary)
  expect_false(result$ok)
  expect_match(result$text, "1 advisory(ies) stand against a pinned version", fixed = TRUE)
  expect_match(result$text,
               "| widget | 6.2.2 | npm | web/package-lock.json | [GHSA-hf66-r44g-p7j9](https://osv.dev/vulnerability/GHSA-hf66-r44g-p7j9) | HIGH | ReDoS in widget numeric helper |",
               fixed = TRUE)
  # the same report in the workflow's summary
  expect_match(paste(readLines(summary), collapse = "\n"), "GHSA-hf66-r44g-p7j9", fixed = TRUE)
})

test_that("an accepted advisory passes, by its id or an alias, for its own package only", {
  env <- dependencyScript()
  osvFor <- function() fakeOsv(list("npm/widget@6.2.2" = "GHSA-hf66-r44g-p7j9"),
                               list("GHSA-hf66-r44g-p7j9" = list(summary = "ReDoS", aliases = list("CVE-2021-23446"))))
  byId <- dependencyFixture("GHSA-hf66-r44g-p7j9,widget,the helper is never reached,Steven L. Shafer,2026-12-28")
  result <- runCheck(env, byId, osvFor())
  expect_true(result$ok)
  expect_match(result$text, "Accepted, with the reason on record", fixed = TRUE)
  expect_match(result$text, "| widget | 6.2.2 |", fixed = TRUE)
  byAlias <- dependencyFixture("CVE-2021-23446,widget,the helper is never reached,Steven L. Shafer,2026-12-28")
  expect_true(runCheck(env, byAlias, osvFor())$ok)
  # the same advisory accepted for another package does not cover this one,
  # and that row is said to match nothing
  other <- dependencyFixture("GHSA-hf66-r44g-p7j9,helper,reason,Steven L. Shafer,2026-12-28")
  result <- runCheck(env, other, osvFor())
  expect_false(result$ok)
  expect_match(result$text, "Accepted rows that match nothing now", fixed = TRUE)
  expect_match(result$text, "- GHSA-hf66-r44g-p7j9 for helper", fixed = TRUE)
})

test_that("a withdrawn advisory does not fail the check", {
  env <- dependencyScript()
  root <- dependencyFixture()
  osv <- fakeOsv(list("CRAN/alpha@1.0.0" = "RSEC-2026-9"),
                 list("RSEC-2026-9" = list(summary = "withdrawn", withdrawn = "2026-06-01T00:00:00Z")))
  result <- runCheck(env, root, osv)
  expect_true(result$ok)
  expect_false(grepl("RSEC-2026-9", result$text, fixed = TRUE))
})

test_that("a package OSV has no ecosystem for is said, not passed over", {
  env <- dependencyScript()
  root <- dependencyFixture(github = TRUE)
  osv <- fakeOsv()
  result <- runCheck(env, root, osv)
  expect_true(result$ok)
  expect_match(result$text, "Not checked, because OSV has no ecosystem", fixed = TRUE)
  expect_match(result$text, "- delta 0.1 (renv.lock)", fixed = TRUE)
  sent <- unlist(lapply(osv$seen$batches, function(b) vapply(b, function(q) q$package$name, "")))
  expect_false("delta" %in% sent)
})

test_that("the accepted list: its own file reads, and a row without a reason is refused", {
  root <- dependencyRoot()
  env <- dependencyScript(root)
  shipped <- env$dependencyAccepted(file.path(root, env$DEPENDENCY_ADVISORY_ACCEPTED))
  expect_identical(names(shipped), env$DEPENDENCY_ACCEPTED_COLUMNS)
  # a row there is a decision with a person's name and a date on it
  if (nrow(shipped) > 0) {
    expect_true(all(grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", shipped$date)))
    expect_true(all(nzchar(shipped$decided_by)))
  }
  bad <- tempfile(fileext = ".csv")
  writeLines(c("id,package,reason,decided_by,date", "GHSA-1,widget,,Steven L. Shafer,2026-12-28"), bad)
  expect_error(env$dependencyAccepted(bad), "needs an id, a package, a reason")
  writeLines(c("id,package,reason", "GHSA-1,widget,why"), bad)
  expect_error(env$dependencyAccepted(bad), "lacks the column")
  expect_identical(nrow(env$dependencyAccepted(file.path(tempdir(), "no-such-file.csv"))), 0L)
})

test_that("an advisory id reaches a command line only if it looks like one", {
  env <- dependencyScript()
  expect_error(env$osvGet("GHSA-1; rm -rf ."), "not an advisory id")
  expect_error(env$osvGet("$(id)"), "not an advisory id")
  expect_error(env$osvGet("a/../b"), "not an advisory id")
})

test_that("a request that fails is an error, and its arguments reach curl whole", {
  skip_if(Sys.which("curl") == "", "curl is not installed")
  env <- dependencyScript()
  # a file: address exercises the same call with no network
  dir <- tempfile("answers")
  dir.create(dir)
  file <- file.path(dir, "answer.json")
  writeLines('{"results": []}', file)
  expect_identical(jsonlite::fromJSON(env$osvCurl(paste0("file://", file)))$results, list())
  expect_error(env$osvCurl(paste0("file://", file.path(dir, "absent.json"))), "OSV request failed")
  # an argument with a space in it is one argument: unquoted, the shell would
  # hand curl "Type:" and "application/json" as two more addresses to fetch,
  # and the call would fail on them
  expect_identical(jsonlite::fromJSON(env$osvCurl(c("--header", "Content-Type: application/json",
                                                    paste0("file://", file))))$results, list())
})

test_that("the workflow asks weekly, on a lockfile's change and by hand, with nothing to protect", {
  root <- dependencyRoot()
  env <- dependencyScript(root)
  w <- readLines(file.path(root, ".github", "workflows", "dependency-advisories.yaml"))
  code <- w[!grepl("^\\s*#", w)]
  # weekly: a five-field cron with a day of the week
  cron <- sub("^\\s*- cron: '(.*)'\\s*$", "\\1", grep("- cron:", code, value = TRUE))
  expect_length(cron, 1L)
  fields <- strsplit(cron, " +")[[1]]
  expect_length(fields, 5L)
  expect_match(fields[5], "^[0-6]$")
  expect_true(any(grepl("^\\s*workflow_dispatch:", code)))
  expect_true(any(grepl("^\\s*pull_request:", code)))
  expect_false(any(grepl("pull_request_target", code, fixed = TRUE)))
  # every file the check reads starts a run when a pull request changes it
  paths <- sub("^\\s*- '(.*)'\\s*$", "\\1", grep("^\\s*- '", code, value = TRUE))
  for (needed in c(env$DEPENDENCY_LOCKFILES, env$DEPENDENCY_ADVISORY_ACCEPTED,
                   "data-raw/dependencyAdvisories.R", ".github/workflows/dependency-advisories.yaml")) {
    expect_true(needed %in% paths, info = needed)
    expect_true(file.exists(file.path(root, needed)), info = needed)
  }
  # read-only, and no secret: a fork's pull request can run it
  permissions <- grep("^\\s*(contents|pull-requests|issues|actions|id-token|packages|checks|statuses|deployments|security-events):",
                      code, value = TRUE)
  expect_identical(trimws(permissions), "contents: read")
  expect_false(any(grepl("secrets.", code, fixed = TRUE)))
  # it runs the check, and a FALSE fails the job
  expect_true(any(grepl('source("data-raw/dependencyAdvisories.R"); if (!checkDependencyAdvisories()) quit(status = 1)',
                        code, fixed = TRUE)))
  # the production deploy is triggered by the workflow NAMED R-CMD-check
  expect_false(any(grepl("^name:\\s*R-CMD-check\\s*$", code)))
})
