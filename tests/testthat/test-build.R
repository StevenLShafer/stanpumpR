# The build the app names in its debug log and the Source link's tooltip
# (stanpumpRBuild(), R/app_globals.R).  (Claude Code, 2026-10-14.)

test_that("the commit comes from the deploy's config first, then the DESCRIPTION, else is not recorded", {
  # soak = NULL throughout: these are about the commit, and the shipped marker
  # would otherwise add itself to every label.
  desc <- list(Version = "1.2.3", RemoteSha = "0c2bf5439c1b46a49e877e268a0f5fab1db6a75d")
  b <- stanpumpRBuild(desc, config = list(commit = "4da8bf7abcdef0123456789"), soak = NULL)
  expect_equal(b$version, "1.2.3")
  expect_equal(b$commit, "4da8bf7abcdef0123456789")
  expect_equal(b$label, "stanpumpR 1.2.3, commit 4da8bf7")

  b <- stanpumpRBuild(desc, config = list(debug = 0), soak = NULL)
  expect_equal(b$commit, "0c2bf5439c1b46a49e877e268a0f5fab1db6a75d")
  expect_equal(b$label, "stanpumpR 1.2.3, commit 0c2bf54")

  b <- stanpumpRBuild(list(Version = "1.2.3"), config = NULL, soak = NULL)
  expect_true(is.na(b$commit))
  expect_equal(b$label, "stanpumpR 1.2.3, commit not recorded")
  # An empty commit setting is no commit
  expect_true(is.na(stanpumpRBuild(list(Version = "1.2.3"), config = list(commit = ""))$commit))
})

test_that("the installed package has a version and the label is one line", {
  b <- stanpumpRBuild()
  expect_false(is.na(b$version))
  expect_match(b$label, "^stanpumpR \\S+, commit ")
})

# The soak deployment's marker (soakDeploy(), R/app_globals.R): a build number
# for a host that publishes from git and so records no commit, which is what an
# audit report has to name.  (Claude Code, 2026-12-11.)

writeDeployJson <- function(text) {
  path <- tempfile(fileext = ".json")
  writeLines(text, path)
  path
}

test_that("a soak marker is read only when it carries a build above zero", {
  expect_null(soakDeploy(file.path(tempdir(), "no-such-deploy-file.json")))
  expect_null(soakDeploy(NA_character_))
  expect_null(soakDeploy(character(0)))

  # The value the repository holds between audits: present, and no marker
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": 0, "soakRound": 0}')))

  # Malformed, or a build that is not a number, is no marker rather than an error
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": ')))
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": "not a number"}')))
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": {"nested": 1}}')))
  expect_null(soakDeploy(writeDeployJson('[1, 2, 3]')))
  expect_null(soakDeploy(writeDeployJson('{"soakBuild": -2}')))

  s <- soakDeploy(writeDeployJson(
    '{"soakBuild": 3, "soakRound": 2, "soakPublished": "2026-12-14"}'))
  expect_equal(s$build, 3L)
  expect_equal(s$round, 2L)
  expect_equal(s$published, "2026-12-14")

  # A marker with no publish date is still a marker
  s <- soakDeploy(writeDeployJson('{"soakBuild": 1}'))
  expect_equal(s$build, 1L)
  expect_true(is.na(s$round))
  expect_true(is.na(s$published))
})

test_that("the label names the soak build where there is one, and is unchanged where there is not", {
  desc <- list(Version = "1.2.3")

  expect_equal(stanpumpRBuild(desc, config = NULL, soak = NULL)$label,
               "stanpumpR 1.2.3, commit not recorded")

  # The case this exists for: Connect Cloud, which records no commit
  expect_equal(
    stanpumpRBuild(desc, config = NULL,
                   soak = list(build = 1L, round = 1L, published = "2026-12-11"))$label,
    "stanpumpR 1.2.3, commit not recorded, soak build 1 of 2026-12-11")

  # A commit and a soak build are not exclusive, and the commit still leads
  expect_equal(
    stanpumpRBuild(desc, config = list(commit = "4da8bf7abcdef0123456789"),
                   soak = list(build = 2L, round = 1L, published = NA_character_))$label,
    "stanpumpR 1.2.3, commit 4da8bf7, soak build 2")

  expect_equal(stanpumpRBuild(desc, config = NULL, soak = NULL)$soak, NULL)
})

test_that("the shipped marker parses, and ships with no build", {
  path <- system.file("extdata", "deploy.json", package = "stanpumpR")
  skip_if(!nzchar(path), "deploy.json is not in the installed package")
  value <- jsonlite::fromJSON(path, simplifyVector = TRUE)
  expect_true(is.list(value))
  expect_true(all(c("soakBuild", "soakRound", "soakPublished", "pendingDeploy") %in% names(value)))
  build <- suppressWarnings(as.integer(value$soakBuild))
  expect_false(is.na(build))
  expect_gte(build, 0L)
  # The soak publishes from master, so master carries the marker: it is bumped
  # in the commit before each republish and mapped to its commit in
  # docs/audits/ui-soak/README.md.  A build above 0 names the day it went up.
  if (build > 0L)
    expect_match(as.character(value$soakPublished), "^[0-9]{4}-[0-9]{2}-[0-9]{2}$")
})

# When the running copy was deployed (deployedAt(), R/app_globals.R), which
# every exported figure carries so that a picture a user sends back names the
# code that drew it.  (Claude Code, 2026-12-23.)

describedAs <- function(package = "stanpumpR") {
  root <- tempfile()
  dir.create(root)
  writeLines(c(paste0("Package: ", package), "Version: 9.9.9"),
             file.path(root, "DESCRIPTION"))
  root
}

test_that("the deploy time comes from the config first, then the DESCRIPTION's Built", {
  built <- list(Built = "R 4.6.1; ; 2026-12-23 07:01:12 UTC; unix")

  # The config wins, as it does for the commit
  expect_equal(deployedAt(built, config = list(deployed = "2026-12-22 23:01:00"),
                          root = tempfile()),
               "2026-12-22 23:01 UTC")

  # ... then an installed package's own Built field
  expect_equal(deployedAt(built, config = NULL, root = tempfile()),
               "2026-12-23 07:01 UTC")

  # An unreadable value falls through rather than being shown as it stands
  expect_true(is.na(deployedAt(list(Built = "R 4.6.1; ; not a time; unix"),
                               config = list(deployed = "nonsense"),
                               root = tempfile())))
})

test_that("a checkout of this package dates the build by its DESCRIPTION, and another's does not", {
  mine <- describedAs("stanpumpR")
  when <- deployedAt(description = NULL, config = NULL, root = mine)
  expect_match(when, "^[0-9]{4}-[0-9]{2}-[0-9]{2} [0-9]{2}:[0-9]{2} UTC$")
  expect_equal(when, format(file.info(file.path(mine, "DESCRIPTION"))$mtime,
                            "%Y-%m-%d %H:%M UTC", tz = "UTC"))

  # Someone else's project, which an installed copy may be run inside: the
  # reason commitFromCheckout() checks the same thing.
  expect_true(is.na(deployedAt(description = NULL, config = NULL,
                               root = describedAs("someoneElse"))))

  # Nothing at all
  expect_true(is.na(deployedAt(description = NULL, config = NULL,
                               root = tempfile())))
})

test_that("the build label names the deploy time when one is known, and not when none is", {
  desc <- list(Version = "1.2.3", RemoteSha = "0c2bf5439c1b46a49e877e268a0f5fab1db6a75d")
  b <- stanpumpRBuild(desc, config = NULL, soak = NULL,
                      deployed = "2026-12-22 23:01 UTC")
  expect_equal(b$deployed, "2026-12-22 23:01 UTC")
  expect_equal(b$label,
               "stanpumpR 1.2.3, commit 0c2bf54, deployed 2026-12-22 23:01 UTC")

  # No deploy time is simply left out: the label never says "not recorded" of
  # a time, since the commit is what reproduces a report.
  b <- stanpumpRBuild(desc, config = NULL, soak = NULL, deployed = NA_character_)
  expect_true(is.na(b$deployed))
  expect_equal(b$label, "stanpumpR 1.2.3, commit 0c2bf54")
  expect_equal(stanpumpRBuild(desc, config = NULL, soak = NULL,
                              deployed = "")$label,
               "stanpumpR 1.2.3, commit 0c2bf54")
})

test_that("the shipped marker adds no soak suffix, so no figure claims to be a soak build", {
  path <- system.file("extdata", "deploy.json", package = "stanpumpR")
  skip_if(!nzchar(path), "deploy.json is not in the installed package")
  # Until 2026-12-23 the file shipped soakBuild 4, so the production item's
  # own tooltip read ", soak build 4 of 2026-12-13" -- a soak that ended
  # before that content item existed.  It is printed on every figure now.
  expect_null(soakDeploy(path))
  expect_false(grepl("soak build", stanpumpRBuild()$label, fixed = TRUE))
})

# The stamp itself (withBuildStamp(), R/sendSlide.R).

test_that("an exported figure carries the build as a caption", {
  plotObject <- ggplot2::ggplot(data.frame(x = 1, y = 1), ggplot2::aes(x, y)) +
    ggplot2::geom_point()
  expect_null(plotObject$labels$caption)

  stamped <- withBuildStamp(plotObject, label = "stanpumpR 1.2.3, commit abc1234")
  expect_equal(stamped$labels$caption, "stanpumpR 1.2.3, commit abc1234")

  # Nothing to stamp, or nothing to say: the plot is returned as it stands,
  # never with an empty or NA caption printed on it.
  expect_null(withBuildStamp(NULL))
  for (bad in list(NA_character_, "", character(0), c("a", "b"), 7))
    expect_null(withBuildStamp(plotObject, label = bad)$labels$caption)
})

test_that("the checkout is dated by the commit's own file, not by DESCRIPTION", {
  skip_if(!nzchar(Sys.which("git")), "git is not on the path")
  root <- tempfile()
  dir.create(root)
  run <- function(...) suppressWarnings(system2("git", c("-C", shQuote(root), ...),
                                                stdout = TRUE, stderr = TRUE))
  run("init", "-q")
  run("config", "user.email", "t@example.com")
  run("config", "user.name", "T")
  writeLines(c("Package: stanpumpR", "Version: 0.0.0"), file.path(root, "DESCRIPTION"))
  run("add", "-A")
  run("commit", "-qm", "one")

  head <- trimws(readLines(file.path(root, ".git", "HEAD"), n = 1, warn = FALSE))
  ref <- file.path(root, ".git", trimws(sub("^ref:", "", head)))
  skip_if(!file.exists(ref), "this git packs its refs")

  # One walk answers both, so the commit and its date cannot come from
  # different places
  expect_equal(normalizePath(commitFromCheckout(root, want = "file"), winslash = "/"),
               normalizePath(ref, winslash = "/"))

  # A fast-forward pull rewrites the ref and leaves DESCRIPTION alone
  # (measured 2026-12-23), so the two are set apart here and the ref must win
  described <- file.path(root, "DESCRIPTION")
  Sys.setFileTime(described, as.POSIXct("2020-01-02 03:04:00", tz = "UTC"))
  Sys.setFileTime(ref, as.POSIXct("2021-06-07 08:09:00", tz = "UTC"))
  expect_equal(deployedAt(description = NULL, config = NULL, root = root),
               "2021-06-07 08:09 UTC")

  # With no git metadata at all -- a bundle the host unpacked -- DESCRIPTION
  # is the only thing written, and its own time is the answer
  unlink(file.path(root, ".git"), recursive = TRUE)
  expect_true(is.na(commitFromCheckout(root, want = "file")))
  expect_equal(deployedAt(description = NULL, config = NULL, root = root),
               "2020-01-02 03:04 UTC")
})

test_that("a deploy time is taken only when the whole value is a timestamp", {
  at <- function(s) deployedAt(NULL, config = list(deployed = s), root = tempfile())

  # The forms a workflow or an operator would write, ISO-8601 included
  expect_equal(at("2026-12-22 23:01:00"), "2026-12-22 23:01 UTC")
  expect_equal(at("2026-12-22 23:01"), "2026-12-22 23:01 UTC")
  expect_equal(at("2026-12-23 07:01:12 UTC"), "2026-12-23 07:01 UTC")
  expect_equal(at("2026-12-22T23:01:00Z"), "2026-12-22 23:01 UTC")
  expect_equal(at("2026-12-22T23:01:00+00:00"), "2026-12-22 23:01 UTC")

  # R's own parser takes a date-only format and ignores what follows, so each
  # of these read as midnight before the shape was checked -- the ISO one by
  # 23 hours, on a value that is not even malformed (CodeRabbit on PR 1391).
  # A bare date is refused too: it carries no time to report.
  expect_true(is.na(at("2026-12-22 not a time")))
  expect_true(is.na(at("2026-12-22 23:01:00 and then some")))
  expect_true(is.na(at("2026-12-22")))
  expect_true(is.na(at("nonsense")))
  # Shaped like a timestamp, but no such date
  expect_true(is.na(at("2026-13-45 00:00")))

  # ... and a value that cannot be read falls THROUGH to the next source,
  # rather than standing in front of it with a wrong answer
  expect_equal(deployedAt(list(Built = "R 4.6.1; ; 2026-12-23 07:01:12 UTC; unix"),
                          config = list(deployed = "2026-12-22 not a time"),
                          root = tempfile()),
               "2026-12-23 07:01 UTC")
})
